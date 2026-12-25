/**
 * SSO discovery for organization-based sign-in.
 *
 * The canister resolves an organization domain to its OIDC configuration and
 * caches the result; this module validates the domain, starts or refreshes
 * that resolution with `discover_sso`, reads it with
 * `get_sso_discovery_status`, and shapes the result for the auth UI.
 */
import { anonymousActor, anonymousAgent, canisterId } from "$lib/globals";
import type { SsoDiscovery } from "$lib/generated/internet_identity_types";
import { nanosToMillis } from "$lib/utils/time";

/** How long one lookup waits for the configuration before it times out. */
const LOOKUP_BUDGET_MILLIS = 30_000;

/**
 * How many times one lookup calls `discover_sso`. The canister starts no fetch
 * when its outcall capacity is exhausted or a failed fetch is still in backoff,
 * and a call while a fetch is running starts no second one, so a few calls
 * spread over the lookup are enough. With gaps of 1, 2, …, 6 seconds between
 * them, the seventh call comes 21 seconds into the lookup.
 */
const MAX_DISCOVER_SSO_CALLS = 7;

/**
 * How much the wait after a `Pending` read grows with each `discover_sso` call
 * made: 1 second after the first call, then 2, 3, … seconds.
 */
const PENDING_GAP_STEP_MILLIS = 1_000;

/** The longest wait after a `Pending` read. */
const MAX_PENDING_GAP_MILLIS = 6_000;

/** Resolved SSO configuration for a domain. */
export interface SsoDiscoveryResult {
  /**
   * The organization domain the user typed on the SSO screen. Carried through
   * so downstream code can label the resulting credential by the SSO
   * provenance rather than by the underlying IdP's issuer.
   */
  domain: string;
  /** The org's primary OIDC client. */
  clientId: string;
  /** The client to run the ceremony against for the target origin; equals {@link clientId} when no origin was passed. */
  resolvedClientId: string;
  /**
   * How long a sign-in through this domain stays valid, in nanoseconds, from the
   * domain's `session_max_age_seconds`, defaulting to eight hours.
   */
  sessionMaxAgeNs: bigint;
  /**
   * Human-readable name for the SSO, if the domain publishes one. Used by the
   * consent UI to render `sso:<domain>:<key>` attribute rows with a friendly
   * prefix (e.g. "DFINITY email:"); falls back to `domain` when absent.
   */
  name?: string;
  discovery: {
    issuer: string;
    authorization_endpoint: string;
    scopes_supported?: string[];
  };
}

/**
 * Raised when a domain's SSO configuration can't be resolved: the origin is
 * gated off (`origin-denied`), the canister reports the resolution failed
 * (`failed`), or it didn't complete in time (`timeout`).
 */
export class DomainNotConfiguredError extends Error {
  readonly reason: "timeout" | "origin-denied" | "failed";
  /**
   * For `failed`: when the canister fetches the domain again, on the browser's
   * clock, so a retry before then fails the same way. Absent when no retry can
   * help.
   */
  readonly retryAfter?: Date;
  /**
   * For `failed`: the canister's explanation, to show as is, when it gives one.
   */
  readonly detail?: string;

  constructor(
    reason: "timeout" | "origin-denied" | "failed",
    retryAfter?: Date,
    detail?: string,
  ) {
    super(`SSO discovery failed (${reason})`);
    this.name = "DomainNotConfiguredError";
    this.reason = reason;
    this.retryAfter = retryAfter;
    this.detail = detail;
  }
}

const MAX_DOMAIN_LENGTH = 253;
const MAX_LABEL_LENGTH = 63;
const DOMAIN_REGEX =
  /^[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?(\.[a-zA-Z0-9]([a-zA-Z0-9-]*[a-zA-Z0-9])?)*$/;

/**
 * `localhost` / `127.0.0.1`, optionally followed by `:<port>`. IPv6 loopback
 * (`[::1]`, etc.) is intentionally not handled — the canister doesn't recognise
 * it either, and the e2e setup uses the hostname form.
 */
const isLoopbackHost = (host: string): boolean => {
  let url: URL;
  try {
    // Parse as a URL authority so the optional `:<port>` is split off for us
    // rather than by hand. Invalid input throws and is treated as non-loopback.
    url = new URL(`http://${host}`);
  } catch {
    return false;
  }
  // A bare `host[:port]` has no path/query/fragment; reject e.g. `localhost/x`.
  if (url.pathname !== "/" || url.search !== "" || url.hash !== "") {
    return false;
  }
  return url.hostname === "localhost" || url.hostname === "127.0.0.1";
};

/**
 * Validate domain input format (DNS name). Loopback hosts (`localhost` and
 * `127.0.0.1`, with or without a port) skip the DNS-format check so e2e tests
 * can use `localhost:11107` without widening the regex. The canister's
 * bare-authority check on the domain is the actual trust gate.
 *
 * @throws {Error} when `domain` is not a valid DNS name.
 */
export const validateDomain = (domain: string): string => {
  const trimmed = domain.trim().toLowerCase();
  if (trimmed.length === 0) {
    throw new Error("Domain cannot be empty");
  }
  if (trimmed.length > MAX_DOMAIN_LENGTH) {
    throw new Error(`Domain too long (max ${MAX_DOMAIN_LENGTH} characters)`);
  }
  if (isLoopbackHost(trimmed)) {
    return trimmed;
  }
  if (!DOMAIN_REGEX.test(trimmed)) {
    throw new Error("Invalid domain format");
  }
  const labels = trimmed.split(".");
  if (labels.length < 2) {
    throw new Error("Domain must have at least two labels");
  }
  for (const label of labels) {
    if (label.length > MAX_LABEL_LENGTH) {
      throw new Error(
        `Domain label too long (max ${MAX_LABEL_LENGTH} characters)`,
      );
    }
  }
  return trimmed;
};

const toResult = (discovery: SsoDiscovery): SsoDiscoveryResult => {
  // `resolved_client_id` is empty only when an origin was supplied and denied by `gate_all_apps`.
  const resolvedClientId = discovery.resolved_client_id[0];
  if (resolvedClientId === undefined) {
    throw new DomainNotConfiguredError("origin-denied");
  }
  return {
    domain: discovery.discovery_domain,
    clientId: discovery.client_id,
    resolvedClientId,
    sessionMaxAgeNs: discovery.session_max_age_ns,
    name: discovery.name[0],
    discovery: {
      issuer: discovery.issuer,
      authorization_endpoint: discovery.authorization_endpoint,
      scopes_supported: discovery.scopes,
    },
  };
};

const throwIfAborted = (signal?: AbortSignal): void => {
  if (signal?.aborted === true) {
    throw new Error("SSO discovery aborted");
  }
};

/**
 * Resolve at `wakeAtMillis` (a `Date.now()` value), at once when that time has
 * passed, early when `signal` aborts, so an aborted lookup makes no further
 * canister call, and early when `call` settles, whether it resolves or
 * rejects. A rejection of `call` is always handled, also after this resolved.
 */
const waitUntil = (
  wakeAtMillis: number,
  signal?: AbortSignal,
  call?: Promise<unknown>,
): Promise<void> =>
  new Promise((resolve) => {
    const delayMillis = wakeAtMillis - Date.now();
    if (delayMillis <= 0 || signal?.aborted === true) {
      call?.catch(() => undefined);
      resolve();
      return;
    }
    const finish = (): void => {
      clearTimeout(timer);
      signal?.removeEventListener("abort", finish);
      resolve();
    };
    const timer = setTimeout(finish, delayMillis);
    signal?.addEventListener("abort", finish, { once: true });
    call?.then(finish, finish);
  });

/**
 * Resolve a domain's SSO configuration. Validates the domain, then runs one
 * sequential loop:
 *
 * 1. Call `discover_sso` (update), which starts the fetch when none is
 *    running and refreshes a stale cached result and the domain's keys, and
 *    wait for its response until `LOOKUP_BUDGET_MILLIS` from the lookup's
 *    start at most. After `MAX_DISCOVER_SSO_CALLS` calls, or once that
 *    budget has passed, this step is skipped.
 * 2. Read the status with `get_sso_discovery_status` (query), waiting for it
 *    until the end of that budget at most. `Resolved` ends the lookup with
 *    the configuration. `Pending` waits 1, 2, …, 6 seconds (growing with
 *    each `discover_sso` call made), then goes back to step 1. `Failed` waits
 *    until its `retry_after`, and at least as long as `Pending` would, then
 *    goes back to step 1.
 *
 * `retry_after` is a time on the IC's clock. It is moved onto the browser's
 * clock with the anonymous agent's time difference to the IC, which is
 * synced with the backend canister first when the agent has not synced yet,
 * so a browser clock that runs ahead or behind doesn't change the wait.
 *
 * The lookup fails with `failed` when the status reads `Failed` and no
 * `discover_sso` call can help within `LOOKUP_BUDGET_MILLIS` of its start:
 * `Failed` carries no `retry_after`, the wait after it ends past that budget,
 * or the calls are used up. It fails with `timeout` when the status still
 * reads `Pending`, or no status arrives, once that budget has passed. An
 * optional `signal` ends the lookup at any point, without a further canister
 * call (the input debounce drops a stale lookup when the user keeps typing).
 * With `origin`, the result carries the client that origin signs in with.
 *
 * @throws {Error} when `domain` is invalid, or the lookup is aborted.
 * @throws {DomainNotConfiguredError} when the origin is denied (`origin-denied`),
 *   the canister reports the resolution failed (`failed`), or it times out.
 */
export const discoverSsoConfig = async (
  domain: string,
  signal?: AbortSignal,
  origin?: string,
): Promise<SsoDiscoveryResult> => {
  const validatedDomain = validateDomain(domain);
  const originArg: [] | [string] = origin !== undefined ? [origin] : [];
  const deadlineMillis = Date.now() + LOOKUP_BUDGET_MILLIS;
  let discoverSsoCallCount = 0;

  for (;;) {
    throwIfAborted(signal);
    if (
      discoverSsoCallCount < MAX_DISCOVER_SSO_CALLS &&
      Date.now() < deadlineMillis
    ) {
      discoverSsoCallCount++;
      // A failed call starts no fetch, which the next status read reports as
      // `Pending` or `Failed` like any other call that started none.
      await waitUntil(
        deadlineMillis,
        signal,
        anonymousActor.discover_sso(validatedDomain),
      );
      throwIfAborted(signal);
    }

    let hasStatusReadSettled = false;
    const statusRead = anonymousActor
      .get_sso_discovery_status({
        org_domain: validatedDomain,
        target_app_origin: originArg,
      })
      .finally(() => {
        hasStatusReadSettled = true;
      });
    await waitUntil(deadlineMillis, signal, statusRead);
    throwIfAborted(signal);
    if (!hasStatusReadSettled) {
      throw new DomainNotConfiguredError("timeout");
    }
    const status = await statusRead;

    if ("Resolved" in status) {
      return toResult(status.Resolved);
    }

    if (
      "Failed" in status &&
      status.Failed.retry_after[0] !== undefined &&
      !anonymousAgent.hasSyncedTime()
    ) {
      // A failed sync leaves the agent's time difference at 0, so
      // `retry_after` is then read as if the browser clock were the IC's.
      await waitUntil(
        deadlineMillis,
        signal,
        anonymousAgent.syncTime({ canisterId }),
      );
      throwIfAborted(signal);
    }

    const pendingGapMillis = Math.min(
      discoverSsoCallCount * PENDING_GAP_STEP_MILLIS,
      MAX_PENDING_GAP_MILLIS,
    );
    let resumeAtMillis = Date.now() + pendingGapMillis;
    if ("Failed" in status) {
      const retryAfterNs = status.Failed.retry_after[0];
      const retryAfterMillis =
        retryAfterNs !== undefined
          ? nanosToMillis(retryAfterNs) - anonymousAgent.getTimeDiffMsecs()
          : undefined;
      if (retryAfterMillis !== undefined) {
        resumeAtMillis = Math.max(resumeAtMillis, retryAfterMillis);
      }
      if (
        retryAfterMillis === undefined ||
        resumeAtMillis >= deadlineMillis ||
        discoverSsoCallCount >= MAX_DISCOVER_SSO_CALLS
      ) {
        throw new DomainNotConfiguredError(
          "failed",
          retryAfterMillis !== undefined
            ? new Date(retryAfterMillis)
            : undefined,
          status.Failed.reason[0],
        );
      }
    } else if (Date.now() >= deadlineMillis) {
      throw new DomainNotConfiguredError("timeout");
    }

    await waitUntil(Math.min(resumeAtMillis, deadlineMillis), signal);
  }
};
