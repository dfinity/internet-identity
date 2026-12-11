import { fetchCapped } from "$lib/utils/appMetadata";
import { resolveCanisterId as resolveCanisterIdFn } from "$lib/utils/canisterIdResolution";
import { remapToLegacyDomain } from "$lib/utils/iiConnection";
import {
  LEGACY_GATEWAY_DOMAIN,
  MAX_ALTERNATIVE_ORIGINS,
} from "$lib/utils/urlUtils";
import { wrapError } from "$lib/utils/utils";
import { Principal } from "@icp-sdk/core/principal";

/** The well-known path of the list of origins an application accepts as its own. */
const ALTERNATIVE_ORIGINS_PATH = "/.well-known/ii-alternative-origins";

/** The well-known path of the custom domains a canister claims, one hostname per
 *  line. The HTTP gateway only serves a custom domain for a canister that lists it
 *  here, see https://internetcomputer.org/docs/current/developer-docs/web-apps/custom-domains/using-custom-domains */
const IC_DOMAINS_PATH = "/.well-known/ic-domains";

/** A generous bound on `/.well-known/ic-domains`: a canister claims a handful of
 *  domains, each at most 253 bytes. */
const MAX_IC_DOMAINS_BYTES = 16 * 1024;

type ValidationResult =
  { result: "valid" } | { result: "invalid"; message: string };

/**
 * Function to validate the derivationOrigin. The derivationOrigin allows an application to request principals of a
 * different origin, given that origin allows this in the .well-known/ii-alternative-origins resource, either by
 * listing the requesting application origin, or by listing the canister that serves it. In the second case the
 * requesting origin is a custom domain, and the canister must claim that domain in its own
 * .well-known/ic-domains resource, so that a server which merely claims to be the canister is not accepted.
 * See the spec for more details: https://github.com/dfinity/internet-identity/blob/main/docs/internet-identity-spec.adoc#alternative-frontend-origins
 *
 * @param authRequestOrigin Origin of the application requesting a delegation
 * @param derivationOrigin Origin to use for the principal derivation for this delegation
 */
export const validateDerivationOrigin = async ({
  requestOrigin,
  derivationOrigin,
  resolveCanisterId = resolveCanisterIdFn,
}: {
  requestOrigin: string;
  derivationOrigin?: string;
  resolveCanisterId?: typeof resolveCanisterIdFn;
}): Promise<ValidationResult> => {
  // Compare in canonical (ic0.app) form so that the three official canister
  // gateway domains (ic0.app, icp0.io, icp.net) are treated as one site.
  const normalizedRequestOrigin = remapToLegacyDomain(requestOrigin);
  if (
    derivationOrigin === undefined ||
    remapToLegacyDomain(derivationOrigin) === normalizedRequestOrigin
  ) {
    // this is the default behaviour -> no further validation necessary
    return { result: "valid" };
  }

  try {
    const canisterIdResult = await resolveCanisterId({
      origin: derivationOrigin,
    });
    if (canisterIdResult === "not_found") {
      return {
        result: "invalid",
        message: `Could not resolve canister id for derivationOrigin "${derivationOrigin}".`,
      };
    }
    canisterIdResult satisfies { ok: Principal };

    // We always query the list of alternative origins from a canister id based URL in order to make sure that the request
    // is made through a BN that checks certification.
    // Some flexibility is allowed by `inferAlternativeOriginsUrl` to allow for dev setups.
    const alternativeOriginsUrl = inferCanisterResourceUrl({
      canisterId: canisterIdResult.ok,
      path: ALTERNATIVE_ORIGINS_PATH,
    });
    const response = await fetch(
      alternativeOriginsUrl,
      // fail on redirects
      {
        redirect: "error",
        headers: {
          Accept: "application/json",
        },
        // do not send cookies or other credentials
        credentials: "omit",
      },
    );

    if (response.status !== 200) {
      return {
        result: "invalid",
        message: `resource ${alternativeOriginsUrl} returned invalid status: ${response.status}`,
      };
    }

    const alternativeOriginsObj = (await response.json()) as {
      alternativeOrigins: string[];
    };

    // check for expected property
    if (!Array.isArray(alternativeOriginsObj?.alternativeOrigins)) {
      return {
        result: "invalid",
        message: `resource ${alternativeOriginsUrl} has invalid format: received ${alternativeOriginsObj}`,
      };
    }

    // check number of entries
    if (
      alternativeOriginsObj.alternativeOrigins.length > MAX_ALTERNATIVE_ORIGINS
    ) {
      return {
        result: "invalid",
        message: `Resource ${alternativeOriginsUrl} has too many entries: To prevent misuse at most ${MAX_ALTERNATIVE_ORIGINS} alternative origins are allowed.`,
      };
    }

    // Check allowed alternative origins. Both the request origin and each
    // listed entry are normalized to the canonical ic0.app form, so listing
    // any one of <canister>.ic0.app, <canister>.icp0.io, or <canister>.icp.net
    // covers requests from all three gateway variants.
    const normalizedAllowed =
      alternativeOriginsObj.alternativeOrigins.map(remapToLegacyDomain);
    if (
      !normalizedAllowed.includes(normalizedRequestOrigin) &&
      !(await isCustomDomainOfListedCanister({
        requestOrigin,
        normalizedAllowed,
        resolveCanisterId,
      }))
    ) {
      return {
        result: "invalid",
        message: `"${requestOrigin}" is not listed in the list of allowed alternative origins. Allowed alternative origins: ${alternativeOriginsObj.alternativeOrigins}`,
      };
    }
  } catch (e) {
    return {
      result: "invalid",
      message: `An error occurred while validating the derivationOrigin "${derivationOrigin}": ${wrapError(
        e,
      )}`,
    };
  }

  // all checks passed --> valid
  return { result: "valid" };
};

/**
 * Whether `requestOrigin` is a custom domain of a canister whose canonical origin
 * (`https://<canister id>.ic0.app`) is in `normalizedAllowed`, the derivation
 * origin's alternative origins in canonical form.
 *
 * The canister is the one `resolveCanisterId` reports for `requestOrigin`. That
 * report comes from the server at `requestOrigin`, which could be any server, so
 * the canister must also claim the domain in its certified
 * `/.well-known/ic-domains`, which only the canister's controllers can write. Any
 * failure along the way answers `false`.
 */
const isCustomDomainOfListedCanister = async ({
  requestOrigin,
  normalizedAllowed,
  resolveCanisterId,
}: {
  requestOrigin: string;
  normalizedAllowed: string[];
  resolveCanisterId: typeof resolveCanisterIdFn;
}): Promise<boolean> => {
  try {
    const requestUrl = new URL(requestOrigin);
    if (
      requestUrl.protocol !== "https:" ||
      requestUrl.origin !== requestOrigin
    ) {
      return false;
    }

    const canisterIdResult = await resolveCanisterId({ origin: requestOrigin });
    if (canisterIdResult === "not_found") {
      return false;
    }
    canisterIdResult satisfies { ok: Principal };
    const canisterId = canisterIdResult.ok;

    const canonicalCanisterOrigin = `https://${canisterId.toText()}.${LEGACY_GATEWAY_DOMAIN}`;
    if (!normalizedAllowed.includes(canonicalCanisterOrigin)) {
      return false;
    }

    const icDomains = await fetchCapped(
      new URL(inferCanisterResourceUrl({ canisterId, path: IC_DOMAINS_PATH })),
      "text/plain",
      MAX_IC_DOMAINS_BYTES,
    );
    if (!icDomains.ok) {
      return false;
    }
    const claimedHostnames = (await icDomains.blob.text())
      .split("\n")
      .map((line) => line.trim().toLowerCase())
      .filter((line) => line.length > 0);
    return claimedHostnames.includes(requestUrl.hostname);
  } catch {
    return false;
  }
};

/**
 * Infer the URL to fetch the resource at `path` of the canister `canisterId` from,
 * based on the current location.
 * Deployments on mainnet, (including production II hosted on ic0.app or internetcomputer.org) will always only use the
 * official icp0.io HTTP gateway.
 * Dev deployments hosted on localhost or custom domains will use the same domain as the current location.
 *
 * @param canisterId The canister id to fetch the resource from.
 * @param path The absolute path of the resource, such as {@link ALTERNATIVE_ORIGINS_PATH}.
 */
const inferCanisterResourceUrl = ({
  canisterId,
  path,
}: {
  canisterId: Principal;
  path: string;
}): string => {
  // The official HTTP gateway
  // We never fetch from a custom domain or a raw URL in order to ensure that the request is made through a BN that checks certification.
  const IC_HTTP_GATEWAY_DOMAIN = "icp0.io";

  const location = window?.location;
  if (location === undefined) {
    // If there is no location, then most likely this is a non-browser environment. All bets
    // are off, but we return something valid just in case.
    return `https://${canisterId.toText()}.${IC_HTTP_GATEWAY_DOMAIN}${path}`;
  }

  // Local deployment -> add query parameter
  // For this asset the query parameter should work regardless of whether we use a canister id based subdomain or not
  if (location.hostname.endsWith("localhost")) {
    // on localhost, use `localhost` as the domain to avoid routing issues in case of canister id subdomain based routing

    // preserve the port if it's not the default
    const portSegment = location.port !== "" ? `:${location.port}` : "";

    return `${location.protocol}//localhost${portSegment}${path}?canisterId=${canisterId}`;
  }
  // Preserve host when using IP addresses
  if (location.hostname === "127.0.0.1" || location.hostname === "0.0.0.0") {
    return `${location.protocol}//${location.host}${path}?canisterId=${canisterId}`;
  }

  // Otherwise, assume it's a mainnet environment.
  return `https://${canisterId.toText()}.${IC_HTTP_GATEWAY_DOMAIN}${path}`;
};
