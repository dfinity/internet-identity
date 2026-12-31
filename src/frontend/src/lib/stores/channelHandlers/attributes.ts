import type { Channel, JsonRequest } from "$lib/utils/transport/utils";
import {
  AttributesParamsSchema,
  Icrc3AttributesParamsSchema,
  INTERACTION_REQUIRED_ERROR_CODE,
  INVALID_PARAMS_ERROR_CODE,
} from "$lib/utils/transport/utils";
import { frontendCanisterConfig } from "$lib/globals";
import { derived, get } from "svelte/store";
import { SHARE_PRIVATE_RELAY_EMAILS } from "$lib/state/featureFlags";
import { promiseQueue } from "$lib/utils/promiseQueue";
import { getDapps } from "$lib/legacy/flows/dappsExplorer/dapps";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/iiConnection";
import {
  type Authenticated,
  authenticationStore,
} from "$lib/stores/authentication.store";
import {
  type AuthorizationFlow,
  type Authorized,
  authorizationPromptStore,
  authorizationStore,
  authorizedStore,
} from "$lib/stores/authorization.store";
import { getMetadataString } from "$lib/utils/openID";
import { discoverSsoConfig } from "$lib/utils/ssoDiscovery";
import {
  isCanisterError,
  retryFor,
  throwCanisterError,
  waitForStore,
} from "$lib/utils/utils";
import { z } from "zod";
import type { ChannelError } from "$lib/stores/channelStore";
import {
  type AttributeGroup,
  type AvailableAttribute,
  attributeConsentResultStore,
  attributeConsentStore,
} from "$lib/stores/attributeConsent.store";
import { claimScreen } from "$lib/stores/pendingScreen.store";
import type {
  ListAvailableAttributesResponse,
  PrepareIcrc3AttributeError,
} from "$lib/generated/internet_identity_types";

/** Extract the attribute name from a fully scoped key.
 *  e.g., "openid:https://accounts.google.com:email" → "email" */
export const extractAttributeName = (key: string): string => {
  const lastColon = key.lastIndexOf(":");
  return lastColon >= 0 ? key.slice(lastColon + 1) : key;
};

/** Extract the scope from a fully scoped key.
 *  e.g., "openid:https://accounts.google.com:email" → "openid:https://accounts.google.com" */
export const extractScope = (key: string): string | undefined => {
  const lastColon = key.lastIndexOf(":");
  return lastColon >= 0 ? key.slice(0, lastColon) : undefined;
};

/** The attribute names the canister knows, mirroring `AttributeName` in
 *  `src/internet_identity_interface/src/internet_identity/types/attributes.rs`. */
const KNOWN_ATTRIBUTE_NAMES = ["email", "name", "verified_email"];

/** What an OpenID issuer in a scope starts with, mirroring
 *  `validate_openid_credential_issuer_identifier` in the same file. */
const OPENID_ISSUER_PREFIXES = ["https://", "http://localhost:"];

/** Longest OpenID issuer in a scope, mirroring `OPENID_ISSUER_MAX_BYTES` in the same
 *  file. */
const MAX_OPENID_ISSUER_BYTES = 1024;

/** Longest SSO domain in a scope, mirroring `SSO_DOMAIN_MAX_BYTES` in the same file. */
const MAX_SSO_DOMAIN_BYTES = 253;

const byteLengthOf = (text: string): number =>
  new TextEncoder().encode(text).length;

const isValidOpenIdIssuer = (issuer: string): boolean =>
  OPENID_ISSUER_PREFIXES.some((prefix) => issuer.startsWith(prefix)) &&
  !/[?#]/.test(issuer) &&
  byteLengthOf(issuer) <= MAX_OPENID_ISSUER_BYTES;

const isValidSsoDomain = (domain: string): boolean =>
  domain.length > 0 &&
  !/\p{White_Space}/u.test(domain) &&
  byteLengthOf(domain) <= MAX_SSO_DOMAIN_BYTES;

/** Whether the canister accepts `scope`, mirroring `AttributeScope` in the same file. */
const isKnownScope = (scope: string): boolean => {
  if (scope.startsWith("openid:")) {
    return isValidOpenIdIssuer(scope.slice("openid:".length));
  }
  if (scope.startsWith("sso:")) {
    return isValidSsoDomain(scope.slice("sso:".length));
  }
  return false;
};

/** Whether the canister accepts the name and the scope of `key`. It refuses a whole
 *  request over one key it does not accept. */
export const isKnownAttributeKey = (key: string): boolean => {
  const scope = extractScope(key);
  return (
    KNOWN_ATTRIBUTE_NAMES.includes(extractAttributeName(key)) &&
    (scope === undefined || isKnownScope(scope))
  );
};

/** Serialize ICRC-3 consent requests so the user only ever sees one
 *  consent screen at a time — if a (possibly malicious) dapp sends several
 *  in parallel, each `setContext` would otherwise overwrite the previous
 *  one and the user could click through on one request while a different
 *  one silently receives their approval. The legacy and 1-click OpenID
 *  handlers don't touch `attributeConsentStore`, so only the consent
 *  handler needs this lock. */
const serializeConsentRequest = promiseQueue();

/** Whether a scoped key is in the 1-click OpenID auto-approve allowlist
 *  for the given issuer — these keys skip the consent screen because the
 *  user already proved possession of that issuer's account during the
 *  1-click flow. */
const isOneClickOpenIdKey = (key: string, configIssuer: string): boolean =>
  key === `openid:${configIssuer}:name` ||
  key === `openid:${configIssuer}:email` ||
  key === `openid:${configIssuer}:verified_email`;

/** SSO equivalent of {@link isOneClickOpenIdKey}.
 *  `verified_email` is intentionally excluded — the canister doesn't yet
 *  support `sso:<domain>:verified_email` (see PR #3805 silent-drop
 *  behaviour), so auto-approving it would be a no-op that hides a
 *  consent the user should still see for any other requested key. */
const isOneClickSsoKey = (key: string, domain: string): boolean =>
  key === `sso:${domain}:name` || key === `sso:${domain}:email`;

/** Resolve a single requested key against available attributes.
 *  A scoped request (e.g. `openid:google:email`) matches only the exact
 *  wire row. An unscoped request (e.g. `email`) fans out across every
 *  source on the anchor: scoped rows from OIDC/SSO whose attribute-name
 *  suffix matches, plus unscoped wire rows from verified emails (where
 *  multiple rows can share the same `email` key with different
 *  addresses). */
const resolveKey = (
  requestedKey: string,
  available: ListAvailableAttributesResponse,
  decoder: TextDecoder,
): AvailableAttribute[] => {
  const decodeRow = (
    [key, value, metadata]: ListAvailableAttributesResponse[number],
    omitScope: boolean,
  ): AvailableAttribute => {
    const rawValue = new Uint8Array(value);
    return {
      key,
      displayValue: decoder.decode(rawValue),
      rawValue,
      omitScope,
      previousChoice: omitScope
        ? metadata[0]?.previous_choice_unscoped[0]
        : metadata[0]?.previous_choice[0],
    };
  };

  // Scoped request (e.g. "openid:google:email"): exact match only.
  const isScopedRequest = requestedKey.includes(":");
  if (isScopedRequest) {
    const exact = available.find(([key]) => key === requestedKey);
    return exact === undefined ? [] : [decodeRow(exact, false)];
  }

  // Unscoped request (e.g. "email"): fan out across every source.
  const unscopedRows = available.filter(([key]) => key === requestedKey);
  const scopedRows = available.filter(([key]) =>
    key.endsWith(`:${requestedKey}`),
  );
  return [...unscopedRows, ...scopedRows].map((row) => decodeRow(row, true));
};

/** The key the app asked for that `attribute` answers: its attribute name where the
 *  app asked unscoped, its own key where the app asked for that scope. */
const requestedKeyOf = (attribute: AvailableAttribute): string =>
  attribute.omitScope ? extractAttributeName(attribute.key) : attribute.key;

/** The `sso:<domain>` scopes the given groups carry, each once. */
export const ssoDomainsOf = (groups: AttributeGroup[]): string[] => {
  const domains: string[] = [];
  for (const group of groups) {
    for (const option of group.options) {
      const scope = extractScope(option.key);
      if (scope?.startsWith("sso:") !== true) {
        continue;
      }
      const domain = scope.slice("sso:".length);
      if (!domains.includes(domain)) {
        domains.push(domain);
      }
    }
  }
  return domains;
};

/**
 * The published name for each `sso:<domain>` in these groups, by domain.
 *
 * Resolved here rather than by the screen, because the screen is chosen once this
 * context is in hand: a name discovered afterwards would be a row repainting, or a
 * skeleton standing in for one. A domain that cannot be discovered is left out, and
 * the row falls back to the bare domain.
 */
export const discoverSsoNames = async (
  groups: AttributeGroup[],
): Promise<Record<string, string>> => {
  const names: Record<string, string> = {};
  await Promise.all(
    ssoDomainsOf(groups).map(async (domain) => {
      try {
        const { name } = await discoverSsoConfig(domain);
        if (name !== undefined && name.length > 0) {
          names[domain] = name;
        }
      } catch (error) {
        console.error(`Failed to discover SSO name for ${domain}`, error);
      }
    }),
  );
  return names;
};

/**
 * Resolve requested attribute keys against the canister's available attributes.
 * Groups results by attribute name for UI rendering.
 * Attributes with no available values are omitted.
 */
export const resolveAttributeGroups = (
  requestedKeys: string[],
  available: ListAvailableAttributesResponse,
): AttributeGroup[] => {
  const decoder = new TextDecoder();
  const groups: AttributeGroup[] = [];

  for (const requestedKey of requestedKeys) {
    const options = resolveKey(requestedKey, available, decoder);
    if (options.length > 0) {
      groups.push({ name: extractAttributeName(requestedKey), options });
    }
  }

  return groups;
};

/**
 * Handle `ii_attributes` requests (the pre-ICRC-3 attribute sharing method
 * that produces per-attribute signatures).
 *
 * Only responds if the user authenticated via OpenID and the dapp supports
 * certified attributes. Filters requested attributes to the implicit consent
 * set, prepares them via the canister, and sends the certified result.
 */
export const handleLegacyAttributes =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (request.id === undefined || request.method !== "ii_attributes") {
      return;
    }
    // Capture the narrowed id so the serialized closure doesn't have to
    // re-narrow across the `await` boundary.
    const requestId = request.id;

    const paramsResult = AttributesParamsSchema.safeParse(request.params);
    if (!paramsResult.success) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INVALID_PARAMS_ERROR_CODE,
          message: z.prettifyError(paramsResult.error),
        },
      });
      return;
    }

    // Only serve attributes to known dapps that have opted into certified
    // attributes, or when running in a dev environment (fetch_root_key enabled).
    const dapp = getDapps().find((d) => d.hasOrigin(channel.origin));
    if (
      dapp?.certifiedAttributes !== true &&
      frontendCanisterConfig.fetch_root_key[0] !== true
    ) {
      return;
    }

    // Attributes are sourced from OpenID credential metadata — non-OpenID
    // flows have nothing to serve, so bail.
    const flow = await waitForStore(authorizationStore, (ctx) => ctx?.flow);
    if (flow.type !== "1-click-openid") {
      return;
    }
    const configIssuer = flow.issuer;

    // Wait for the user to authorize before serving attributes.
    await waitForStore(authorizedStore);
    const authenticated = await waitForStore(authenticationStore);

    // Confirm `icrc95DerivationOrigin` is an alternate origin the channel's
    // origin is permitted to use — prevents dapp A from certifying
    // attributes under dapp B's origin by claiming B as its derivation.
    const validationResult = await validateDerivationOrigin({
      requestOrigin: channel.origin,
      derivationOrigin: paramsResult.data.icrc95DerivationOrigin,
    });
    if (validationResult.result === "invalid") {
      onError("unverified-origin");
      return;
    }

    // Use the request's derivation origin if provided, else channel origin,
    // remapped to legacy domain for backwards compatibility.
    const origin = remapToLegacyDomain(
      paramsResult.data.icrc95DerivationOrigin ?? channel.origin,
    );

    // Legacy attributes only certify the 1-click OpenID allowlist.
    const oneClickKeys = paramsResult.data.attributes.filter((key) =>
      isOneClickOpenIdKey(key, configIssuer),
    );

    try {
      // Two-phase certification: `prepare_attributes` produces the message
      // to certify, `get_attributes` returns the signature once the message
      // has been certified (retried because certification lags by a few
      // heartbeats).
      const { attributes, issued_at_timestamp_ns } = await authenticated.actor
        .prepare_attributes({
          origin,
          attribute_keys: oneClickKeys,
          account_number: [],
          identity_number: authenticated.identityNumber,
        })
        .then(throwCanisterError);

      const { certified_attributes, expires_at_timestamp_ns } = await retryFor(
        8,
        () =>
          authenticated.actor
            .get_attributes({
              origin,
              account_number: [],
              identity_number: authenticated.identityNumber,
              attributes,
              issued_at_timestamp_ns,
            })
            .then(throwCanisterError),
      );

      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        result: {
          attributes: Object.fromEntries(
            certified_attributes.map((attribute) => [
              attribute.key,
              {
                value: z.util.uint8ArrayToBase64(
                  new Uint8Array(attribute.value),
                ),
                signature: z.util.uint8ArrayToBase64(
                  new Uint8Array(attribute.signature),
                ),
                expiration: expires_at_timestamp_ns.toString(),
              },
            ]),
          ),
        },
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    }
  };

/**
 * Everything the consent handler needs to drive the consent UI and, once
 * the user agrees, certify + send. Built by `resolveConsentPipeline`.
 *
 * `origin` is the legacy-remapped value used for principal derivation.
 * `unmappedOrigin` is the dapp's actual origin (icp0.io, custom domain,
 * etc.) and is what the canister will certify as `implicit:origin`.
 */
type ConsentPipeline = {
  accountNumberPromise: Promise<bigint | undefined>;
  authenticated: Authenticated;
  authorized: Authorized;
  origin: string;
  unmappedOrigin: string;
  groups: AttributeGroup[];
  /** The published name for each `sso:<domain>` the groups carry, by domain. */
  ssoNames: Record<string, string>;
  recoveryAddresses: string[];
  verifiedAddresses: string[];
  openidAddresses: string[];
};

/** A sign-in, and the authorization the user gave with it. */
interface AuthorizedIdentity {
  authenticated: Authenticated;
  authorized: Authorized;
}

/**
 * Resolves once the user has authorized with the sign-in that stands. A switch replaces
 * the sign-in first and the authorization once the account of the identity is read, so in
 * between the two don't belong together, also where the user switches back to an
 * identity they had authorized with. `previousAuthorized` is an authorization to wait
 * past, `undefined` to take the one that stands.
 */
const waitForAuthorizedIdentity = (
  previousAuthorized: Authorized | undefined,
): Promise<AuthorizedIdentity> =>
  waitForStore(
    derived([authenticationStore, authorizedStore], (stores) => stores),
    ([authenticated, authorized]) =>
      authenticated !== undefined &&
      authorized !== undefined &&
      authorized !== previousAuthorized &&
      authorized.identity === authenticated.identity
        ? { authenticated, authorized }
        : undefined,
  );

/**
 * Resolves with the flow of the sign-in that stands. Between a switch of identity and
 * its authorization the flow is still the earlier identity's, so it is waited past.
 */
const waitForSettledFlow = (): Promise<AuthorizationFlow> =>
  waitForStore(
    derived(
      [authorizationStore, authenticationStore, authorizedStore],
      (stores) => stores,
    ),
    ([context, authenticated, authorized]) =>
      authorized !== undefined &&
      authorized.identity !== authenticated?.identity
        ? undefined
        : context?.flow,
  );

/** Whether the user has signed in or authorized again since, also as the same identity:
 *  each sign-in has an `identity` of its own. */
const isSuperseded = ({
  authenticated,
  authorized,
}: AuthorizedIdentity): boolean =>
  get(authorizedStore) !== authorized ||
  get(authenticationStore)?.identity !== authenticated.identity;

/**
 * Resolve everything the consent handler needs before it can either show
 * the consent UI or certify an empty set: ask the canister for available
 * attributes, and shape the groups for the UI.
 * Errors are swallowed and reported via `onError` — returning `null` tells the
 * caller to give up without throwing (Svelte's `{#await}` doesn't render
 * rejected promises). Returns `"restart"`, and reports nothing, when the user
 * switched identity meanwhile: what was read, or failed to be, is then about
 * the earlier one. `derivationOrigin` has to be validated already.
 */
const resolveConsentPipeline = async (params: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  derivationOrigin: string | undefined;
  requestedKeys: string[];
  authorizedIdentity: AuthorizedIdentity;
}): Promise<ConsentPipeline | "restart" | null> => {
  const {
    channel,
    onError,
    derivationOrigin,
    requestedKeys,
    authorizedIdentity,
  } = params;
  const { authenticated, authorized } = authorizedIdentity;
  const { accountNumberPromise } = authorized;
  try {
    const unmappedOrigin = derivationOrigin ?? channel.origin;
    const origin = remapToLegacyDomain(unmappedOrigin);

    // TODO: pass `[requestedKeys]` once the canister silently drops unknown
    // keys. Today it errors on anything it doesn't recognise, which would
    // reject mixed `["email", "favorite_color"]` requests outright — so for
    // now we ask for everything available on the anchor and filter below.
    const availablePromise: Promise<ListAvailableAttributesResponse> =
      requestedKeys.length > 0
        ? accountNumberPromise
            .then((accountNumber) =>
              authenticated.actor.list_available_attributes({
                identity_number: authenticated.identityNumber,
                attributes: [],
                include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
                origin: [origin],
                account_number:
                  accountNumber !== undefined ? [accountNumber] : [],
              }),
            )
            .then(throwCanisterError)
        : Promise.resolve([]);
    const identityInfoPromise = authenticated.actor
      .identity_info(authenticated.identityNumber)
      .then(throwCanisterError);
    const [available, identityInfo] = await Promise.all([
      availablePromise,
      identityInfoPromise,
      // Read with the rest, so an account that can't be read ends the request here and
      // not after the user has answered.
      accountNumberPromise,
    ]);
    const recoveryAddresses = (identityInfo.email_recovery[0] ?? []).map(
      (c: { address: string }) => c.address,
    );
    const verifiedAddresses = (identityInfo.verified_emails[0] ?? []).map(
      (e: { address: string }) => e.address,
    );
    const openidAddresses = (identityInfo.openid_credentials[0] ?? [])
      .map((c) => getMetadataString(c.metadata, "email"))
      .filter((e): e is string => e !== undefined);

    const groups = resolveAttributeGroups(requestedKeys, available);
    const ssoNames = await discoverSsoNames(groups);
    if (isSuperseded(authorizedIdentity)) {
      return "restart";
    }
    return {
      accountNumberPromise,
      authenticated,
      authorized,
      origin,
      unmappedOrigin,
      groups,
      ssoNames,
      recoveryAddresses,
      verifiedAddresses,
      openidAddresses,
    };
  } catch (error) {
    if (isSuperseded(authorizedIdentity)) {
      return "restart";
    }
    console.error(error);
    onError("attributes-failed");
    return null;
  }
};

/**
 * Fetch the signature of a `message` that `prepare_icrc3_attributes` returned
 * and resolve both, base64-encoded, as the result of the relying party's
 * request. The signature is retried because certification lags the prepare
 * call by a few heartbeats.
 */
const certifyMessage = async (params: {
  authenticated: { identityNumber: bigint; actor: Authenticated["actor"] };
  accountNumber: bigint | undefined;
  origin: string;
  message: Uint8Array | number[];
}): Promise<{ data: string; signature: string }> => {
  const { authenticated, accountNumber, origin, message } = params;
  const { signature } = await retryFor(8, () =>
    authenticated.actor
      .get_icrc3_attributes({
        origin,
        account_number: accountNumber !== undefined ? [accountNumber] : [],
        identity_number: authenticated.identityNumber,
        message,
      })
      .then(throwCanisterError),
  );

  return {
    data: z.util.uint8ArrayToBase64(new Uint8Array(message)),
    signature: z.util.uint8ArrayToBase64(new Uint8Array(signature)),
  };
};

/**
 * Drive the canister's two-phase ICRC-3 certification and hand the result
 * back to the relying party: `prepare_icrc3_attributes` returns a message
 * to certify, {@link certifyMessage} its signature. Shared by both
 * ICRC-3 handlers.
 */
const certifyAndSend = async (params: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  requestId: string | number;
  nonce: string;
  authenticated: { identityNumber: bigint; actor: Authenticated["actor"] };
  accountNumber: bigint | undefined;
  origin: string;
  unmappedOrigin: string;
  attributeSpecs: Array<{
    key: string;
    value: [] | [Uint8Array];
    omit_scope: boolean;
  }>;
  /** Keys the app asked for, as it asked for them, that the user chose not to share. */
  declinedAttributes?: string[];
}): Promise<void> => {
  const {
    channel,
    onError,
    requestId,
    nonce,
    authenticated,
    accountNumber,
    origin,
    unmappedOrigin,
    attributeSpecs,
    declinedAttributes,
  } = params;
  try {
    const { message } = await authenticated.actor
      .prepare_icrc3_attributes({
        origin,
        unmapped_origin: [unmappedOrigin],
        account_number: accountNumber !== undefined ? [accountNumber] : [],
        identity_number: authenticated.identityNumber,
        attributes: attributeSpecs,
        nonce: z.util.base64ToUint8Array(nonce),
        declined_attributes:
          declinedAttributes !== undefined ? [declinedAttributes] : [],
        include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
      })
      .then(throwCanisterError);

    const result = await certifyMessage({
      authenticated,
      accountNumber,
      origin,
      message,
    });
    await channel.send({ jsonrpc: "2.0", id: requestId, result });
  } catch (error) {
    console.error(error);
    onError("attributes-failed");
  }
};

/** Whether `error`, from `prepare_icrc3_attributes`, means the user has to be asked. */
const needsConsent = (error: unknown): boolean => {
  if (!isCanisterError<PrepareIcrc3AttributeError>(error)) {
    return false;
  }
  switch (error.type) {
    case "ConsentRequired":
    case "ValidationError":
    case "AttributeMismatch":
      return true;
    case "AuthorizationError":
    case "GetAccountError":
    case "InternalCanisterError":
      return false;
  }
};

/**
 * Whether the user shared every key in `requestedKeys` earlier, for the account numbered
 * `accountNumber` (the unnumbered account where `undefined`) at `origin`, with a value the
 * identity still holds. A key the user declined, never chose about or shared another value
 * for counts as not shared.
 */
const hasSharedEveryKey = async (params: {
  authenticated: Authenticated;
  accountNumber: bigint | undefined;
  origin: string;
  requestedKeys: string[];
}): Promise<boolean> => {
  const { authenticated, accountNumber, origin, requestedKeys } = params;
  const availableAttributes = await authenticated.actor
    .list_available_attributes({
      identity_number: authenticated.identityNumber,
      attributes: [],
      include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
      origin: [origin],
      account_number: accountNumber !== undefined ? [accountNumber] : [],
    })
    .then(throwCanisterError);

  return requestedKeys.every((key) =>
    resolveAttributeGroups([key], availableAttributes).some(({ options }) =>
      options.some(
        ({ previousChoice }) =>
          previousChoice !== undefined && "Shared" in previousChoice,
      ),
    ),
  );
};

/**
 * Answer the request with what the account `authorizedIdentity` names shared
 * with this app before, without the consent screen: every requested key goes to
 * `prepare_icrc3_attributes` without a value (an unscoped key with
 * `omit_scope`), and the canister certifies the earlier choices. Resolves
 * `"ask"` where the user has to be asked: no choice within the past 30 days,
 * a new value since, or keys the canister can't answer this way. The canister leaves
 * out a key the user declined or the identity has no value for; with `isSilent` such a key
 * resolves `"ask"` too, before `prepare_icrc3_attributes` is called (see
 * {@link hasSharedEveryKey}), and so does any failure. Resolves `"restart"`
 * without answering when, by the time the answer is certified or has failed,
 * the user has switched identity or authorized again, so a switch of identity
 * mid-call never sends the earlier account's attributes or error. Resolves
 * `"done"` once the request is answered, or, without `isSilent`, its failure reported
 * through `onError`. `releaseScreen` is called once `prepare_icrc3_attributes` has
 * succeeded, before the signature of the answer is fetched.
 * `derivationOrigin` has to be validated already.
 */
const shareAsBefore = async (params: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  requestId: string | number;
  nonce: string;
  derivationOrigin: string | undefined;
  requestedKeys: string[];
  authorizedIdentity: AuthorizedIdentity;
  isSilent: boolean;
  releaseScreen: () => void;
}): Promise<"done" | "ask" | "restart"> => {
  const {
    channel,
    onError,
    requestId,
    nonce,
    derivationOrigin,
    requestedKeys,
    authorizedIdentity,
    isSilent,
    releaseScreen,
  } = params;
  const { authenticated, authorized } = authorizedIdentity;
  try {
    const unmappedOrigin = derivationOrigin ?? channel.origin;
    const origin = remapToLegacyDomain(unmappedOrigin);
    const accountNumber = await authorized.accountNumberPromise;

    if (
      isSilent &&
      !(await hasSharedEveryKey({
        authenticated,
        accountNumber,
        origin,
        requestedKeys,
      }))
    ) {
      return isSuperseded(authorizedIdentity) ? "restart" : "ask";
    }

    const prepared = await authenticated.actor
      .prepare_icrc3_attributes({
        origin,
        unmapped_origin: [unmappedOrigin],
        account_number: accountNumber !== undefined ? [accountNumber] : [],
        identity_number: authenticated.identityNumber,
        attributes: requestedKeys.map((key) => ({
          key,
          value: [],
          omit_scope: extractScope(key) === undefined,
        })),
        nonce: z.util.base64ToUint8Array(nonce),
        declined_attributes: [],
        include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
      })
      .then(throwCanisterError)
      .catch((error: unknown) => {
        if (needsConsent(error)) {
          return undefined;
        }
        throw error;
      });
    if (isSuperseded(authorizedIdentity)) {
      return "restart";
    }
    if (prepared === undefined) {
      return "ask";
    }
    releaseScreen();

    const result = await certifyMessage({
      authenticated,
      accountNumber,
      origin,
      message: prepared.message,
    });
    if (isSuperseded(authorizedIdentity)) {
      return "restart";
    }
    await channel.send({ jsonrpc: "2.0", id: requestId, result });
    return "done";
  } catch (error) {
    if (isSuperseded(authorizedIdentity)) {
      return "restart";
    }
    console.error(error);
    if (isSilent) {
      return "ask";
    }
    onError("attributes-failed");
    return "done";
  }
};

/**
 * Handle `ii-icrc3-attributes` requests where the user has signed in via the
 * 1-click OpenID flow and every requested key is in that issuer's
 * auto-approve allowlist (no consent UI needed).
 *
 * Waits for the authorization flow, which the authorize page sets once it knows how the
 * user signs in.
 * Returns early for non-OpenID flows; the consent handler takes those.
 */
export const handleIcrc3OneClickOpenIdAttributes =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (request.id === undefined || request.method !== "ii-icrc3-attributes") {
      return;
    }
    const requestId = request.id;

    const paramsResult = Icrc3AttributesParamsSchema.safeParse(request.params);
    if (!paramsResult.success) {
      // The consent handler is always registered alongside this one and
      // reports the parse failure to the RP; staying silent here avoids a
      // duplicate JSON-RPC error response on the channel.
      return;
    }

    const requestedKeys = paramsResult.data.keys;
    if (requestedKeys.length === 0) {
      return;
    }

    const flow = await waitForSettledFlow();
    if (flow.type !== "1-click-openid") {
      return;
    }
    const configIssuer = flow.issuer;
    if (!requestedKeys.every((key) => isOneClickOpenIdKey(key, configIssuer))) {
      return;
    }

    try {
      const {
        authenticated,
        authorized: { accountNumberPromise },
      } = await waitForAuthorizedIdentity(undefined);

      const validationResult = await validateDerivationOrigin({
        requestOrigin: channel.origin,
        derivationOrigin: paramsResult.data.icrc95DerivationOrigin,
      });
      if (validationResult.result === "invalid") {
        onError("unverified-origin");
        return;
      }

      const unmappedOrigin =
        paramsResult.data.icrc95DerivationOrigin ?? channel.origin;
      const origin = remapToLegacyDomain(unmappedOrigin);

      // Filter to keys the canister actually has — the user may not have
      // granted every claim in the allowlist (e.g. missing verified_email).
      // TODO: pass `[requestedKeys]` once the canister silently drops unknown
      // keys; today it errors on unknown names, so fetch everything and
      // filter via `availableValues` below.
      const available = await authenticated.actor
        .list_available_attributes({
          identity_number: authenticated.identityNumber,
          attributes: [],
          include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
          origin: [],
          account_number: [],
        })
        .then(throwCanisterError);
      const availableValues = new Map(
        available.map(([key, value]) => [key, value] as const),
      );
      const attributeSpecs = requestedKeys.flatMap((key) => {
        const value = availableValues.get(key);
        if (value === undefined) {
          return [];
        }
        return [
          {
            key,
            value: [new Uint8Array(value)] satisfies [Uint8Array],
            omit_scope: false,
          },
        ];
      });

      const accountNumber = await accountNumberPromise;
      await certifyAndSend({
        channel,
        onError,
        requestId,
        nonce: paramsResult.data.nonce,
        authenticated,
        accountNumber,
        origin,
        unmappedOrigin,
        attributeSpecs,
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    }
  };

/**
 * SSO equivalent of {@link handleIcrc3OneClickOpenIdAttributes}. When the app
 * requested SSO sign-in via the `?sso=<domain>` 1-click entry and every
 * requested key is in that domain's auto-approve allowlist, certify and send
 * without showing the consent UI.
 */
export const handleIcrc3OneClickSsoAttributes =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (request.id === undefined || request.method !== "ii-icrc3-attributes") {
      return;
    }
    const requestId = request.id;

    const paramsResult = Icrc3AttributesParamsSchema.safeParse(request.params);
    if (!paramsResult.success) {
      // The consent handler reports parse failures; staying silent here
      // avoids a duplicate JSON-RPC error.
      return;
    }

    const requestedKeys = paramsResult.data.keys;
    if (requestedKeys.length === 0) {
      return;
    }

    try {
      const flow = await waitForSettledFlow();
      // Auto-approve only the `?sso=<domain>` 1-click entry, not the manual wizard or a passkey/OpenID session.
      if (flow.type !== "1-click-sso") {
        return;
      }
      if (!requestedKeys.every((key) => isOneClickSsoKey(key, flow.domain))) {
        return;
      }
      const {
        authenticated,
        authorized: { accountNumberPromise },
      } = await waitForAuthorizedIdentity(undefined);

      const validationResult = await validateDerivationOrigin({
        requestOrigin: channel.origin,
        derivationOrigin: paramsResult.data.icrc95DerivationOrigin,
      });
      if (validationResult.result === "invalid") {
        onError("unverified-origin");
        return;
      }

      const unmappedOrigin =
        paramsResult.data.icrc95DerivationOrigin ?? channel.origin;
      const origin = remapToLegacyDomain(unmappedOrigin);

      // Filter to keys the canister actually has — the user may have
      // signed in with a subset of the allowlist (e.g. no email claim).
      // `list_available_attributes` covers both `openid:<issuer>` and
      // `sso:<domain>` scopes (`verified_email` is omitted under
      // `sso:` because the canister can't certify it there).
      const available = await authenticated.actor
        .list_available_attributes({
          identity_number: authenticated.identityNumber,
          attributes: [],
          include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
          origin: [],
          account_number: [],
        })
        .then(throwCanisterError);
      const availableValues = new Map(
        available.map(([key, value]) => [key, value] as const),
      );
      const attributeSpecs = requestedKeys.flatMap((key) => {
        const value = availableValues.get(key);
        if (value === undefined) {
          return [];
        }
        return [
          {
            key,
            value: [new Uint8Array(value)] satisfies [Uint8Array],
            omit_scope: false,
          },
        ];
      });

      const accountNumber = await accountNumberPromise;
      await certifyAndSend({
        channel,
        onError,
        requestId,
        nonce: paramsResult.data.nonce,
        authenticated,
        accountNumber,
        origin,
        unmappedOrigin,
        attributeSpecs,
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    }
  };

/**
 * Handle `ii-icrc3-attributes` requests that require explicit consent (or
 * have nothing to certify). Pairs with `handleIcrc3OneClickOpenIdAttributes`
 * and `handleIcrc3OneClickSsoAttributes`: returns early when either of those
 * handlers will take the request.
 *
 * A silent request, on a page opened with `prompt=none`, never asks the user. Without a
 * 1-click sign-in it is refused at once with `INTERACTION_REQUIRED_ERROR_CODE` (3002).
 * After one, it is answered where it asks for no details, or only for ones the user
 * shared with this app before and has no new choice to make about. Otherwise, or when
 * sharing those again fails, it is refused with the same error, except where the app's
 * derivation origin is not allowed: that shows the error screen and sends no answer.
 */
export const handleIcrc3ConsentAttributes =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (request.id === undefined || request.method !== "ii-icrc3-attributes") {
      return;
    }
    const requestId = request.id;

    const paramsResult = Icrc3AttributesParamsSchema.safeParse(request.params);
    if (!paramsResult.success) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INVALID_PARAMS_ERROR_CODE,
          message: z.prettifyError(paramsResult.error),
        },
      });
      return;
    }

    const requestedKeys = paramsResult.data.keys;

    const { prompt, isOneClickSignIn } = get(authorizationPromptStore);
    const isSilent = prompt === "none";
    const refuseSilentRequest = () =>
      channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INTERACTION_REQUIRED_ERROR_CODE,
          message: "Interaction required",
        },
      });
    // Only a 1-click sign-in can share details without a screen, and its flow is known
    // once the user is back from the provider. Any other silent request for details is
    // refused at once, also beside an `icrc34_delegation` request, which ignores
    // `prompt=none` and shows the sign-in screens. `ii_session_delegation` respects it.
    if (isSilent && isOneClickSignIn !== true) {
      await refuseSilentRequest();
      return;
    }

    const claimScreenToAsk = () => (isSilent ? () => {} : claimScreen());
    // Held from here until this request knows its answer, its wait behind another
    // consent request included, so neither authorizing nor answering that one takes the
    // screen the user is on while this one may still have something to ask.
    let releaseScreen = claimScreenToAsk();
    // A request one of the 1-click handlers takes asks nothing, so it leaves before it
    // would wait behind another request's question.
    const flow = await waitForSettledFlow();
    const oneClickHandlerWillHandle =
      requestedKeys.length > 0 &&
      ((flow.type === "1-click-openid" &&
        requestedKeys.every((key) => isOneClickOpenIdKey(key, flow.issuer))) ||
        (flow.type === "1-click-sso" &&
          requestedKeys.every((key) => isOneClickSsoKey(key, flow.domain))));
    if (oneClickHandlerWillHandle) {
      releaseScreen();
      return;
    }
    if (isSilent && flow.type === "regular") {
      await refuseSilentRequest();
      return;
    }

    await serializeConsentRequest(async () => {
      try {
        // Only unscoped email/verified_email; scoped keys are pinned to
        // a source that the inline verify wizard can't satisfy.
        const requestedEmailKeys = requestedKeys.filter((key) => {
          if (extractScope(key) !== undefined) return false;
          const name = extractAttributeName(key);
          return name === "email" || name === "verified_email";
        });
        const emailRequested = requestedEmailKeys.length > 0;

        // The authorization the previous pass asked with. Switching back to its
        // identity authorizes again, and this is not that authorization.
        let previousAuthorized: Authorized | undefined;
        for (;;) {
          // Held until this pass knows its answer, so authorizing does not take
          // the screen the user is on while the pipeline is still reading what
          // this app may ask for. Claimed on every pass, since a pass that shares
          // as before releases it before it knows whether it has to restart, and
          // before the previous pass's claim is released, so the screen is never
          // let go between two passes.
          const releasePassScreen = claimScreenToAsk();
          releaseScreen();
          releaseScreen = releasePassScreen;

          // Set the consent context synchronously from the (still-pending)
          // answer, before the user authorizes: the delegation handlers hold
          // the delegation while a consent context is pending, so it is minted
          // for the identity the user settles on here.
          const answerPromise = (async () => {
            const authorizedIdentity =
              await waitForAuthorizedIdentity(previousAuthorized);
            previousAuthorized = authorizedIdentity.authorized;

            const derivationOrigin = paramsResult.data.icrc95DerivationOrigin;
            const validationResult = await validateDerivationOrigin({
              requestOrigin: channel.origin,
              derivationOrigin,
            });
            if (validationResult.result === "invalid") {
              onError("unverified-origin");
              return "done";
            }

            const knownRequestedKeys = [...new Set(requestedKeys)].filter(
              isKnownAttributeKey,
            );
            const isUnknownKeyRequested =
              !requestedKeys.every(isKnownAttributeKey);
            if (
              !(isSilent && isUnknownKeyRequested) &&
              authorizedIdentity.authorized.shouldShareAsBefore &&
              knownRequestedKeys.length > 0
            ) {
              const outcome = await shareAsBefore({
                channel,
                onError,
                requestId,
                nonce: paramsResult.data.nonce,
                derivationOrigin,
                requestedKeys: knownRequestedKeys,
                authorizedIdentity,
                isSilent,
                releaseScreen: releasePassScreen,
              });
              if (outcome !== "ask") {
                return outcome;
              }
            }
            if (isSilent && requestedKeys.length > 0) {
              await refuseSilentRequest();
              return "done";
            }
            return resolveConsentPipeline({
              channel,
              onError,
              derivationOrigin,
              requestedKeys,
              authorizedIdentity,
            });
          })();
          const pipelinePromise = answerPromise.then((answer) =>
            answer === "done" ? null : answer,
          );

          if (!isSilent) {
            attributeConsentStore.setContext(
              pipelinePromise.then((pipeline) =>
                pipeline === "restart"
                  ? // Never settles, so it stays loading until the next pass replaces it.
                    new Promise<never>(() => {})
                  : {
                      groups: pipeline?.groups ?? [],
                      ssoNames: pipeline?.ssoNames ?? {},
                      effectiveOrigin: pipeline?.origin ?? "",
                      requestedKeys,
                      recoveryAddresses: pipeline?.recoveryAddresses ?? [],
                      verifiedAddresses: pipeline?.verifiedAddresses ?? [],
                      openidAddresses: pipeline?.openidAddresses ?? [],
                    },
              ),
            );
          }

          const answer = await answerPromise;
          if (answer === "restart") {
            continue;
          }
          if (answer === "done") {
            attributeConsentStore.setConsent({
              attributes: [],
              offeredAttributes: [],
            });
            return;
          }
          const pipeline = answer;
          if (pipeline === null) {
            // Error already reported — resolve the consent result so the UI
            // transitions away from the loading state instead of hanging.
            attributeConsentStore.setConsent({
              attributes: [],
              offeredAttributes: [],
            });
            return;
          }

          let attributeSpecs: Array<{
            key: string;
            value: [] | [Uint8Array];
            omit_scope: boolean;
          }>;
          let declinedAttributes: string[];

          if (pipeline.groups.length === 0 && !emailRequested) {
            // Nothing to share and no inline "Verify an email" affordance —
            // certify an empty set so the UI skips the empty picker view.
            attributeSpecs = [];
            declinedAttributes = [];
            attributeConsentStore.setConsent({
              attributes: [],
              offeredAttributes: [],
            });
          } else {
            const outcome = await waitForStore(
              derived(
                [
                  attributeConsentResultStore,
                  authorizedStore,
                  authenticationStore,
                ],
                (stores) => stores,
              ),
              ([consent, authorized, authenticated]) => {
                if (consent !== undefined) {
                  return { type: "consent" as const, consent };
                }
                // The identity changes before the new one is authorized, and the
                // question about the earlier one can't be answered in between.
                if (
                  authorized !== pipeline.authorized ||
                  authenticated?.identity !== pipeline.authenticated.identity
                ) {
                  return { type: "restart" as const };
                }
                return undefined;
              },
            );
            if (outcome.type === "restart") {
              continue;
            }
            attributeSpecs = outcome.consent.attributes.map((attr) => ({
              key: attr.key,
              value: [new Uint8Array(attr.rawValue)] as [Uint8Array],
              omit_scope: attr.omitScope,
            }));
            const sharedKeys = new Set(
              outcome.consent.attributes.map(requestedKeyOf),
            );
            const offeredKeys = new Set(
              outcome.consent.offeredAttributes.map(requestedKeyOf),
            );
            // An email key with no row of its own counts as declined: the
            // screen offered adding an email, either as the verify prompt or
            // as "Add another email" on the email row.
            declinedAttributes = [
              ...new Set([...requestedEmailKeys, ...offeredKeys]),
            ].filter((key) => !sharedKeys.has(key));
          }

          releaseScreen();

          const accountNumber = await pipeline.accountNumberPromise;
          await certifyAndSend({
            channel,
            onError,
            requestId,
            nonce: paramsResult.data.nonce,
            authenticated: pipeline.authenticated,
            accountNumber,
            origin: pipeline.origin,
            unmappedOrigin: pipeline.unmappedOrigin,
            attributeSpecs,
            declinedAttributes,
          });
          return;
        }
      } finally {
        releaseScreen();
        // Always reset consent state so the next request on this channel
        // starts from a clean slate (no leftover context/result from us).
        attributeConsentStore.clear();
      }
    });
  };
