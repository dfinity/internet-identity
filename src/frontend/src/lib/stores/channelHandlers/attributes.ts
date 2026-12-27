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
import { getDapps } from "$lib/legacy/flows/dappsExplorer/dapps";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/iiConnection";
import {
  type Authenticated,
  authenticationStore,
} from "$lib/stores/authentication.store";
import {
  type AuthorizationFlow,
  authorizationPromptStore,
  type Authorized,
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
import {
  type AuthorizedIdentity,
  authorizedIdentityStore,
  isSuperseded,
} from "$lib/stores/authorizedIdentity.store";
import {
  type AppAccount,
  claimSilentAnswer,
  selectAppAccount,
} from "$lib/stores/appAccount.store";
import { claimScreen } from "$lib/stores/pendingScreen.store";
import {
  type Question,
  receiveQuestion,
  resolveUnlessSwitched,
} from "$lib/stores/signInQuestions.store";
import type {
  AttributeSpec,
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

/** Whether signing in with `flow` approved sharing `key`, which is then never a question,
 *  whatever the user chose about it at another sign-in. */
const isOneClickKey = (flow: AuthorizationFlow, key: string): boolean => {
  switch (flow.type) {
    case "1-click-openid":
      return isOneClickOpenIdKey(key, flow.issuer);
    case "1-click-sso":
      return isOneClickSsoKey(key, flow.domain);
    case "regular":
      return false;
  }
};

/** Whether signing in with `flow` approved sharing every one of `requestedKeys`. */
const isApprovedByOneClick = (
  flow: AuthorizationFlow,
  requestedKeys: string[],
): boolean => requestedKeys.every((key) => isOneClickKey(flow, key));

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
    const authorized = await waitForStore(authorizedStore);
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
      // An account number belongs to the origin of the sign-in. A window that only asks for
      // attributes has no such origin, and its account would never be looked up.
      const accountNumber =
        get(authorizationStore)?.effectiveOrigin === origin
          ? await authorized.accountNumberPromise
          : undefined;
      const accountNumberArg: [] | [bigint] =
        accountNumber !== undefined ? [accountNumber] : [];

      // Two-phase certification: `prepare_attributes` produces the message
      // to certify, `get_attributes` returns the signature once the message
      // has been certified (retried because certification lags by a few
      // heartbeats).
      const { attributes, issued_at_timestamp_ns } = await authenticated.actor
        .prepare_attributes({
          origin,
          attribute_keys: oneClickKeys,
          account_number: accountNumberArg,
          identity_number: authenticated.identityNumber,
        })
        .then(throwCanisterError);

      const { certified_attributes, expires_at_timestamp_ns } = await retryFor(
        8,
        () =>
          authenticated.actor
            .get_attributes({
              origin,
              account_number: accountNumberArg,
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
  /** The requested keys the user has to be asked about. */
  questionKeys: string[];
  groups: AttributeGroup[];
  /** The details the 1-click sign-in approved, which are shared whatever the user answers. */
  oneClickSpecs: AttributeSpec[];
  /** The published name for each `sso:<domain>` the groups carry, by domain. */
  ssoNames: Record<string, string>;
  recoveryAddresses: string[];
  verifiedAddresses: string[];
  openidAddresses: string[];
};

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

/** Reads every detail the identity has, without what the user chose about it before. */
const listAvailableAttributes = ({
  identityNumber,
  actor,
}: Pick<
  Authenticated,
  "identityNumber" | "actor"
>): Promise<ListAvailableAttributesResponse> =>
  // TODO: pass the requested keys once the canister silently drops unknown ones; today it
  // errors on unknown names.
  actor
    .list_available_attributes({
      identity_number: identityNumber,
      attributes: [],
      include_private_relay_emails: [get(SHARE_PRIVATE_RELAY_EMAILS)],
      origin: [],
      account_number: [],
    })
    .then(throwCanisterError);

/** The specs that share the values `available` has for `keys`, each under its own key. */
const specsOf = (
  keys: string[],
  available: ListAvailableAttributesResponse,
): AttributeSpec[] => {
  const availableValues = new Map(
    available.map(([key, value]) => [key, value] as const),
  );
  return [...new Set(keys)].flatMap((key) => {
    const value = availableValues.get(key);
    return value === undefined
      ? []
      : [{ key, value: [new Uint8Array(value)], omit_scope: false }];
  });
};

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

    const flow = await waitForSettledFlow();
    const questionKeys = requestedKeys.filter(
      (key) => !isOneClickKey(flow, key),
    );
    const groups = resolveAttributeGroups(questionKeys, available);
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
      questionKeys,
      groups,
      oneClickSpecs: specsOf(
        requestedKeys.filter((key) => isOneClickKey(flow, key)),
        available,
      ),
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
 * Drive the canister's two-phase ICRC-3 certification and resolve with the
 * result for the relying party: `prepare_icrc3_attributes` returns a message
 * to certify, {@link certifyMessage} its signature. Shared by the
 * ICRC-3 handlers.
 */
const certifyAttributes = async (params: {
  nonce: string;
  authenticated: { identityNumber: bigint; actor: Authenticated["actor"] };
  accountNumber: bigint | undefined;
  origin: string;
  unmappedOrigin: string;
  attributeSpecs: AttributeSpec[];
  /** Keys the app asked for, as it asked for them, that the user chose not to share. */
  declinedAttributes?: string[];
}): Promise<CertifiedAnswer["result"]> => {
  const {
    nonce,
    authenticated,
    accountNumber,
    origin,
    unmappedOrigin,
    attributeSpecs,
    declinedAttributes,
  } = params;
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

  return certifyMessage({ authenticated, accountNumber, origin, message });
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

/** How old a certified answer may be when it is sent. Apps refuse attributes certified
 *  more than five minutes ago, and other questions, which have no time limit, can be open
 *  between the two. */
const MAX_CERTIFIED_ANSWER_AGE_MS = 2 * 60_000;

/** An answer that only waits to be sent to the relying party. */
interface CertifiedAnswer {
  type: "certified";
  certifiedAtMillis: number;
  result: { data: string; signature: string };
}

/**
 * Read the answer to the request from what the account `authorizedIdentity` names
 * shared with this app before, without the consent screen: every requested key goes to
 * `prepare_icrc3_attributes` without a value (an unscoped key with
 * `omit_scope`), and the canister certifies the earlier choices. A key that the 1-click
 * sign-in approved goes with its value, which no earlier choice changes. Resolves
 * `"ask"` where the user has to be asked: no choice within the past 30 days,
 * a new value since, or keys the canister can't answer this way. Resolves `"restart"`
 * when the user switches identity or authorizes again before the answer is
 * certified or has failed, so a switch of identity mid-call never sends the
 * earlier account's attributes or error. Resolves `null` once a failure is
 * reported through `onError`, and else to the certified answer to send.
 * `releaseScreen` is called once `prepare_icrc3_attributes` has succeeded, before the
 * signature of the answer is fetched.
 * `derivationOrigin` has to be validated already.
 */
const shareAsBefore = async (params: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  nonce: string;
  derivationOrigin: string | undefined;
  requestedKeys: string[];
  authorizedIdentity: AuthorizedIdentity;
  releaseScreen: () => void;
}): Promise<CertifiedAnswer | "ask" | "restart" | null> => {
  const {
    channel,
    onError,
    nonce,
    derivationOrigin,
    requestedKeys,
    authorizedIdentity,
    releaseScreen,
  } = params;
  const { authenticated, authorized } = authorizedIdentity;
  try {
    const unmappedOrigin = derivationOrigin ?? channel.origin;
    const origin = remapToLegacyDomain(unmappedOrigin);
    const accountNumber = await authorized.accountNumberPromise;
    const flow = await waitForSettledFlow();
    const oneClickKeys = requestedKeys.filter((key) =>
      isOneClickKey(flow, key),
    );
    const oneClickSpecs =
      oneClickKeys.length > 0
        ? specsOf(oneClickKeys, await listAvailableAttributes(authenticated))
        : [];
    const questionSpecs = requestedKeys
      .filter((key) => !isOneClickKey(flow, key))
      .map((key): AttributeSpec => ({
        key,
        value: [],
        omit_scope: extractScope(key) === undefined,
      }));

    const prepared = await authenticated.actor
      .prepare_icrc3_attributes({
        origin,
        unmapped_origin: [unmappedOrigin],
        account_number: accountNumber !== undefined ? [accountNumber] : [],
        identity_number: authenticated.identityNumber,
        attributes: [...oneClickSpecs, ...questionSpecs],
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
    return { type: "certified", certifiedAtMillis: Date.now(), result };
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
 * Resolves with the identity a 1-click sign-in shares its own details for, once the
 * sign-in `question` holds only waits for them, or with `"switched"` where the user switched
 * identity first. Signing in with the provider is what approved sharing its details, so
 * another identity has to be asked.
 */
const waitForOneClickIdentity = async (
  question: Question,
): Promise<AuthorizedIdentity | "switched"> => {
  const raceController = new AbortController();
  const { signal } = raceController;
  const flowSwitch = waitForStore(
    authorizationStore,
    (ctx) =>
      ctx?.flow?.type === "regular" ? ("switched" as const) : undefined,
    signal,
  );
  const authorizedIdentity = await Promise.race([
    flowSwitch,
    question
      .waitForTurn(signal)
      .then(() => waitForStore(authorizedIdentityStore, undefined, signal)),
  ]).finally(() => raceController.abort());
  if (authorizedIdentity === "switched") {
    return "switched";
  }
  const outcome = await question.waitForSignIn(authorizedIdentity.authorized);
  return outcome === "switched" ? "switched" : authorizedIdentity;
};

/** Tells the app that a silent request needs the user. */
const refuseSilently = (
  channel: Channel,
  requestId: string | number,
): Promise<void> =>
  channel.send({
    jsonrpc: "2.0",
    id: requestId,
    error: {
      code: INTERACTION_REQUIRED_ERROR_CODE,
      message: "Interaction required",
    },
  });

/** Sends the app the certified details of `account`, or tells it that the user is needed where
 *  a silent window answered it for another account. */
const sendDetails = async ({
  channel,
  requestId,
  params,
  account,
  result,
}: {
  channel: Channel;
  requestId: string | number;
  params: z.infer<typeof Icrc3AttributesParamsSchema>;
  account: AppAccount;
  result: CertifiedAnswer["result"];
}): Promise<void> => {
  const isClaimed = claimSilentAnswer({
    channel,
    effectiveOrigin: remapToLegacyDomain(
      params.icrc95DerivationOrigin ?? channel.origin,
    ),
    account,
    isSignIn: false,
  });
  if (!isClaimed) {
    await refuseSilently(channel, requestId);
    return;
  }
  await channel.send({ jsonrpc: "2.0", id: requestId, result });
};

/**
 * Certifies those of `requestedKeys` that the identity of a 1-click sign-in has, and sends
 * them without the consent UI. Where the user switched identity first, the other one is
 * asked instead.
 */
const shareOneClickAttributes = async ({
  channel,
  onError,
  requestId,
  params,
  question,
}: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  requestId: string | number;
  params: z.infer<typeof Icrc3AttributesParamsSchema>;
  question: Question;
}): Promise<void> => {
  const authorizedIdentity = await waitForOneClickIdentity(question);
  if (authorizedIdentity !== "switched") {
    const { authorized } = authorizedIdentity;
    const validationResult = await resolveUnlessSwitched(
      authorizedIdentity,
      validateDerivationOrigin({
        requestOrigin: channel.origin,
        derivationOrigin: params.icrc95DerivationOrigin,
      }),
    );
    if (validationResult === "switched" || isSuperseded(authorizedIdentity)) {
      await shareOneClickAttributes({
        channel,
        onError,
        requestId,
        params,
        question,
      });
      return;
    }
    if (validationResult.result === "invalid") {
      onError("unverified-origin");
      return;
    }

    const answer = await resolveUnlessSwitched(
      authorizedIdentity,
      Promise.all([
        certifyAvailableAttributes({
          authorizedIdentity,
          requestedKeys: params.keys,
          nonce: params.nonce,
          unmappedOrigin: params.icrc95DerivationOrigin ?? channel.origin,
        }),
        authorized.accountNumberPromise,
      ]),
    );
    if (
      answer !== "switched" &&
      (await question.settle(authorized)) === "released"
    ) {
      const [result, accountNumber] = answer;
      const { identityNumber } = authorizedIdentity.authenticated;
      await sendDetails({
        channel,
        requestId,
        params,
        account: { identityNumber, accountNumber },
        result,
      });
      return;
    }
  }

  await askForAttributes({ channel, onError, requestId, params, question });
};

/** Certifies the values that the identity has for `requestedKeys`: the user may not have
 *  granted the provider every one, and the canister can't certify `verified_email` under
 *  `sso:`. */
const certifyAvailableAttributes = async ({
  authorizedIdentity: { authenticated, authorized },
  requestedKeys,
  nonce,
  unmappedOrigin,
}: {
  authorizedIdentity: AuthorizedIdentity;
  requestedKeys: string[];
  nonce: string;
  unmappedOrigin: string;
}): Promise<CertifiedAnswer["result"]> => {
  return certifyAttributes({
    nonce,
    authenticated,
    accountNumber: await authorized.accountNumberPromise,
    origin: remapToLegacyDomain(unmappedOrigin),
    unmappedOrigin,
    attributeSpecs: specsOf(
      requestedKeys,
      await listAvailableAttributes(authenticated),
    ),
  });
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

    const question = receiveQuestion("attributes");
    try {
      const flow = await waitForSettledFlow();
      if (flow.type !== "1-click-openid") {
        return;
      }
      const configIssuer = flow.issuer;
      if (
        !requestedKeys.every((key) => isOneClickOpenIdKey(key, configIssuer))
      ) {
        return;
      }
      await shareOneClickAttributes({
        channel,
        onError,
        requestId,
        params: paramsResult.data,
        question,
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    } finally {
      question.close();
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

    const question = receiveQuestion("attributes");
    try {
      const flow = await waitForSettledFlow();
      // Auto-approve only the `?sso=<domain>` 1-click entry, not the manual wizard or a passkey/OpenID session.
      if (flow.type !== "1-click-sso") {
        return;
      }
      if (!requestedKeys.every((key) => isOneClickSsoKey(key, flow.domain))) {
        return;
      }
      await shareOneClickAttributes({
        channel,
        onError,
        requestId,
        params: paramsResult.data,
        question,
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    } finally {
      question.close();
    }
  };

/**
 * Handle `ii-icrc3-attributes` requests that require explicit consent (or
 * have nothing to certify). Pairs with `handleIcrc3OneClickOpenIdAttributes`
 * and `handleIcrc3OneClickSsoAttributes`: returns early when either of those
 * handlers will take the request.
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

    // Held from here until this request knows its answer, its wait behind another
    // question included, so neither authorizing nor answering that one takes the
    // screen the user is on while this one may still have something to ask.
    const releaseScreen = claimScreen();
    const question = receiveQuestion("attributes");
    try {
      const { prompt, isOneClick } = get(authorizationPromptStore);
      if (prompt === "none" && isOneClick === true) {
        await setSilentOneClickOrigin({
          channel,
          question,
          derivationOrigin: paramsResult.data.icrc95DerivationOrigin,
        });
        if (!isApprovedByOneClick(await waitForSettledFlow(), requestedKeys)) {
          await refuseSilently(channel, requestId);
          return;
        }
      }

      const isVerified = await openScreensWithoutSignIn({
        channel,
        question,
        derivationOrigin: paramsResult.data.icrc95DerivationOrigin,
      });
      if (!isVerified) {
        onError("unverified-origin");
        return;
      }

      // A request one of the 1-click handlers takes asks nothing, so it leaves before
      // it would wait behind another request's question.
      const flow = await waitForSettledFlow();
      const oneClickHandlerWillHandle =
        requestedKeys.length > 0 && isApprovedByOneClick(flow, requestedKeys);
      if (oneClickHandlerWillHandle) {
        return;
      }
      await askForAttributes({
        channel,
        onError,
        requestId,
        params: paramsResult.data,
        question,
        releaseScreen,
      });
    } catch (error) {
      console.error(error);
      onError("attributes-failed");
    } finally {
      question.close();
      releaseScreen();
    }
  };

/**
 * Tells a silent 1-click sign-in which origin it is for where only attributes are asked
 * for: an SSO sign-in waits for it, and can share its own details only when it was made
 * for that origin. An origin the app may not use is left out here, and reported once the
 * sign-in is done.
 */
const setSilentOneClickOrigin = async ({
  channel,
  question,
  derivationOrigin,
}: {
  channel: Channel;
  question: Question;
  derivationOrigin: string | undefined;
}): Promise<void> => {
  const { result } = await validateDerivationOrigin({
    requestOrigin: channel.origin,
    derivationOrigin,
  });
  if (result === "valid" && !question.isSignInPending()) {
    authorizationStore.setSilentOneClickOrigin(
      remapToLegacyDomain(derivationOrigin ?? channel.origin),
    );
  }
};

/**
 * Opens the sign-in screens for a window that asks only for attributes, on the account
 * the app is using where that is known. A window with a sign-in is opened by that one. A
 * 1-click window shows those screens only once its sign-in was canceled or failed, and
 * reads the app's account for the origin set here. A silent window opens nothing: it only
 * finds the account for a 1-click sign-in that succeeded and approved the details.
 * Resolves `false` where the app may not use `derivationOrigin` and no other request
 * opened the window, which would leave the failure unreported.
 */
const openScreensWithoutSignIn = async ({
  channel,
  question,
  derivationOrigin,
}: {
  channel: Channel;
  question: Question;
  derivationOrigin: string | undefined;
}): Promise<boolean> => {
  const { prompt, isOneClick } = get(authorizationPromptStore);
  if (prompt === "none" && isOneClick !== true) {
    return true;
  }

  const isOpened = () =>
    question.isSignInPending() ||
    get(authorizationStore)?.effectiveOrigin !== undefined;
  if (isOpened()) {
    return true;
  }

  const validationResult = await validateDerivationOrigin({
    requestOrigin: channel.origin,
    derivationOrigin,
  });
  if (isOpened()) {
    return true;
  }
  if (validationResult.result === "invalid") {
    return false;
  }

  const effectiveOrigin = remapToLegacyDomain(
    derivationOrigin ?? channel.origin,
  );
  await selectAppAccount(effectiveOrigin, channel);
  if (!isOpened()) {
    authorizationStore.setRequestOrigin(effectiveOrigin);
  }
  return true;
};

/**
 * Ask the user which attributes to share, and send the answer once the sign-in
 * `question` holds goes out. Asks again for the identity the user ends on where they
 * switch, also after they answered. Skips the consent screen where there is nothing to
 * ask. `releaseScreen` ends the claim on the screen the caller made, if any.
 */
const askForAttributes = async ({
  channel,
  onError,
  requestId,
  params,
  question,
  releaseScreen = () => {},
}: {
  channel: Channel;
  onError: (error: ChannelError) => void;
  requestId: string | number;
  params: z.infer<typeof Icrc3AttributesParamsSchema>;
  question: Question;
  releaseScreen?: () => void;
}): Promise<void> => {
  const requestedKeys = params.keys;
  try {
    // Only unscoped email/verified_email; scoped keys are pinned to
    // a source that the inline verify wizard can't satisfy.
    const requestedEmailKeys = requestedKeys.filter((key) => {
      if (extractScope(key) !== undefined) return false;
      const name = extractAttributeName(key);
      return name === "email" || name === "verified_email";
    });
    const emailRequested = requestedEmailKeys.length > 0;

    const knownRequestedKeys = [...new Set(requestedKeys)].filter(
      isKnownAttributeKey,
    );
    const shareKnownKeysAsBefore = (
      authorizedIdentity: AuthorizedIdentity,
      releasePassScreen: () => void,
    ) =>
      shareAsBefore({
        channel,
        onError,
        nonce: params.nonce,
        derivationOrigin: params.icrc95DerivationOrigin,
        requestedKeys: knownRequestedKeys,
        authorizedIdentity,
        releaseScreen: releasePassScreen,
      });

    const readAnswer = async (
      authorizedIdentity: AuthorizedIdentity,
      releasePassScreen: () => void,
    ) => {
      const derivationOrigin = params.icrc95DerivationOrigin;
      const validationResult = await validateDerivationOrigin({
        requestOrigin: channel.origin,
        derivationOrigin,
      });
      if (isSuperseded(authorizedIdentity)) {
        return "restart";
      }
      if (validationResult.result === "invalid") {
        onError("unverified-origin");
        return null;
      }

      if (
        authorizedIdentity.authorized.shouldShareAsBefore &&
        knownRequestedKeys.length > 0
      ) {
        const isUpToDate = question.areEarlierAnswersMade(
          authorizedIdentity.authorized,
        );
        const outcome = await shareKnownKeysAsBefore(
          authorizedIdentity,
          releasePassScreen,
        );
        if (outcome !== "ask") {
          return outcome === null || outcome === "restart"
            ? outcome
            : { ...outcome, authorizedIdentity, isUpToDate };
        }
      }
      return resolveConsentPipeline({
        channel,
        onError,
        derivationOrigin,
        requestedKeys,
        authorizedIdentity,
      });
    };

    // Never settles, so the question stays loading until the next pass replaces it.
    const loadingContext = new Promise<never>(() => {});

    for (;;) {
      // Held until this pass knows its answer, so authorizing does not take
      // the screen the user is on while the pipeline is still reading what
      // this app may ask for. Claimed on every pass, since a pass that shares
      // as before releases it before it knows whether it has to restart, and
      // before the previous pass's claim is released, so the screen is never
      // let go between two passes.
      const releasePassScreen = claimScreen();
      releaseScreen();
      releaseScreen = releasePassScreen;

      await question.waitForTurn();

      // Set the consent context synchronously from the (still-pending)
      // answer, so the question about an identity the user switched away
      // from is replaced by a loading state at once.
      const answerPromise = (async () => {
        const authorizedIdentity = await waitForStore(authorizedIdentityStore);
        // A switch does not wait for what is read for the earlier identity: the user
        // could answer another question meanwhile, or be left with a loading state.
        const raceController = new AbortController();
        return Promise.race([
          readAnswer(authorizedIdentity, releasePassScreen),
          waitForStore(
            authorizedIdentityStore,
            () =>
              isSuperseded(authorizedIdentity)
                ? ("restart" as const)
                : undefined,
            raceController.signal,
          ),
        ]).finally(() => raceController.abort());
      })();
      const pipelinePromise = answerPromise.then((answer) =>
        answer === null || answer === "restart" || !("result" in answer)
          ? answer
          : null,
      );

      attributeConsentStore.setContext(
        pipelinePromise.then((pipeline) =>
          pipeline === "restart"
            ? loadingContext
            : {
                groups: pipeline?.groups ?? [],
                ssoNames: pipeline?.ssoNames ?? {},
                effectiveOrigin: pipeline?.origin ?? "",
                requestedKeys: pipeline?.questionKeys ?? [],
                recoveryAddresses: pipeline?.recoveryAddresses ?? [],
                verifiedAddresses: pipeline?.verifiedAddresses ?? [],
                openidAddresses: pipeline?.openidAddresses ?? [],
              },
        ),
      );

      const answer = await answerPromise;
      if (answer === "restart") {
        continue;
      }
      if (answer === null) {
        // The failure is reported already.
        attributeConsentStore.clear();
        return;
      }
      if ("result" in answer) {
        attributeConsentStore.clear();
        const { authenticated, authorized } = answer.authorizedIdentity;
        if ((await question.waitForSignIn(authorized)) === "switched") {
          continue;
        }
        const isOutdated =
          !answer.isUpToDate ||
          Date.now() - answer.certifiedAtMillis > MAX_CERTIFIED_ANSWER_AGE_MS;
        const latestAnswer = isOutdated
          ? await resolveUnlessSwitched(
              answer.authorizedIdentity,
              shareKnownKeysAsBefore(answer.authorizedIdentity, () => {}),
            )
          : answer;
        if (latestAnswer === null) {
          // The failure is reported already.
          return;
        }
        if (latestAnswer === "restart" || latestAnswer === "switched") {
          continue;
        }
        const { identityNumber } = authenticated;
        const accountNumber = await authorized.accountNumberPromise;
        if ((await question.settle(authorized)) === "switched") {
          continue;
        }
        await sendDetails({
          channel,
          requestId,
          params,
          account: { identityNumber, accountNumber },
          // Nothing the user was not asked about is shared where they would have to be
          // asked by now: the earlier answer stands.
          result: (latestAnswer === "ask" ? answer : latestAnswer).result,
        });
        return;
      }
      const pipeline = answer;

      let attributeSpecs: AttributeSpec[];
      let declinedAttributes: string[];

      if (pipeline.groups.length === 0 && !emailRequested) {
        // Nothing to share and no inline "Verify an email" affordance —
        // certify an empty set so the UI skips the empty picker view.
        attributeSpecs = [];
        declinedAttributes = [];
      } else {
        const outcome = await waitForStore(
          derived(
            [attributeConsentResultStore, authorizedStore, authenticationStore],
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
          attributeConsentStore.setContext(loadingContext);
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

      // Cleared before the answer waits for the sign-in, since the next question
      // opens meanwhile.
      attributeConsentStore.clear();
      releaseScreen();
      if ((await question.waitForSignIn(pipeline.authorized)) === "switched") {
        continue;
      }

      const certifiedAnswer = await resolveUnlessSwitched(
        pipeline,
        pipeline.accountNumberPromise.then(async (accountNumber) => ({
          accountNumber,
          result: await certifyAttributes({
            nonce: params.nonce,
            authenticated: pipeline.authenticated,
            accountNumber,
            origin: pipeline.origin,
            unmappedOrigin: pipeline.unmappedOrigin,
            attributeSpecs: [...pipeline.oneClickSpecs, ...attributeSpecs],
            declinedAttributes,
          }),
        })),
      );
      if (
        certifiedAnswer === "switched" ||
        (await question.settle(pipeline.authorized)) === "switched"
      ) {
        continue;
      }
      const { accountNumber, result } = certifiedAnswer;
      const { identityNumber } = pipeline.authenticated;
      await sendDetails({
        channel,
        requestId,
        params,
        account: { identityNumber, accountNumber },
        result,
      });
      return;
    }
  } finally {
    releaseScreen();
  }
};
