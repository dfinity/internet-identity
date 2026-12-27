import type { Channel, JsonRequest } from "$lib/utils/transport/utils";
import {
  Base64ToBytesCodec,
  Base64ToPublicKeyCodec,
  INTERACTION_REQUIRED_ERROR_CODE,
  INVALID_PARAMS_ERROR_CODE,
  OriginSchema,
  Nat64StringCodec,
  StringToBigIntCodec,
} from "$lib/utils/transport/utils";
import {
  authorizationPromptStore,
  authorizationStore,
} from "$lib/stores/authorization.store";
import type { AuthorizedIdentity } from "$lib/stores/authorizedIdentity.store";
import {
  appSessionsForOrigin,
  rememberAppAccount,
  storeAppSession,
  type AppSessionRecord,
} from "$lib/stores/app-session.store";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { toPermissionsArg } from "$lib/utils/accessLevel";
import {
  isCanisterError,
  retryFor,
  throwCanisterError,
} from "$lib/utils/utils";
import { agentOptions, canisterId } from "$lib/globals";
import { Actor, HttpAgent } from "@icp-sdk/core/agent";
import { idlFactory as internet_identity_idl } from "$lib/generated/internet_identity_idl";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import { Principal } from "@icp-sdk/core/principal";
import {
  Delegation,
  DelegationChain,
  DelegationIdentity,
  ECDSAKeyIdentity,
} from "@icp-sdk/core/identity";
import type { PublicKey, Signature } from "@icp-sdk/core/agent";
import { get } from "svelte/store";
import {
  chooseSilentSession,
  type SilentDenial,
} from "$lib/stores/channelHandlers/silentReauth";
import type { AccountSessionError } from "$lib/generated/internet_identity_types";
import { serializeSignInRequest } from "$lib/stores/channelHandlers/serialize";
import { completeSignIn } from "$lib/stores/channelHandlers/completeSignIn";
import {
  claimSilentAnswer,
  findPrimaryAccountNumber,
  rememberAnswer,
  selectAppAccount,
} from "$lib/stores/appAccount.store";
import { receiveSignIn } from "$lib/stores/signInQuestions.store";
import { repairNotificationPath } from "$lib/stores/channelHandlers/notificationRepair";
import { MIN_REMAINING_LIFETIME_MS } from "$lib/stores/channelHandlers/credentialLifetime";
import {
  StaleBrowserKeyError,
  withBrowserProof,
} from "$lib/stores/browser-key.store";
import { describeBrowser } from "$lib/utils/describeBrowser";
import { grantedTimeToLive } from "$lib/utils/sessionDuration";
import { z } from "zod";
import type { ChannelError } from "$lib/stores/channelStore";

export const SESSION_DELEGATION_METHOD = "ii_session_delegation";

const SessionParamsCodec = z.object({
  sessionPublicKey: Base64ToPublicKeyCodec,
  // How long the app is willing for the session to last. A ceiling rather than a
  // request: what the user picks at consent wins, an SSO organization's cap
  // narrows it further, and the canister clamps the result.
  maxTimeToLive: z.optional(Nat64StringCodec),
  // How long the session may go unminted before the canister ends it. A ceiling
  // like `maxTimeToLive`: the canister clamps it to between 10 minutes and the
  // session's own granted length, and applies its own default where absent.
  maxTimeToIdle: z.optional(Nat64StringCodec),
  icrc95DerivationOrigin: z.optional(OriginSchema),
  /** The app signs in from its installed web app, which subscribes for itself. */
  installedApp: z.optional(z.boolean()),
});

/**
 * Unlike the ICRC-34 result, this one carries `targets`. The session chain is restricted
 * to the II canister, so an app that reaches for it where it meant its app delegation
 * fails immediately and visibly instead of appearing to work.
 */
const SessionResultSchema = z.codec(
  z.object({
    publicKey: z.base64(),
    signerDelegation: z.array(
      z.object({
        delegation: z.object({
          pubkey: z.base64(),
          expiration: z.string(),
          targets: z.optional(z.array(z.string())),
        }),
        signature: z.base64(),
      }),
    ),
  }),
  z.custom<{
    chain: DelegationChain;
  }>(),
  {
    decode: ({ publicKey, signerDelegation }) => ({
      chain: DelegationChain.fromDelegations(
        signerDelegation.map(
          ({ delegation: { pubkey, expiration, targets }, signature }) => ({
            delegation: new Delegation(
              Base64ToBytesCodec.decode(pubkey),
              StringToBigIntCodec.decode(expiration),
              targets?.map((target) => Principal.fromText(target)),
            ),
            signature: Base64ToBytesCodec.decode(signature) as Signature,
          }),
        ),
        Base64ToBytesCodec.decode(publicKey),
      ),
    }),
    encode: ({ chain }) => ({
      publicKey: Base64ToBytesCodec.encode(
        new Uint8Array(chain.publicKey) as Uint8Array<ArrayBuffer>,
      ),
      signerDelegation: chain.delegations.map((signed) => ({
        delegation: {
          pubkey: Base64ToBytesCodec.encode(
            new Uint8Array(signed.delegation.pubkey) as Uint8Array<ArrayBuffer>,
          ),
          expiration: signed.delegation.expiration.toString(),
          targets: signed.delegation.targets?.map((target) => target.toText()),
        },
        signature: Base64ToBytesCodec.encode(
          new Uint8Array(signed.signature) as Uint8Array<ArrayBuffer>,
        ),
      })),
    }),
  },
);

const extendToApp = async (
  record: AppSessionRecord,
  appPublicKey: PublicKey,
): Promise<DelegationChain> =>
  DelegationChain.create(
    await ECDSAKeyIdentity.fromKeyPair(record.keyPair),
    appPublicKey,
    new Date(record.expiresAtMillis),
    {
      previous: DelegationChain.fromJSON(JSON.parse(record.chainJson)),
      targets: [Principal.from(canisterId)],
    },
  );

/**
 * Whether the canister still holds the session this record names.
 *
 * A record can outlive its session: revoking from settings or from another app leaves
 * this browser's copy in place. Answering from the record alone would hand the app a
 * chain that cannot mint, and the failure would surface later as something the client
 * cannot tell apart from a real error.
 *
 * A hint and not an authority. The reply is a query reply, so it is uncertified and
 * anyone able to answer it can say no — which is why a no only skips the silent path.
 * Nothing here is deleted on it: a wrong no would otherwise destroy a working session's
 * key, turning a flake into something an attacker can trigger. A no that was a lie costs
 * one silent attempt, and the next one asks again.
 */
const sessionIsLive = async (record: AppSessionRecord): Promise<boolean> => {
  try {
    const identity = DelegationIdentity.fromDelegation(
      await ECDSAKeyIdentity.fromKeyPair(record.keyPair),
      DelegationChain.fromJSON(JSON.parse(record.chainJson)),
    );
    const actor = Actor.createActor<_SERVICE>(internet_identity_idl, {
      agent: HttpAgent.createSync({ ...agentOptions, identity }),
      canisterId,
    });
    return await actor.check_session();
  } catch {
    return false;
  }
};

/**
 * Obtains the session an app re-issues its own delegations from.
 *
 * The response carries a session and nothing else: the app mints its first app
 * delegation through `app_prepare_delegation`, the same call it uses for every
 * subsequent one, so `icrc34_delegation` keeps behaving exactly as it does today and an
 * app that cannot refresh simply never calls this.
 */
export const handleSessionDelegationRequest =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (
      request.id === undefined ||
      request.method !== SESSION_DELEGATION_METHOD
    ) {
      return;
    }
    const requestId = request.id;

    const isSilent = get(authorizationPromptStore).prompt === "none";
    const deny = async (reason: SilentDenial) => {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INTERACTION_REQUIRED_ERROR_CODE,
          message: "Interaction required",
          data: { reason },
        },
      });
    };

    const parsed = SessionParamsCodec.safeParse(request.params);
    if (!parsed.success) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INVALID_PARAMS_ERROR_CODE,
          message: z.prettifyError(parsed.error),
        },
      });
      // A malformed request is still a protocol error rather than a denial, so the code
      // stays INVALID_PARAMS. What the silent path must not do is render: it was asked to
      // answer without showing the user anything, and that holds however it fails.
      if (!isSilent) {
        onError("invalid-request");
      }
      return;
    }

    // A silent request never asks the user anything, so no question waits for it.
    const signIn = isSilent ? undefined : receiveSignIn();
    await serializeSignInRequest(async () => {
      try {
        const params = parsed.data;
        const validation = await validateDerivationOrigin({
          requestOrigin: channel.origin,
          derivationOrigin: params.icrc95DerivationOrigin,
        });
        if (validation.result === "invalid") {
          if (isSilent) {
            await deny("login_required");
            return;
          }
          onError("unverified-origin");
          return;
        }

        const effectiveOrigin = remapToLegacyDomain(
          params.icrc95DerivationOrigin ?? channel.origin,
        );

        const { prompt, hint, resumable } = get(authorizationPromptStore);
        // Silence is something an app asks for. Anything else, an absent `prompt` included,
        // runs the ceremony, so a held session is never handed over without the user
        // seeing a screen they did not request.
        const stored =
          prompt === "none" ? await appSessionsForOrigin(effectiveOrigin) : [];
        // Liveness before the choice, not after it: choosing among the stored records
        // counts a session the user ended elsewhere, so one live record beside one
        // revoked record read as two candidates and were refused as an ambiguity.
        //
        // The records stay either way. A session that is really gone leaves a record
        // that is filtered out on read once it expires, and removing it would need a
        // certified answer — an update call, made by the app, not by this.
        const alive = await Promise.all(
          stored.map((entry) => sessionIsLive(entry.record)),
        );
        const held = stored.filter((_, index) => alive[index]);
        const chosen = chooseSilentSession({ held, hint });

        const usable = "session" in chosen ? chosen.session : undefined;

        if (usable) {
          const chain = await extendToApp(
            usable.record,
            params.sessionPublicKey,
          );
          const { identityNumber } = usable;
          // A session from before the primary account got its name has no number for it.
          const accountNumber =
            usable.accountNumber ??
            (await findPrimaryAccountNumber(identityNumber, effectiveOrigin));
          const isClaimed = claimSilentAnswer({
            channel,
            effectiveOrigin,
            account: { identityNumber, accountNumber },
            isSignIn: true,
          });
          if (!isClaimed) {
            await deny("login_required");
            return;
          }
          await channel.send({
            jsonrpc: "2.0",
            id: requestId,
            result: SessionResultSchema.encode({
              chain,
            }),
          });
          return;
        }

        if (signIn === undefined) {
          await deny("denial" in chosen ? chosen.denial : "login_required");
          return;
        }

        await selectAppAccount(effectiveOrigin);
        authorizationStore.setRequestContext(
          effectiveOrigin,
          params.maxTimeToLive,
        );
        const { credentials: session, account } = await completeSignIn({
          signIn,
          origin: effectiveOrigin,
          mint: (authorizedIdentity) =>
            createSession(
              authorizedIdentity,
              effectiveOrigin,
              params.maxTimeToLive,
              params.maxTimeToIdle,
              resumable === true,
            ),
          checkNotifications: ({ authenticated }, { accountPrincipal }) =>
            repairNotificationPath({
              identityNumber: authenticated.identityNumber,
              origin: effectiveOrigin,
              frontendOrigin: channel.origin,
              accountPrincipal,
              isInstalledApp: params.installedApp === true,
              actor: authenticated.actor,
            }),
          // An open question can also last long enough for the canister to end the
          // session as idle.
          isStale: async ({ record }, isAsked) =>
            record.expiresAtMillis - Date.now() < MIN_REMAINING_LIFETIME_MS ||
            (isAsked && !(await sessionIsLive(record))),
        });
        const chain = await extendToApp(
          session.record,
          params.sessionPublicKey,
        );
        await session.keepSession();
        rememberAnswer({ channel, effectiveOrigin, account, isSignIn: true });
        await channel.send({
          jsonrpc: "2.0",
          id: requestId,
          result: SessionResultSchema.encode({
            chain,
          }),
        });
        signIn.markSent();
      } catch (error) {
        console.error(error);
        if (isSilent) {
          await deny("login_required");
          return;
        }
        onError("delegation-failed");
      }
    });
  };

/**
 * The canister reaches a browser's entry only through the successor that browser
 * announced, so a key it has retired is refused rather than enrolled again. Named in the
 * form the key store acts on, which is where the successor that does resolve is kept.
 */
export const asBrowserKeyError = (error: unknown): unknown =>
  isCanisterError<AccountSessionError>(error) &&
  error.type === "StaleBrowserKey"
    ? new StaleBrowserKeyError()
    : error;

const createSession = async (
  { authenticated, authorized }: AuthorizedIdentity,
  effectiveOrigin: string,
  requestedMaxTimeToLive: bigint | undefined,
  requestedMaxTimeToIdle: bigint | undefined,
  resumable: boolean,
): Promise<{
  record: AppSessionRecord;
  /** Keeps the session for a later silent sign-in where the app asked for that. Called
   *  only for the session the app is sent: one minted for an identity the user then
   *  switched away from must not be the one a later request resumes. */
  keepSession: () => Promise<void>;
  /** The account the session was minted for, which the notification check is about. */
  accountPrincipal: Principal;
}> => {
  const accountNumber = await authorized.accountNumberPromise;
  const { identityNumber, actor, authMethod } = authenticated;
  // An SSO organization caps how long its sign-ins stay valid, and a session must not
  // outlive that, so an SSO identity sends a duration even when the user picked none.
  const ssoSessionMaxAgeNs =
    "openid" in authMethod ? authMethod.openid.ssoSessionMaxAgeNs : undefined;
  const validFor = grantedTimeToLive({
    authorized: authorized.maxTimeToLive,
    requested: requestedMaxTimeToLive,
    ssoSessionMaxAgeNs,
  });

  const recordKey = { identityNumber, accountNumber, origin: effectiveOrigin };

  // The canister never certifies a delegation toward a key the request supplied. Over a
  // redirect no browser-verified origin identifies the requester, so a malicious page
  // could otherwise have II authenticate for another domain's derivation origin toward
  // the attacker's own key and then read the finished delegation out of certified chain
  // state. Signing to a key held only here makes what is on chain inert: the usable
  // chain is completed below by a second hop this key makes. Same reason `url.ts` gives
  // for its intermediate-key middleware, which covers `icrc34_delegation` and passes
  // this method through. Keeping the pair in the session record is also what lets a
  // later silent re-auth resume the session — a consequence, not the reason.
  const iiSessionIdentity = await ECDSAKeyIdentity.generate({
    extractable: false,
  });
  const iiSessionPublicKey = new Uint8Array(
    iiSessionIdentity.getPublicKey().toDer(),
  );
  const browserDescription = await describeBrowser();

  const prepared = await withBrowserProof(
    identityNumber,
    iiSessionPublicKey,
    browserDescription,
    async (browser) => {
      const prepared = await actor
        .prepare_account_session({
          identity_number: identityNumber,
          origin: effectiveOrigin,
          account_number: accountNumber !== undefined ? [accountNumber] : [],
          session_key: iiSessionPublicKey,
          browser_description: browserDescription,
          current_browser_key: browser.publicKey,
          next_browser_key: browser.nextPublicKey,
          current_browser_key_signature: browser.signature,
          next_browser_key_signature: browser.nextSignature,
          permissions: toPermissionsArg(authorized.accessLevel),
          // The duration the user chose at consent, clamped by the canister. Dropping it
          // would honour half of a consent and silently discard the other half.
          valid_for: validFor !== undefined ? [validFor] : [],
          // Straight through: the bound is the app's to ask for and the
          // canister's to clamp, and nothing at consent narrows it.
          max_idle:
            requestedMaxTimeToIdle !== undefined
              ? [requestedMaxTimeToIdle]
              : [],
        })
        .then(throwCanisterError)
        .catch((error: unknown) => {
          throw asBrowserKeyError(error);
        });
      return prepared;
    },
    (prepared) => prepared.browser_id,
  );

  const fetched = await retryFor(8, () =>
    actor
      .get_account_session({
        identity_number: identityNumber,
        origin: effectiveOrigin,
        account_number: accountNumber !== undefined ? [accountNumber] : [],
        session_key: iiSessionPublicKey,
        session_id: prepared.session_id,
        expiration: prepared.expiration,
      })
      .then(throwCanisterError),
  );

  const canisterChain = DelegationChain.fromDelegations(
    [
      {
        delegation: new Delegation(
          new Uint8Array(fetched.signed_delegation.delegation.pubkey),
          fetched.signed_delegation.delegation.expiration,
          // Carried, not dropped: `targets` is part of the message the canister signed,
          // so a delegation rebuilt without them hashes to something no signature in the
          // tree covers, and every call the app makes with this chain is refused.
          fetched.signed_delegation.delegation.targets[0],
        ),
        signature: new Uint8Array(
          fetched.signed_delegation.signature,
        ) as Signature,
      },
    ],
    new Uint8Array(prepared.user_key),
  );

  const record: AppSessionRecord = {
    keyPair: iiSessionIdentity.getKeyPair(),
    chainJson: JSON.stringify(canisterChain.toJSON()),
    expiresAtMillis: Number(prepared.expiration / BigInt(1_000_000)),
    sessionId: prepared.session_id,
    accessLevel: authorized.accessLevel,
  };
  // The mapping is not a credential and is kept either way, so a later hint still names
  // an account this browser has seen. The session is what an app has to ask to have kept.
  await rememberAppAccount(recordKey, {
    accountPrincipal: prepared.account_principal.toText(),
  });
  return {
    record,
    keepSession: () =>
      resumable ? storeAppSession(recordKey, record) : Promise.resolve(),
    accountPrincipal: prepared.account_principal,
  };
};
