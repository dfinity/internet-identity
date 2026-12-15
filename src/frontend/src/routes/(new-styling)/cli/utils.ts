import { toPermissionsArg, type AccessLevel } from "$lib/utils/accessLevel";
import type { Authenticated } from "$lib/stores/authentication.store";
import { DelegationChain, ECDSAKeyIdentity } from "@icp-sdk/core/identity";
import type { DerEncodedPublicKey } from "@icp-sdk/core/agent";
import { resolveDerivationOrigin } from "$lib/utils/resolveDerivationOrigin";
import {
  fromBase64URL,
  retryFor,
  throwCanisterError,
  transformSignedDelegation,
} from "$lib/utils/utils";

/** Derivation origin used when the CLI signs in to II itself (no `app=`). */
export const CLI_GENERIC_DERIVATION_ORIGIN = "https://cli.id.ai";

interface CliAuthorizeInput {
  authenticated: Authenticated;
  /** base64url-encoded DER session pubkey supplied by the CLI. */
  publicKey: string;
  /** Origin of the app to get an identity for, or undefined for generic mode
   *  (the auth page's own default, e.g. cli.id.ai). */
  appOrigin?: string;
  /** Lifetime in minutes. */
  ttlMinutes: number;
  /** Loopback URL the delegation chain is form-POSTed to. */
  callback: string;
  /** Single-use secret from the URL fragment, echoed back so the loopback
   *  server can tell this page's POST from a stray or forged local request. */
  nonce: string;
  /** The access the CLI's delegation grants. The CLI flow defaults to
   *  "read-only" (query calls only); "full-access" is the opt-in. */
  accessLevel: AccessLevel;
}

/**
 * The origin the CLI's delegation is derived for: the one /authorize derives
 * for a sign-in from `appOrigin` that sends no derivation origin, so the CLI
 * acts as the same account as the app, or {@link CLI_GENERIC_DERIVATION_ORIGIN}
 * when no app is named.
 *
 * @param appOrigin Origin of the app to get an identity for, if any.
 */
const resolveCliDerivationOrigin = async (
  appOrigin: string | undefined,
): Promise<string> => {
  if (appOrigin === undefined) {
    return CLI_GENERIC_DERIVATION_ORIGIN;
  }
  const resolution = await resolveDerivationOrigin({
    requestOrigin: appOrigin,
    derivationOrigin: undefined,
  });
  if (resolution.result === "invalid") {
    throw new Error(resolution.message);
  }
  return resolution.origin;
};

/**
 * Builds a two-hop delegation chain rooted at the user's identity and ending
 * at the CLI's public key, then delivers it to the CLI's loopback callback via
 * a top-level form-POST navigation.
 *
 * A top-level navigation is used instead of `fetch` because Chrome's Local
 * Network Access gates public-origin→loopback subresource requests behind a
 * permission prompt. The loopback server reads the form post and redirects the
 * browser back to `/cli` with a `status` so this page keeps owning the UI.
 *
 * The canister only ever signs a delegation to a freshly-generated,
 * non-extractable browser key — never to the public_key from the URL
 * fragment (which is attacker-controllable). The CLI's public key only
 * enters the chain via a sub-delegation signed by the ephemeral key.
 */
export const cliAuthorize = async ({
  authenticated,
  publicKey,
  appOrigin,
  ttlMinutes,
  callback,
  nonce,
  accessLevel,
}: CliAuthorizeInput): Promise<void> => {
  const { identityNumber, actor } = authenticated;
  const effectiveOrigin = await resolveCliDerivationOrigin(appOrigin);
  const maxTimeToLiveNanos = BigInt(ttlMinutes) * BigInt(60) * BigInt(1e9);

  const ephemeralIdentity = await ECDSAKeyIdentity.generate({
    extractable: false,
  });
  const ephemeralPublicKey = new Uint8Array(
    ephemeralIdentity.getPublicKey().toDer(),
  );

  const { user_key, expiration } = await actor
    .prepare_account_delegation(
      identityNumber,
      effectiveOrigin,
      [],
      ephemeralPublicKey,
      [maxTimeToLiveNanos],
      // The user's choice (read-only by default); passed explicitly so it
      // is honored regardless of the backend's omitted-arg default.
      toPermissionsArg(accessLevel),
    )
    .then(throwCanisterError);

  const canisterChain = await retryFor(8, () =>
    actor
      .get_account_delegation(
        identityNumber,
        effectiveOrigin,
        [],
        ephemeralPublicKey,
        expiration,
        // Must match the value passed to `prepare_account_delegation` above.
        toPermissionsArg(accessLevel),
      )
      .then(throwCanisterError)
      .then(transformSignedDelegation)
      .then((delegation) =>
        DelegationChain.fromDelegations([delegation], new Uint8Array(user_key)),
      ),
  );

  // Sub-delegate from the ephemeral key to the CLI's public key. The
  // expiration matches the canister-signed delegation so the chain
  // expires as a whole.
  const cliPubKey = fromBase64URL(publicKey);
  const expirationDate = new Date(Number(expiration / BigInt(1_000_000)));
  const chain = await DelegationChain.create(
    ephemeralIdentity,
    { toDer: () => cliPubKey as DerEncodedPublicKey },
    expirationDate,
    { previous: canisterChain },
  );

  // Submit as a top-level navigation. The browser leaves id.ai for the
  // loopback server, which redirects back to /cli with a status param.
  const form = document.createElement("form");
  form.method = "POST";
  form.action = callback;
  const delegationInput = document.createElement("input");
  delegationInput.type = "hidden";
  delegationInput.name = "delegation";
  delegationInput.value = JSON.stringify(chain.toJSON());
  form.appendChild(delegationInput);
  // Echo the nonce so the loopback server can confirm the POST came from the
  // page the user logged in through rather than a stray or forged request.
  const nonceInput = document.createElement("input");
  nonceInput.type = "hidden";
  nonceInput.name = "nonce";
  nonceInput.value = nonce;
  form.appendChild(nonceInput);
  document.body.appendChild(form);
  form.submit();
};
