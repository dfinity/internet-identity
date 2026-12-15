import { remapToLegacyDomain } from "$lib/utils/iiConnection";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";

/**
 * The origin a request derives its principals from, or why the requesting app
 * may not use the derivation origin it asked for. `origin` is the canonical form
 * of `remapToLegacyDomain`, which principals are derived from; `unmappedOrigin`
 * is the same origin before that remap, as the app named it.
 */
type DerivationOriginResolution =
  | { result: "resolved"; origin: string; unmappedOrigin: string }
  | { result: "invalid"; message: string };

/**
 * Resolves the origin that principals, attributes and consent are keyed by for
 * a request from `requestOrigin`: the `derivationOrigin` the app asked for once
 * {@link validateDerivationOrigin} confirms the app may use it, or
 * `requestOrigin` itself when the app asked for none. The resolved `origin` is
 * in the canonical form of `remapToLegacyDomain`, so the three official gateway
 * domains of a canister resolve to the same origin.
 *
 * @param requestOrigin Origin of the application making the request.
 * @param derivationOrigin Origin the application asked to derive from, if any.
 */
export const resolveDerivationOrigin = async ({
  requestOrigin,
  derivationOrigin,
}: {
  requestOrigin: string;
  derivationOrigin: string | undefined;
}): Promise<DerivationOriginResolution> => {
  const validation = await validateDerivationOrigin({
    requestOrigin,
    derivationOrigin,
  });
  if (validation.result === "invalid") {
    return validation;
  }

  const unmappedOrigin = derivationOrigin ?? requestOrigin;
  return {
    result: "resolved",
    origin: remapToLegacyDomain(unmappedOrigin),
    unmappedOrigin,
  };
};
