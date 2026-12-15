/**
 * Which origin an app's principals are derived from.
 *
 * An app that derives from another origin than its own can say so in two
 * ways: by sending `derivationOrigin` with its request, or by declaring it in
 * a file at {@link DERIVATION_ORIGIN_PATH} on its own origin, so it doesn't
 * have to pass it from its own code. The origin the app sends always takes
 * precedence over the file, and a file that can't be read declares nothing,
 * as a missing one does. Either way the app may only use the origin once
 * {@link validateDerivationOrigin} confirms that origin lists the app.
 */
import { fetchCapped } from "$lib/utils/appMetadata";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { OriginSchema } from "$lib/utils/transport/utils";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";

/** Where an app declares its derivation origin: one origin on a single line. */
export const DERIVATION_ORIGIN_PATH = "/.well-known/ii-derivation-origin";

/** Maximum size of the derivation origin file in bytes. One origin fits with
 *  room to spare; a larger body (an SPA serving its `index.html` at every
 *  path) declares nothing. */
const MAX_DERIVATION_ORIGIN_FILE_BYTES = 512;

/** How long the read of the derivation origin file may take before it counts
 *  as unreadable. Short, because a 1-click SSO sign-in resumes after its
 *  redirect only once the origin is resolved, and gives up on it after 15
 *  seconds (`waitForEffectiveOrigin` in the authorize page); the file read and
 *  the alternative origins check that follows must both fit in that. */
const DERIVATION_ORIGIN_FETCH_TIMEOUT_MILLIS = 3_000;

/**
 * The read of each app's declaration on this page load, so the handlers of one
 * sign-in (the delegation, attributes, notification consent) share one fetch.
 * A new authorize window reads the file afresh. Holds one entry per app origin
 * that sends requests to this page, which is the one app that opened it.
 */
const declaredDerivationOrigins = new Map<
  string,
  Promise<string | undefined>
>();

/**
 * The origin a request derives its principals from, or why the requesting app
 * may not use it. `origin` is the canonical form of `remapToLegacyDomain`,
 * which principals are derived from; `unmappedOrigin` is the same origin
 * before that remap, as the app named it.
 */
type DerivationOriginResolution =
  | { result: "resolved"; origin: string; unmappedOrigin: string }
  | { result: "invalid"; message: string };

/**
 * Resolves the origin that principals, attributes and consent are keyed by for
 * a request from `requestOrigin`: the `derivationOrigin` the app sent, else the
 * one it declares at {@link DERIVATION_ORIGIN_PATH}, else `requestOrigin`
 * itself, once {@link validateDerivationOrigin} confirms the app may use it.
 * The resolved `origin` is in the canonical form of `remapToLegacyDomain`, so
 * the three official gateway domains of a canister resolve to the same origin.
 *
 * @param requestOrigin Origin of the application making the request.
 * @param derivationOrigin Origin the application sent to derive from, if any.
 */
export const resolveDerivationOrigin = async ({
  requestOrigin,
  derivationOrigin,
}: {
  requestOrigin: string;
  derivationOrigin: string | undefined;
}): Promise<DerivationOriginResolution> => {
  const requestedOrigin =
    derivationOrigin ?? (await readDeclaredDerivationOrigin(requestOrigin));

  const validation = await validateDerivationOrigin({
    requestOrigin,
    derivationOrigin: requestedOrigin,
  });
  if (validation.result === "invalid") {
    return validation;
  }

  const unmappedOrigin = requestedOrigin ?? requestOrigin;
  return {
    result: "resolved",
    origin: remapToLegacyDomain(unmappedOrigin),
    unmappedOrigin,
  };
};

/**
 * Reads the derivation origin `appOrigin` declares at
 * {@link DERIVATION_ORIGIN_PATH}, fetching it on the first call for
 * `appOrigin` on this page load and reusing that read afterwards.
 *
 * @param appOrigin Origin of the application whose declaration to read.
 */
const readDeclaredDerivationOrigin = (
  appOrigin: string,
): Promise<string | undefined> => {
  const existingRead = declaredDerivationOrigins.get(appOrigin);
  if (existingRead !== undefined) {
    return existingRead;
  }
  const declaredOrigin = fetchDeclaredDerivationOrigin(appOrigin);
  declaredDerivationOrigins.set(appOrigin, declaredOrigin);
  return declaredOrigin;
};

/**
 * Fetches the derivation origin `appOrigin` declares at
 * {@link DERIVATION_ORIGIN_PATH}, or `undefined` when it declares none. A file
 * that is missing, can't be read (a network error, a response without CORS
 * headers, a fetch the CSP blocks, a redirect) or isn't one origin declares
 * nothing.
 *
 * @param appOrigin Origin of the application whose declaration to fetch.
 */
const fetchDeclaredDerivationOrigin = async (
  appOrigin: string,
): Promise<string | undefined> => {
  try {
    const response = await fetchCapped(
      new URL(DERIVATION_ORIGIN_PATH, appOrigin),
      "text/plain",
      MAX_DERIVATION_ORIGIN_FILE_BYTES,
      // Bypasses the HTTP cache, so a changed file takes effect on the next
      // sign-in whatever cache headers the app serves it with.
      {
        timeoutMillis: DERIVATION_ORIGIN_FETCH_TIMEOUT_MILLIS,
        cache: "no-store",
      },
    );
    if (!response.ok) {
      return undefined;
    }
    return parseDerivationOriginFile(await response.blob.text());
  } catch {
    return undefined;
  }
};

/**
 * Parses the body of {@link DERIVATION_ORIGIN_PATH}: exactly one non-empty
 * line holding an origin, with an optional trailing `/`. Anything else, such
 * as a bare host, a path, a query or a second line, declares nothing.
 *
 * @param text Body of the file.
 * @returns The declared origin, or `undefined` when the body declares none.
 */
export const parseDerivationOriginFile = (text: string): string | undefined => {
  const lines = text
    .split("\n")
    .map((line) => line.trim())
    .filter((line) => line.length > 0);
  if (lines.length !== 1) {
    return undefined;
  }
  const [line] = lines;

  const origin = OriginSchema.safeParse(
    line.endsWith("/") ? line.slice(0, -1) : line,
  );
  return origin.success ? origin.data : undefined;
};
