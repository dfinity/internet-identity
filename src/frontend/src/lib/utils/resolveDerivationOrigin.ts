/**
 * Which origin an app's principals are derived from.
 *
 * An app that derives from another origin than its own can say so in two
 * ways: by sending `derivationOrigin` with its request, or by declaring it in
 * a file at {@link DERIVATION_ORIGIN_PATH} on its own origin, so it doesn't
 * have to pass it from its own code. The origin the app sends always takes
 * precedence over the file. Either way the app may only use the origin once
 * {@link validateDerivationOrigin} confirms that origin lists the app.
 */
import { fetchCapped } from "$lib/utils/appMetadata";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { OriginSchema } from "$lib/utils/transport/utils";
import { wrapError } from "$lib/utils/utils";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";

/** Where an app declares its derivation origin: one origin on a single line. */
export const DERIVATION_ORIGIN_PATH = "/.well-known/ii-derivation-origin";

/** Maximum size of the derivation origin file in bytes. One origin fits with
 *  room to spare; a larger body (an SPA serving its `index.html` at every
 *  path) declares nothing. */
const MAX_DERIVATION_ORIGIN_FILE_BYTES = 512;

/** HTTP status of a missing file, which declares nothing. */
const NOT_FOUND_STATUS = 404;

/** HTTP status `fetchCapped` reports for a body over the size cap, which
 *  declares nothing. */
const OK_STATUS = 200;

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
 * The last declaration read, so the handlers of one authorization request
 * share one fetch. Holds a single origin, since the requests of an authorize
 * page all come from one app.
 */
let declaredDerivationOriginRead:
  | { appOrigin: string; declaredOrigin: Promise<string | undefined> }
  | undefined;

/**
 * Resolves the origin that principals, attributes and consent are keyed by for
 * a request from `requestOrigin`: the `derivationOrigin` the app sent, else the
 * one it declares at {@link DERIVATION_ORIGIN_PATH}, else `requestOrigin`
 * itself, once {@link validateDerivationOrigin} confirms the app may use it.
 * The resolved `origin` is in the canonical form of `remapToLegacyDomain`, so
 * the three official gateway domains of a canister resolve to the same origin.
 * A declaration that can't be read, other than a missing file, makes the
 * request invalid rather than falling back to `requestOrigin`, which would
 * derive different principals than the app declared.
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
  let requestedOrigin = derivationOrigin;
  if (requestedOrigin === undefined) {
    try {
      requestedOrigin = await readDeclaredDerivationOrigin(requestOrigin);
    } catch (error) {
      return {
        result: "invalid",
        message: `Could not read ${DERIVATION_ORIGIN_PATH} of "${requestOrigin}": ${wrapError(error)}`,
      };
    }
  }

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
 * {@link DERIVATION_ORIGIN_PATH}, reusing the read of the previous call for
 * the same `appOrigin`. Resolves `undefined` when the app declares none, and
 * rejects when the file can't be read; a rejected read isn't reused, so the
 * next call tries again.
 *
 * @param appOrigin Origin of the application whose declaration to read.
 */
const readDeclaredDerivationOrigin = (
  appOrigin: string,
): Promise<string | undefined> => {
  if (declaredDerivationOriginRead?.appOrigin === appOrigin) {
    return declaredDerivationOriginRead.declaredOrigin;
  }

  const declaredOrigin = fetchDeclaredDerivationOrigin(appOrigin);
  declaredDerivationOriginRead = { appOrigin, declaredOrigin };
  // The caller handles the rejection; this only forgets the failed read.
  void declaredOrigin.catch(() => {
    if (declaredDerivationOriginRead?.declaredOrigin === declaredOrigin) {
      declaredDerivationOriginRead = undefined;
    }
  });
  return declaredOrigin;
};

/**
 * Fetches the derivation origin `appOrigin` declares at
 * {@link DERIVATION_ORIGIN_PATH}. A missing file or a body that isn't a
 * declaration resolves `undefined`; any other failure rejects.
 *
 * @param appOrigin Origin of the application whose declaration to fetch.
 */
const fetchDeclaredDerivationOrigin = async (
  appOrigin: string,
): Promise<string | undefined> => {
  const response = await fetchCapped(
    new URL(DERIVATION_ORIGIN_PATH, appOrigin),
    "text/plain",
    MAX_DERIVATION_ORIGIN_FILE_BYTES,
  );
  if (response.ok) {
    return parseDerivationOriginFile(await response.blob.text());
  }
  if (response.status === NOT_FOUND_STATUS || response.status === OK_STATUS) {
    return undefined;
  }
  throw new Error(`status ${response.status}`);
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

  let url: URL;
  try {
    url = new URL(line);
  } catch {
    return undefined;
  }
  const hasOnlyOrigin =
    url.username === "" &&
    url.password === "" &&
    url.search === "" &&
    url.hash === "" &&
    url.pathname === "/" &&
    !line.endsWith("?") &&
    !line.endsWith("#");
  if (!hasOnlyOrigin) {
    return undefined;
  }

  const origin = OriginSchema.safeParse(url.origin);
  return origin.success ? origin.data : undefined;
};
