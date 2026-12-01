/** Checks whether the error corresponds with the WebAuthnSpec for cancelling the operation:
 *  * https://www.w3.org/TR/webauthn-2/#sctn-createCredential (Step 16)
 *  * https://www.w3.org/TR/webauthn-2/#sctn-getAssertion (Step 12)
 *
 * Note: there are many more cases where `NotAllowedError`s can be thrown, however
 * those cases mostly correspond to situations that should never happen with II
 * (such as using an opaque origin for the rpId or trying to register a WebAuthn
 * credential in a cross-origin iFrame).
 *
 * @param error error to check
 */
export const isWebAuthnCancelError = (error: unknown): boolean => {
  return (
    error instanceof DOMException &&
    // According to WebAuthn spec, the browser must throw a NotAllowedError when the user cancels the operation.
    // However, some browsers (Firefox) throw an AbortError instead.
    (error.name === "NotAllowedError" || error.name === "AbortError")
  );
};

/** The WebAuthn ceremony a {@link WebAuthnCredentialMissingError} was raised for:
 *  `"create"` registers a new passkey (`navigator.credentials.create`), `"get"`
 *  authenticates with an existing one (`navigator.credentials.get`). */
export type WebAuthnCeremony = "create" | "get";

/** Diagnostic context captured when a WebAuthn ceremony resolves to `null`.
 *  Every field is one of Internet Identity's own origins/config values or the
 *  browser's user agent — never user data — so it is safe to log. */
export interface WebAuthnCredentialMissingContext {
  /** Whether the `null` came from registering (`create`) or authenticating (`get`). */
  ceremony: WebAuthnCeremony;
  /** The page origin the ceremony ran on, e.g. `https://identity.ic0.app`. */
  origin: string;
  /** The relying-party id (a hostname) passed to the ceremony, or `undefined`
   *  when it defaulted to the page's effective domain (same-origin ceremony). */
  rpId: string | undefined;
  /** The configured primary origin, e.g. `https://id.ai`, or `undefined` when
   *  none is configured. A `primaryOrigin` that differs from `origin` means the
   *  ceremony ran cross-origin against this primary origin. */
  primaryOrigin: string | undefined;
  /** The browser user agent, to identify browser/OS-specific `null` behavior. */
  userAgent: string;
}

/** Raised when `navigator.credentials.create()`/`.get()` resolves to `null`
 *  instead of a credential or a `DOMException`. This is distinct from a user
 *  cancellation, which rejects with `NotAllowedError`/`AbortError` (see
 *  {@link isWebAuthnCancelError}): a `null` result is a rare edge case where a
 *  browser, OS WebAuthn layer or password-manager provider returns no credential
 *  without raising an error. Carries {@link WebAuthnCredentialMissingContext} so
 *  the condition can be diagnosed from logs rather than guessed at. */
export class WebAuthnCredentialMissingError extends Error {
  readonly context: WebAuthnCredentialMissingContext;

  constructor(context: WebAuthnCredentialMissingContext) {
    super(`WebAuthn ${context.ceremony} ceremony returned no credential`);
    Object.setPrototypeOf(this, WebAuthnCredentialMissingError.prototype);
    this.name = "WebAuthnCredentialMissingError";
    this.context = context;
  }
}
