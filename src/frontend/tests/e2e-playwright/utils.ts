import {
  BrowserContext,
  CDPSession,
  ConsoleMessage,
  expect,
  Locator,
  Page,
} from "@playwright/test";
import { Principal } from "@icp-sdk/core/principal";
import { readCanisterId } from "@dfinity/internet-identity-vite-plugins/utils";
import { DER_COSE_OID, wrapDER } from "@icp-sdk/core/identity";
import {
  Actor,
  ActorSubclass,
  type DerEncodedPublicKey,
  HttpAgent,
  type PublicKey,
  type Signature,
  SignIdentity,
} from "@icp-sdk/core/agent";
import { Agent } from "undici";
import borc from "borc";
import { _SERVICE } from "$lib/generated/internet_identity_types";
import { idlFactory as internet_identity_idl } from "$lib/generated/internet_identity_idl";
import { APP_METADATA_PATH } from "$lib/utils/appMetadata";

const testAppCanisterId = readCanisterId({ canisterName: "test_app" });
const iiCanisterId = readCanisterId({ canisterName: "internet_identity" });
export const II_URL = "https://id.ai";
export const LEGACY_II_URL = "https://identity.ic0.app";
export const ALT_LEGACY_II_URL = "https://identity.internetcomputer.org";
export const TEST_APP_URL = "https://nice-name.com";
/** Siblings of one domain, sharing `TEST_APP_DERIVATION_ORIGIN`. */
export const TEST_APP_SIBLING_A_URL = "https://a.nice-name.com";
export const TEST_APP_SIBLING_B_URL = "https://b.nice-name.com";
export const TEST_APP_DERIVATION_ORIGIN = "https://auth.nice-name.com";
export const NOT_TEST_APP_URL = "https://very-nice-name.com";
/** The test app at an origin wider than the sign-in panel, whose first label has
 *  no hyphen, so neither the origin badge nor a line naming the host can wrap
 *  without help. */
export const TEST_APP_LONG_ORIGIN_URL =
  "https://averyveryverylongappsubdomainwithnohyphenstobreakat.nice-name.com";
export const TEST_APP_CANONICAL_URL = `https://${testAppCanisterId}.icp0.io`;

export type DummyAuthFn = (page: Page) => void;

export const getRandomIndex = (): bigint => {
  const bytes = crypto.getRandomValues(new Uint8Array(32));
  const hex =
    "0x" +
    Array.from(bytes)
      .map((byte) => byte.toString(16).padStart(2, "0"))
      .join("");
  return BigInt(hex);
};

/**
 * Create dummy auth index value instance
 * @returns Function that can be called to respond to the next index prompt
 */
export const dummyAuth = (index = getRandomIndex()): DummyAuthFn => {
  return (page: Page) => {
    page.once("dialog", (dialog) => dialog.accept(`${index}`));
  };
};

export const cancelDummyAuth = (page: Page) => {
  page.once("dialog", (dialog) => dialog.dismiss());
};

/**
 * Authorize with test app
 * @param page The page that will load the test app
 * @param authenticate The method that will be called within authorize page
 * @returns Authenticated principal
 */
export const authorize = (
  page: Page,
  authenticate: (page: Page) => Promise<void>,
): Promise<string> => {
  return authorizeWithUrl(page, TEST_APP_URL, II_URL, authenticate);
};

/**
 * Makes `window.open` on `origin` behave the way it does in Safari: a window
 * opens only while the press that asked for it is being handled, and `null`
 * comes back afterwards.
 *
 * Chromium as these tests launch it blocks no pop-up at all, and a regular
 * Chrome opens one for seconds after a press, whatever was awaited in
 * between. A sign-in that awaits something before its pop-up therefore passes
 * here and fails for every Safari user, which is what this is for.
 *
 * "Being handled" is the task of the click and its microtasks. Whatever comes
 * back in a task of its own (IndexedDB, the network, a timer) is too late.
 * Safari gives timers, and lately fetches, some leeway; this gives none.
 *
 * Not covered: WebCrypto. Chromium settles most `crypto.subtle` promises
 * within the click's microtasks, so a pop-up opened after awaiting a digest
 * or a signature passes here, where WebKit refuses it.
 *
 * Takes effect in the documents the context loads after the call: a page that
 * is open already is covered from its next navigation on.
 * @param context The browser context II's windows open in.
 * @param origin The origin to block late pop-ups on.
 */
export const blockPopupsOutsideOfPresses = async (
  context: BrowserContext,
  origin: string,
): Promise<void> => {
  await context.addInitScript((blockedOrigin) => {
    if (window.location.origin !== blockedOrigin) {
      return;
    }
    let isPressBeingHandled = false;
    const endPress = () => {
      isPressBeingHandled = false;
    };
    const channel = new MessageChannel();
    channel.port1.onmessage = endPress;
    window.addEventListener(
      "click",
      (event) => {
        if (!event.isTrusted) {
          return;
        }
        isPressBeingHandled = true;
        // Both run as tasks of their own, queued ahead of anything the click
        // goes on to start; whichever comes first ends the press.
        setTimeout(endPress);
        channel.port2.postMessage(undefined);
      },
      true,
    );
    const open = window.open.bind(window);
    window.open = (...args) => (isPressBeingHandled ? open(...args) : null);
  }, origin);
};

/**
 * Makes `window.open` on `origin` return `null` the first time it is called, the
 * way a browser that blocks the pop-up answers, and open windows after that.
 *
 * Takes effect in the documents the context loads after the call.
 * @param context The browser context II's windows open in.
 * @param origin The origin to refuse the first pop-up on.
 */
export const refuseFirstPopup = async (
  context: BrowserContext,
  origin: string,
): Promise<void> => {
  await context.addInitScript((refusedOrigin) => {
    if (window.location.origin !== refusedOrigin) {
      return;
    }
    const open = window.open.bind(window);
    let isRefused = false;
    window.open = (...args) => {
      if (isRefused) {
        return open(...args);
      }
      isRefused = true;
      return null;
    };
  }, origin);
};

/**
 * Installs the page's clock, anchored at the real time and still ticking.
 *
 * Before the page is navigated, so every timer it creates is one a scenario can
 * move: `install` only replaces the timer functions from that moment, and a
 * refresh scheduled during sign-in would otherwise keep running on real time
 * where `fastForward` cannot reach it.
 *
 * Anchored, because `install()` on its own starts the page at the Unix epoch —
 * and a delegation the canister issues for this year is then never due, so
 * ageing it moves nothing. Resumed, because the app polls: a frozen clock would
 * stop it reporting.
 *
 * Both paths into the test app call this. Leaving it to one of them is what let
 * the fixture-driven scenarios fast-forward a page whose clock had never been
 * installed, where the base is zero and the jump means nothing.
 * @param page The page about to be navigated to the test app.
 */
export const installTestAppClock = async (page: Page): Promise<void> => {
  await page.clock.install({ time: new Date() });
  await page.clock.resume();
};

/**
 * Watches for `page` to start a timer of `delayMs`, and returns a function that tells
 * whether it has.
 *
 * A clock moved before the page starts a timer doesn't bring that timer closer, so a test
 * that moves a paused clock has to know the timer is there.
 */
export const watchForTimer = async (
  page: Page,
  delayMs: number,
): Promise<() => Promise<boolean>> => {
  const watchedTimer = await page.evaluateHandle((watchedDelayMs) => {
    const timer = { hasStarted: false };
    const originalSetTimeout = window.setTimeout;
    window.setTimeout = new Proxy(originalSetTimeout, {
      apply: (target, thisArg, args) => {
        if (args[1] === watchedDelayMs) {
          timer.hasStarted = true;
          window.setTimeout = originalSetTimeout;
        }
        return Reflect.apply(target, thisArg, args);
      },
    });
    return timer;
  }, delayMs);

  return () => watchedTimer.evaluate((timer) => timer.hasStarted);
};

/**
 * Reports what the test app only tells its own console.
 *
 * The app writes a failed call to `console.error` and leaves the element it was
 * filling reading "Loading...", so a rejected call and a slow one look alike
 * from outside: the assertion waits for text that is never coming and reports a
 * timeout rather than the refusal that caused it. Chromium's own notices about
 * a response's status are left out — those name a request, not a cause, and the
 * app makes failing ones it goes on to handle.
 * @param message A console message the test app's page emitted.
 */
export const reportPageError = (message: ConsoleMessage): void => {
  if (message.type() !== "error") return;
  if (message.text().startsWith("Failed to load resource")) return;
  console.error(`test app console: ${message.text()}`);
};

/**
 * States which identity provider the test app signs in with.
 *
 * The canister id is filled in beside the URL, because a session chain names
 * the provider that signed it and the client refuses one naming any other. The
 * client takes the two together or not at all, so a page that sets only the URL
 * is configured for neither and signs in against mainnet.
 * @param page The test app's page.
 * @param authorizeUrl The provider's authorize URL.
 */
export const setTestAppProvider = async (
  page: Page,
  authorizeUrl: string,
): Promise<void> => {
  await page
    .getByRole("textbox", { name: "Identity Provider" })
    .fill(authorizeUrl);
  await page
    .getByRole("textbox", { name: "II canister id:" })
    .fill(readCanisterId({ canisterName: "internet_identity" }));
};

/**
 * States which protocol the test app signs in with.
 *
 * Two boxes rather than one: the app carries the request over ICRC-25, and a
 * session is what it asks for across it. They moved apart when the app gained a
 * plain app-delegation path, so a caller that ticked one box now has to say
 * whether it meant a session too.
 * @param page The test app's page.
 * @param useSessions Whether to use ICRC-25 and ask for a session over it.
 */
export const setTestAppProtocol = async (
  page: Page,
  useSessions: boolean,
): Promise<void> => {
  await page
    .getByRole("checkbox", { name: "Use ICRC-25:" })
    .setChecked(useSessions);
  await page
    .getByRole("checkbox", { name: "Use session:" })
    .setChecked(useSessions);
};

/**
 * Selects the raw postMessage protocol, which creates no session.
 *
 * The test app defaults to the session path, so a test that drives it directly
 * has to say which protocol it means rather than inherit whichever the app
 * happens to prefer.
 */
export const useLegacyProtocol = async (page: Page): Promise<void> => {
  await setTestAppProtocol(page, false);
};

/**
 * Authorize with a custom app URL
 * @param page The page that will load the test app
 * @param appUrl The URL of the app to authorize with
 * @param authenticate The method that will be called within authorize page
 * @returns Authenticated principal
 */
export const authorizeWithUrl = async (
  page: Page,
  appUrl: string,
  iiURL: string,
  authenticate: (page: Page) => Promise<void>,
  useIcrc25?: boolean,
  attributes?: string[],
): Promise<string> => {
  // Open demo app and assert that user isn't authenticated yet
  await page.goto(appUrl);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(iiURL);
  // Set either way rather than relying on the test app's default, which selects
  // the session path and would otherwise decide this for every caller.
  await setTestAppProtocol(page, useIcrc25 === true);
  if (useIcrc25 === true) {
    // The session the client is handed is restricted to one identity provider,
    // and the client refuses a chain that names any other. Its default is the
    // mainnet canister, so a local sign-in needs this filled in.
    await page
      .getByRole("textbox", { name: "II canister id:" })
      .fill(iiCanisterId);

    // If also requesting attributes, fill them in the textarea
    if (attributes !== undefined) {
      await page
        .getByRole("textbox", { name: "Request attributes:" })
        .fill(attributes.join("\n"));
    }
  }
  await expect(page.locator("#principal")).toBeHidden();
  const pagePromise = page.context().waitForEvent("page");

  // Open II window
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Authenticate (with supplied argument fn)
  await authenticate(authPage);

  // Wait for II window to close.
  // During the identity upgrade flow there is a delay of 5s
  await authPage.waitForEvent("close", { timeout: 15_000 });

  // The window closing is not the app being finished: over the session protocol
  // it has still to mint a delegation, and it keeps `#principal` hidden until it
  // has one.
  await expect(page.locator("#principal")).toBeVisible({ timeout: 15_000 });

  // Assert that the user is authenticated (valid principal)
  const principal = (await page.locator("#principal").textContent()) ?? "";
  expect(principal).toEqual(Principal.fromText(principal).toText());

  return principal;
};

/**
 * Serves `metadata` as the app metadata file (`APP_METADATA_PATH`)
 * of `appOrigin` to every page of `context`, with the CORS header II's
 * cross-origin fetch of it needs.
 * @param context The browser context II's windows open in.
 * @param appOrigin The origin the metadata belongs to, e.g. `TEST_APP_URL`.
 * @param metadata The JSON document to serve, as an app would publish it.
 */
export const serveAppMetadata = async (
  context: BrowserContext,
  appOrigin: string,
  metadata: { name: string },
): Promise<void> => {
  const metadataUrl = new URL(APP_METADATA_PATH, appOrigin);
  await context.route(metadataUrl.href, (route) =>
    route.fulfill({
      status: 200,
      contentType: "application/json",
      headers: { "access-control-allow-origin": "*" },
      body: JSON.stringify(metadata),
    }),
  );
};

/**
 * Asserts that the text of the element `locator` points at is fully on screen:
 * the element lies inside the viewport, uncut by an ancestor that clips it, and
 * its text stays within the element's width. Text that can't wrap does one of
 * two things depending on how its element is sized: it widens an element sized
 * to its content until an ancestor clips it, or it spills out of an element
 * sized by its container, which no viewport check sees.
 * @param locator The element whose text must be fully visible.
 */
export const expectTextFullyVisible = async (
  locator: Locator,
): Promise<void> => {
  await expect(locator).toBeInViewport({ ratio: 1 });
  await expect
    .poll(() =>
      locator.evaluate((element) => element.scrollWidth <= element.clientWidth),
    )
    .toBe(true);
};

/**
 * Creates a new identity in II page assuming there is no stored identity
 *
 * @param page
 * @param name
 * @param dummyAuth
 */
export const createNewIdentityInII = async (
  page: Page,
  name: string,
  dummyAuth: DummyAuthFn,
): Promise<void> => {
  // Wait for page to load
  await Promise.any([
    page.getByRole("button", { name: "Continue with passkey" }).waitFor(),
    page.getByRole("button", { name: "Switch identity" }).waitFor(),
  ]);

  // Check if we're on the continue screen or not
  const onContinueScreen = await page
    .getByRole("button", { name: "Continue with passkey" })
    .isHidden();
  if (onContinueScreen) {
    // If we're on the continue screen, go through the identity switcher
    await page.getByRole("button", { name: "Switch identity" }).click();
    await page.getByRole("button", { name: "Add identity" }).click();
  }

  // Create passkey identity
  await page.getByRole("button", { name: "Continue with passkey" }).click();
  await page.getByRole("button", { name: "Create new identity" }).click();
  await page.getByLabel("Identity name").fill(name);
  dummyAuth(page);
  await page.getByRole("button", { name: "Create identity" }).click();
};

/**
 * Create passkey identity with dummy auth
 * @param page The authorization page (either initial or continue)
 * @param name The name that should be given to the identity
 * @param dummyAuth The dummy auth instance to create the identity with
 */
export const createIdentity = (
  page: Page,
  name: string,
  dummyAuth: DummyAuthFn,
): Promise<string> =>
  authorize(page, async (authPage) => {
    await createNewIdentityInII(authPage, name, dummyAuth);

    // Continue to dapp
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });

/**
 * Clear II localstorage, this is particularly used in tests
 * where the last used data need to be cleared to make sure
 * that we're back at the initial non-continue page.
 */
export const clearStorage = async (page: Page): Promise<void> => {
  await page.goto(II_URL);
  await page.evaluate(() => localStorage.clear());
};

export const addPasskeyCurrentDevice = async (
  page: Page,
  dummyAuth: DummyAuthFn,
): Promise<void> => {
  await page.getByRole("button", { name: "Add new" }).click();
  // The chooser triggers WebAuthn `create()` directly — arm the dummy
  // authenticator before the click so the upcoming prompt is satisfied.
  dummyAuth(page);
  await page.getByRole("button", { name: "Continue with passkey" }).click();
};

export const renamePasskey = async (
  page: Page,
  currentName: string,
  nextName: string,
): Promise<void> => {
  // Open the rename passkey dialog
  await page
    .getByRole("listitem")
    .filter({ hasText: "Passkey" })
    .filter({ hasText: currentName })
    .getByRole("button", { name: "More options" })
    .click();
  await page.getByRole("menuitem", { name: "Rename" }).click();

  // Wait for the rename dialog to open
  await expect(
    page.getByRole("heading", { name: "Rename passkey" }),
  ).toBeVisible();

  const input = page.getByRole("textbox");
  await input.clear();
  await input.fill(nextName);
  await page.getByRole("button", { name: "Save changes" }).click();

  // Wait for the rename dialog to close
  await expect(
    page.getByRole("heading", { name: "Rename passkey" }),
  ).toBeHidden();
};

export const removePasskey = async (
  page: Page,
  name: string,
  isCurrent: boolean,
): Promise<void> => {
  // Open the remove passkey dialog
  await page
    .getByRole("listitem")
    .filter({ hasText: name })
    .getByRole("button", { name: "More options" })
    .click();
  await page.getByRole("menuitem", { name: "Remove" }).click();

  // Wait for the remove dialog to open with the correct message
  await expect(
    page.getByRole("heading", { name: "Are you sure?" }),
  ).toBeVisible();
  await expect(
    page.getByText(
      "Removing this passkey means you won't be able to use it to sign in anymore. You can always add a new one later.",
    ),
  ).toBeVisible();
  const signedInMessage = page.getByText(
    "As you are currently signed in with this access method, you will be signed out immediately after removal.",
  );
  if (isCurrent) {
    await expect(signedInMessage).toBeVisible();
  } else {
    await expect(signedInMessage).toBeHidden();
  }

  // Remove the passkey
  await page.getByRole("button", { name: "Remove" }).click();

  // Wait for the remove dialog to close
  await expect(
    page.getByRole("heading", { name: "Are you sure?" }),
  ).toBeHidden();
};

export const signOut = async (page: Page): Promise<void> => {
  // Navigating to landing page (reloading) is sufficient for now to sign out
  await page.goto(II_URL);
};

/**
 * Opens test app and configures II URL
 */
export const openTestAppWithII = async (page: Page): Promise<void> => {
  await page.goto(TEST_APP_URL);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
};

/**
 * Opens II popup tab and returns the popup page
 */
export const openIiTab = async (page: Page): Promise<Page> => {
  const pagePromise = page.context().waitForEvent("page");
  await page.locator("#openIiWindowBtn").click();
  return await pagePromise;
};

// HoldToConfirm requires a sustained press. Dispatching `mousedown` directly
// bypasses Playwright's input-device emulation (which differs across desktop
// and mobile contexts) — the component's listener fires on any synthetic
// event. The controller releases itself at the 2500ms duration, so no
// matching mouseup is needed.
export const holdToConfirm = async (
  page: Page,
  name = "Hold to confirm",
): Promise<void> => {
  const button = page.getByRole("button", { name });
  await expect(button).toBeEnabled();
  await button.dispatchEvent("mousedown");
};

/**
 * Waits for nth message to appear in test app
 */
export const waitForNthMessage = async (
  page: Page,
  messageNo: number,
): Promise<void> => {
  await page.locator(`div.postMessage:nth-child(${messageNo})`).waitFor();
};

/**
 * Gets message text from nth message in test app
 */
export const getMessageText = async (
  page: Page,
  messageNo: number,
): Promise<string> => {
  return (
    (await page
      .locator(`div.postMessage:nth-child(${messageNo}) > div:nth-child(2)`)
      .textContent()) ?? ""
  );
};

// WebAuthn CDP client cache to reuse the same session per Page
const webauthnClientCache = new WeakMap<Page, Promise<CDPSession>>();
const getWebAuthnClient = (page: Page) => {
  let clientPromise = webauthnClientCache.get(page);
  if (clientPromise === undefined) {
    clientPromise = (async () => {
      const client = await page.context().newCDPSession(page);
      await client.send("WebAuthn.enable");
      return client;
    })();
    webauthnClientCache.set(page, clientPromise);
  }
  return clientPromise;
};

/**
 * Adds a virtual authenticator to the browser
 * @param page The page to add the virtual authenticator to
 * @returns The authenticator ID
 */
export const addVirtualAuthenticator = async (page: Page): Promise<string> => {
  const client = await getWebAuthnClient(page);
  const { authenticatorId } = await client.send(
    "WebAuthn.addVirtualAuthenticator",
    {
      options: {
        protocol: "ctap2",
        transport: "usb",
        hasResidentKey: true,
        hasUserVerification: true,
        isUserVerified: true,
      },
    },
  );
  return authenticatorId;
};

/**
 * Removes a virtual authenticator from the browser
 * @param page The page to remove the virtual authenticator from
 * @param authenticatorId The authenticator ID
 */
export const removeVirtualAuthenticator = async (
  page: Page,
  authenticatorId: string,
): Promise<void> => {
  const client = await getWebAuthnClient(page);
  await client.send("WebAuthn.removeVirtualAuthenticator", {
    authenticatorId,
  });
};

/**
 * Gets credentials from a virtual authenticator
 * @param page The page to get the credentials from
 * @param authenticatorId The authenticator ID
 * @returns The credentials
 */
export const getCredentialsFromVirtualAuthenticator = async (
  page: Page,
  authenticatorId: string,
) => {
  const client = await getWebAuthnClient(page);
  const { credentials } = await client.send("WebAuthn.getCredentials", {
    authenticatorId,
  });
  return credentials;
};

/**
 * A CDP WebAuthn credential, derived from the CDP protocol types Playwright
 * bundles rather than from a separate `devtools-protocol` dependency. Playwright
 * type-checks `CDPSession.send` against its own bundled copy, so deriving the
 * type from a session call is what keeps it assignable in both directions —
 * an independently versioned copy drifts as Chrome changes the protocol.
 */
export type WebAuthnCredential = Awaited<
  ReturnType<typeof getCredentialsFromVirtualAuthenticator>
>[number];

/**
 * Adds a credential to a virtual authenticator
 * @param page The page to add the credential to
 * @param authenticatorId The authenticator ID
 * @param credential The credential to add
 */
export const addCredentialToVirtualAuthenticator = async (
  page: Page,
  authenticatorId: string,
  credential: WebAuthnCredential,
): Promise<void> => {
  const client = await getWebAuthnClient(page);
  await client.send("WebAuthn.addCredential", {
    authenticatorId,
    credential,
  });
};

/**
 * Removes a credential from a virtual authenticator
 * @param page The page to remove the credential from
 * @param authenticatorId The authenticator ID
 * @param credentialId The credential ID to remove
 */
export const removeCredentialFromVirtualAuthenticator = async (
  page: Page,
  authenticatorId: string,
  credentialId: string,
): Promise<void> => {
  const client = await getWebAuthnClient(page);
  await client.send("WebAuthn.removeCredential", {
    authenticatorId,
    credentialId,
  });
};

export const fromBase64 = (base64: string): Uint8Array =>
  Uint8Array.from(globalThis.atob(base64), (m) => m.charCodeAt(0));

export const fromBase64URL = (base64Url: string): Uint8Array =>
  fromBase64(
    base64Url
      .replace(/-/g, "+")
      .replace(/_/g, "/")
      .padEnd(Math.ceil(base64Url.length / 4) * 4, "="),
  );

export const toBase64 = (bytes: Uint8Array): string => {
  if ("toBase64" in bytes && typeof bytes.toBase64 === "function") {
    return bytes.toBase64();
  }
  if (typeof globalThis.btoa !== "undefined") {
    let binary = "";
    for (let i = 0; i < bytes.byteLength; i++) {
      binary += String.fromCharCode(bytes[i]);
    }
    return btoa(binary);
  }
  throw Error("Could not encode base64 string");
};

export const toBase64URL = (bytes: Uint8Array): string =>
  toBase64(bytes).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");

export class CredentialIdentity extends SignIdentity {
  #privateKey: CryptoKey;
  #derPublicKey: DerEncodedPublicKey;
  #credential: WebAuthnCredential;
  #originHost: string;

  private constructor(
    privateKey: CryptoKey,
    derPublicKey: Uint8Array,
    credential: WebAuthnCredential,
    originHost: string,
  ) {
    super();
    this.#privateKey = privateKey;
    this.#derPublicKey = derPublicKey as DerEncodedPublicKey;
    this.#credential = credential;
    this.#originHost = originHost;
  }

  static async fromCredential(
    credential: WebAuthnCredential,
  ): Promise<CredentialIdentity> {
    if (credential.rpId === undefined) {
      throw new Error("Credential rpId is required");
    }
    const originHost = credential.rpId;

    // Convert the WebAuthn CDP private key (base64 PKCS#8 DER) to a
    // DER-encoded COSE public key (DER wrapper with DER_COSE_OID).
    const privateKeyDer = Buffer.from(credential.privateKey, "base64");
    const privateKeyObject = await crypto.subtle.importKey(
      "pkcs8",
      privateKeyDer,
      { name: "ECDSA", namedCurve: "P-256" },
      true,
      ["sign"],
    );
    const publicJwk = (await crypto.subtle.exportKey(
      "jwk",
      privateKeyObject,
    )) as JsonWebKey;
    if (
      publicJwk.kty !== "EC" ||
      publicJwk.crv !== "P-256" ||
      publicJwk.x === undefined ||
      publicJwk.y === undefined
    ) {
      throw new Error("Expected an EC P-256 WebAuthn key");
    }
    const x = fromBase64URL(publicJwk.x);
    const y = fromBase64URL(publicJwk.y);
    const coseKey = borc.encode(
      new Map<number, number | Uint8Array>([
        [1, 2],
        [3, -7],
        [-1, 1],
        [-2, x],
        [-3, y],
      ]),
    );
    const derPublicKey = wrapDER(coseKey, DER_COSE_OID);
    const privateKey = await crypto.subtle.importKey(
      "pkcs8",
      Buffer.from(credential.privateKey, "base64"),
      { name: "ECDSA", namedCurve: "P-256" },
      true,
      ["sign"],
    );
    return new CredentialIdentity(
      privateKey,
      derPublicKey,
      credential,
      originHost,
    );
  }

  getPublicKey(): PublicKey {
    const derPublicKey = this.#derPublicKey;
    return {
      toDer: () => derPublicKey,
    };
  }

  /**
   * Signs a blob using the WebAuthn virtual authenticator and returns a CBOR-encoded signature object.
   */
  async sign(blob: Uint8Array): Promise<Signature> {
    // Update sign counter and determine rpId
    const nextSignCount = (this.#credential.signCount ?? 0) + 1;
    this.#credential.signCount = nextSignCount;
    const rpId = this.#originHost;
    const origin = `https://${rpId}`;

    // Construct WebAuthn client data JSON and hash
    const challenge = new Uint8Array(blob);
    const clientDataJson = JSON.stringify({
      type: "webauthn.get",
      challenge: toBase64URL(challenge),
      origin,
      crossOrigin: false,
    });
    const clientDataBytes = new Uint8Array(
      new TextEncoder().encode(clientDataJson),
    );
    const clientDataHash = new Uint8Array(
      await crypto.subtle.digest("SHA-256", clientDataBytes),
    );

    // Construct authenticator data (rpId hash, user present, sign counter)
    const rpIdBytes = new Uint8Array(new TextEncoder().encode(rpId));
    const rpIdHash = new Uint8Array(
      await crypto.subtle.digest("SHA-256", rpIdBytes),
    );
    const authenticatorData = new Uint8Array(37);
    authenticatorData.set(rpIdHash, 0);
    authenticatorData[32] = 0x01; // User Present
    new DataView(authenticatorData.buffer).setUint32(33, nextSignCount, false);

    // Concatenate authenticator data and client data hash for signing
    const signInput = new Uint8Array(
      authenticatorData.length + clientDataHash.length,
    );
    signInput.set(authenticatorData, 0);
    signInput.set(clientDataHash, authenticatorData.length);

    // Sign input with ECDSA P-256
    const signature = await crypto.subtle.sign(
      {
        name: "ECDSA",
        hash: { name: "SHA-256" },
      },
      this.#privateKey,
      signInput,
    );
    const sigBytes = new Uint8Array(signature);
    // Convert raw r||s signature to ASN.1 DER sequence
    // DER encoding requires each integer (r, s) to be minimally encoded and positive.
    // This block slices the signature into r and s, trims leading zeros, and prepends a zero byte if the value is negative.
    if (sigBytes.length % 2 !== 0) {
      throw new Error("Expected ECDSA signature in raw r||s format");
    }
    /**
     * Encodes an integer for DER: trims leading zeros, prepends 0x00 if MSB is set.
     * This ensures the integer is positive and minimally encoded.
     */
    const encodeInt = (bytes: Uint8Array): Uint8Array => {
      let start = 0;
      while (start < bytes.length - 1 && bytes[start] === 0) {
        start += 1;
      }
      let value = bytes.slice(start);
      if ((value[0] & 0x80) !== 0) {
        value = Uint8Array.from([0, ...value]);
      }
      return value;
    };
    const half = sigBytes.length / 2;
    const r = encodeInt(sigBytes.slice(0, half));
    const s = encodeInt(sigBytes.slice(half));
    // Construct DER sequence: 0x30 [len] 0x02 [rlen] r 0x02 [slen] s
    const derSignature = Uint8Array.from([
      0x30,
      2 + r.length + 2 + s.length,
      0x02,
      r.length,
      ...r,
      0x02,
      s.length,
      ...s,
    ]);

    // Return CBOR-encoded signature object
    const cbor = borc.encode(
      new borc.Tagged(55799, {
        authenticator_data: authenticatorData,
        client_data_json: clientDataJson,
        signature: derSignature,
      }),
    );
    return cbor as Signature;
  }
}

// Fetch that's compatible with Vite server's self-signed certs
const insecureAgent = new Agent({
  connect: {
    rejectUnauthorized: false,
  },
});
const insecureFetch: typeof fetch = (url, options = {}) =>
  fetch(url, {
    dispatcher: insecureAgent,
    ...options,
  } as RequestInit);

/**
 * Creates an Internet Identity actor authenticated as the supplied credential.
 */
export const createActorForCredential = async (
  host: string,
  canisterId: Principal,
  credential: WebAuthnCredential,
): Promise<ActorSubclass<_SERVICE>> => {
  const identity = await CredentialIdentity.fromCredential(credential);
  const agent = await HttpAgent.create({
    host,
    shouldFetchRootKey: true,
    verifyQuerySignatures: false,
    fetch: insecureFetch,
    identity,
  });
  const actor = Actor.createActor<_SERVICE>(internet_identity_idl, {
    agent,
    canisterId,
  });
  return actor;
};

export const LEGACY_PASSKEY_ALIAS = "pre-upgrade-passkey";

/**
 * Creates a virtual authenticator scoped to LEGACY_II_URL, registers a
 * passkey credential against that RP ID, removes the authenticator, and
 * returns the raw CDP credential so callers can re-add it on demand.
 */
export const createLegacyCredential = async (
  page: Page,
): Promise<WebAuthnCredential> => {
  await page.goto(LEGACY_II_URL + "/self-service");
  const legacyAuthenticatorId = await addVirtualAuthenticator(page);
  await page.evaluate(
    async (rpId) => {
      await navigator.credentials.create({
        publicKey: {
          challenge: Uint8Array.from("<ic0.app>", (c) => c.charCodeAt(0)),
          attestation: "direct",
          pubKeyCredParams: [{ type: "public-key", alg: -7 }],
          rp: { name: "Internet Identity Service", id: rpId },
          user: {
            id: window.crypto.getRandomValues(new Uint8Array(16)),
            displayName: "Internet Identity User",
            name: "Internet Identity User",
          },
        },
      });
    },
    LEGACY_II_URL.replace(/^https?:\/\//, ""),
  );
  const [credential] = await getCredentialsFromVirtualAuthenticator(
    page,
    legacyAuthenticatorId,
  );
  await removeVirtualAuthenticator(page, legacyAuthenticatorId);
  return credential;
};

/**
 * Registers a legacy passkey on the given identity and removes the existing
 * modern passkey, leaving the identity in the pre-upgrade state (only
 * accessible via the legacy RP ID).
 *
 * @param actor - An actor authenticated as `identity.credentials[0]`
 * @param identity - The fixture identity whose passkey will be swapped
 * @param legacyCredential - The CDP credential created by `createLegacyCredential`
 * @param alias - Alias stored in the passkey metadata (defaults to LEGACY_PASSKEY_ALIAS)
 */
export const swapToLegacyOnlyIdentity = async (
  actor: ActorSubclass<_SERVICE>,
  identity: {
    identityNumber: bigint;
    credentials: WebAuthnCredential[];
  },
  legacyCredential: WebAuthnCredential,
  alias: string = LEGACY_PASSKEY_ALIAS,
): Promise<void> => {
  const legacyIdentity =
    await CredentialIdentity.fromCredential(legacyCredential);
  await actor.authn_method_add(identity.identityNumber, {
    metadata: [
      ["alias", { String: alias }],
      ["origin", { String: LEGACY_II_URL }],
    ],
    authn_method: {
      WebAuthn: {
        pubkey: legacyIdentity.getPublicKey().toDer(),
        credential_id: fromBase64URL(legacyCredential.credentialId),
        aaguid: [],
      },
    },
    security_settings: {
      protection: { Unprotected: null },
      purpose: { Authentication: null },
    },
    last_authentication: [],
    created_at: [],
  });

  const modernIdentity = await CredentialIdentity.fromCredential(
    identity.credentials[0],
  );
  await actor.authn_method_remove(
    identity.identityNumber,
    modernIdentity.getPublicKey().toDer(),
  );
};

/**
 * Read current text value from clipboard, this is an alternative to
 * `navigator.clipboard.readText()` since that is blocked by CSP.
 */
export const readClipboard = async (page: Page): Promise<string> => {
  // Create temporary text area and focus it
  const textarea = await page.evaluateHandle(() => {
    const el = document.createElement("textarea");
    // Append element to dialog if present so it can always be focused
    const dialog = document.body.querySelector("dialog");
    (dialog ?? document.body).appendChild(el);
    el.focus();
    return el;
  });
  // Paste clipboard content into it, read the textarea value and clean it up
  await page.keyboard.press(
    process.platform === "darwin" ? "Meta+V" : "Control+V",
  );
  return page.evaluate((el) => {
    const text = el.value;
    el.remove();
    return text;
  }, textarea);
};

/**
 * The dedicated upgrade panel on /authorize is gated by the GUIDED_UPGRADE feature flag,
 * which only auto-enables when the page loads on a non-primary origin (legacy domain).
 * Persisting the override in localStorage beats the domain-based default and gives every
 * popup opened in this context a visible "Upgrade" entry.
 */
export const showUpgradePanel = async (
  context: BrowserContext,
): Promise<void> => {
  await context.addInitScript(() => {
    try {
      window.localStorage.setItem(
        "ii-localstorage-feature-flags__GUIDED_UPGRADE",
        JSON.stringify(true),
      );
    } catch {
      // localStorage may be locked in some test contexts.
    }
  });
};
