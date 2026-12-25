import { Ed25519KeyIdentity } from "@icp-sdk/core/identity";
import { Principal } from "@icp-sdk/core/principal";
import { expect, test as base, type Page } from "@playwright/test";
import {
  fromBase64,
  II_URL,
  TEST_APP_CANONICAL_URL,
  TEST_APP_URL,
  toBase64,
} from "../utils";

/**
 * An app that sends the requests a test tells it to, when the test tells it to.
 *
 * The test app sends what its form says, all at once and in one order. Which screen comes
 * next depends on when each request arrives, so these tests speak the protocol themselves.
 */

/** A JSON-RPC request to Internet Identity, named by its `id`. */
export interface AppRequest {
  id: string;
  method: string;
  params?: Record<string, unknown>;
}

export interface AppResponse {
  id: string;
  result?: unknown;
  error?: { code: number; message: string };
}

/** How often the app says it is still there. Internet Identity closes the channel after
 *  two seconds without. */
const HEARTBEAT_INTERVAL_MS = 200;

/** The callback the test app declares for the redirect transport. */
const CALLBACK_URL = new URL("/callback", TEST_APP_URL).href;

/** Stands in for the test app's callback page, which would consume the answers itself. */
const CALLBACK_PAGE = `<!doctype html><script>
  const params = new URLSearchParams(location.hash.slice(1));
  window.__iiResponses = JSON.parse(params.get("message"));
</script>`;

/** What the page keeps between the calls of a test. */
interface AppWindow {
  __iiWindow?: Window | null;
  __iiResponses?: AppResponse[];
}

/** A public key for a sign-in to certify. The key itself signs nothing here. */
const newPublicKey = (): string =>
  toBase64(
    new Uint8Array(Ed25519KeyIdentity.generate().getPublicKey().toDer()),
  );

/** A sign-in as a standard ICRC-34 delegation, which leaves no session behind. */
export const signInRequest = (id = "sign-in"): AppRequest => ({
  id,
  method: "icrc34_delegation",
  params: { publicKey: newPublicKey() },
});

/** A sign-in that starts a session, which is what registers this browser for
 *  notifications. */
export const sessionSignInRequest = (id = "sign-in"): AppRequest => ({
  id,
  method: "ii_session_delegation",
  params: { sessionPublicKey: newPublicKey() },
});

export const attributesRequest = (
  keys: string[],
  id = "attributes",
): AppRequest => ({
  id,
  method: "ii-icrc3-attributes",
  params: { keys, nonce: toBase64(crypto.getRandomValues(new Uint8Array(32))) },
});

/** `request` from an app that uses the test app's canister origin as its derivation
 *  origin, which Internet Identity checks with that origin first. */
export const withDerivationOrigin = (request: AppRequest): AppRequest => ({
  ...request,
  params: {
    ...request.params,
    icrc95DerivationOrigin: TEST_APP_CANONICAL_URL,
  },
});

export const notificationsRequest = (id = "notifications"): AppRequest => ({
  id,
  method: "ii_notification_consent",
  params: {},
});

/** Asks what Internet Identity supports, which it answers at once whatever is on screen.
 *  Its answer shows that the page has gone on since the request was sent. */
export const standardsRequest = (id = "standards"): AppRequest => ({
  id,
  method: "icrc25_supported_standards",
});

export class ScriptedApp {
  readonly #page: Page;

  constructor(page: Page) {
    this.#page = page;
  }

  /**
   * Opens Internet Identity's window and sends `requests` as soon as it takes them.
   *
   * A 1-click sign-in names its provider in `query` and takes requests only once the
   * window is back from it, so `signInAtProvider` goes through the provider first.
   */
  async open(
    requests: AppRequest[],
    {
      query = {},
      signInAtProvider,
    }: {
      query?: Record<string, string>;
      signInAtProvider?: (authPage: Page) => Promise<void>;
    } = {},
  ): Promise<Page> {
    const authorizeUrl = new URL("/authorize", II_URL);
    authorizeUrl.search = new URLSearchParams(query).toString();
    await this.#page.goto(TEST_APP_URL);
    const authPagePromise = this.#page.context().waitForEvent("page");
    await this.#page.evaluate(
      ({ url, heartbeatIntervalMs }) => {
        const app = window as unknown as AppWindow;
        const origin = new URL(url).origin;
        const responses: AppResponse[] = [];
        app.__iiResponses = responses;
        app.__iiWindow = window.open(url, "_blank");
        window.addEventListener("message", (event) => {
          if (event.origin === origin && event.source === app.__iiWindow) {
            responses.push(event.data);
          }
        });
        setInterval(() => {
          app.__iiWindow?.postMessage(
            { jsonrpc: "2.0", id: "heartbeat", method: "icrc29_status" },
            origin,
          );
        }, heartbeatIntervalMs);
      },
      {
        url: authorizeUrl.href,
        heartbeatIntervalMs: HEARTBEAT_INTERVAL_MS,
      },
    );
    const authPage = await authPagePromise;
    await signInAtProvider?.(authPage);
    await expect
      .poll(() => this.#statuses(), { timeout: 15_000 })
      .toContain("ready");
    await this.send(requests);
    return authPage;
  }

  /**
   * Sends `requests` over the redirect transport, which takes the app's own page to
   * Internet Identity. The answers come together, once `returnFromVisit` has seen the page
   * come back.
   */
  async visit(
    requests: AppRequest[],
    { query = {} }: { query?: Record<string, string> } = {},
  ): Promise<Page> {
    const authorizeUrl = new URL("/authorize", II_URL);
    authorizeUrl.search = new URLSearchParams(query).toString();
    authorizeUrl.hash = new URLSearchParams({
      message: JSON.stringify(
        requests.map((request) => ({ jsonrpc: "2.0", ...request })),
      ),
      callback: CALLBACK_URL,
      state: "scripted",
    }).toString();
    await this.#page.route(CALLBACK_URL, (route) =>
      route.fulfill({ contentType: "text/html", body: CALLBACK_PAGE }),
    );
    await this.#page.goto(authorizeUrl.href);
    return this.#page;
  }

  /** Waits until Internet Identity has sent the page back with the answers. */
  async returnFromVisit(): Promise<void> {
    await this.#page.waitForURL(
      (url) => `${url.origin}${url.pathname}` === CALLBACK_URL,
      { timeout: 30_000 },
    );
  }

  /** Sends `requests` in one go, in the order given. */
  async send(requests: AppRequest[]): Promise<void> {
    await this.#page.evaluate(
      ({ requests, origin }) => {
        const app = window as unknown as AppWindow;
        requests.forEach((request) =>
          app.__iiWindow?.postMessage({ jsonrpc: "2.0", ...request }, origin),
        );
      },
      { requests, origin: new URL(II_URL).origin },
    );
  }

  /** The one answer to the request `id` names, once it has come. */
  async response(id: string): Promise<AppResponse> {
    await expect
      .poll(() => this.#responsesTo(id).then(({ length }) => length), {
        message: `the answer to "${id}"`,
        timeout: 30_000,
      })
      .toBe(1);
    const [response] = await this.#responsesTo(id);
    return response;
  }

  /** The public key the sign-in `id` names was answered with. An app gets the same one for
   *  every `signInRequest` of one identity, and another one for another identity. */
  async signedInPublicKey(id = "sign-in"): Promise<string> {
    const { result } = await this.response(id);
    if (
      typeof result !== "object" ||
      result === null ||
      !("publicKey" in result) ||
      typeof result.publicKey !== "string"
    ) {
      throw new Error(`"${id}" was not answered with a sign-in`);
    }
    return result.publicKey;
  }

  /** The principal the app gets from the sign-in `id` names. */
  async signedInPrincipal(id = "sign-in"): Promise<string> {
    return Principal.selfAuthenticating(
      fromBase64(await this.signedInPublicKey(id)),
    ).toText();
  }

  /** What the attributes request `id` names was answered with, as the text it holds. */
  async sharedDetails(id = "attributes"): Promise<string> {
    const { result } = await this.response(id);
    if (
      typeof result !== "object" ||
      result === null ||
      !("data" in result) ||
      typeof result.data !== "string"
    ) {
      throw new Error(`"${id}" was not answered with attributes`);
    }
    return new TextDecoder().decode(fromBase64(result.data));
  }

  /** The public key an app gets for the identity `signIn` signs in with, from a window
   *  that asks for nothing else. Answers of the window before it are gone afterwards. */
  async publicKeyFor(
    signIn: (authPage: Page) => Promise<void>,
  ): Promise<string> {
    const authPage = await this.open([signInRequest()]);
    await signIn(authPage);
    const publicKey = await this.signedInPublicKey();
    await authPage.close();
    return publicKey;
  }

  /** The principal an app gets for the account `signIn` signs in with, which this browser
   *  knows as that account's from then on, so an app can hint at it. */
  async hintFor(signIn: (authPage: Page) => Promise<void>): Promise<string> {
    const authPage = await this.open([
      sessionSignInRequest("session"),
      signInRequest(),
    ]);
    await signIn(authPage);
    await this.response("session");
    const principal = await this.signedInPrincipal();
    await authPage.close();
    return principal;
  }

  /** Fails if the request `id` names has been answered. */
  async expectUnanswered(id: string): Promise<void> {
    expect(await this.#responsesTo(id)).toEqual([]);
  }

  /** What Internet Identity said to each heartbeat: "pending" while it goes to a
   *  provider and back, "ready" once it takes requests. */
  async #statuses(): Promise<unknown[]> {
    const responses = await this.#responsesTo("heartbeat");
    return responses.map(({ result }) => result);
  }

  #responsesTo(id: string): Promise<AppResponse[]> {
    return this.#page.evaluate(
      (id) =>
        ((window as unknown as AppWindow).__iiResponses ?? []).filter(
          (response) => response.id === id,
        ),
      id,
    );
  }
}

export const test = base.extend<{ scriptedApp: ScriptedApp }>({
  scriptedApp: async ({ page }, use) => {
    await use(new ScriptedApp(page));
  },
});
