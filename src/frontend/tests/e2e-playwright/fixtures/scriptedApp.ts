import { Ed25519KeyIdentity } from "@icp-sdk/core/identity";
import { expect, test as base, type Page } from "@playwright/test";
import { II_URL, TEST_APP_URL, toBase64 } from "../utils";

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

export const attributesRequest = (
  keys: string[],
  id = "attributes",
): AppRequest => ({
  id,
  method: "ii-icrc3-attributes",
  params: { keys, nonce: toBase64(crypto.getRandomValues(new Uint8Array(32))) },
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
