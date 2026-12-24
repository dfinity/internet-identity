import { Ed25519KeyIdentity } from "@icp-sdk/core/identity";
import { test as base, type Page } from "@playwright/test";
import { z } from "zod";
import { II_URL, TEST_APP_URL, toBase64 } from "../utils";

/** Where the test app declares that it takes responses. */
const CALLBACK_URL = new URL("/callback", TEST_APP_URL).href;

/** Told back to the app with the responses, so it can match them to its requests. */
const REQUEST_STATE = "redirect-app";

/** A JSON-RPC request to Internet Identity, named by its `id`. */
interface AppRequest {
  id: string;
  method: string;
  params: Record<string, unknown>;
}

const ResponsesSchema = z.array(
  z.object({
    jsonrpc: z.literal("2.0"),
    id: z.string(),
    result: z.optional(z.any()),
    error: z.optional(z.object({ code: z.number(), message: z.string() })),
  }),
);

/**
 * An app that sends the requests a test hands it over the ICRC-167 redirect transport,
 * and keeps the responses for the test to read.
 *
 * The test app sends what its form offers and turns a failed sign-in into an alert.
 */
export class RedirectApp {
  readonly #page: Page;

  constructor(page: Page) {
    this.#page = page;
  }

  /** A standard ICRC-34 sign-in for a key that signs nothing here. */
  signInRequest(): AppRequest {
    const publicKey = Ed25519KeyIdentity.generate().getPublicKey().toDer();
    return {
      id: "sign-in",
      method: "icrc34_delegation",
      params: { publicKey: toBase64(new Uint8Array(publicKey)) },
    };
  }

  /** A request for the details named by `keys`. */
  detailsRequest(keys: string[]): AppRequest {
    return {
      id: "details",
      method: "ii-icrc3-attributes",
      params: {
        keys,
        nonce: toBase64(crypto.getRandomValues(new Uint8Array(32))),
      },
    };
  }

  /** Goes to Internet Identity with `requests` in one batch, and `query` in its URL. */
  async open(
    requests: AppRequest[],
    query: Record<string, string>,
  ): Promise<void> {
    await this.#page.route(CALLBACK_URL, (route) =>
      route.fulfill({ contentType: "text/html", body: "" }),
    );
    const authorizeUrl = new URL("/authorize", II_URL);
    authorizeUrl.search = new URLSearchParams(query).toString();
    authorizeUrl.hash = new URLSearchParams({
      message: JSON.stringify(
        requests.map((request) => ({ jsonrpc: "2.0", ...request })),
      ),
      callback: CALLBACK_URL,
      state: REQUEST_STATE,
    }).toString();
    await this.#page.goto(authorizeUrl.href);
  }

  /** The responses Internet Identity went back to the app with, in request order. */
  async responses(): Promise<z.infer<typeof ResponsesSchema>> {
    await this.#page.waitForURL(`${CALLBACK_URL}#*`, { timeout: 30_000 });
    const fragment = new URLSearchParams(
      new URL(this.#page.url()).hash.slice(1),
    );
    return ResponsesSchema.parse(JSON.parse(fragment.get("message") ?? ""));
  }
}

export const test = base.extend<{ redirectApp: RedirectApp }>({
  redirectApp: async ({ page }, use) => {
    await use(new RedirectApp(page));
  },
});
