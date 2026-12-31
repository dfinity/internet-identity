import { expect, test as base, type Page } from "@playwright/test";
import { z } from "zod";
import { II_URL, TEST_APP_URL } from "../utils";
import type { AppRequest } from "./scriptedApp";

/** Where the test app declares that it takes responses. */
const CALLBACK_URL = new URL("/callback", TEST_APP_URL).href;

/** Told back to the app with the responses, so it can match them to its requests. */
const REQUEST_STATE = "redirect-app";

/** The batch of JSON-RPC responses Internet Identity puts in the callback URL. */
const ResponsesSchema = z.array(
  z.looseObject({
    jsonrpc: z.literal("2.0"),
    id: z.string(),
    result: z.optional(z.any()),
    error: z.optional(z.looseObject({ code: z.number(), message: z.string() })),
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
    expect(fragment.get("state")).toBe(REQUEST_STATE);
    return ResponsesSchema.parse(JSON.parse(fragment.get("message") ?? ""));
  }
}

export const test = base.extend<{ redirectApp: RedirectApp }>({
  redirectApp: async ({ page }, use) => {
    await use(new RedirectApp(page));
  },
});
