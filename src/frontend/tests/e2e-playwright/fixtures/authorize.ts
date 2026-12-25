import { IDL } from "@icp-sdk/core/candid";
import { Principal } from "@icp-sdk/core/principal";
import { readCanisterId } from "@dfinity/internet-identity-vite-plugins/utils";
import { test as base, expect, type Page } from "@playwright/test";
import {
  II_URL,
  installTestAppClock,
  reportPageError,
  setTestAppProtocol,
  toBase64,
} from "../utils";

export type AuthorizeConfig = {
  testAppURL: string;
  internetIdentityURL: string;
  protocol: "legacy" | "icrc25";
  /**
   * Sign-in transport the test app uses. Defaults to `"window"` (the popup /
   * postMessage flow). `"redirect"` drives the ICRC-167 single-tab redirect
   * flow: clicking "Sign In" navigates the same tab to the callback page and on
   * to II, and the response is delivered back by navigation (no popup).
   */
  transport?: "window" | "redirect";
} & (
  | { protocol: "legacy" }
  | {
      protocol: "icrc25";
      /** Triggers `?openid=<issuer>` 1-click direct OpenID. */
      openid?: string;
      /**
       * Triggers `?sso=<domain>` 1-click SSO discovery. Mutually
       * exclusive with `openid` — combining the two surfaces an error
       * page rather than picking one silently.
       */
      sso?: string;
      attributes?: string[];
      icrc3Nonce?: Uint8Array;
    }
);

export class AuthorizePage {
  readonly #page: Page;

  constructor(page: Page) {
    this.#page = page;
  }

  get page(): Page {
    return this.#page;
  }

  /** On the Continue screen, shows all options, and adds and picks an account named
   *  `name`, which becomes the default sign-in with `isDefaultSignIn`. */
  async addAccount(
    name: string,
    { isDefaultSignIn = false }: { isDefaultSignIn?: boolean } = {},
  ): Promise<void> {
    await this.#page
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await this.#page
      .getByRole("button", { name: "Add another account" })
      .click();
    await this.#page.getByLabel("Account name").fill(name);
    await this.#page
      .getByRole("checkbox", { name: "Set as default sign-in" })
      .setChecked(isDefaultSignIn);
    await this.#page.getByRole("button", { name: "Create account" }).click();
    const account = this.#page.getByRole("radio", { name });
    await account.click();
    await expect(account).toBeChecked();
  }

  /** Checks that the dialog to add or edit an account can't be closed while it saves, which
   *  the button named `savingLabel` shows. */
  async expectAccountDialogHeld(savingLabel: string): Promise<void> {
    const dialog = this.#page.getByRole("dialog");
    const savingButton = dialog.getByRole("button", { name: savingLabel });
    await expect(savingButton).toBeDisabled();
    await expect(dialog.getByRole("button", { name: "Close" })).toBeHidden();
    // Chromium closes a dialog on the third Escape in a row, even where the page
    // prevents it.
    for (let numPresses = 0; numPresses < 3; numPresses++) {
      await this.#page.keyboard.press("Escape");
    }
    await expect(savingButton).toBeVisible();
  }

  /** On the Continue screen, shows all options and unticks "Share same details as
   *  before", so an attribute request at this sign-in asks for consent. */
  async uncheckShareAsBefore(): Promise<void> {
    await this.#page
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    const checkbox = this.#page.getByRole("checkbox", {
      name: "Share same details as before",
    });
    await expect(checkbox).toBeChecked();
    await checkbox.uncheck();
    await expect(checkbox).not.toBeChecked();
  }
}

/**
 * Waits for a sign-in to have produced its result on the test app's page.
 *
 * The provider's window closes before the app has anything to show: over the
 * session protocol the app has still to mint a delegation, and the redirect
 * transport has still to navigate back. The app hides `#principal` until it has
 * one, so its appearance is the signal that the rest of the page can be read.
 *
 * A sign-in that produced nothing never shows it, and so does a test that drove
 * the provider directly and has no test app page at all. Both are outcomes the
 * readers below report rather than fail on, so the wait is bounded and running
 * out is not an error.
 */
const waitForSignInResult = async (
  testAppPage: Page,
  authPage: Page | undefined,
): Promise<void> => {
  if (authPage !== undefined) {
    await authPage.waitForEvent("close", { timeout: 15_000 });
  }
  // Waited for rather than counted: the redirect transport navigates this same
  // tab through `/callback` and back, so the element is missing while the flow
  // is still in the middle of it — and a count taken then reports the same
  // absence as a page that never had one, which read the result before it
  // existed.
  await testAppPage
    .locator("#principal")
    .waitFor({ state: "attached", timeout: 15_000 })
    .catch(() => undefined);
  if ((await testAppPage.locator("#principal").count()) === 0) {
    return;
  }
  await expect(testAppPage.locator("#principal"))
    .toBeVisible({ timeout: 15_000 })
    .catch(() => undefined);
};

export const test = base.extend<{
  authorizeConfig: Partial<AuthorizeConfig> | undefined;
  authorizePage: AuthorizePage;
  authorizedPrincipal: Principal | undefined;
  authorizedIcrc3Attributes: { data: string; signature: string } | undefined;
  /**
   * The delegation chain the test app signs its calls with, parsed from its
   * `#delegation` view (pubkeys and publicKey are hex, expirations hex
   * nanoseconds). Lets a spec assert the chain's shape — how many hops it has,
   * which key each one targets, and how long it lasts. Waits for the redirect
   * return before reading, like {@link authorizedPrincipal}; `undefined` when
   * the page has no delegation.
   */
  authorizedDelegation:
    | {
        delegations: { delegation: { pubkey: string; expiration: string } }[];
        publicKey: string;
      }
    | undefined;
  /**
   * The II backend canister id, discovered by visiting the II URL in a
   * throwaway page and reading `<body data-canister-id>` (the II
   * frontend canister rewrites the served HTML to embed the backend
   * canister id there at request time). Used by
   * {@link canisterEchoedIcrc3Attributes} as the `signer` for the
   * `AttributesIdentity` round-trip.
   */
  iiBackendCanisterId: Principal;
  /**
   * Triggers the test_app's "Send attributes to canister" flow against
   * the test_app canister using `AttributesIdentity` wrapping the
   * delegation identity. Returns the canister-echoed attribute map
   * (parsed from `caller_attributes`'s response) as plain string
   * entries, or `undefined` if the prior auth flow didn't produce an
   * ICRC-3 bundle. Makes the round-trip from II → frontend →
   * AttributesIdentity → canister observable in tests so the consent
   * specs can assert end-to-end attribute delivery.
   */
  canisterEchoedIcrc3Attributes: Record<string, string> | undefined;
}>({
  authorizeConfig: undefined,
  authorizePage: async ({ page, authorizeConfig }, use) => {
    if (authorizeConfig === undefined) {
      throw new Error("authorizeConfig must be defined");
    }

    // The app reports a failed sign-in with `alert`, which Playwright dismisses
    // without a word — so a ceremony that threw looked exactly like one that
    // never finished. Surfaced here instead, where a failing run shows the cause
    // rather than only the timeout it caused.
    page.on("dialog", (dialog) => {
      console.error(`test app alert: ${dialog.message()}`);
      void dialog.dismiss();
    });
    page.on("pageerror", (error) => {
      console.error(`test app error: ${error.message}`);
    });
    page.on("console", reportPageError);

    await installTestAppClock(page);
    await page.goto(authorizeConfig.testAppURL ?? "https://nice-name.com");
    const testAppPage = page;

    const internetIdentityURL =
      authorizeConfig.internetIdentityURL ?? "https://id.ai";
    const protocol = authorizeConfig.protocol ?? "legacy";

    if (protocol === "icrc25") {
      const queryParams: string[] = [];
      if ("openid" in authorizeConfig && authorizeConfig.openid !== undefined) {
        queryParams.push(
          `openid=${encodeURIComponent(authorizeConfig.openid)}`,
        );
      }
      if ("sso" in authorizeConfig && authorizeConfig.sso !== undefined) {
        queryParams.push(`sso=${encodeURIComponent(authorizeConfig.sso)}`);
      }
      const querySuffix =
        queryParams.length > 0 ? `?${queryParams.join("&")}` : "";
      await testAppPage
        .getByRole("textbox", { name: "Identity Provider" })
        .fill(internetIdentityURL + "/authorize" + querySuffix);
      // The client refuses a session chain that names any provider but the one it
      // was configured with, and its default is the mainnet canister.
      await testAppPage
        .getByRole("textbox", { name: "II canister id:" })
        .fill(readCanisterId({ canisterName: "internet_identity" }));
      if (
        "icrc3Nonce" in authorizeConfig &&
        authorizeConfig.icrc3Nonce !== undefined
      ) {
        await testAppPage
          .getByRole("textbox", { name: "ICRC-3 nonce (base64):" })
          .fill(toBase64(authorizeConfig.icrc3Nonce));
      }
      if (
        "attributes" in authorizeConfig &&
        authorizeConfig.attributes !== undefined &&
        authorizeConfig.attributes.length > 0
      ) {
        await testAppPage
          .getByRole("textbox", { name: "Request attributes:" })
          .fill(authorizeConfig.attributes.join("\n"));
      }
    } else {
      await testAppPage
        .getByRole("textbox", { name: "Identity Provider" })
        .fill(internetIdentityURL + "#authorize");
    }

    // Stated for both protocols rather than only for the session one. The app's
    // sign-in button defaults to ICRC-25 and sessions, so a legacy flow that
    // leaves this alone runs the session path under a legacy config.
    await setTestAppProtocol(testAppPage, protocol === "icrc25");

    await expect(testAppPage.locator("#principal")).toBeHidden();

    const transport = authorizeConfig.transport ?? "window";
    switch (transport) {
      case "redirect": {
        // Redirect flow: clicking "Sign In" navigates THIS tab to /callback → II
        // /authorize. The authenticate interaction runs on the same page, and II
        // delivers the response back by navigation — no popup.
        await testAppPage.locator("#transport").selectOption("redirect");
        await testAppPage.getByRole("button", { name: "Sign In" }).click();

        await use(new AuthorizePage(testAppPage));

        // On the return load the homepage renders the principal.
        await expect(testAppPage.locator("#principal")).toBeVisible({
          timeout: 15_000,
        });
        break;
      }
      case "window": {
        // Window flow: clicking "Sign In" opens II in a new tab; the response
        // comes back over postMessage and the tab closes.
        const authPagePromise = testAppPage.context().waitForEvent("page");
        await testAppPage.getByRole("button", { name: "Sign In" }).click();
        const authPage = await authPagePromise;
        const closePromise = authPage.waitForEvent("close", {
          timeout: 15_000,
        });

        await use(new AuthorizePage(authPage));

        await closePromise;
        break;
      }
      default: {
        transport satisfies never;
        throw new Error(`Unhandled transport: ${String(transport)}`);
      }
    }
  },
  authorizedPrincipal: async ({ page }, use) => {
    const [testAppPage, authPage] = page.context().pages();
    await waitForSignInResult(testAppPage, authPage);

    const principal = await testAppPage.locator("#principal").textContent();
    // Empty is the same answer as absent: the wait above is bounded, so a
    // sign-in that produced nothing leaves the element there and blank, and
    // `Principal.fromText("")` would report that as a bad checksum.
    if (principal === null || principal === "") {
      return use(undefined);
    }

    await use(Principal.fromText(principal));
  },
  authorizedIcrc3Attributes: async ({ page }, use) => {
    const [testAppPage, authPage] = page.context().pages();
    await waitForSignInResult(testAppPage, authPage);

    // Tests that bypass the test_app entirely (e.g. the channel-error
    // test that goes straight to the authorize URL) won't have the
    // `#icrc3Attributes` element on the page. Bail out gracefully so
    // the fixture can still be destructured by a global afterEach
    // without forcing a 30s locator timeout.
    if ((await testAppPage.locator("#icrc3Attributes").count()) === 0) {
      return use(undefined);
    }
    const icrc3Attributes = await testAppPage
      .locator("#icrc3Attributes")
      .innerText();
    if (icrc3Attributes === "") {
      return use(undefined);
    }

    await use(JSON.parse(icrc3Attributes));
  },
  authorizedDelegation: async ({ page }, use) => {
    const [testAppPage, authPage] = page.context().pages();
    await waitForSignInResult(testAppPage, authPage);

    const delegation = await testAppPage.locator("#delegation").innerText();
    // The test app writes a plain status string here (e.g. "Current identity is
    // not a DelegationIdentity") when no delegation was delivered, so parse
    // defensively: anything that isn't valid JSON means "no delegation" and
    // should fail the `toBeDefined()` assertion, not throw a SyntaxError from
    // inside the fixture.
    let parsed: Parameters<typeof use>[0];
    try {
      parsed = delegation === "" ? undefined : JSON.parse(delegation);
    } catch {
      parsed = undefined;
    }

    await use(parsed);
  },
  iiBackendCanisterId: async ({ browser }, use) => {
    // The II frontend canister rewrites every served HTML to embed
    // `<body data-canister-id="<II backend canister id>" ...>`. Visiting
    // the II URL in a throwaway context lets the fixture read the id
    // without depending on icp-cli or filesystem state.
    const context = await browser.newContext();
    const page = await context.newPage();
    try {
      await page.goto(II_URL);
      const id = await page.locator("body").getAttribute("data-canister-id");
      if (id === null || id === "") {
        throw new Error(
          "II frontend page didn't expose `data-canister-id` on <body>",
        );
      }
      await use(Principal.fromText(id));
    } finally {
      await page.close();
      await context.close();
    }
  },
  canisterEchoedIcrc3Attributes: async (
    { page, authorizedIcrc3Attributes, iiBackendCanisterId },
    use,
  ) => {
    if (authorizedIcrc3Attributes === undefined) {
      return use(undefined);
    }

    const [testAppPage] = page.context().pages();
    await testAppPage
      .getByRole("textbox", { name: "II canister id:" })
      .fill(iiBackendCanisterId.toText());
    const humanReadableLocator = testAppPage.locator(
      "#canisterEchoedAttributes",
    );
    const rawLocator = testAppPage.locator("#canisterEchoedAttributesRaw");
    await testAppPage
      .getByRole("button", { name: "Send attributes to canister" })
      .click();
    await expect(humanReadableLocator).not.toHaveText("");
    await expect(humanReadableLocator).not.toHaveText("Loading...");
    const humanReadable = await humanReadableLocator.innerText();
    if (humanReadable.startsWith("Failed:")) {
      throw new Error(`Canister rejected the round-trip: ${humanReadable}`);
    }
    const raw = JSON.parse(await rawLocator.innerText()) as {
      signer: string | null;
      data: string;
    };
    await use(decodeIcrc3TextEntries(raw.data));
  },
});

// Parse a Candid-encoded ICRC-3 `Value` (Map of Text → Text) from a
// base64 string. Mirrors `consent.spec.ts` / `openid.spec.ts` so the
// authorize fixture stays self-contained.
type Icrc3Value =
  | { Nat: bigint }
  | { Int: bigint }
  | { Blob: number[] }
  | { Text: string }
  | { Array: Icrc3Value[] }
  | { Map: [string, Icrc3Value][] };

const Icrc3Value = IDL.Rec();
Icrc3Value.fill(
  IDL.Variant({
    Nat: IDL.Nat,
    Int: IDL.Int,
    Blob: IDL.Vec(IDL.Nat8),
    Text: IDL.Text,
    Array: IDL.Vec(Icrc3Value),
    Map: IDL.Vec(IDL.Tuple(IDL.Text, Icrc3Value)),
  }),
);

function decodeIcrc3TextEntries(base64Data: string): Record<string, string> {
  const dataBytes = Uint8Array.from(atob(base64Data), (c) => c.charCodeAt(0));
  const { Map: map } = IDL.decode([Icrc3Value], dataBytes)[0] as {
    Map: [string, Icrc3Value][];
  };
  return Object.fromEntries(
    map
      .filter(
        (entry): entry is [string, { Text: string }] => "Text" in entry[1],
      )
      .map(([k, { Text: text }]) => [k, text]),
  );
}
