import {
  expect,
  test as base,
  type Locator,
  type Page,
} from "@playwright/test";

/**
 * Records every screen `/authorize` puts in front of the user, in order.
 *
 * Asserting on the screen a test expects next misses one that shows for a moment in
 * between, and one that comes back after it was answered. The page is therefore read on
 * every animation frame, which is as short as a screen can show, and a test asserts the
 * whole sequence from start to end.
 */

/** What the recorder calls each screen. Any other heading is recorded as it reads, so a
 *  screen the recorder does not know fails the sequence rather than going unnoticed. */
export type AuthorizeScreenName =
  | "sign-in methods"
  | "account picker"
  | "attributes loading"
  | "attributes"
  | "email prompt"
  | "notifications"
  | "notifications blocked"
  | "notification check"
  | "identity upgraded"
  | "first SSO sign-in"
  | "SSO connecting"
  | "redirect"
  | "error";

/** One screen on one page, for as long as it stayed. */
interface RecordedScreen {
  /** The document it showed in: a reload or a redirect back starts another. */
  documentId: string;
  name: string;
}

const RECORD_BINDING = "__iiRecordAuthorizeScreen";

/** Where the user picks who to sign in as. */
const SIGN_IN_SCREENS: string[] = [
  "sign-in methods",
  "account picker",
] satisfies AuthorizeScreenName[];

/** What comes after the user has picked. */
const LATER_SCREENS: string[] = [
  "attributes loading",
  "attributes",
  "email prompt",
  "notifications",
  "notifications blocked",
  "notification check",
  "redirect",
] satisfies AuthorizeScreenName[];

/** What answers a screen or replaces who it asks. */
const SCREEN_CONTROLS =
  /^(Continue|Authenticating\.\.\.|Verify an email address|Skip for now|Deny all|Allow|Setting up…|Not now|Go to the app.*|Switch identity|Add another account|Edit .+|Upgrade|Upgrade your identity)$/;

/** Answers the "email prompt" screen without an email address. */
export const skipEmailButton = (page: Page): Locator =>
  page.getByRole("button", { name: "Skip for now" });

/** Answers the "notifications" screen with a no. */
export const declineNotificationsButton = (page: Page): Locator =>
  page.getByRole("button", { name: "Not now" });

/** The header's identity switcher. */
export const switchIdentityButton = (page: Page): Locator =>
  page.getByRole("button", { name: "Switch identity" });

/** Runs in the page, so it can only use what it is handed. */
const recordScreens = (bindingName: string): void => {
  if (window.top !== window) {
    return;
  }
  const headings: [RegExp, string][] = [
    [/^(Sign in to Internet Identity|Create an Identity)$/, "sign-in methods"],
    [/^Continue to /, "account picker"],
    [/^(Allow to access this info|Review permissions)$/, "attributes"],
    [/^Associate an email address/, "email prompt"],
    [/^Let .+ notify you$/, "notifications"],
    [/^Notifications are blocked$/, "notifications blocked"],
    [/^Checking notifications$/, "notification check"],
    [/^Identity upgraded\.$/, "identity upgraded"],
    [/^First sign-in with /, "first SSO sign-in"],
  ];
  const errors =
    /^(Unable to connect|Connection closed|Invalid request|Unverified origin|Unsupported browser|Authentication failed|Attribute sharing failed|Notification setup failed)$/;
  const documentId = `${performance.timeOrigin}`;
  const readScreen = (): string | undefined => {
    const view = document.querySelector('[data-page="new-authorize-view"]');
    if (view === null) {
      const title = document.querySelector("h1:not(header h1)")?.textContent;
      return title !== undefined && errors.test(title.trim())
        ? "error"
        : undefined;
    }
    if (view.querySelector('[aria-label="Loading permissions"]') !== null) {
      return "attributes loading";
    }
    const heading = Array.from(view.querySelectorAll("h1")).find(
      (element) => element.closest("header, dialog, [role=dialog]") === null,
    );
    const title = heading?.textContent?.trim();
    if (title !== undefined) {
      return headings.find(([pattern]) => pattern.test(title))?.[1] ?? title;
    }
    const text = view.textContent ?? "";
    if (text.includes("Signing in securely")) {
      return "redirect";
    }
    if (text.includes("Connecting to your organization")) {
      return "SSO connecting";
    }
    return undefined;
  };

  let shown: string | undefined;
  const readFrame = () => {
    const name = readScreen();
    if (name !== undefined && name !== shown) {
      shown = name;
      void (
        window as unknown as Record<
          string,
          (screen: { documentId: string; name: string }) => Promise<void>
        >
      )[bindingName]({ documentId, name });
    }
    requestAnimationFrame(readFrame);
  };
  requestAnimationFrame(readFrame);
};

export class AuthorizeScreens {
  readonly #recorded = new Map<Page, RecordedScreen[]>();

  record(page: Page, screen: RecordedScreen): void {
    this.#recorded.set(page, [...(this.#recorded.get(page) ?? []), screen]);
  }

  /** Every screen `page` has shown so far. */
  shownOn(page: Page): string[] {
    return (this.#recorded.get(page) ?? []).map(({ name }) => name);
  }

  /** Fails unless `page` has shown exactly `screens`, waiting for the last of them. */
  async expectShown(page: Page, screens: AuthorizeScreenName[]): Promise<void> {
    await expect
      .poll(() => this.shownOn(page), {
        message: "the screens /authorize showed, in order",
        timeout: 15_000,
      })
      .toEqual(screens);
  }

  /** Fails unless the screen `page` shows takes no more answers and no identity switch,
   *  which is what a screen does that only stays up until the next one is known. */
  async expectHeld(page: Page): Promise<void> {
    const controls = (disabled: boolean) =>
      page.getByRole("button", { name: SCREEN_CONTROLS, disabled });
    await expect(controls(false)).toHaveCount(0);
    await expect(controls(true)).not.toHaveCount(0);
  }

  /** Every time a sign-in screen came back after the user had moved on from it. */
  get returnedSignInScreens(): string[][] {
    return [...this.#recorded.values()].flatMap((recorded) => {
      const documentIds = new Set(recorded.map(({ documentId }) => documentId));
      return [...documentIds]
        .map((documentId) =>
          recorded
            .filter((screen) => screen.documentId === documentId)
            .map(({ name }) => name),
        )
        .filter((names) => {
          const signedInAt = names.findIndex((name) =>
            SIGN_IN_SCREENS.includes(name),
          );
          const movedOnAt = names.findIndex(
            (name, index) =>
              signedInAt !== -1 &&
              index > signedInAt &&
              LATER_SCREENS.includes(name),
          );
          return (
            movedOnAt !== -1 &&
            names
              .slice(movedOnAt)
              .some((name) => SIGN_IN_SCREENS.includes(name))
          );
        });
    });
  }
}

export const test = base.extend<{ authorizeScreens: AuthorizeScreens }>({
  // Automatic, so every test that signs in to an app fails when a sign-in screen the user
  // was done with comes back, whatever else it is about.
  authorizeScreens: [
    async ({ context }, use) => {
      const screens = new AuthorizeScreens();
      await context.exposeBinding(
        RECORD_BINDING,
        ({ page }, screen: RecordedScreen) => screens.record(page, screen),
      );
      await context.addInitScript(recordScreens, RECORD_BINDING);
      await use(screens);
      expect(
        screens.returnedSignInScreens,
        "a sign-in screen came back after the user had moved on from it",
      ).toEqual([]);
    },
    { auto: true },
  ],
});
