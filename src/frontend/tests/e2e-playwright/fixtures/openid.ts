import { test as base, expect, type Page } from "@playwright/test";
import { AuthorizePage } from "./authorize";

export const DEFAULT_OPENID_PORT = 11105;
export const ALTERNATE_OPENID_PORT = 11106;

export type OpenIdConfig = {
  defaultPort?: number;
  createUsers: Array<{
    port?: number;
    claims?: Record<string, unknown>;
  }>;
};

export type OpenIdUser = {
  id: string;
  issuer: { name: string; url: string };
  claims: Record<string, unknown>;
};

export const test = base.extend<{
  openIdConfig: OpenIdConfig;
  openIdUsers: OpenIdUser[];
  signInWithOpenId: (page: Page, userId: string) => Promise<void>;
  /** Cancels at the provider's sign-in page, which sends the user back without a token. */
  cancelOpenIdSignIn: (page: Page) => Promise<void>;
  /**
   * Runs `press`, which opens the provider's pop-up, signs in there as
   * `userId`, and waits for the pop-up to close.
   */
  signInWithOpenIdPopup: (
    opener: Page,
    press: () => Promise<void>,
    userId: string,
  ) => Promise<void>;
  /**
   * Signs up as `userId`, who has no identity yet. `press` opens the provider's pop-up
   * from `opener`, which then asks to sign up in a dialog.
   */
  signUpWithOpenIdPopup: (
    opener: Page,
    press: () => Promise<void>,
    userId: string,
  ) => Promise<void>;
  /** Signs up as `user` through Add identity in the header, which leaves them signed in
   *  and selected on `authPage`. */
  addOpenIdIdentity: (authPage: Page, user: OpenIdUser) => Promise<void>;
  /** Signs up as `user` like `addOpenIdIdentity`, and continues to the app, with a new
   *  account named `accountName` if there is one. */
  continueAsNewOpenIdUser: (
    user: OpenIdUser,
    accountName?: string,
  ) => (authPage: Page) => Promise<void>;
}>({
  openIdConfig: {
    defaultPort: DEFAULT_OPENID_PORT,
    createUsers: [
      {
        claims: { name: "John Doe", email: "john.doe@example.com" },
      },
    ],
  },
  openIdUsers: async ({ openIdConfig }, use) => {
    const defaultPort = openIdConfig.defaultPort ?? DEFAULT_OPENID_PORT;
    const users: OpenIdUser[] = openIdConfig.createUsers.map((config) => ({
      id: crypto.randomUUID(),
      issuer: {
        name: `Test OpenID ${config.port ?? defaultPort}`,
        url: `http://localhost:${config.port ?? defaultPort}`,
      },
      claims: config.claims ?? {},
    }));
    await Promise.all(
      users.map((user) =>
        fetch(`${user.issuer.url}/account/${user.id}/claims`, {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: JSON.stringify(user.claims ?? {}),
        }),
      ),
    );
    await use(users);
  },
  signInWithOpenId: async ({ openIdUsers }, use) => {
    await use(async (page: Page, userId?: string) => {
      const user =
        userId === undefined
          ? openIdUsers[0]
          : openIdUsers.find((u) => u.id === userId);
      if (user === undefined) {
        throw new Error("User not found");
      }
      await expect(
        page.getByRole("heading", {
          name: "Sign-in",
        }),
      ).toBeVisible();
      await page.getByPlaceholder("Enter any login").fill(user.id);
      await page.getByPlaceholder("and password").fill("any-password-works");
      await page.getByRole("button", { name: "Sign-in" }).click();
      await expect(
        page.getByRole("heading", {
          name: "Authorize",
        }),
      ).toBeVisible();
      await page.getByRole("button", { name: "Continue" }).click();
    });
  },
  // eslint-disable-next-line no-empty-pattern
  cancelOpenIdSignIn: async ({}, use) => {
    await use(async (page) => {
      await expect(
        page.getByRole("heading", { name: "Sign-in" }),
      ).toBeVisible();
      await page.getByRole("link", { name: "Cancel" }).click();
    });
  },
  signInWithOpenIdPopup: async ({ signInWithOpenId }, use) => {
    await use(async (opener, press, userId) => {
      const popupPromise = opener.context().waitForEvent("page");
      await press();
      const popup = await popupPromise;
      const closePromise = popup.waitForEvent("close", { timeout: 15_000 });
      await signInWithOpenId(popup, userId);
      await closePromise;
    });
  },
  signUpWithOpenIdPopup: async ({ signInWithOpenIdPopup }, use) => {
    await use(async (opener, press, userId) => {
      await signInWithOpenIdPopup(opener, press, userId);
      const dialog = opener.getByRole("dialog");
      await dialog
        .getByRole("button", { name: "Sign up", exact: true })
        .click();
      await expect(dialog).toBeHidden({ timeout: 15_000 });
    });
  },
  addOpenIdIdentity: async ({ signUpWithOpenIdPopup }, use) => {
    await use(async (authPage, { id, issuer }) => {
      await authPage.getByRole("button", { name: "Switch identity" }).click();
      await authPage.getByRole("button", { name: "Add identity" }).click();
      await signUpWithOpenIdPopup(
        authPage,
        () =>
          authPage
            .getByRole("dialog")
            .getByRole("button", { name: issuer.name })
            .click(),
        id,
      );
      await authPage.context().clearCookies();
    });
  },
  continueAsNewOpenIdUser: async ({ addOpenIdIdentity }, use) => {
    await use((user, accountName) => async (authPage) => {
      await addOpenIdIdentity(authPage, user);
      if (accountName !== undefined) {
        await new AuthorizePage(authPage).addAccount(accountName);
      }
      await authPage
        .getByRole("button", { name: "Continue", exact: true })
        .click();
    });
  },
});
