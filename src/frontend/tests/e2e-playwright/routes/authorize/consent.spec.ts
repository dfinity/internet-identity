import { expect } from "@playwright/test";
import { IDL } from "@icp-sdk/core/candid";
import { test } from "../../fixtures";
import {
  ALTERNATE_OPENID_PORT,
  DEFAULT_OPENID_PORT,
} from "../../fixtures/openid";
import { SSO_DISCOVERY_DOMAIN, SSO_OPENID_PORT } from "../../fixtures/sso";
import { ManageAccessPage } from "../../fixtures/manageAccessPage";
import {
  authorizeWithUrl,
  fromBase64,
  II_URL,
  TEST_APP_URL,
} from "../../utils";

// ---------------------------------------------------------------------------
// ICRC-3 decoding — same shape as `openid.spec.ts`. Duplicated locally rather
// than shared so each spec file stays self-contained.
// ---------------------------------------------------------------------------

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
  const dataBytes = fromBase64(base64Data);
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

// Cover the ICRC-3 attribute consent screen — the path taken when a
// dapp's requested keys aren't all in the 1-click auto-approve
// allowlist (so the fast-path `handleIcrc3OneClickOpenIdAttributes` /
// `handleIcrc3OneClickSsoAttributes` bails and
// `handleIcrc3ConsentAttributes` shows the consent UI). The consent UI
// itself is provider-agnostic; we use direct OpenID for setup because
// it's the simplest flow that lets us exercise every UI shape.

test.describe("Authorize — explicit consent UI", () => {
  // Round-trip verification: every test in this spec that exercises an
  // ICRC-3 attribute flow must end with the same attributes echoed back
  // from the test_app canister via `AttributesIdentity`. This proves the
  // attribute bundle is propagated end-to-end (II → frontend →
  // sender_info → IC verification → canister → response) and not just
  // surfaced in the postMessage authorize response.
  test.afterEach(
    ({ authorizedIcrc3Attributes, canisterEchoedIcrc3Attributes }) => {
      if (authorizedIcrc3Attributes === undefined) return;
      const expected = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(canisterEchoedIcrc3Attributes).toEqual(expected);
    },
  );

  test.describe("with unscoped email", () => {
    // A single scoped `openid:issuer:email` would be auto-approved via
    // 1-click OpenID; a bare `email` never is, so the consent screen
    // appears.
    const email = "unscoped.user@example.com";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["email"],
      },
    });

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      expect(authorizedPrincipal?.isAnonymous()).toBe(false);
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      // `omit_scope: true` → certified key is the bare attribute name.
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.email).toBe(email);
    });

    test("should certify the matching scoped email unscoped", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.accept();
    });
  });

  test.describe("with email and verified_email merging", () => {
    // Neither is on the 1-click OpenID allowlist (unscoped), so the consent
    // handler takes the request; the view merges them into a single "Email"
    // row whose consent still emits both certified forms.
    const email = "verified.merge@example.com";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { email, email_verified: "true" } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["email", "verified_email"],
      },
    });

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      // Originals list preserved on the merged option → both forms certified.
      expect(entries.email).toBe(email);
      expect(entries.verified_email).toBe(email);
    });

    test("should merge into one row and certify both forms", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      // Exactly one picker row is shown (the merged "Email" row).
      await expect(consent.row("Email:")).toBeVisible();
      await expect(consent.rows).toHaveCount(1);
      await consent.continue();
    });
  });

  test.describe("with scoped and unscoped of same attribute", () => {
    // The scoped form is auto-approved on its own via 1-click OpenID, but
    // pairing it with the unscoped form forces the consent handler (not all
    // keys are on the allowlist). The dedupe logic keys by (name, omitScope),
    // so the two requests survive as distinct rows with distinct labels.
    const email = "mixed.forms@example.com";
    const issuer = `http://localhost:${DEFAULT_OPENID_PORT}`;
    const providerName = `Test OpenID ${DEFAULT_OPENID_PORT}`;

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: [`openid:${issuer}:email`, "email"],
      },
    });

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      // Both key shapes are in the certified map.
      expect(entries[`openid:${issuer}:email`]).toBe(email);
      expect(entries.email).toBe(email);
    });

    test("should show provider-labeled scoped and generic unscoped rows", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      await expect(consent.row(`${providerName} email:`)).toBeVisible();
      await expect(consent.row("Email:")).toBeVisible();
      await consent.continue();
    });
  });

  test.describe("with multi-provider unscoped email", () => {
    // User has two OpenID credentials (default + alternate); an unscoped
    // `email` resolves to options from both, rendered as a picker. Default
    // selection is the first option (default provider).
    const defaultEmail = "user@default.example";
    const altEmail = "user@alt.example";

    test.use({
      openIdConfig: {
        createUsers: [
          { port: DEFAULT_OPENID_PORT, claims: { email: defaultEmail } },
          { port: ALTERNATE_OPENID_PORT, claims: { email: altEmail } },
        ],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["email"],
      },
    });

    // Link both providers to the identity before running the test itself, so
    // both emails are available when the consent handler asks the canister.
    test.beforeEach(
      async ({
        page,
        identities,
        signInWithIdentity,
        signInWithOpenId,
        openIdUsers,
      }) => {
        await page.goto(II_URL + "/manage/access");
        await signInWithIdentity(page, identities[0].identityNumber);
        for (const user of openIdUsers) {
          await page.getByRole("button", { name: "Add new" }).click();
          const popupPromise = page.context().waitForEvent("page");
          await page.getByRole("button", { name: user.issuer.name }).click();
          const popup = await popupPromise;
          const closePromise = popup.waitForEvent("close", { timeout: 15_000 });
          await signInWithOpenId(popup, user.id);
          await closePromise;
          // The popup closes once it hands back the token, before the credential is
          // added; the dialog closes only once it has been.
          await expect(page.getByRole("dialog")).toBeHidden();
        }
      },
    );

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      // Default selection picks the first option — the default provider's email.
      expect(entries.email).toBe(defaultEmail);
    });

    test("should certify default picker option", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      // The picker button is only rendered when the row has >1 option.
      await expect(consent.pickerButton).toBeVisible();
      await consent.continue();
    });
  });

  test.describe("with all attributes denied", () => {
    const email = "denied@example.com";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["email"],
      },
    });

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      expect(authorizedPrincipal?.isAnonymous()).toBe(false);
      // Authentication still succeeded; the ICRC-3 response is signed but
      // carries no attribute text entries.
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.email).toBeUndefined();
    });

    test("should deny all rows and continue", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      await consent.denyAll();
      await consent.continue();
    });
  });

  test.describe("with one attribute unchecked", () => {
    const name = "Selective User";
    const email = "selective@example.com";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name, email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["name", "email"],
      },
    });

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.name).toBe(name);
      expect(entries.email).toBeUndefined();
    });

    test("should omit only the unchecked attribute", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      await consent.uncheckRow("Email:");
      await consent.continue();
    });
  });

  test.describe("on a second visit from another device", () => {
    const name = "Returning User";
    const email = "returning@example.com";

    test.use({
      identityConfig: { createIdentities: [{ name: "Returning" }] },
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name, email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        attributes: ["name", "email"],
      },
    });

    // Links the OpenID account, then shares only the name on a first visit from
    // a browser context of its own, so nothing the second visit sees can come
    // from this browser's storage.
    test.beforeEach(
      async ({
        browser,
        identities,
        signInWithIdentity,
        signInWithOpenId,
        openIdUsers,
        attributeConsentView,
      }) => {
        test.setTimeout(240_000);
        const otherDeviceContext = await browser.newContext();
        const otherDevicePage = await otherDeviceContext.newPage();
        try {
          const accessPage = new ManageAccessPage(otherDevicePage);
          await accessPage.goto();
          await signInWithIdentity(
            otherDevicePage,
            identities[0].identityNumber,
          );
          await accessPage.add((dialog) =>
            dialog.openid(openIdUsers[0].issuer.name, (popup) =>
              signInWithOpenId(popup, openIdUsers[0].id),
            ),
          );

          await authorizeWithUrl(
            otherDevicePage,
            TEST_APP_URL,
            `${II_URL}/authorize`,
            async (authPage) => {
              await signInWithIdentity(authPage, identities[0].identityNumber);
              await authPage
                .getByRole("button", { name: "Continue", exact: true })
                .click();
              const consent = attributeConsentView(authPage);
              await consent.waitForVisible();
              await consent.uncheckRow("Email:");
              await consent.continue();
            },
            true,
            ["name", "email"],
          );
        } finally {
          await otherDevicePage.close();
          await otherDeviceContext.close();
        }
      },
    );

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.name).toBe(name);
      expect(entries.email).toBeUndefined();
    });

    test("should share the same as before without asking @slow", async ({
      identities,
      signInWithIdentity,
      authorizePage,
    }) => {
      await signInWithIdentity(
        authorizePage.page,
        identities[0].identityNumber,
      );
      const closedPromise = authorizePage.page.waitForEvent("close");
      await authorizePage.page
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await closedPromise;
    });

    test("should start from what was shared before when asked again @slow", async ({
      identities,
      signInWithIdentity,
      attributeConsentView,
      authorizePage,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithIdentity(
        authorizePage.page,
        identities[0].identityNumber,
      );
      await authorizePage.uncheckShareAsBefore();
      await authorizePage.page
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await consent.waitForVisible();
      await expect(consent.row("Name:").getByRole("checkbox")).toBeChecked();
      await expect(
        consent.row("Email:").getByRole("checkbox"),
      ).not.toBeChecked();
      await consent.continue();
    });
  });

  test.describe("when verifying another email", () => {
    const issuer = `http://localhost:${DEFAULT_OPENID_PORT}`;
    const email = "linked.before@example.com";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name: "Verifying User", email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: issuer,
        attributes: ["name", "email", `openid:${issuer}:email`],
      },
    });

    test.afterEach(
      ({ authorizedIcrc3Attributes, emailRecovery: { fromAddress } }) => {
        expect(authorizedIcrc3Attributes).toBeDefined();
        if (authorizedIcrc3Attributes === undefined) return;
        const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
        expect(entries.email).toBe(fromAddress);
        expect(entries.name).toBeUndefined();
        expect(entries[`openid:${issuer}:email`]).toBe(email);
      },
    );

    test("should select the new address and leave the other rows as they were", async ({
      attributeConsentView,
      authorizePage,
      emailRecovery,
      signInWithOpenId,
      openIdUsers,
    }) => {
      test.slow();
      const authPage = authorizePage.page;
      const consent = attributeConsentView(authPage);
      const scopedEmailRow = consent.row(
        `Test OpenID ${DEFAULT_OPENID_PORT} email:`,
      );
      await emailRecovery.installDohInterceptor(authPage);
      await signInWithOpenId(authPage, openIdUsers[0].id);
      await consent.waitForVisible();
      await consent.uncheckRow("Name:");
      await consent.uncheckRow("Email:");

      await consent.addAnotherEmail(async (wizard) => {
        await wizard.enterAddress(emailRecovery.fromAddress);
        await wizard.expectVerifyEmailView();
        await emailRecovery.submitEmail(
          { to: "register@id.ai", subject: await wizard.readNonce() },
          authPage,
        );
        await wizard.confirmSuccess();
      });

      await expect(consent.row("Email:")).toContainText(
        emailRecovery.fromAddress,
      );
      await expect(consent.row("Email:").getByRole("checkbox")).toBeChecked();
      await expect(
        consent.row("Name:").getByRole("checkbox"),
      ).not.toBeChecked();
      await expect(scopedEmailRow).toContainText(email);
      await expect(scopedEmailRow.getByRole("checkbox")).toBeChecked();
      await consent.continue();
    });
  });

  test.describe("with unknown attribute keys", () => {
    // Consent handler asks the canister for everything the anchor has, then
    // resolves the request against that set on the frontend, so unknown names
    // (`favorite_color`, `ghost`) simply don't match anything rather than
    // rejecting the whole request. The consent UI only shows rows for keys
    // that resolved to something.
    const name = "Partly Known";

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["name", "favorite_color", "ghost"],
      },
    });

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.name).toBe(name);
      expect(entries.favorite_color).toBeUndefined();
      expect(entries.ghost).toBeUndefined();
    });

    test("should silently drop the unknown keys", async ({
      attributeConsentView,
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await consent.waitForVisible();
      await expect(consent.row("Name:")).toBeVisible();
      await expect(consent.rows).toHaveCount(1);
      await consent.continue();
    });
  });

  test.describe("with no available attributes for an unscoped email request", () => {
    // An unscoped `email` request against an anchor with no email source
    // surfaces the inline "Verify an email" empty-state CTA. The user can
    // either verify a fresh address (covered elsewhere) or skip — the
    // skip path falls through to an empty consent set, matching the old
    // auto-resolve behavior.
    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: {} }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        openid: `http://localhost:${DEFAULT_OPENID_PORT}`,
        attributes: ["email"],
      },
    });

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      expect(authorizedPrincipal?.isAnonymous()).toBe(false);
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.email).toBeUndefined();
    });

    test("should surface the verify-email CTA and skip cleanly", async ({
      authorizePage,
      signInWithOpenId,
      openIdUsers,
    }) => {
      await signInWithOpenId(authorizePage.page, openIdUsers[0].id);
      await expect(
        authorizePage.page.getByRole("heading", {
          name: "Associate an email address with your Internet Identity",
        }),
      ).toBeVisible();
      await authorizePage.page
        .getByRole("button", { name: "Skip for now" })
        .click();
    });
  });

  test.describe("with a name but no email for an unscoped email request", () => {
    const name = "Nameonly User";
    const iiUrlWithOpenId = `${II_URL}/authorize?openid=${encodeURIComponent(`http://localhost:${DEFAULT_OPENID_PORT}`)}`;

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name } }],
      },
    });

    test.afterEach(({ authorizedIcrc3Attributes }) => {
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.name).toBe(name);
      expect(entries.email).toBeUndefined();
    });

    test("should ask to verify an email before the name and remember the skip", async ({
      page,
      attributeConsentView,
      signInWithOpenId,
      openIdUsers,
    }) => {
      await authorizeWithUrl(
        page,
        TEST_APP_URL,
        iiUrlWithOpenId,
        async (authPage) => {
          const consent = attributeConsentView(authPage);
          const emailPromptHeading = authPage.getByRole("heading", {
            name: "Associate an email address with your Internet Identity",
          });
          await signInWithOpenId(authPage, openIdUsers[0].id);
          await expect(emailPromptHeading).toBeVisible();
          await consent.expectHidden();
          await authPage.getByRole("button", { name: "Skip for now" }).click();
          await consent.waitForVisible();
          await expect(emailPromptHeading).toBeHidden();
          await expect(consent.row("Name:")).toBeVisible();
          await expect(consent.rows).toHaveCount(1);
          await consent.continue();
        },
        true,
        ["email", "name"],
      );
      await expect(page.locator("#icrc3Attributes")).not.toHaveText("");
      const firstVisitEntries = decodeIcrc3TextEntries(
        JSON.parse(await page.locator("#icrc3Attributes").innerText()).data,
      );
      expect(firstVisitEntries.name).toBe(name);
      expect(firstVisitEntries.email).toBeUndefined();

      await page.context().clearCookies();
      await authorizeWithUrl(
        page,
        TEST_APP_URL,
        iiUrlWithOpenId,
        // The window closes on its own only when no consent screen holds it.
        (authPage) => signInWithOpenId(authPage, openIdUsers[0].id),
        true,
        ["email", "name"],
      );
    });
  });

  test.describe("with linked OpenID credential", () => {
    // User signs in via passkey, not 1-click OpenID — so `flow.type` is
    // "regular" and the 1-click OpenID fast-path never runs. Attributes
    // are still sourced from the OpenID credential that was linked to
    // the anchor ahead of time, so the consent handler has something to
    // show. Scoped requests so the row labels render with the issuer
    // name, mirroring the SSO scope test below.
    const name = "Linked User";
    const email = "linked@example.com";
    const issuer = `http://localhost:${DEFAULT_OPENID_PORT}`;
    const providerName = `Test OpenID ${DEFAULT_OPENID_PORT}`;

    test.use({
      openIdConfig: {
        defaultPort: DEFAULT_OPENID_PORT,
        createUsers: [{ claims: { name, email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        // No `openid:` → the authorize page does not take the 1-click route.
        attributes: [`openid:${issuer}:name`, `openid:${issuer}:email`],
      },
    });

    // Link the OpenID credential to the passkey identity before the test
    // runs the dapp sign-in.
    test.beforeEach(
      async ({
        page,
        identities,
        signInWithIdentity,
        signInWithOpenId,
        openIdUsers,
      }) => {
        await page.goto(II_URL + "/manage/access");
        await signInWithIdentity(page, identities[0].identityNumber);
        for (const user of openIdUsers) {
          await page.getByRole("button", { name: "Add new" }).click();
          const popupPromise = page.context().waitForEvent("page");
          await page.getByRole("button", { name: user.issuer.name }).click();
          const popup = await popupPromise;
          const closePromise = popup.waitForEvent("close", { timeout: 15_000 });
          await signInWithOpenId(popup, user.id);
          await closePromise;
          // The popup closes once it hands back the token, before the credential is
          // added; the dialog closes only once it has been.
          await expect(page.getByRole("dialog")).toBeHidden();
        }
      },
    );

    // The consent screen shows only after the user has pressed the final
    // "Continue", which authorizes the app.
    test.beforeEach(
      async ({
        attributeConsentView,
        authorizePage,
        identities,
        signInWithIdentity,
      }) => {
        await signInWithIdentity(
          authorizePage.page,
          identities[0].identityNumber,
        );
        await authorizePage.page
          .getByRole("button", { name: "Continue", exact: true })
          .click();
        await attributeConsentView(authorizePage.page).waitForVisible();
      },
    );

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      expect(authorizedPrincipal?.isAnonymous()).toBe(false);
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries[`openid:${issuer}:email`]).toBe(email);
      expect(entries[`openid:${issuer}:name`]).toBe(name);
    });

    test("should label rows with the issuer name", async ({
      attributeConsentView,
      authorizePage,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await expect(consent.row(`${providerName} email:`)).toBeVisible();
      await expect(consent.row(`${providerName} name:`)).toBeVisible();
      await consent.continue();
    });

    test("should go from consent straight to the redirect without showing the account picker again", async ({
      attributeConsentView,
      authorizePage,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      await consent.continueToRedirect();
    });
  });

  test.describe("with linked SSO credential", () => {
    // SSO credentials surface via `sso:<domain>:<key>`. The consent UI
    // resolves the domain's published name through the same two-hop
    // discovery the sign-in path uses, so the rows render with the
    // friendly prefix (e.g. `Test SSO 11107 email:`) rather than the
    // bare domain. We sign up via the wizard SSO flow inline since the
    // canister has no SSO credential before this test.
    const name = "Linked User";
    const email = "linked@example.com";

    test.use({
      openIdConfig: {
        defaultPort: SSO_OPENID_PORT,
        createUsers: [{ claims: { name, email } }],
      },
      authorizeConfig: {
        protocol: "icrc25",
        attributes: [
          `sso:${SSO_DISCOVERY_DOMAIN}:name`,
          `sso:${SSO_DISCOVERY_DOMAIN}:email`,
        ],
      },
    });

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      expect(authorizedPrincipal?.isAnonymous()).toBe(false);
      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries[`sso:${SSO_DISCOVERY_DOMAIN}:name`]).toBe(name);
      expect(entries[`sso:${SSO_DISCOVERY_DOMAIN}:email`]).toBe(email);
    });

    test("should label rows with the SSO domain name", async ({
      attributeConsentView,
      authorizePage,
      openSsoPopup,
      signInWithOpenId,
      openIdUsers,
    }) => {
      const consent = attributeConsentView(authorizePage.page);
      const ssoPage = await openSsoPopup(
        authorizePage.page,
        undefined,
        "signin",
      );
      const closePromise = ssoPage.waitForEvent("close", { timeout: 15_000 });
      await signInWithOpenId(ssoPage, openIdUsers[0].id);
      await closePromise;
      // Fresh SSO user surfaces IdentityNotConnectedDialog — confirm
      // sign-up before the authorize "Continue" is available.
      await authorizePage.page
        .getByRole("dialog")
        .getByRole("button", { name: "Sign up" })
        .click();
      await authorizePage.page
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await consent.waitForVisible();
      await expect(
        consent.row(`Test SSO ${SSO_OPENID_PORT} email:`),
      ).toBeVisible();
      await expect(
        consent.row(`Test SSO ${SSO_OPENID_PORT} name:`),
      ).toBeVisible();
      await consent.continue();
    });
  });

  test.describe("switching identity mid-consent", () => {
    // Regression coverage for the bug where switching identity via the
    // header popover during the attribute-consent screen kept certifying
    // the *original* identity's selections. Two identities each get their
    // own linked OpenID email so the certified/echoed attributes can be
    // tied back to one identity or the other unambiguously.
    const emailA = "identity-a@example.com";
    const emailB = "identity-b@example.com";

    test.use({
      identityConfig: {
        createIdentities: [{ name: "Identity A" }, { name: "Identity B" }],
      },
      openIdConfig: {
        createUsers: [
          { port: DEFAULT_OPENID_PORT, claims: { email: emailA } },
          { port: ALTERNATE_OPENID_PORT, claims: { email: emailB } },
        ],
      },
      authorizeConfig: {
        protocol: "icrc25",
        attributes: ["email"],
      },
    });

    let expectedPrincipalA: string;
    let expectedPrincipalB: string;

    test.beforeEach(
      async ({
        page,
        identities,
        signInWithIdentity,
        signInWithOpenId,
        openIdUsers,
      }) => {
        // Two full authorize round-trips plus two OpenID-linking round-trips
        // comfortably exceed the default 60s test timeout on a loaded machine.
        test.setTimeout(240_000);

        // Capture each identity's own default-account principal for this
        // dapp (same protocol/origin as the main flow below) so the final
        // assertion can prove the switched-to identity's principal, and
        // only that one, comes back.
        expectedPrincipalA = await authorizeWithUrl(
          page,
          TEST_APP_URL,
          `${II_URL}/authorize`,
          async (authPage) => {
            await signInWithIdentity(authPage, identities[0].identityNumber);
            await authPage
              .getByRole("button", { name: "Continue", exact: true })
              .click();
          },
          true,
        );
        expectedPrincipalB = await authorizeWithUrl(
          page,
          TEST_APP_URL,
          `${II_URL}/authorize`,
          async (authPage) => {
            await signInWithIdentity(authPage, identities[1].identityNumber);
            await authPage
              .getByRole("button", { name: "Continue", exact: true })
              .click();
          },
          true,
        );

        // Link a distinct OpenID email to each identity, so the consent
        // handler resolves a different value per identity. Each linking
        // round-trip runs in its own throwaway context (mirroring the
        // `identities` fixture) so identity A's authenticated session on
        // `/manage/access` doesn't linger and interfere with signing in as
        // identity B right after.
        const browser = page.context().browser()!;
        for (const [identity, user] of [
          [identities[0], openIdUsers[0]],
          [identities[1], openIdUsers[1]],
        ] as const) {
          const linkContext = await browser.newContext();
          const linkPage = await linkContext.newPage();
          try {
            const accessPage = new ManageAccessPage(linkPage);
            await accessPage.goto();
            await signInWithIdentity(linkPage, identity.identityNumber);
            await accessPage.add((dialog) =>
              dialog.openid(user.issuer.name, (popup) =>
                signInWithOpenId(popup, user.id),
              ),
            );
          } finally {
            await linkPage.close();
            await linkContext.close();
          }
        }
      },
    );

    test.afterEach(({ authorizedPrincipal, authorizedIcrc3Attributes }) => {
      // The principal and certified attributes must belong to B, never A.
      expect(authorizedPrincipal?.toText()).toBe(expectedPrincipalB);
      expect(authorizedPrincipal?.toText()).not.toBe(expectedPrincipalA);

      expect(authorizedIcrc3Attributes).toBeDefined();
      if (authorizedIcrc3Attributes === undefined) return;
      const entries = decodeIcrc3TextEntries(authorizedIcrc3Attributes.data);
      expect(entries.email).toBe(emailB);
      expect(entries.email).not.toBe(emailA);
    });

    test("should restart consent for the switched-to identity and certify only its attributes @slow", async ({
      identities,
      signInWithIdentity,
      addAuthenticatorForIdentity,
      attributeConsentView,
      authorizePage,
    }) => {
      const consent = attributeConsentView(authorizePage.page);

      // Reach the consent screen signed in as identity A.
      await signInWithIdentity(
        authorizePage.page,
        identities[0].identityNumber,
      );
      await authorizePage.page
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await consent.waitForVisible();
      await expect(consent.row("Email:")).toBeVisible();
      const emailRowBeforeSwitch = await consent.row("Email:").elementHandle();

      // Switch to identity B via the header popover — mirrors
      // `continue.spec.ts`'s switch pattern: install B's passkey on the
      // popup's virtual authenticator before triggering the switch.
      await addAuthenticatorForIdentity(
        authorizePage.page,
        identities[1].identityNumber,
      );
      await authorizePage.page
        .getByRole("button", { name: "Switch identity" })
        .click();
      await authorizePage.page
        .getByRole("button", { name: identities[1].name })
        .click();

      // Switching identity re-authenticates and re-authorizes in the
      // background (WebAuthn ceremony + two canister round-trips) before
      // the consent handler's restart logic sees a new `authorizedStore`
      // value. Wait for the header to reflect the new identity and for the
      // original consent row to actually detach — the row's label is
      // identical across identities, so without this the assertions below
      // would trivially pass against the still-mounted A view.
      await expect(
        authorizePage.page.getByRole("button", { name: "Switch identity" }),
      ).toContainText(identities[1].name);
      if (emailRowBeforeSwitch !== null) {
        await emailRowBeforeSwitch.waitForElementState("hidden");
      }

      // The consent view restarts and rebuilds for identity B.
      await consent.waitForVisible();
      await expect(consent.row("Email:")).toBeVisible();
      await consent.continue();
    });
  });
});
