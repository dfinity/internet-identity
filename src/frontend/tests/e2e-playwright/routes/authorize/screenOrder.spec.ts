import { expect, type Page } from "@playwright/test";
import { AuthorizePage } from "../../fixtures/authorize";
import { test } from "../../fixtures";
import {
  declineNotificationsButton,
  skipEmailButton,
  switchIdentityButton,
  type AuthorizeScreenName,
} from "../../fixtures/authorizeScreens";
import { DEFAULT_OPENID_PORT } from "../../fixtures/openid";
import { SSO_DISCOVERY_DOMAIN, SSO_OPENID_PORT } from "../../fixtures/sso";
import { armPushNotifications } from "../../fixtures/notifications";
import {
  attributesRequest,
  notificationsRequest,
  sessionSignInRequest,
  signInRequest,
  standardsRequest,
  withDerivationOrigin,
} from "../../fixtures/scriptedApp";
import {
  readSessionPublicKey,
  serveAppMetadata,
  showUpgradePanel,
  TEST_APP_DERIVATION_ORIGIN,
  TEST_APP_URL,
} from "../../utils";
import { continueAs } from "./app-sessions/helpers";

/**
 * Which screens `/authorize` shows, and in which order, for the requests an app can send
 * around a sign-in.
 *
 * The identities here have no email address, so a request for one asks the user to verify
 * or skip, and a request for a name has nothing to ask.
 */

test.beforeEach(({ context }) => armPushNotifications(context));

test.describe("requests sent together", () => {
  test("holds each screen until the next question is ready", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const reading = await holdCanisterCalls("list_available_attributes");
    const minting = await holdCanisterCalls("prepare_account_delegation");
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
      notificationsRequest(),
    ]);
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await expect(
      authPage.getByRole("button", { name: "Add another account" }),
    ).toBeEnabled();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();

    await reading.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    reading.release();

    await skipEmailButton(authPage).click();
    await minting.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    await expect(skipEmailButton(authPage)).toBeVisible();
    minting.release();

    await declineNotificationsButton(authPage).click();

    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "notifications",
      "redirect",
    ]);
  });

  test("goes from the account picker to the redirect when no request has anything to ask", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["name"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);

    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "redirect",
    ]);
  });

  test("goes from the account picker to the redirect after an earlier no to notifications", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authenticate = continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    );
    const firstAuthPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await authenticate(firstAuthPage);
    await declineNotificationsButton(firstAuthPage).click();
    await scriptedApp.response("notifications");
    await firstAuthPage.close();

    const authPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await authenticate(authPage);

    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
    ]);
  });

  const orders = [
    ["sign-in", "notifications", "attributes"],
    ["attributes", "sign-in", "notifications"],
    ["attributes", "notifications", "sign-in"],
    ["notifications", "sign-in", "attributes"],
    ["notifications", "attributes", "sign-in"],
  ] as const;
  for (const order of orders) {
    test(`shows the same screens for ${order.join(", then ")}`, async ({
      identities,
      signInWithIdentity,
      scriptedApp,
      authorizeScreens,
    }) => {
      const requests = {
        "sign-in": signInRequest(),
        attributes: attributesRequest(["email"]),
        notifications: notificationsRequest(),
      };
      const authPage = await scriptedApp.open(
        order.map((name) => requests[name]),
      );
      await continueAs(
        identities[0].identityNumber,
        signInWithIdentity,
      )(authPage);
      await skipEmailButton(authPage).click();
      await expect(declineNotificationsButton(authPage)).toBeEnabled();
      await scriptedApp.expectUnanswered("sign-in");
      await scriptedApp.expectUnanswered("attributes");
      await declineNotificationsButton(authPage).click();

      expect((await scriptedApp.response("sign-in")).result).toBeDefined();
      expect((await scriptedApp.response("attributes")).result).toBeDefined();
      expect((await scriptedApp.response("notifications")).result).toEqual({
        granted: false,
      });
      await authorizeScreens.expectShown(authPage, [
        "sign-in methods",
        "account picker",
        "email prompt",
        "notifications",
        "redirect",
      ]);
    });
  }

  test("names the app the notifications are for where the sign-in is for another origin", async ({
    context,
    identities,
    signInWithIdentity,
    testApp,
    scriptedApp,
    authorizeScreens,
  }) => {
    await testApp.visit();
    await testApp.declareAlternativeOrigins([TEST_APP_URL]);
    await serveAppMetadata(context, TEST_APP_URL, { name: "Nice Shop" });
    await serveAppMetadata(context, TEST_APP_DERIVATION_ORIGIN, {
      name: "Nice Rewards",
    });
    const authPage = await scriptedApp.open([
      signInRequest(),
      {
        ...notificationsRequest(),
        params: { icrc95DerivationOrigin: TEST_APP_DERIVATION_ORIGIN },
      },
    ]);
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await expect(
      authPage.getByRole("heading", { name: "Continue to Nice Shop" }),
    ).toBeVisible();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();

    await expect(
      authPage.getByRole("heading", { name: "Let Nice Rewards notify you" }),
    ).toBeVisible();
    await declineNotificationsButton(authPage).click();

    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
  });
});

test.describe("requests sent without a sign-in", () => {
  test.use({ identityConfig: { createIdentities: [{ name: "Test 1" }] } });

  test("asks who to share details for where the app's account isn't known", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([attributesRequest(["email"])]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await skipEmailButton(authPage).click();

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "redirect",
    ]);
  });
});

test.describe("requests sent later", () => {
  test("asks from the redirect and returns to it", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([signInRequest()]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await scriptedApp.response("sign-in");

    await scriptedApp.send([attributesRequest(["email"])]);
    await expect(skipEmailButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await skipEmailButton(authPage).click();
    await scriptedApp.response("attributes");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "redirect",
      "email prompt",
      "redirect",
    ]);

    await scriptedApp.send([notificationsRequest()]);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await declineNotificationsButton(authPage).click();
    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "redirect",
      "email prompt",
      "redirect",
      "notifications",
      "redirect",
    ]);
  });

  test("offers no way back to the app while a request may still ask something", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([signInRequest()]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    const returnToApp = authPage.getByRole("button", { name: "Return to app" });
    await expect(returnToApp).toBeVisible({ timeout: 20_000 });

    const reading = await holdCanisterCalls("list_available_attributes");
    await scriptedApp.send([attributesRequest(["email"])]);
    await reading.waitForCall();
    await expect(returnToApp).toBeHidden();
    reading.release();
    await skipEmailButton(authPage).click();

    await scriptedApp.response("attributes");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "redirect",
      "email prompt",
      "redirect",
    ]);
  });

  test("leaves the notifications question up when attributes are asked for meanwhile", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();

    const reading = await holdCanisterCalls("list_available_attributes");
    await scriptedApp.send([attributesRequest(["email"])]);
    await declineNotificationsButton(authPage).click();
    await scriptedApp.response("sign-in");
    await reading.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    reading.release();
    await skipEmailButton(authPage).click();

    await scriptedApp.response("notifications");
    await scriptedApp.response("attributes");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "email prompt",
      "redirect",
    ]);
  });

  test("holds the notifications question while a sign-in that came later goes first", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([notificationsRequest()]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();

    const minting = await holdCanisterCalls("prepare_account_delegation");
    await authPage.getByRole("button", { name: "Switch identity" }).click();
    const addIdentity = authPage.getByRole("button", {
      name: "Add identity",
    });
    await expect(addIdentity).toBeVisible();
    await scriptedApp.send([signInRequest()]);
    await minting.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    await expect(addIdentity).toBeHidden();
    minting.release();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await scriptedApp.expectUnanswered("sign-in");
    await declineNotificationsButton(authPage).click();

    await scriptedApp.response("sign-in");
    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
  });
});

test.describe("questions a sign-in waits for", () => {
  test.use({
    identityConfig: {
      createIdentities: [{ name: "Test 1" }, { name: "Test 2" }],
    },
  });

  test("signs in before a question that came after Continue, and offers no other identity on it", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(skipEmailButton(authPage)).toBeEnabled();
    await scriptedApp.send([notificationsRequest()]);

    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await skipEmailButton(authPage).click();

    const publicKey = await scriptedApp.signedInPublicKey();
    await scriptedApp.response("attributes");
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await scriptedApp.expectUnanswered("notifications");
    await declineNotificationsButton(authPage).click();
    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "attributes loading",
      "email prompt",
      "notifications",
      "redirect",
    ]);

    await authPage.close();
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );
  });

  test("signs in as the identity switched to on the notifications question, with its own details", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await skipEmailButton(authPage).click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();

    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await skipEmailButton(authPage).click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("attributes");
    await declineNotificationsButton(authPage).click();

    const publicKey = await scriptedApp.signedInPublicKey();
    await scriptedApp.response("attributes");
    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "notifications",
      "email prompt",
      "notifications",
      "redirect",
    ]);

    await authPage.close();
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );
  });

  test("signs in an identity added on the question with a session key of its own", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    const earlierSessionKey = await readSessionPublicKey(authPage);

    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    expect(await readSessionPublicKey(authPage)).not.toEqual(earlierSessionKey);
    await declineNotificationsButton(authPage).click();

    const publicKey = await scriptedApp.signedInPublicKey();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
    await authPage.close();
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );
  });

  test("signs in over a redirect as the identity switched to on the question", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.visit([
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await declineNotificationsButton(authPage).click();

    await scriptedApp.returnFromVisit();
    const publicKey = await scriptedApp.signedInPublicKey();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );
  });

  test("allows notifications for an identity switched to that is new to this browser", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      sessionSignInRequest("session"),
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    const allowButton = authPage.getByRole("button", {
      name: "Allow",
      exact: true,
    });
    await expect(allowButton).toBeEnabled();
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await allowButton.click();

    expect((await scriptedApp.response("session")).result).toBeDefined();
    const publicKey = await scriptedApp.signedInPublicKey();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: true,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
    await authPage.close();
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );

    // Allowed for the identity switched to only.
    const nextAuthPage = await scriptedApp.open([
      sessionSignInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[1].identityNumber,
      signInWithIdentity,
    )(nextAuthPage);
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: true,
    });
    await authorizeScreens.expectShown(nextAuthPage, [
      "account picker",
      "redirect",
    ]);
    await nextAuthPage.close();

    const otherAuthPage = await scriptedApp.open([
      sessionSignInRequest(),
      notificationsRequest(),
    ]);
    await signInWithIdentity(otherAuthPage, identities[0].identityNumber);
    await expect(switchIdentityButton(otherAuthPage)).toContainText(
      identities[0].name,
    );
    await otherAuthPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(declineNotificationsButton(otherAuthPage)).toBeEnabled();
    await authorizeScreens.expectShown(otherAuthPage, [
      "account picker",
      "notifications",
    ]);
  });

  test("does not sign in when the window is closed on a question", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
    ]);

    await authPage.close();

    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("notifications");
  });
});

test.describe("an identity with a name but no email address", () => {
  test.use({
    openIdConfig: {
      defaultPort: DEFAULT_OPENID_PORT,
      createUsers: [{ claims: { name: "Nameonly User" } }],
    },
  });

  for (const { requests, isAskedForNotifications } of [
    { requests: "details", isAskedForNotifications: false },
    { requests: "details and notifications", isAskedForNotifications: true },
  ]) {
    test(`goes from the email prompt straight to the name when asked for ${requests}`, async ({
      openIdUsers,
      signUpWithOpenIdPopup,
      attributeConsentView,
      scriptedApp,
      authorizeScreens,
    }) => {
      const [user] = openIdUsers;
      const authPage = await scriptedApp.open([
        signInRequest(),
        attributesRequest(["email", "name"]),
        ...(isAskedForNotifications ? [notificationsRequest()] : []),
      ]);
      await signUpWithOpenIdPopup(
        authPage,
        () => authPage.getByRole("button", { name: user.issuer.name }).click(),
        user.id,
      );
      await authPage
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await skipEmailButton(authPage).click();
      const consent = attributeConsentView(authPage);
      await expect(consent.row("Name:")).toBeVisible();
      await expect(consent.rows).toHaveCount(1);
      await consent.continue();
      if (isAskedForNotifications) {
        await declineNotificationsButton(authPage).click();
        expect((await scriptedApp.response("notifications")).result).toEqual({
          granted: false,
        });
      }

      expect((await scriptedApp.response("sign-in")).result).toBeDefined();
      expect((await scriptedApp.response("attributes")).result).toBeDefined();
      await authorizeScreens.expectShown(authPage, [
        "sign-in methods",
        "account picker",
        "email prompt",
        "attributes",
        ...(isAskedForNotifications ? (["notifications"] as const) : []),
        "redirect",
      ]);
    });
  }
});

test.describe("1-click sign-ins", () => {
  test.use({
    identityConfig: {
      createIdentities: [{ name: "Test 1" }, { name: "Test 2" }],
    },
    openIdConfig: {
      createUsers: [
        {
          port: DEFAULT_OPENID_PORT,
          claims: { name: "John Doe", email: "john.doe@example.com" },
        },
        {
          port: SSO_OPENID_PORT,
          claims: { name: "Jane Doe", email: "jane.doe@example.com" },
        },
        {
          port: DEFAULT_OPENID_PORT,
          claims: { name: "Mary Major", email: "mary.major@example.com" },
        },
      ],
    },
  });

  const flows: {
    name: string;
    query: (issuer: string) => Record<string, string>;
    userIndex: number;
    /** What shows on the way to the provider. */
    connectingScreens: AuthorizeScreenName[];
    /** The email address of the provider signed in with, shared without asking. */
    ownEmailKey: (issuer: string) => string;
  }[] = [
    {
      name: "OpenID",
      query: (issuer) => ({ openid: issuer }),
      userIndex: 0,
      connectingScreens: [],
      ownEmailKey: (issuer) => `openid:${issuer}:email`,
    },
    {
      name: "SSO",
      query: () => ({ sso: SSO_DISCOVERY_DOMAIN }),
      userIndex: 1,
      connectingScreens: ["SSO connecting"],
      ownEmailKey: () => `sso:${SSO_DISCOVERY_DOMAIN}:email`,
    },
  ];
  for (const {
    name,
    query,
    userIndex,
    connectingScreens,
    ownEmailKey,
  } of flows) {
    test(`holds each question of a 1-click ${name} sign-in until the next is ready`, async ({
      openIdUsers,
      signInWithOpenId,
      scriptedApp,
      authorizeScreens,
      holdCanisterCalls,
    }) => {
      const user = openIdUsers[userIndex];
      const minting = await holdCanisterCalls("prepare_account_delegation");
      const authPage = await scriptedApp.open(
        [signInRequest(), attributesRequest(["email"]), notificationsRequest()],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );

      await authPage
        .getByRole("button", { name: "Continue", exact: true })
        .click();
      await minting.waitForCall();
      await authorizeScreens.expectHeld(authPage);
      minting.release();
      await declineNotificationsButton(authPage).click();

      await scriptedApp.response("sign-in");
      await scriptedApp.response("notifications");
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "attributes",
        "notifications",
        "redirect",
      ]);
    });

    test(`does not hold a 1-click ${name} question for details shared by themselves`, async ({
      openIdUsers,
      signInWithOpenId,
      scriptedApp,
      authorizeScreens,
      holdCanisterCalls,
    }) => {
      const user = openIdUsers[userIndex];
      const authPage = await scriptedApp.open(
        [
          signInRequest(),
          attributesRequest(["email"], "asked"),
          attributesRequest([ownEmailKey(user.issuer.url)], "shared"),
        ],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );
      const continueButton = authPage.getByRole("button", {
        name: "Continue",
        exact: true,
      });
      await expect(continueButton).toBeEnabled();
      await scriptedApp.expectUnanswered("shared");

      const sharing = await holdCanisterCalls("prepare_icrc3_attributes");
      await continueButton.click();
      await sharing.waitForCall();
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "attributes",
        "redirect",
      ]);
      sharing.release();

      expect((await scriptedApp.response("asked")).result).toBeDefined();
      expect((await scriptedApp.response("shared")).result).toBeDefined();
    });

    test(`asks a 1-click ${name} user only for details the sign-in does not share by itself`, async ({
      openIdUsers,
      signInWithOpenId,
      attributeConsentView,
      scriptedApp,
      authorizeScreens,
    }) => {
      const user = openIdUsers[userIndex];
      const authPage = await scriptedApp.open(
        [
          signInRequest(),
          attributesRequest([ownEmailKey(user.issuer.url), "name"]),
        ],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );
      const consent = attributeConsentView(authPage);
      await expect(consent.row("Name:")).toBeVisible();
      await expect(consent.rows).toHaveCount(1);

      await consent.uncheckRow("Name:");
      await consent.continue();

      const sharedDetails = await scriptedApp.sharedDetails();
      expect(sharedDetails).toContain(user.claims.email);
      expect(sharedDetails).not.toContain(user.claims.name);
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "attributes",
        "redirect",
      ]);
    });

    test(`signs a 1-click ${name} app in as the identity switched to on its question`, async ({
      openIdUsers,
      signInWithOpenId,
      identities,
      signInWithIdentity,
      scriptedApp,
      authorizeScreens,
    }) => {
      const user = openIdUsers[userIndex];
      // The window has an identity switcher only where an identity was used before.
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      );
      const authPage = await scriptedApp.open(
        [
          signInRequest(),
          attributesRequest([ownEmailKey(user.issuer.url)]),
          notificationsRequest(),
        ],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );
      await expect(declineNotificationsButton(authPage)).toBeEnabled();
      await scriptedApp.expectUnanswered("sign-in");
      await scriptedApp.expectUnanswered("attributes");

      await signInWithIdentity(authPage, identities[0].identityNumber);
      await expect(switchIdentityButton(authPage)).toContainText(
        identities[0].name,
      );
      await declineNotificationsButton(authPage).click();

      const publicKey = await scriptedApp.signedInPublicKey();
      expect(await scriptedApp.sharedDetails()).not.toContain(
        user.claims.email,
      );
      expect((await scriptedApp.response("notifications")).result).toEqual({
        granted: false,
      });
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "notifications",
        "redirect",
      ]);
      await authPage.close();
      expect(publicKey).toBe(
        await scriptedApp.publicKeyFor(
          continueAs(identities[0].identityNumber, signInWithIdentity),
        ),
      );
    });

    test(`signs a 1-click ${name} app in with the hinted account`, async ({
      context,
      openIdUsers,
      signInWithOpenId,
      signUpWithOpenIdPopup,
      openSsoPopup,
      scriptedApp,
      authorizeScreens,
    }) => {
      const user = openIdUsers[userIndex];
      const hint = await scriptedApp.hintFor(async (page) => {
        await signUpWithOpenIdPopup(
          page,
          async () => {
            if (name === "SSO") {
              await openSsoPopup(page, SSO_DISCOVERY_DOMAIN, "signin");
              return;
            }
            await page.getByRole("button", { name: user.issuer.name }).click();
          },
          user.id,
        );
        await new AuthorizePage(page).addAccount("Work account");
        await page
          .getByRole("button", { name: "Continue", exact: true })
          .click();
      });
      const workPublicKey = await scriptedApp.signedInPublicKey();
      await context.clearCookies();

      const authPage = await scriptedApp.open([signInRequest()], {
        query: { ...query(user.issuer.url), hint },
        signInAtProvider: (page) => signInWithOpenId(page, user.id),
      });

      expect(await scriptedApp.signedInPublicKey()).toBe(workPublicKey);
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
      ]);
    });

    test(`answers a 1-click ${name} app that only asks for details`, async ({
      openIdUsers,
      signInWithOpenId,
      scriptedApp,
      authorizeScreens,
    }) => {
      const user = openIdUsers[userIndex];
      const authPage = await scriptedApp.open(
        [attributesRequest([ownEmailKey(user.issuer.url)])],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );

      expect(await scriptedApp.sharedDetails()).toContain(user.claims.email);
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
      ]);
    });

    test(`asks for details after a canceled 1-click ${name} sign-in`, async ({
      openIdUsers,
      cancelOpenIdSignIn,
      identities,
      signInWithIdentity,
      scriptedApp,
      authorizeScreens,
    }) => {
      const authPage = await scriptedApp.open(
        [signInRequest(), attributesRequest(["email"])],
        {
          query: query(openIdUsers[userIndex].issuer.url),
          signInAtProvider: cancelOpenIdSignIn,
        },
      );
      await continueAs(
        identities[0].identityNumber,
        signInWithIdentity,
      )(authPage);
      await skipEmailButton(authPage).click();

      expect((await scriptedApp.response("sign-in")).result).toBeDefined();
      expect((await scriptedApp.response("attributes")).result).toBeDefined();
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "sign-in methods",
        "account picker",
        "email prompt",
        "redirect",
      ]);
    });

    test(`keeps the question of a 1-click ${name} sign-in when another identity is managed`, async ({
      openIdUsers,
      signInWithOpenId,
      identities,
      signInWithIdentity,
      addAuthenticatorForIdentity,
      scriptedApp,
      authorizeScreens,
      holdCanisterCalls,
    }) => {
      const user = openIdUsers[userIndex];
      const managedPublicKey = await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      );
      const authPage = await scriptedApp.open(
        [signInRequest(), attributesRequest(["email"])],
        {
          query: query(user.issuer.url),
          signInAtProvider: (page) => signInWithOpenId(page, user.id),
        },
      );
      const continueButton = authPage.getByRole("button", {
        name: "Continue",
        exact: true,
      });
      await expect(continueButton).toBeEnabled();

      await addAuthenticatorForIdentity(authPage, identities[1].identityNumber);
      const attributeReads = await holdCanisterCalls(
        "list_available_attributes",
      );
      await switchIdentityButton(authPage).click();
      await authPage
        .getByRole("button", { name: "Manage your Internet Identity" })
        .click();
      await attributeReads.waitForCall();
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "attributes",
        "attributes loading",
      ]);
      attributeReads.release();
      const managePagePromise = authPage.context().waitForEvent("page");
      await authPage.getByRole("button", { name: "Open manage" }).click();
      const managePage = await managePagePromise;
      // On its sign-in page where it loaded too late to take over the sign-in.
      await expect(
        managePage.getByText(identities[1].name).first(),
      ).toBeVisible();
      await managePage.close();
      await scriptedApp.expectUnanswered("sign-in");
      await continueButton.click();

      expect(await scriptedApp.signedInPublicKey()).not.toBe(managedPublicKey);
      expect(await scriptedApp.sharedDetails()).toContain(user.claims.email);
      await authorizeScreens.expectShown(authPage, [
        ...connectingScreens,
        "redirect",
        "attributes",
        "attributes loading",
        "attributes",
        "redirect",
      ]);
    });
  }

  test("answers a silent 1-click SSO app that only asks for details", async ({
    openIdUsers,
    signInWithOpenId,
    scriptedApp,
    authorizeScreens,
  }) => {
    const user = openIdUsers[1];
    const authPage = await scriptedApp.open(
      [attributesRequest([`sso:${SSO_DISCOVERY_DOMAIN}:email`])],
      {
        query: { sso: SSO_DISCOVERY_DOMAIN, prompt: "none" },
        signInAtProvider: (page) => signInWithOpenId(page, user.id),
      },
    );

    expect(await scriptedApp.sharedDetails()).toContain(user.claims.email);
    await authorizeScreens.expectShown(authPage, [
      "SSO connecting",
      "redirect",
    ]);
  });

  test("offers other identities after a canceled 1-click sign-in", async ({
    openIdUsers,
    cancelOpenIdSignIn,
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([signInRequest()], {
      query: { openid: openIdUsers[0].issuer.url },
      signInAtProvider: cancelOpenIdSignIn,
    });
    await signInWithIdentity(authPage, identities[0].identityNumber);

    const switchIdentity = authPage.getByRole("button", {
      name: "Switch identity",
    });
    await expect(switchIdentity).toContainText(identities[0].name);
    await switchIdentity.click();
    await expect(
      authPage.getByRole("button", { name: "Add identity" }),
    ).toBeVisible();
    await authorizeScreens.expectShown(authPage, [
      "redirect",
      "sign-in methods",
      "account picker",
    ]);
  });

  test("continues on the regular screens after a failed 1-click sign-in", async ({
    openIdUsers,
    signInWithOpenId,
    signUpWithOpenIdPopup,
    attributeConsentView,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const [user] = openIdUsers;
    const signingIn = await holdCanisterCalls("openid_prepare_delegation");
    const authPage = await scriptedApp.open(
      [signInRequest(), attributesRequest([`openid:${user.issuer.url}:email`])],
      {
        query: { openid: user.issuer.url },
        signInAtProvider: (page) => signInWithOpenId(page, user.id),
      },
    );
    await signingIn.waitForCall();
    signingIn.refuse();
    const providerButton = authPage.getByRole("button", {
      name: user.issuer.name,
    });
    await expect(providerButton).toBeVisible({ timeout: 15_000 });
    signingIn.passLaterCalls();

    await authPage.context().clearCookies();
    await signUpWithOpenIdPopup(
      authPage,
      () => providerButton.click(),
      user.id,
    );
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    const consent = attributeConsentView(authPage);
    await consent.waitForVisible();
    await consent.continue();

    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await authorizeScreens.expectShown(authPage, [
      "redirect",
      "sign-in methods",
      "account picker",
      "attributes",
      "redirect",
    ]);
  });
});

test.describe("requests that fail", () => {
  test("shows the error instead of the held screen", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const minting = await holdCanisterCalls("prepare_account_delegation");
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await skipEmailButton(authPage).click();
    await minting.waitForCall();
    minting.refuse();

    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "error",
    ]);
  });

  test("does not sign in when the details the user shares can't be signed", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(skipEmailButton(authPage)).toBeEnabled();
    const signingCalls = await holdCanisterCalls("prepare_icrc3_attributes");
    await skipEmailButton(authPage).click();
    await declineNotificationsButton(authPage).click();
    await signingCalls.waitForCall();
    signingCalls.refuse();

    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "notifications",
      "redirect",
      "error",
    ]);
    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("attributes");
    await scriptedApp.expectUnanswered("notifications");
  });
});

test.describe("switching identity", () => {
  test.use({
    identityConfig: {
      createIdentities: [
        { name: "Test 1" },
        { name: "Test 2" },
        { name: "Test 3" },
      ],
    },
  });

  test("asks about attributes again without leaving the earlier identity's question up", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(skipEmailButton(authPage)).toBeEnabled();

    const switching = await holdCanisterCalls("get_default_account");
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await switching.waitForCall();
    await expect(authPage.getByLabel("Loading permissions")).toBeVisible();
    await expect(skipEmailButton(authPage)).toBeHidden();
    switching.release();
    await skipEmailButton(authPage).click();

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await scriptedApp.response("sign-in");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "attributes loading",
      "email prompt",
      "redirect",
    ]);
  });

  test("asks about notifications again and takes no answer for the earlier identity", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      notificationsRequest(),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(declineNotificationsButton(authPage)).toBeEnabled();

    const reading = await holdCanisterCalls("notification_consent_granted");
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await reading.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    reading.release();
    await declineNotificationsButton(authPage).click();

    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "notifications",
      "redirect",
    ]);
  });

  test("shows an error when the account switched to on the attributes question can't be read", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(skipEmailButton(authPage)).toBeEnabled();

    const accountReads = await holdCanisterCalls("get_default_account");
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await accountReads.waitForCall();
    accountReads.refuse();

    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "attributes loading",
      "error",
    ]);
    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("attributes");
  });

  test("asks an identity switched back to only once it is authorized again", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await expect(skipEmailButton(authPage)).toBeEnabled();

    const earlierAttributesRead = await holdCanisterCalls(
      "list_available_attributes",
    );
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await earlierAttributesRead.waitForCall();
    earlierAttributesRead.passLaterCalls();
    const accountReads = await holdCanisterCalls("get_default_account");
    await signInWithIdentity(authPage, identities[2].identityNumber);
    await accountReads.waitForCall();
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(
      authPage.getByRole("button", { name: "Switch identity" }),
    ).toContainText(identities[1].name);
    earlierAttributesRead.release();
    await earlierAttributesRead.waitForAnswer();
    await scriptedApp.send([standardsRequest()]);
    await scriptedApp.response("standards");
    await expect(skipEmailButton(authPage)).toBeHidden();
    accountReads.release();
    await skipEmailButton(authPage).click();

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    expect((await scriptedApp.response("sign-in")).result).toBeDefined();
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "email prompt",
      "attributes loading",
      "email prompt",
      "redirect",
    ]);
  });
});

test.describe("an app that hints at its user", () => {
  test.use({
    identityConfig: {
      createIdentities: [{ name: "Hinted" }, { name: "Last used" }],
    },
    openIdConfig: {
      createUsers: [
        { claims: { name: "John Doe" } },
        { claims: { name: "Mary Major" } },
      ],
    },
  });

  let hint: string;
  let hintedPublicKey: string;
  let lastUsedPublicKey: string;

  test.beforeEach(async ({ identities, signInWithIdentity, scriptedApp }) => {
    hint = await scriptedApp.hintFor(
      continueAs(identities[0].identityNumber, signInWithIdentity),
    );
    hintedPublicKey = await scriptedApp.signedInPublicKey();
    await scriptedApp.hintFor(
      continueAs(identities[1].identityNumber, signInWithIdentity),
    );
    lastUsedPublicKey = await scriptedApp.signedInPublicKey();
  });

  test("signs in as the identity the user picks instead of the hinted one", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open(
      [signInRequest(), notificationsRequest()],
      { query: { hint } },
    );
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[0].name,
    );
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await declineNotificationsButton(authPage).click();

    expect(await scriptedApp.signedInPublicKey()).toBe(lastUsedPublicKey);
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "notifications",
      "redirect",
    ]);
  });

  test.describe("with an account that is not the default one", () => {
    let workHint: string;
    let workPublicKey: string;

    test.beforeEach(async ({ identities, signInWithIdentity, scriptedApp }) => {
      workHint = await scriptedApp.hintFor(async (authPage) => {
        await signInWithIdentity(authPage, identities[0].identityNumber);
        await new AuthorizePage(authPage).addAccount("Work account");
        await authPage
          .getByRole("button", { name: "Continue", exact: true })
          .click();
      });
      workPublicKey = await scriptedApp.signedInPublicKey();
      expect(workPublicKey).not.toBe(hintedPublicKey);
    });

    test("signs in with the hinted account without showing the accounts", async ({
      identities,
      addAuthenticatorForIdentity,
      scriptedApp,
      authorizeScreens,
    }) => {
      const authPage = await scriptedApp.open([signInRequest()], {
        query: { hint: workHint },
      });
      await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
      await authPage
        .getByRole("switch", { name: "Show all options" })
        .setChecked(false);
      await authPage
        .getByRole("button", { name: "Continue", exact: true })
        .click();

      expect(await scriptedApp.signedInPublicKey()).toBe(workPublicKey);
      await authorizeScreens.expectShown(authPage, [
        "account picker",
        "redirect",
      ]);
    });

    for (const { account, isHinted, pickedAccount, isWorkAccount } of [
      {
        account: "the hinted account",
        isHinted: true,
        pickedAccount: undefined,
        isWorkAccount: true,
      },
      {
        account: "the account the user picked",
        isHinted: true,
        pickedAccount: /^My /,
        isWorkAccount: false,
      },
      {
        account: "the account the user picked without a hint",
        isHinted: false,
        pickedAccount: "Work account",
        isWorkAccount: true,
      },
    ]) {
      test(`signs in with ${account} after a switch to another identity and back`, async ({
        identities,
        signInWithIdentity,
        scriptedApp,
        authorizeScreens,
      }) => {
        const authPage = await scriptedApp.open(
          [signInRequest(), notificationsRequest()],
          { query: isHinted ? { hint: workHint } : {} },
        );
        await signInWithIdentity(authPage, identities[0].identityNumber);
        await authPage
          .getByRole("switch", { name: "Show all options" })
          .setChecked(true);
        await expect(
          authPage.getByRole("radio", { name: "Work account" }),
        ).toBeChecked();
        if (pickedAccount !== undefined) {
          await authPage.getByRole("radio", { name: pickedAccount }).click();
        }
        await authPage
          .getByRole("button", { name: "Continue", exact: true })
          .click();
        await expect(declineNotificationsButton(authPage)).toBeEnabled();
        for (const { identityNumber, name } of [identities[1], identities[0]]) {
          await signInWithIdentity(authPage, identityNumber);
          await expect(switchIdentityButton(authPage)).toContainText(name);
          await expect(declineNotificationsButton(authPage)).toBeEnabled();
        }
        await declineNotificationsButton(authPage).click();

        expect(await scriptedApp.signedInPublicKey()).toBe(
          isWorkAccount ? workPublicKey : hintedPublicKey,
        );
        expect((await scriptedApp.response("notifications")).result).toEqual({
          granted: false,
        });
        await authorizeScreens.expectShown(authPage, [
          "account picker",
          "notifications",
          "redirect",
        ]);
      });
    }
  });

  test("asks only the hinted identity where the app does not ask for a sign-in", async ({
    context,
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    await showUpgradePanel(context);
    const upgradeButton = (page: Page) =>
      page.getByRole("button", { name: "Upgrade your identity" });
    const signInPage = await scriptedApp.open([signInRequest()], {
      query: { hint },
    });
    await expect(switchIdentityButton(signInPage)).toBeVisible();
    await expect(upgradeButton(signInPage)).toBeVisible();
    await signInPage.close();

    const authPage = await scriptedApp.open([notificationsRequest()], {
      query: { hint },
    });
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    const continueButton = authPage.getByRole("button", {
      name: "Continue",
      exact: true,
    });
    await expect(continueButton).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await expect(upgradeButton(authPage)).toBeHidden();
    await continueButton.click();
    const allowButton = authPage.getByRole("button", {
      name: "Allow",
      exact: true,
    });
    await expect(allowButton).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await allowButton.click();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: true,
    });
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "notifications",
      "redirect",
    ]);
    await authPage.close();

    // Allowed for the hinted identity, so there is nothing left to ask it.
    const nextAuthPage = await scriptedApp.open([notificationsRequest()], {
      query: { hint },
    });
    await addAuthenticatorForIdentity(
      nextAuthPage,
      identities[0].identityNumber,
    );
    await nextAuthPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: true,
    });
    await authorizeScreens.expectShown(nextAuthPage, [
      "account picker",
      "redirect",
    ]);
  });

  test("asks the identity the user picks at the provider instead of the hinted one @slow", async ({
    context,
    openIdUsers,
    continueAsNewOpenIdUser,
    signInWithOpenIdPopup,
    attributeConsentView,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const [hintedUser, otherUser] = openIdUsers;
    const workHint = await scriptedApp.hintFor(
      continueAsNewOpenIdUser(hintedUser, "Work account"),
    );
    await scriptedApp.hintFor(continueAsNewOpenIdUser(otherUser));

    const detailsPage = await scriptedApp.open([attributesRequest(["name"])], {
      query: { hint: workHint },
    });
    await expect(detailsPage.getByText("Stay signed in for")).toBeVisible();
    await expect(switchIdentityButton(detailsPage)).toBeHidden();
    await signInWithOpenIdPopup(
      detailsPage,
      () =>
        detailsPage
          .getByRole("button", { name: "Continue", exact: true })
          .click(),
      otherUser.id,
    );
    const consent = attributeConsentView(detailsPage);
    await expect(consent.row("Name:")).toBeVisible();
    await expect(switchIdentityButton(detailsPage)).toBeHidden();
    await consent.continue();
    const sharedDetails = await scriptedApp.sharedDetails();
    expect(sharedDetails).toContain(otherUser.claims.name);
    expect(sharedDetails).not.toContain(hintedUser.claims.name);
    await authorizeScreens.expectShown(detailsPage, [
      "account picker",
      "attributes",
      "redirect",
    ]);
    await detailsPage.close();
    await context.clearCookies();

    const authPage = await scriptedApp.open([notificationsRequest()], {
      query: { hint: workHint },
    });
    await expect(authPage.getByText("Stay signed in for")).toBeVisible();
    await expect(authPage.getByRole("radio")).toHaveCount(0);
    const allOptionsSwitch = authPage.getByRole("switch", {
      name: "Show all options",
    });
    await allOptionsSwitch.setChecked(false);
    const accountReads = await holdCanisterCalls("get_accounts");
    accountReads.refuse();
    // The accounts can't be read with what the browser kept, so the next press signs in.
    await allOptionsSwitch.click();
    await expect(allOptionsSwitch).not.toBeChecked({ timeout: 15_000 });
    accountReads.passLaterCalls();
    await signInWithOpenIdPopup(
      authPage,
      () => allOptionsSwitch.click(),
      otherUser.id,
    );
    await expect(authPage.getByRole("radio", { name: /^My / })).toBeChecked();
    await expect(authPage.getByRole("radio")).toHaveCount(1);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await declineNotificationsButton(authPage).click();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "notifications",
      "redirect",
    ]);
  });

  test("signs in with an account of the identity the user picks at the provider instead of the listed one @slow", async ({
    openIdUsers,
    continueAsNewOpenIdUser,
    signInWithOpenIdPopup,
    scriptedApp,
    authorizeScreens,
  }) => {
    test.slow();
    const [hintedUser, otherUser] = openIdUsers;
    const workHint = await scriptedApp.hintFor(
      continueAsNewOpenIdUser(hintedUser, "Work account"),
    );
    const otherPublicKey = await scriptedApp.publicKeyFor(
      continueAsNewOpenIdUser(otherUser),
    );

    const authPage = await scriptedApp.open([signInRequest()], {
      query: { hint: workHint },
    });
    await expect(
      authPage.getByRole("radio", { name: "Work account" }),
    ).toBeChecked();
    await signInWithOpenIdPopup(
      authPage,
      () =>
        authPage.getByRole("button", { name: "Continue", exact: true }).click(),
      otherUser.id,
    );

    expect(await scriptedApp.signedInPublicKey()).toBe(otherPublicKey);
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
    ]);
  });

  test("signs in with the account created for the identity the user picks at the provider @slow", async ({
    context,
    openIdUsers,
    addOpenIdIdentity,
    continueAsNewOpenIdUser,
    signInWithOpenIdPopup,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    test.slow();
    const [hintedUser, otherUser] = openIdUsers;
    // Continuing with all options shown remembers the primary account for this identity.
    const hint = await scriptedApp.hintFor(async (page) => {
      await addOpenIdIdentity(page, hintedUser);
      await page
        .getByRole("switch", { name: "Show all options" })
        .setChecked(true);
      await expect(page.getByRole("radio", { name: /^My / })).toBeChecked();
      await page.getByRole("button", { name: "Continue", exact: true }).click();
    });
    const otherHint = await scriptedApp.hintFor(
      continueAsNewOpenIdUser(otherUser),
    );

    const authPage = await scriptedApp.open([signInRequest()], {
      query: { hint },
    });
    const addAccountButton = authPage.getByRole("button", {
      name: "Add another account",
    });
    await addAccountButton.click();
    await authPage.getByLabel("Account name").fill("Travel account");
    await authPage
      .getByRole("checkbox", { name: "Set as default sign-in" })
      .check();
    const accountReads = await holdCanisterCalls("get_accounts");
    await signInWithOpenIdPopup(
      authPage,
      () => authPage.getByRole("button", { name: "Create account" }).click(),
      otherUser.id,
    );
    await accountReads.waitForCall();
    await new AuthorizePage(authPage).expectAccountDialogHeld(
      "Creating account...",
    );
    await expect(addAccountButton).toBeHidden();
    accountReads.release();
    await expect(authPage.getByRole("dialog")).toBeHidden({ timeout: 15_000 });

    const allOptionsSwitch = authPage.getByRole("switch", {
      name: "Show all options",
    });
    const travelAccount = authPage.getByRole("radio", {
      name: "Travel account",
    });
    await expect(travelAccount).toBeChecked({ timeout: 15_000 });
    await allOptionsSwitch.setChecked(false);
    await expect(travelAccount).toBeHidden();
    await allOptionsSwitch.setChecked(true);
    await expect(travelAccount).toBeChecked({ timeout: 15_000 });
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();

    const travelPrincipal = await scriptedApp.signedInPrincipal();
    expect(travelPrincipal).not.toBe(otherHint);
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
    ]);
    await authPage.close();
    await context.clearCookies();

    const laterPage = await scriptedApp.open([signInRequest()], {
      query: { hint: otherHint },
    });
    await laterPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await laterPage.getByRole("radio", { name: "Travel account" }).click();
    await signInWithOpenIdPopup(
      laterPage,
      () =>
        laterPage
          .getByRole("button", { name: "Continue", exact: true })
          .click(),
      otherUser.id,
    );
    expect(await scriptedApp.signedInPrincipal()).toBe(travelPrincipal);
  });

  test("offers other identities once a sign-in follows the question", async ({
    identities,
    addAuthenticatorForIdentity,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([notificationsRequest()], {
      query: { hint },
    });
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();

    await scriptedApp.send([signInRequest()]);
    await expect(switchIdentityButton(authPage)).toBeEnabled();
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await declineNotificationsButton(authPage).click();

    expect(await scriptedApp.signedInPublicKey()).toBe(lastUsedPublicKey);
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "notifications",
      "redirect",
    ]);
  });

  test("shows an error for details asked for an origin the app may not use", async ({
    allowAlternativeOrigins,
    scriptedApp,
    authorizeScreens,
  }) => {
    await allowAlternativeOrigins([]);
    const authPage = await scriptedApp.open([
      withDerivationOrigin(attributesRequest(["email"])),
    ]);

    await authorizeScreens.expectShown(authPage, ["error"]);
    await scriptedApp.expectUnanswered("attributes");
  });
});

test.describe("a question asked over a redirect after the sign-in", () => {
  test.use({
    identityConfig: {
      createIdentities: [{ name: "Test 1" }, { name: "Test 2" }],
    },
  });

  test("asks the identity that signed in, not the one used last", async ({
    identities,
    addAuthenticatorForIdentity,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.visit([signInRequest()]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await scriptedApp.returnFromVisit();
    const publicKey = await scriptedApp.signedInPublicKey();
    // Another window makes the other identity the one used last.
    expect(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    ).not.toBe(publicKey);

    await scriptedApp.visit([notificationsRequest()]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    const continueButton = authPage.getByRole("button", {
      name: "Continue",
      exact: true,
    });
    await expect(continueButton).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await continueButton.click();
    await expect(declineNotificationsButton(authPage)).toBeEnabled();
    await expect(switchIdentityButton(authPage)).toBeHidden();
    await declineNotificationsButton(authPage).click();

    await scriptedApp.returnFromVisit();
    expect((await scriptedApp.response("notifications")).result).toEqual({
      granted: false,
    });
    await authorizeScreens.expectShown(authPage, [
      "sign-in methods",
      "account picker",
      "redirect",
      "account picker",
      "notifications",
      "redirect",
    ]);
  });
});

test.describe("details shared as before", () => {
  test.use({
    identityConfig: {
      createIdentities: [{ name: "Test 1" }, { name: "Test 2" }],
    },
  });

  // Skipping the email prompt is a choice too, so the next request for an email has
  // nothing to ask.
  test.beforeEach(async ({ identities, signInWithIdentity, scriptedApp }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await continueAs(
      identities[0].identityNumber,
      signInWithIdentity,
    )(authPage);
    await skipEmailButton(authPage).click();
    await scriptedApp.response("sign-in");
    await scriptedApp.response("attributes");
    await authPage.close();
  });

  test("goes from the account picker to the next question without asking again", async ({
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const sharing = await holdCanisterCalls("prepare_icrc3_attributes");
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
      notificationsRequest(),
    ]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await sharing.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    sharing.release();
    await declineNotificationsButton(authPage).click();

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await scriptedApp.response("notifications");
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "notifications",
      "redirect",
    ]);
  });

  test("stays on the redirect for a request that comes later", async ({
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([signInRequest()]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await scriptedApp.response("sign-in");
    await scriptedApp.send([attributesRequest(["email"])]);

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
    ]);
  });

  test("goes from the held account picker to the error when the details can't be shared", async ({
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const sharing = await holdCanisterCalls("prepare_icrc3_attributes");
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await sharing.waitForCall();
    await authorizeScreens.expectHeld(authPage);
    sharing.refuse();

    await authorizeScreens.expectShown(authPage, ["account picker", "error"]);
    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("attributes");
  });

  test("goes from the redirect to the error when the shared details can't be signed", async ({
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const signing = await holdCanisterCalls("get_icrc3_attributes");
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await signing.waitForCall();
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
    ]);
    await authPage.clock.install();
    signing.refuse();
    // Signing is tried again for over half a minute before it counts as failed.
    await expect
      .poll(
        async () => {
          await authPage.clock.fastForward("00:08");
          return authPage
            .getByRole("heading", { name: "Attribute sharing failed" })
            .isVisible();
        },
        { intervals: [100], timeout: 20_000 },
      )
      .toBe(true);

    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "redirect",
      "error",
    ]);
    await scriptedApp.expectUnanswered("sign-in");
    await scriptedApp.expectUnanswered("attributes");
  });

  test("asks again when the user chooses to", async ({
    identities,
    addAuthenticatorForIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await new AuthorizePage(authPage).uncheckShareAsBefore();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await skipEmailButton(authPage).click();

    await scriptedApp.response("attributes");
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "email prompt",
      "redirect",
    ]);
  });

  test("asks the identity switched to when the user chose to be asked", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(
      authPage.getByRole("button", { name: "Switch identity" }),
    ).toContainText(identities[1].name);
    await new AuthorizePage(authPage).uncheckShareAsBefore();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(skipEmailButton(authPage)).toBeEnabled();

    await signInWithIdentity(authPage, identities[0].identityNumber);
    await expect(
      authPage.getByRole("button", { name: "Switch identity" }),
    ).toContainText(identities[0].name);
    await skipEmailButton(authPage).click();

    await scriptedApp.response("attributes");
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "email prompt",
      "attributes loading",
      "email prompt",
      "redirect",
    ]);
  });

  test("asks the identity switched to while the earlier one's details are read", async ({
    identities,
    signInWithIdentity,
    scriptedApp,
    authorizeScreens,
    holdCanisterCalls,
  }) => {
    const authPage = await scriptedApp.open([
      signInRequest(),
      attributesRequest(["email"]),
    ]);
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(switchIdentityButton(authPage)).toContainText(
      identities[1].name,
    );
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
    await expect(skipEmailButton(authPage)).toBeEnabled();

    const sharing = await holdCanisterCalls("prepare_icrc3_attributes");
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await sharing.waitForCall();
    sharing.passLaterCalls();
    await signInWithIdentity(authPage, identities[1].identityNumber);
    await expect(skipEmailButton(authPage)).toBeEnabled();
    sharing.release();
    await skipEmailButton(authPage).click();

    expect((await scriptedApp.response("attributes")).result).toBeDefined();
    const publicKey = await scriptedApp.signedInPublicKey();
    await authorizeScreens.expectShown(authPage, [
      "account picker",
      "email prompt",
      "attributes loading",
      "email prompt",
      "redirect",
    ]);
    await authPage.close();
    expect(publicKey).toBe(
      await scriptedApp.publicKeyFor(
        continueAs(identities[1].identityNumber, signInWithIdentity),
      ),
    );
  });
});
