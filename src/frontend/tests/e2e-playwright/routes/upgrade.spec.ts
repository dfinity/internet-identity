import { test } from "../fixtures";
import { expect } from "@playwright/test";
import {
  declineNotificationsButton,
  skipEmailButton,
} from "../fixtures/authorizeScreens";
import { armPushNotifications } from "../fixtures/notifications";
import {
  attributesRequest,
  notificationsRequest,
  signInRequest,
} from "../fixtures/scriptedApp";
import {
  addVirtualAuthenticator,
  authorize,
  removeVirtualAuthenticator,
  addCredentialToVirtualAuthenticator,
  createActorForCredential,
  createLegacyCredential,
  showUpgradePanel,
  swapToLegacyOnlyIdentity,
} from "../utils";

test("Can upgrade identity", async ({ page, identities }) => {
  const legacyCredential = await createLegacyCredential(page);

  const actor = await createActorForCredential(
    identities[0].host,
    identities[0].canisterId,
    identities[0].credentials[0],
  );
  await swapToLegacyOnlyIdentity(actor, identities[0], legacyCredential);

  await showUpgradePanel(page.context());

  // Verify identity can be upgraded multiple times via the dapp-driven
  // /authorize flow — the new canonical entry point for legacy users.
  for (let attempt = 0; attempt < 3; attempt++) {
    await authorize(page, async (authPage) => {
      const authenticatorId = await addVirtualAuthenticator(authPage);
      await addCredentialToVirtualAuthenticator(
        authPage,
        authenticatorId,
        legacyCredential,
      );

      // First attempt: the panel renders expanded with a primary
      // "Upgrade your identity" button. After the first success the
      // panel collapses (state persisted to `ii-guided-upgrade-collapsed`
      // in localStorage) and the entry becomes the secondary "Upgrade"
      // link in the collapsed header.
      const upgradeButton =
        attempt === 0
          ? authPage.getByRole("button", { name: "Upgrade your identity" })
          : authPage.getByRole("button", { name: "Upgrade", exact: true });
      await upgradeButton.click();

      const dialog = authPage.getByRole("dialog");
      await dialog
        .getByPlaceholder("Internet Identity number")
        .fill(identities[0].identityNumber.toString());
      await dialog.getByRole("button", { name: "Continue" }).click();

      // On subsequent attempts the identity is already migrated; the
      // wizard surfaces the "already upgraded" view with an explicit
      // "Upgrade again" CTA.
      if (attempt > 0) {
        await expect(
          dialog.getByRole("heading", { name: "Identity already upgraded" }),
        ).toBeVisible();
        await dialog.getByRole("button", { name: "Upgrade again" }).click();
      }

      // Complete the upgrade. The wizard creates a fresh passkey in the
      // authenticator and routes to the success view.
      await dialog.getByLabel("Identity name").fill(identities[0].name);
      await dialog.getByRole("button", { name: "Upgrade identity" }).click();

      // Cleanup the popup's authenticator before driving the success
      // view forward — the next iteration spins up a fresh authenticator
      // and re-attaches the legacy credential alone.
      await removeVirtualAuthenticator(authPage, authenticatorId);

      // The success view auto-redirects to the dapp after a 5s
      // countdown; clicking is faster and matches a real user.
      await authPage.getByRole("button", { name: /Go to the app/ }).click();
    });
  }
});

test("holds the upgraded screen until the app's question is ready", async ({
  page,
  identities,
  scriptedApp,
  authorizeScreens,
  holdCanisterCalls,
}) => {
  const legacyCredential = await createLegacyCredential(page);
  const [identity] = identities;
  const actor = await createActorForCredential(
    identity.host,
    identity.canisterId,
    identity.credentials[0],
  );
  await swapToLegacyOnlyIdentity(actor, identity, legacyCredential);
  await showUpgradePanel(page.context());

  const reading = await holdCanisterCalls("list_available_attributes");
  const authPage = await scriptedApp.open([
    signInRequest(),
    attributesRequest(["email"]),
  ]);
  const authenticatorId = await addVirtualAuthenticator(authPage);
  await addCredentialToVirtualAuthenticator(
    authPage,
    authenticatorId,
    legacyCredential,
  );
  await authPage.getByRole("button", { name: "Upgrade your identity" }).click();
  const dialog = authPage.getByRole("dialog");
  await dialog
    .getByPlaceholder("Internet Identity number")
    .fill(identity.identityNumber.toString());
  await dialog.getByRole("button", { name: "Continue" }).click();
  await dialog.getByLabel("Identity name").fill(identity.name);
  await dialog.getByRole("button", { name: "Upgrade identity" }).click();
  await authPage.getByRole("button", { name: /Go to the app/ }).click();

  await reading.waitForCall();
  await authorizeScreens.expectHeld(authPage);
  reading.release();
  await skipEmailButton(authPage).click();

  await scriptedApp.response("sign-in");
  await scriptedApp.response("attributes");
  await authorizeScreens.expectShown(authPage, [
    "sign-in methods",
    "identity upgraded",
    "email prompt",
    "redirect",
  ]);
});

test("offers the upgrade only until the user has continued to the app", async ({
  context,
  identities,
  signInWithIdentity,
  scriptedApp,
}) => {
  await armPushNotifications(context);
  await showUpgradePanel(context);
  const authPage = await scriptedApp.open([
    signInRequest(),
    attributesRequest(["email"]),
    notificationsRequest(),
  ]);
  const upgradeButton = authPage.getByRole("button", {
    name: "Upgrade your identity",
  });
  await signInWithIdentity(authPage, identities[0].identityNumber);
  const continueButton = authPage.getByRole("button", {
    name: "Continue",
    exact: true,
  });
  await expect(continueButton).toBeEnabled();
  await expect(upgradeButton).toBeVisible();
  await continueButton.click();

  await expect(skipEmailButton(authPage)).toBeEnabled();
  await expect(upgradeButton).toBeHidden();
  await skipEmailButton(authPage).click();
  await expect(declineNotificationsButton(authPage)).toBeEnabled();
  await expect(upgradeButton).toBeHidden();
  await declineNotificationsButton(authPage).click();

  expect((await scriptedApp.response("sign-in")).result).toBeDefined();
  await scriptedApp.response("attributes");
  await scriptedApp.response("notifications");
});
