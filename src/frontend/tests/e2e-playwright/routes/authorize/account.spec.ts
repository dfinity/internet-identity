import { expect } from "@playwright/test";
import { test } from "../../fixtures";
import { AuthorizePage } from "../../fixtures/authorize";
import { authorize } from "../../utils";

test("Create another account and authorize with primary", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const principal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Add another account" }).click();
    await authPage.getByLabel("Account name").fill("Work account");
    await authPage.getByRole("button", { name: "Create account" }).click();
    await authPage.getByRole("radio", { name: "My Test Dapp account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(principal).toEqual(primaryPrincipal);
});

test("Create another account and authorize with it", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const principal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Add another account" }).click();
    await authPage.getByLabel("Account name").fill("Social account");
    await authPage.getByRole("button", { name: "Create account" }).click();
    await authPage.getByRole("radio", { name: "Social account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(principal).not.toEqual(primaryPrincipal);
});

test("Create another account, make it default and authorize with it", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
  holdCanisterCalls,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const principal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Add another account" }).click();
    await authPage.getByLabel("Account name").fill("Test account");
    await authPage
      .getByRole("checkbox", { name: "Set as default sign-in" })
      .setChecked(true);
    const defaultAccountCalls = await holdCanisterCalls("set_default_account");
    await authPage.getByRole("button", { name: "Create account" }).click();
    await defaultAccountCalls.waitForCall();
    await authPage
      .getByRole("dialog")
      .getByRole("button", { name: "Close" })
      .click();
    // The accounts are read again while the new one is made the default.
    const allOptionsSwitch = authPage.getByRole("switch", {
      name: "Show all options",
    });
    await allOptionsSwitch.setChecked(false);
    await allOptionsSwitch.setChecked(true);
    await expect(
      authPage.getByRole("radio", { name: "Test account" }),
    ).toBeVisible();
    defaultAccountCalls.release();
    await expect(
      authPage.getByRole("radio", { name: "Test account Default" }),
    ).toHaveCount(1, { timeout: 15_000 });
    await expect(authPage.getByRole("radio")).toHaveCount(2);
    await authPage.getByRole("radio", { name: "My Test Dapp account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const secondaryPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    // With all options off, Continue signs in with the default account,
    // which is now "Test account".
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(false);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(principal).toEqual(primaryPrincipal);
  expect(secondaryPrincipal).not.toEqual(primaryPrincipal);
});

test("Rename primary account and authorize with it", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const principal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await new AuthorizePage(authPage).addAccount("Work account", {
      isDefaultSignIn: true,
    });
    await authPage.getByRole("radio", { name: "My Test Dapp account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const renamedPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    // Chosen before in this browser, and not picked again here.
    await expect(
      authPage.getByRole("radio", { name: "My Test Dapp account" }),
    ).toBeChecked();
    await authPage
      .getByRole("button", { name: "Edit My Test Dapp account" })
      .click();
    await authPage.getByLabel("Account name").fill("Renamed account");
    await authPage.getByRole("button", { name: "Save changes" }).click();
    await expect(
      authPage.getByRole("radio", { name: "Renamed account" }),
    ).toBeChecked();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(principal).toEqual(primaryPrincipal);
  expect(renamedPrincipal).toEqual(primaryPrincipal);
});

test("Rename secondary account and authorize with it", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const principal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Add another account" }).click();
    await authPage.getByLabel("Account name").fill("Test account");
    await authPage.getByRole("button", { name: "Create account" }).click();
    await authPage.getByRole("radio", { name: "My Test Dapp account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const secondaryPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Edit Test account" }).click();
    await authPage.getByLabel("Account name").fill("Renamed account");
    await authPage.getByRole("button", { name: "Save changes" }).click();
    await authPage.getByRole("radio", { name: "Renamed account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(principal).toEqual(primaryPrincipal);
  expect(secondaryPrincipal).not.toEqual(primaryPrincipal);
});

test("Can't create more than 5 accounts", async ({
  page,
  identities,
  signInWithIdentity,
}) => {
  await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    for (let i = 1; i <= 4; i++) {
      await authPage
        .getByRole("button", { name: "Add another account" })
        .click();
      await authPage.getByLabel("Account name").fill(`Additional account ${i}`);
      await authPage.getByRole("button", { name: "Create account" }).click();
    }
    await expect(
      authPage.getByRole("button", { name: "Add another account" }),
    ).toBeDisabled();
    // Authentication needs to complete in `authorize()` to pass the test
    await authPage.getByRole("radio", { name: "My Test Dapp account" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
});

test("All options start from the account and duration last chosen on this browser", async ({
  page,
  identities,
  addAuthenticatorForIdentity,
  signInWithIdentity,
}) => {
  const primaryPrincipal = await authorize(page, async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const workPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(true);
    await authPage.getByRole("button", { name: "Add another account" }).click();
    await authPage.getByLabel("Account name").fill("Work");
    await authPage.getByRole("button", { name: "Create account" }).click();
    await authPage.getByRole("radio", { name: "Work" }).click();
    await authPage.getByRole("button", { name: "30 days" }).click();
    await authPage.getByRole("menuitem", { name: "1 day" }).click();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const rememberedPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await expect(authPage.getByRole("radio", { name: "Work" })).toBeChecked();
    await expect(authPage.getByRole("button", { name: "1 day" })).toBeVisible();
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  const optionsOffPrincipal = await authorize(page, async (authPage) => {
    await addAuthenticatorForIdentity(authPage, identities[0].identityNumber);
    await authPage
      .getByRole("switch", { name: "Show all options" })
      .setChecked(false);
    await authPage
      .getByRole("button", { name: "Continue", exact: true })
      .click();
  });
  expect(workPrincipal).not.toEqual(primaryPrincipal);
  expect(rememberedPrincipal).toEqual(workPrincipal);
  expect(optionsOffPrincipal).toEqual(primaryPrincipal);
});
