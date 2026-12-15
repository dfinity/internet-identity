import { expect } from "@playwright/test";
import { test } from "../../fixtures";
import { TEST_APP_CANONICAL_URL, TEST_APP_URL } from "../../utils";
import { continueAs } from "./app-sessions/helpers";

test.describe("A derivation origin the app declares", () => {
  test("is derived from when the app sends none", async ({
    testApp,
    identities,
    signInWithIdentity,
  }) => {
    const signIn = continueAs(identities[0].identityNumber, signInWithIdentity);
    await testApp.visit();
    await testApp.declareAlternativeOrigins([TEST_APP_URL]);

    await testApp.open({ derivationOrigin: TEST_APP_CANONICAL_URL });
    await testApp.signIn(signIn);
    const canonicalAccount = await testApp.accountPrincipal();
    await testApp.signOut();
    await testApp.expectSignedOut();

    await testApp.declareDerivationOrigin(TEST_APP_CANONICAL_URL);
    await testApp.open();
    await testApp.signIn(signIn);

    await testApp.expectAccount(canonicalAccount);
  });

  test("gives way to a derivation origin the app sends", async ({
    testApp,
    identities,
    signInWithIdentity,
  }) => {
    const signIn = continueAs(identities[0].identityNumber, signInWithIdentity);
    await testApp.visit();
    await testApp.declareAlternativeOrigins([TEST_APP_URL]);

    await testApp.open({ derivationOrigin: TEST_APP_CANONICAL_URL });
    await testApp.signIn(signIn);
    const canonicalAccount = await testApp.accountPrincipal();
    await testApp.signOut();
    await testApp.expectSignedOut();

    await testApp.declareDerivationOrigin(TEST_APP_CANONICAL_URL);
    await testApp.open({ derivationOrigin: TEST_APP_URL });
    await testApp.signIn(signIn);

    await testApp.expectAccountOtherThan(canonicalAccount);
  });

  test("is refused when it does not list the app", async ({ testApp }) => {
    await testApp.visit();
    await testApp.declareAlternativeOrigins([]);
    await testApp.declareDerivationOrigin(TEST_APP_CANONICAL_URL);
    await testApp.open();

    await testApp.abandonSignIn(async (authPage) => {
      await expect(authPage.getByText("Unverified origin")).toBeVisible();
    });
  });
});
