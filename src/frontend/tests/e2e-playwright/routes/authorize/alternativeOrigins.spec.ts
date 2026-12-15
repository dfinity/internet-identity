import { expect } from "@playwright/test";
import {
  addVirtualAuthenticator,
  II_URL,
  NOT_TEST_APP_URL,
  serveDerivationOriginFile,
  TEST_APP_CANONICAL_URL,
  TEST_APP_URL,
  useLegacyProtocol,
} from "../../utils";
import { test } from "../../fixtures";

test("Should not issue delegation when alternative origins are empty", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);

  // Configure the test app
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");
  await page
    .locator("#newAlternativeOrigins")
    .fill('{"alternativeOrigins":[]}');
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    '{"alternativeOrigins":[]}',
    { timeout: 10000 },
  );

  // Set derivation origin
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Attempt to sign in
  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Verify error message is displayed in II
  await expect(authPage.getByText("Unverified origin")).toBeVisible();
});

test("Should not issue delegation when origin is missing from /.well-known/ii-alternative-origins", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);

  // Configure the test app
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");
  const alternativeOrigins = JSON.stringify({
    alternativeOrigins: [NOT_TEST_APP_URL],
  });
  await page.locator("#newAlternativeOrigins").fill(alternativeOrigins);
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    alternativeOrigins,
    { timeout: 10000 },
  );

  // Set derivation origin
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Attempt to sign in
  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Verify error message is displayed in II
  await expect(authPage.getByText("Unverified origin")).toBeVisible();
});

// Add a positive test case where alternative origins are properly configured
test("Should issue delegation when derivationOrigin is properly configured in /.well-known/ii-alternative-origins", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);

  // Configure the test app
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  const alternativeOrigins = JSON.stringify({
    alternativeOrigins: [TEST_APP_URL],
  });
  await page.locator("#hostUrl").fill("https://localhost:5173");
  await page.locator("#newAlternativeOrigins").fill(alternativeOrigins);
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    alternativeOrigins,
    { timeout: 10000 },
  );

  // Set derivation origin
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Attempt to sign in
  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Create a new identity in II
  await addVirtualAuthenticator(authPage);
  await authPage.getByRole("button", { name: "Create", exact: true }).click();
  await authPage.getByRole("button", { name: "Create with passkey" }).click();
  await authPage.getByLabel("Identity name").fill("John Doe");
  await authPage.getByRole("button", { name: "Create identity" }).click();
  await expect(
    authPage.getByRole("heading", { name: /^Continue to / }),
  ).toBeVisible();
  await authPage.getByRole("button", { name: "Continue", exact: true }).click();

  // Wait for II window to close
  await authPage.waitForEvent("close");

  // Verify successful authentication by checking for a principal
  const principal = await page.locator("#principal").textContent();
  expect(principal).toBeTruthy();
});

test("Should not issue delegation when /.well-known/ii-alternative-origins has too many entries", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);

  // Configure the test app
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");

  // Set up alternative origins with 101 entries (exceeding the 100 limit).
  // The requesting origin is one of them, so the only thing that can make
  // this sign-in fail is the entry limit itself.
  const tooManyOrigins = JSON.stringify({
    alternativeOrigins: [
      ...Array.from({ length: 100 }, (_, index) => `https://a${index}.com`),
      TEST_APP_URL,
    ],
  });

  await page.locator("#newAlternativeOrigins").fill(tooManyOrigins);
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(tooManyOrigins, {
    timeout: 10000,
  });

  // Set derivation origin
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Attempt to sign in
  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Verify error message is displayed in II
  await expect(authPage.getByText("Unverified origin")).toBeVisible();
});

test("Should not follow redirect returned by /.well-known/ii-alternative-origins", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);

  // Configure the test app
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");

  // Set up alternative origins that will return a redirect
  const redirectOrigins = JSON.stringify({
    alternativeOrigins: ["https://evil.com"],
  });

  await page.locator("#newAlternativeOrigins").fill(redirectOrigins);
  // Enable redirect mode to configure the test app to simulate a scenario where
  // alternative origins return a redirect. This is necessary to verify that the
  // system does not follow unverified redirects, ensuring security.
  await page.locator("#redirect").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    redirectOrigins,
    { timeout: 10000 },
  );

  // Set derivation origin
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Attempt to sign in
  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  // Verify error message is displayed in II (redirect should not be followed)
  await expect(authPage.getByText("Unverified origin")).toBeVisible();
});

test("Should issue the same principal to nice url and canonical url", async ({
  page,
  identities,
  signInWithIdentity,
}) => {
  // First authentication: Test app configured with canonical URL as derivation origin
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");

  // Configure alternative origins to include the nice URL
  const alternativeOrigins = JSON.stringify({
    alternativeOrigins: [TEST_APP_URL],
  });
  await page.locator("#newAlternativeOrigins").fill(alternativeOrigins);
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();

  // Wait for alternative origins to update
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    alternativeOrigins,
    { timeout: 10000 },
  );

  // Set derivation origin to canonical URL
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);

  // Authenticate and get the first principal
  const pagePromise1 = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage1 = await pagePromise1;

  // Sign in with identity
  await signInWithIdentity(authPage1, identities[0].identityNumber);
  await authPage1
    .getByRole("button", { name: "Continue", exact: true })
    .click();

  // Wait for II window to close
  await authPage1.waitForEvent("close");

  // Get the first principal
  await expect(page.locator("#principal")).not.toBeEmpty();
  const principal1 = await page.locator("#principal").textContent();
  expect(principal1).toBeTruthy();

  // Second authentication: Simulate nice URL scenario with same derivation origin
  // Clear the current session by reloading the page
  await page.reload();
  await page.goto(TEST_APP_CANONICAL_URL);
  await useLegacyProtocol(page);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");

  // Authenticate with the existing identity
  const pagePromise2 = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage2 = await pagePromise2;

  // Use existing identity and passkey
  await signInWithIdentity(authPage2, identities[0].identityNumber);
  await authPage2
    .getByRole("button", { name: "Continue", exact: true })
    .click();

  // Wait for II window to close
  await authPage2.waitForEvent("close");

  // Get the second principal
  await expect(page.locator("#principal")).not.toBeEmpty();
  const principal2 = await page.locator("#principal").textContent();
  expect(principal2).toBeTruthy();

  // Verify both principals are the same
  expect(principal1).toEqual(principal2);
});

test("Should derive from the origin an app declares in /.well-known/ii-derivation-origin", async ({
  page,
  identities,
  signInWithIdentity,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");
  const alternativeOrigins = JSON.stringify({
    alternativeOrigins: [TEST_APP_URL],
  });
  await page.locator("#newAlternativeOrigins").fill(alternativeOrigins);
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    alternativeOrigins,
    { timeout: 10000 },
  );

  // The principal of the app's own origin, before it declares anything.
  const ownOriginPagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const ownOriginAuthPage = await ownOriginPagePromise;
  await signInWithIdentity(ownOriginAuthPage, identities[0].identityNumber);
  await ownOriginAuthPage
    .getByRole("button", { name: "Continue", exact: true })
    .click();
  await ownOriginAuthPage.waitForEvent("close");
  await expect(page.locator("#principal")).not.toBeEmpty();
  const ownOriginPrincipal = await page.locator("#principal").textContent();

  // The principal of the canonical origin, sent as the derivation origin.
  await page.locator("#derivationOrigin").fill(TEST_APP_CANONICAL_URL);
  const sentPagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const sentAuthPage = await sentPagePromise;
  await signInWithIdentity(sentAuthPage, identities[0].identityNumber);
  await sentAuthPage
    .getByRole("button", { name: "Continue", exact: true })
    .click();
  await sentAuthPage.waitForEvent("close");
  await expect(page.locator("#principal")).not.toHaveText(
    ownOriginPrincipal ?? "",
  );
  const sentPrincipal = await page.locator("#principal").textContent();

  // The app sends no derivation origin and declares the canonical one instead.
  await serveDerivationOriginFile(
    page.context(),
    TEST_APP_URL,
    TEST_APP_CANONICAL_URL,
  );
  await page.reload();
  await useLegacyProtocol(page);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");
  const declaredPagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const declaredAuthPage = await declaredPagePromise;
  await signInWithIdentity(declaredAuthPage, identities[0].identityNumber);
  await declaredAuthPage
    .getByRole("button", { name: "Continue", exact: true })
    .click();
  await declaredAuthPage.waitForEvent("close");

  await expect(page.locator("#principal")).toHaveText(sentPrincipal ?? "");

  // An origin the app sends takes precedence over the one it declares.
  await page.locator("#derivationOrigin").fill(TEST_APP_URL);
  const overridePagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const overrideAuthPage = await overridePagePromise;
  await signInWithIdentity(overrideAuthPage, identities[0].identityNumber);
  await overrideAuthPage
    .getByRole("button", { name: "Continue", exact: true })
    .click();
  await overrideAuthPage.waitForEvent("close");

  await expect(page.locator("#principal")).toHaveText(ownOriginPrincipal ?? "");
});

test("Should not issue delegation when the declared derivation origin does not list the app", async ({
  page,
}) => {
  await page.goto(TEST_APP_URL);
  await useLegacyProtocol(page);
  await page.getByRole("textbox", { name: "Identity Provider" }).fill(II_URL);
  await page.locator("#hostUrl").fill("https://localhost:5173");
  await page
    .locator("#newAlternativeOrigins")
    .fill('{"alternativeOrigins":[]}');
  await page.locator("#certified").click();
  await page.locator("#updateNewAlternativeOrigins").click();
  await expect(page.locator("#alternativeOrigins")).toHaveText(
    '{"alternativeOrigins":[]}',
    { timeout: 10000 },
  );
  await serveDerivationOriginFile(
    page.context(),
    TEST_APP_URL,
    TEST_APP_CANONICAL_URL,
  );

  const pagePromise = page.context().waitForEvent("page");
  await page.getByRole("button", { name: "Sign In" }).click();
  const authPage = await pagePromise;

  await expect(authPage.getByText("Unverified origin")).toBeVisible();
});
