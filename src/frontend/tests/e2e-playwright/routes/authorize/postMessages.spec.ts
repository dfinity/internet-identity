import { expect } from "@playwright/test";
import { test } from "../../fixtures";
import {
  getMessageText,
  holdUpdateCalls,
  II_URL,
  openIiTab,
  openTestAppWithII,
  waitForNthMessage,
} from "../../utils";

test("Authorize ready message should be sent immediately", async ({ page }) => {
  await openTestAppWithII(page);
  const iiPage = await openIiTab(page);
  await waitForNthMessage(page, 1);
  const messageText = await getMessageText(page, 1);
  expect(messageText).toContain("authorize-ready");
  await iiPage.close();
});

test("Should allow valid message", async ({
  page,
  identities,
  signInWithIdentity,
}) => {
  await openTestAppWithII(page);
  const iiPage = await openIiTab(page);

  // Wait for authorize-ready message, then send valid message
  await waitForNthMessage(page, 1); // message 1: authorize-ready
  await page.locator("#validMessageBtn").click(); // message 2: authorize-client

  // Complete authentication in II popup
  await signInWithIdentity(iiPage, identities[0].identityNumber);
  await iiPage.getByRole("button", { name: "Continue", exact: true }).click();

  // Wait for success notification in II
  await iiPage
    .getByRole("heading", { name: "Authentication successful" })
    .waitFor({ timeout: 15_000 });

  // Setup the listener because clicking closes the page immediately
  // and we might not add the listener on time.
  const closePromise = iiPage.waitForEvent("close");
  await iiPage.getByRole("button", { name: "Return to app" }).click();
  await closePromise;

  // Verify success message and expiration in test app
  await waitForNthMessage(page, 3); // message 3: authorize-success
  const successMessage = await getMessageText(page, 3);
  expect(successMessage).toContain("authorize-client-success");

  // Wait for principal to be populated (indicating successful authentication)
  await expect(page.locator("#principal")).not.toBeEmpty();
});

test("Should show error for invalid message", async ({ page }) => {
  await openTestAppWithII(page);
  const iiPage = await openIiTab(page);

  // Wait for authorize-ready message, then send invalid data
  await waitForNthMessage(page, 1); // message 1: authorize-ready
  await page.locator("#invalidDataBtn").click(); // Send invalid post message

  // Check for specific error message in II popup
  await expect(
    iiPage.getByRole("heading", { name: "Unable to connect" }),
  ).toBeVisible({ timeout: 15000 });

  // Setup the listener because clicking closes the page immediately
  // and we might not add the listener on time.
  const closePromise = iiPage.waitForEvent("close");
  await iiPage.getByRole("button", { name: "Return to app" }).click();
  await closePromise;
});

test("Should show error after not receiving message for 10 seconds", async ({
  page,
}) => {
  await openTestAppWithII(page);
  const iiPage = await openIiTab(page);

  await new Promise((resolve) => setTimeout(resolve, 10_000));

  // Check for specific error message in II popup
  await expect(
    iiPage.getByRole("heading", { name: "Unable to connect" }),
  ).toBeVisible();

  // Setup the listener because clicking closes the page immediately
  // and we might not add the listener on time.
  const closePromise = iiPage.waitForEvent("close");
  await iiPage.getByRole("button", { name: "Return to app" }).click();
  await closePromise;
});

test("Should show error after manually navigating to authorize url", async ({
  page,
}) => {
  await page.goto(II_URL + "#authorize");

  // Check for specific error message in II popup
  await expect(
    page.getByRole("heading", { name: "Unable to connect" }),
  ).toBeVisible({ timeout: 15000 });
});

test("Should keep showing that the connection closed when the sign-in under way fails after it", async ({
  testApp,
  identities,
  signInWithIdentity,
}) => {
  await testApp.open();
  let releaseUpdateCalls = () => {};
  const authPage = await testApp.closeDuringSignIn(async (authPage) => {
    await signInWithIdentity(authPage, identities[0].identityNumber);
    const continueButton = authPage.getByRole("button", {
      name: "Continue",
      exact: true,
    });
    await expect(continueButton).toBeEnabled({ timeout: 15_000 });
    releaseUpdateCalls = await holdUpdateCalls(authPage);
    const updateCall = authPage.waitForRequest("**/api/*/canister/*/call");
    await continueButton.click();
    await updateCall;
  });
  const connectionClosed = authPage.getByRole("heading", {
    name: "Connection closed",
  });
  await expect(connectionClosed).toBeVisible({ timeout: 15_000 });

  const failedAnswer = authPage.waitForEvent("console", {
    predicate: (message) =>
      message.text().includes("Post message channel is closed"),
    timeout: 20_000,
  });
  releaseUpdateCalls();
  await failedAnswer;

  await expect(connectionClosed).toBeVisible();
});
