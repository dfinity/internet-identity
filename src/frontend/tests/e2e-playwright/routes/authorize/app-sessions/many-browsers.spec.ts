import { expect, type BrowserContext } from "@playwright/test";
import { test } from "../../../fixtures";
import type { TestApp } from "../../../fixtures/testApp";
import { continueAs, listedBrowserRows, openSettings } from "./helpers";

/**
 * An identity keeps a bounded list of the browsers it is signed in from, so
 * signing in from one more than it holds has to drop one rather than refuse. This
 * is that boundary: the newest sign-in works, the list stays capped, and the
 * browser that was dropped loses its access.
 *
 * Runs CAP-6 of `docs/ongoing/session-test-scenarios.md`. The rest of that group
 * needs more apps than an identity keeps rows for, which is not something a
 * browser can reach.
 */
test.describe("using many apps and browsers", () => {
  test(
    "signing in from more browsers than the list holds drops the oldest",
    { tag: "@slow" },
    async ({ browser, openTestApp, identities, signInWithIdentity }) => {
      test.setTimeout(15 * 60 * 1000);
      // A context is a separate browser as far as the identity is concerned, so the
      // 20-entry cap is reachable without 20 machines.
      const CAP = 20;
      const authenticate = continueAs(
        identities[0].identityNumber,
        signInWithIdentity,
      );
      const browsers: { context: BrowserContext; app: TestApp }[] = [];

      // Closed in `finally`, so a sign-in that throws part way through does not
      // leave contexts open for the tests that follow.
      try {
        for (let index = 0; index < CAP + 2; index++) {
          const context = await browser.newContext({ ignoreHTTPSErrors: true });
          const app = openTestApp(await context.newPage());
          await app.open();
          await app.signIn(authenticate);
          browsers.push({ context, app });
        }

        // DEV-14: reaching the limit drops the least recently used rather than
        // refusing, so the newest sign-in worked and the list is capped.
        const settings = await openSettings(
          browsers[browsers.length - 1].context,
          identities[0].identityNumber,
          signInWithIdentity,
        );
        // Exactly the cap, and asserted on the locator so it retries: `<= CAP`
        // also passes for an empty list or one pruned too far, and reading
        // `.count()` once takes whatever the page happened to be showing.
        //
        // Rows rather than buttons, because the browser reading the list is one of
        // the ones kept and its own row offers nothing to press.
        await expect(listedBrowserRows(settings)).toHaveCount(CAP);
        await settings.close();

        // DEV-15: dropping an entry ends that browser's sessions.
        const oldest = browsers[0].app;
        await oldest.focus();
        await oldest.ageDelegation();
        await oldest.replaceDelegation();
        await oldest.expectSessionEnded();
      } finally {
        await Promise.allSettled(
          browsers.map(({ context }) => context.close()),
        );
      }
    },
  );
});
