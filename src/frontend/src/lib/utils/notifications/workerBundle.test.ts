import { describe, expect, it } from "vitest";
import { existsSync, readFileSync } from "node:fs";

/** One import of `$lib/globals` pulls lit-html in through the page's error template, and lit-html reads `document` at module scope, which a module worker has none of. */
const BUNDLE = ".svelte-kit/output/client/service-worker.js";

/** Outside CI the test is skipped where the build output is absent, since `npm run check` runs without one. CI runs the unit tests after the build, so a missing bundle fails the test there. */
const shouldTestBundle = existsSync(BUNDLE) || process.env.CI !== undefined;

describe.runIf(shouldTestBundle)("the built service worker", () => {
  it("pulls in nothing that reads the DOM while it loads", () => {
    const source = readFileSync(BUNDLE, "utf8");

    // lit-html's module scope does `const l = document, P = l.createTreeWalker(l, 129)`.
    expect(source).not.toContain("createTreeWalker");
  });
});
