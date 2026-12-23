import { test as base, type Request } from "@playwright/test";

/** Canister calls of one method, stopped before they leave the browser. */
export interface HeldCalls {
  /** Resolves once a call has been stopped, so the page is known to be waiting on it. */
  waitForCall: () => Promise<void>;
  /** Lets the stopped calls go, and every later one. */
  release: () => void;
  /** Refuses the stopped calls, and every later one, as a canister that is down. */
  refuse: () => void;
}

/** Whether `request` calls `method`: a call carries the method's name as text in its
 *  CBOR body. */
const isCallTo = (request: Request, method: string): boolean => {
  const body = request.postDataBuffer();
  // CBOR writes a text's length in front of it, which keeps a name from matching
  // the longer name it is the end of.
  const name = Buffer.from(method, "utf8");
  const header =
    name.length < 24
      ? Buffer.from([0x60 + name.length])
      : Buffer.from([0x78, name.length]);
  return body?.includes(Buffer.concat([header, name])) ?? false;
};

export const test = base.extend<{
  /**
   * Stops every call to `method` until the test releases it.
   *
   * What a screen does while the canister is working is otherwise a matter of how fast
   * the canister answers. Holding the call keeps the page in that state for as long as
   * the test looks at it.
   */
  holdCanisterCalls: (method: string) => Promise<HeldCalls>;
}>({
  holdCanisterCalls: async ({ context }, use) => {
    const releases: (() => void)[] = [];
    await use(async (method) => {
      let decide: (decision: "release" | "refuse") => void = () => {};
      const decided = new Promise<"release" | "refuse">((resolve) => {
        decide = resolve;
      });
      const release = () => decide("release");
      releases.push(release);
      let reportCall = () => {};
      const called = new Promise<void>((resolve) => {
        reportCall = resolve;
      });
      await context.route("**/api/**", async (route) => {
        if (isCallTo(route.request(), method)) {
          reportCall();
          if ((await decided) === "refuse") {
            await route.fulfill({ status: 400, body: "refused by the test" });
            return;
          }
        }
        await route.fallback();
      });
      return {
        waitForCall: () => called,
        release,
        refuse: () => decide("refuse"),
      };
    });
    releases.forEach((release) => release());
    await context.unrouteAll({ behavior: "ignoreErrors" });
  },
});
