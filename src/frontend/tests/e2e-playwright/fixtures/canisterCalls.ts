import {
  test as base,
  type BrowserContext,
  type Request,
} from "@playwright/test";
import { TEST_APP_CANONICAL_URL } from "../utils";

/** Where Internet Identity reads which origins may use the test app's canister origin. */
const ALTERNATIVE_ORIGINS_URL = `${TEST_APP_CANONICAL_URL}/.well-known/ii-alternative-origins*`;

/** The calls to one canister method, which a test stops before they leave the browser. */
export interface HeldCalls {
  /** Resolves once a call has been stopped, so the page is known to be waiting on it. */
  waitForCall: () => Promise<void>;
  /** Lets every later call go, while the stopped ones stay stopped. */
  passLaterCalls: () => void;
  /** Resolves once the browser has the answer to the first stopped call. */
  waitForAnswer: () => Promise<void>;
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

/** Stops the requests to `url` that `isHeld` picks. */
const holdRequests = async (
  context: BrowserContext,
  url: string,
  isHeld: (request: Request) => boolean,
): Promise<HeldCalls> => {
  let decide: (decision: "release" | "refuse") => void = () => {};
  const decided = new Promise<"release" | "refuse">((resolve) => {
    decide = resolve;
  });
  let reportCall: (request: Request) => void = () => {};
  const called = new Promise<Request>((resolve) => {
    reportCall = resolve;
  });
  let isPassing = false;
  await context.route(url, async (route) => {
    const request = route.request();
    if (isPassing || !isHeld(request)) {
      await route.fallback();
      return;
    }
    reportCall(request);
    if ((await decided) === "refuse") {
      await route.fulfill({ status: 400, body: "refused by the test" });
    } else {
      await route.fallback();
    }
  });
  return {
    waitForCall: async () => {
      await called;
    },
    passLaterCalls: () => {
      isPassing = true;
    },
    waitForAnswer: async () => {
      const request = await called;
      const response = await request.response();
      await response?.finished();
    },
    release: () => decide("release"),
    refuse: () => decide("refuse"),
  };
};

export const test = base.extend<{
  /**
   * Stops every call to `method` until the test releases it.
   *
   * What a screen does while the canister is working is otherwise a matter of how fast
   * the canister answers. Holding the call keeps the page in that state for as long as
   * the test looks at it. The calls are those of the test's own `context`, or of
   * `otherContext`, such as an app on the Home Screen.
   */
  holdCanisterCalls: (
    method: string,
    otherContext?: BrowserContext,
  ) => Promise<HeldCalls>;
  /** Lets exactly `origins` use the test app's canister origin as their derivation
   *  origin. */
  allowAlternativeOrigins: (origins: string[]) => Promise<void>;
}>({
  holdCanisterCalls: async ({ context }, use) => {
    const heldCalls: HeldCalls[] = [];
    await use(async (method, otherContext = context) => {
      const held = await holdRequests(otherContext, "**/api/**", (request) =>
        isCallTo(request, method),
      );
      heldCalls.push(held);
      return held;
    });
    heldCalls.forEach(({ release }) => release());
    await context.unrouteAll({ behavior: "ignoreErrors" });
  },
  allowAlternativeOrigins: async ({ context }, use) => {
    await use(async (origins) => {
      await context.route(ALTERNATIVE_ORIGINS_URL, (route) =>
        route.fulfill({
          headers: { "Access-Control-Allow-Origin": "*" },
          json: { alternativeOrigins: origins },
        }),
      );
    });
  },
});
