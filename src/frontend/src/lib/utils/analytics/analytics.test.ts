import { beforeEach, describe, expect, it, vi } from "vitest";
import type { AnalyticsConfig } from "$lib/generated/internet_identity_types";

// Mock the Plausible tracker: `initAnalytics` calls the default export to build
// a tracker exposing `trackEvent` / `trackPageview`, which we spy on.
const { plausibleFactory, trackEvent, trackPageview } = vi.hoisted(() => ({
  plausibleFactory: vi.fn(),
  trackEvent: vi.fn(),
  trackPageview: vi.fn(),
}));

vi.mock("plausible-tracker", () => ({ default: plausibleFactory }));

// Keep `withAuthorizationOrigin` deterministic and free of app deps: an empty
// channel store means no `authorizationOrigin` is added to props.
vi.mock("$lib/stores/establishedChannel.store", async () => {
  const { writable } = await import("svelte/store");
  return { establishedChannelStore: writable(undefined) };
});

// A config that `convertToPlausibleConfig` accepts (opt fields are `[] | [v]`).
const ENABLED_CONFIG = {
  Plausible: {
    domain: ["identity.internetcomputer.org"],
    track_localhost: [],
    hash_mode: [],
    api_host: [],
  },
} as unknown as AnalyticsConfig;

let analytics: typeof import("./analytics").analytics;
let initAnalytics: typeof import("./analytics").initAnalytics;

beforeEach(async () => {
  // Fresh module state (the tracker / queue / initialized flag are module-level).
  vi.resetModules();
  plausibleFactory.mockReset().mockReturnValue({ trackEvent, trackPageview });
  trackEvent.mockReset();
  trackPageview.mockReset();
  ({ analytics, initAnalytics } = await import("./analytics"));
});

describe("analytics init ordering", () => {
  it("queues events fired before init and flushes them once initialized", () => {
    // Emitted before the tracker exists — as the /mcp page's onMount does,
    // before the client `init` hook has created the tracker.
    analytics.event("start-mcp-authorize");
    analytics.pageView();

    // Nothing sent yet: the tracker isn't built until init.
    expect(plausibleFactory).not.toHaveBeenCalled();
    expect(trackEvent).not.toHaveBeenCalled();
    expect(trackPageview).not.toHaveBeenCalled();

    initAnalytics(ENABLED_CONFIG);

    // The queued hits are flushed to the freshly-built tracker: exactly one of
    // each, no extras, and in the order they were emitted (event, then
    // pageView).
    expect(plausibleFactory).toHaveBeenCalledTimes(1);
    expect(trackEvent).toHaveBeenCalledTimes(1);
    expect(trackEvent).toHaveBeenCalledWith(
      "start-mcp-authorize",
      { props: undefined },
      expect.anything(),
    );
    expect(trackPageview).toHaveBeenCalledTimes(1);
    expect(trackEvent.mock.invocationCallOrder[0]).toBeLessThan(
      trackPageview.mock.invocationCallOrder[0],
    );
  });

  it("sends events directly once initialized", () => {
    initAnalytics(ENABLED_CONFIG);
    analytics.event("mcp-authorize--confirmed");

    expect(trackEvent).toHaveBeenCalledWith(
      "mcp-authorize--confirmed",
      { props: undefined },
      expect.anything(),
    );
  });

  it("drops pre-init events when analytics is disabled (no unbounded queue)", () => {
    analytics.event("start-mcp-authorize");

    // Init with no config = analytics disabled: no tracker is built, so the
    // queued event is discarded rather than sent or retained.
    initAnalytics(undefined);

    expect(plausibleFactory).not.toHaveBeenCalled();
    expect(trackEvent).not.toHaveBeenCalled();

    // Subsequent events are dropped, not queued. Prove they were not merely
    // withheld pending a later init: bringing analytics up (enabled) afterwards
    // builds a tracker but must flush nothing, so `trackEvent` stays uncalled.
    analytics.event("mcp-authorize--confirmed");
    initAnalytics(ENABLED_CONFIG);
    expect(plausibleFactory).toHaveBeenCalledTimes(1);
    expect(trackEvent).not.toHaveBeenCalled();
  });
});

describe("reported url", () => {
  it("never reports the notification app's fragment, which holds its link key", () => {
    window.history.replaceState(
      null,
      "",
      "/ios-icp-alerts#anchor=10000&key=secret&from=authorize",
    );
    initAnalytics({
      Plausible: { ...ENABLED_CONFIG.Plausible, hash_mode: [true] },
    } as unknown as AnalyticsConfig);
    analytics.event("icp-alerts--app-linked");

    expect(trackEvent).toHaveBeenCalledWith(
      "icp-alerts--app-linked",
      { props: undefined },
      { url: `${window.location.origin}/ios-icp-alerts` },
    );
  });

  it("never reports the same-device link page's fragment, which holds its link key", () => {
    window.history.replaceState(null, "", "/ios-installed-app#key=secret");
    initAnalytics({
      Plausible: { ...ENABLED_CONFIG.Plausible, hash_mode: [true] },
    } as unknown as AnalyticsConfig);
    analytics.pageView();

    expect(trackPageview).toHaveBeenCalledWith({
      url: `${window.location.origin}/ios-installed-app`,
    });
  });

  it.each([["/activate"], ["/pair"]])(
    "never reports the fragment of the pairing link page %s, which holds a registration id",
    (path) => {
      window.history.replaceState(null, "", `${path}#Ab3dE`);
      initAnalytics({
        Plausible: { ...ENABLED_CONFIG.Plausible, hash_mode: [true] },
      } as unknown as AnalyticsConfig);
      analytics.pageView();

      expect(trackPageview).toHaveBeenCalledWith({
        url: `${window.location.origin}${path}`,
      });
    },
  );

  it.each([
    ["path mode", []],
    ["hash mode", [true]],
  ])(
    "never reports the registration id in the activate search parameter, in %s",
    (_mode, hash_mode) => {
      window.history.replaceState(
        null,
        "",
        "/manage/access?activate=Ab3dE&tab=passkeys",
      );
      initAnalytics({
        Plausible: { ...ENABLED_CONFIG.Plausible, hash_mode },
      } as unknown as AnalyticsConfig);
      analytics.pageView();

      expect(trackPageview).toHaveBeenCalledWith({
        url: `${window.location.origin}/manage/access?tab=passkeys`,
      });
    },
  );

  it.each([
    ["path mode", []],
    ["hash mode", [true]],
  ])(
    "never reports the next search parameter, which can carry a registration id, in %s",
    (_mode, hash_mode) => {
      window.history.replaceState(
        null,
        "",
        "/login?next=%2Fmanage%2Faccess%3Factivate%3DAb3dE&tab=passkeys",
      );
      initAnalytics({
        Plausible: { ...ENABLED_CONFIG.Plausible, hash_mode },
      } as unknown as AnalyticsConfig);
      analytics.pageView();

      expect(trackPageview).toHaveBeenCalledWith({
        url: `${window.location.origin}/login?tab=passkeys`,
      });
    },
  );
});
