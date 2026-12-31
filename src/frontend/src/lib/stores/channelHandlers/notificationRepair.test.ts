import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { Principal } from "@icp-sdk/core/principal";
import type { Writable } from "svelte/store";
import type { ActorSubclass } from "@icp-sdk/core/agent";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import type { BrowserCalls } from "$lib/utils/notifications/repairPath";
import { authenticationStore } from "$lib/stores/authentication.store";
import { authorizationStore } from "$lib/stores/authorization.store";
import { repairNotificationPath } from "./notificationRepair";
import { notificationConsentStore } from "$lib/stores/notificationConsent.store";
import { notificationDeclinesStore } from "$lib/stores/notificationDeclines.store";
import { UnregisteredBrowserError } from "$lib/utils/notifications/browserActor";
import { currentBrowserId } from "$lib/stores/browser-key.store";
import { browserNotificationsFunnel } from "$lib/utils/analytics/browserNotificationsFunnel";
import { showRepairFailure } from "$lib/utils/notifications/repairFailure";
import { get } from "svelte/store";
import { notificationProbeStore } from "$lib/stores/notificationProbe.store";

vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/state/featureFlags", async (importOriginal) => {
  const { readable } = await import("svelte/store");
  return {
    ...(await importOriginal<typeof import("$lib/state/featureFlags")>()),
    PUSH_NOTIFICATIONS: readable(true),
  };
});

vi.mock("$lib/stores/browser-key.store", async (importOriginal) => ({
  ...(await importOriginal<typeof import("$lib/stores/browser-key.store")>()),
  currentBrowserId: vi.fn(),
}));
vi.mock("$lib/utils/notifications/repairFailure", () => ({
  showRepairFailure: vi.fn(),
}));

const IDENTITY_NUMBER = BigInt(10_000);
const OTHER_IDENTITY_NUMBER = BigInt(10_001);
const THIS_BROWSER_ID = 3;
/** Inside the wait for a probe's answer. */
const WHILE_THE_PROBE_WAITS_MS = 1_000;
/** Past it, and short of the check's deadline. */
const PAST_THE_PROBE_WAIT_MS = 20_000;
/** Past the longest the check may hold a sign-in. */
const PAST_THE_CHECK_DEADLINE_MS = 41_000;

// Mocked as a plain writable above; only its real type is in scope here.
const signedIn = authenticationStore as unknown as Writable<unknown>;

// Only the consent read is reached before the identity changes.
const actor = {
  notification_consent_granted: () => Promise.resolve(true),
} as unknown as ActorSubclass<_SERVICE>;

/** A browser whose installed app is past its limit and never answers a probe. */
const silentInstalledApp: BrowserCalls = {
  get_notification_path_status: ({ path }) =>
    Promise.resolve({
      Ok: {
        subscriptions:
          "ThisBrowser" in path
            ? []
            : [
                {
                  unanswered_pushes: [
                    {
                      count: 3,
                      first_sent_at_ns: BigInt(0),
                      is_past_limit: true,
                    },
                  ],
                  probe_sent_at_ns: [BigInt(1)],
                  has_probe_had_its_answer_time: true,
                  is_disabled: [false],
                },
              ],
      },
    }),
  probe_notification_path: () => Promise.resolve({ Ok: null }),
  remove_unanswered_pwa_webpush_subscriptions: () =>
    Promise.resolve({ Ok: null }),
  disable_notification_app: () => Promise.resolve({ Ok: null }),
};

/** This browser's own path is past its limit and its probe never answers, so the
 *  check asks the user, on the steps that need a permission prompt. */
const silentBrowser: BrowserCalls = {
  ...silentInstalledApp,
  get_notification_path_status: ({ path }) =>
    Promise.resolve({
      Ok: {
        subscriptions:
          "ThisBrowser" in path
            ? [
                {
                  unanswered_pushes: [
                    {
                      count: 3,
                      first_sent_at_ns: BigInt(0),
                      is_past_limit: true,
                    },
                  ],
                  probe_sent_at_ns: [BigInt(1)],
                  has_probe_had_its_answer_time: true,
                  is_disabled: [false],
                },
              ]
            : [],
      },
    }),
};

const repair = () =>
  repairNotificationPath({
    identityNumber: IDENTITY_NUMBER,
    origin: "https://app.example",
    frontendOrigin: "https://app.example",
    accountPrincipal: Principal.fromText("2vxsx-fae"),
    isInstalledApp: false,
    actor,
    browserActor: () => Promise.resolve(silentInstalledApp),
  });

describe("repairNotificationPath", () => {
  beforeEach(() => {
    vi.useFakeTimers();
    signedIn.set({ identityNumber: IDENTITY_NUMBER });
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("tells the sign-in the identity changed when the user switches while it checks", async () => {
    const repaired = repair();
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    await expect(repaired).resolves.toBe("identity-changed");
  });

  it("tells the sign-in the identity changed when the user signs out while it checks", async () => {
    const repaired = repair();
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    signedIn.set(undefined);
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    await expect(repaired).resolves.toBe("identity-changed");
  });

  it("skips an origin that is not a web page's, whatever this browser holds", async () => {
    const browserActor = vi.fn(() => new Promise<BrowserCalls>(() => {}));

    await expect(
      repairNotificationPath({
        identityNumber: IDENTITY_NUMBER,
        origin: "chrome-extension://abcdefghijklmnop",
        frontendOrigin: "chrome-extension://abcdefghijklmnop",
        accountPrincipal: Principal.fromText("2vxsx-fae"),
        isInstalledApp: false,
        actor,
        browserActor,
      }),
    ).resolves.toBe("done");
    expect(browserActor).not.toHaveBeenCalled();
  });

  it("skips a frontend that is not a web page's, whatever this browser holds", async () => {
    const browserActor = vi.fn(() => new Promise<BrowserCalls>(() => {}));

    await expect(
      repairNotificationPath({
        identityNumber: IDENTITY_NUMBER,
        origin: "https://app.example",
        frontendOrigin: "chrome-extension://abcdefghijklmnop",
        accountPrincipal: Principal.fromText("2vxsx-fae"),
        isInstalledApp: false,
        actor,
        browserActor,
      }),
    ).resolves.toBe("done");
    expect(browserActor).not.toHaveBeenCalled();
  });

  it("lets the sign-in go on when the check never answers", async () => {
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor,
      browserActor: () => new Promise<BrowserCalls>(() => {}),
    });

    await vi.advanceTimersByTimeAsync(PAST_THE_CHECK_DEADLINE_MS);

    await expect(repaired).resolves.toBe("done");
  });

  it("shows the probe while it waits and takes it down once the check is over", async () => {
    const repaired = repair();
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);
    expect(get(notificationProbeStore)).toBe(true);

    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    await expect(repaired).resolves.toBe("done");
    expect(get(notificationProbeStore)).toBe(false);
  });

  it("shows no probe for a lookup that finishes after the deadline", async () => {
    let lookedUp: (browser: BrowserCalls) => void = () => {};
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor,
      browserActor: () =>
        new Promise<BrowserCalls>((resolve) => {
          lookedUp = resolve;
        }),
    });
    await vi.advanceTimersByTimeAsync(PAST_THE_CHECK_DEADLINE_MS);
    await expect(repaired).resolves.toBe("done");

    lookedUp(silentInstalledApp);
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    expect(get(notificationProbeStore)).toBe(false);
  });

  it("leaves no unhandled rejection from a check stopped before it started", async () => {
    vi.useRealTimers();
    const unhandled: unknown[] = [];
    const recordUnhandled = (reason: unknown) => unhandled.push(reason);
    process.on("unhandledRejection", recordUnhandled);
    try {
      // The identity changed before the check began, and its lookup then fails.
      signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });
      const repaired = repairNotificationPath({
        identityNumber: IDENTITY_NUMBER,
        origin: "https://app.example",
        frontendOrigin: "https://app.example",
        accountPrincipal: Principal.fromText("2vxsx-fae"),
        isInstalledApp: false,
        actor,
        browserActor: () => Promise.reject(new Error("the lookup failed")),
      });

      await expect(repaired).resolves.toBe("identity-changed");
      await new Promise((resolve) => setTimeout(resolve, 10));

      expect(unhandled).toEqual([]);
    } finally {
      process.off("unhandledRejection", recordUnhandled);
    }
  });

  it("tells the sign-in the identity changed when it switched while this browser was looked up", async () => {
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor,
      browserActor: () => {
        signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });
        return Promise.reject(new UnregisteredBrowserError());
      },
    });
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    await expect(repaired).resolves.toBe("identity-changed");
  });
});

describe("repairNotificationPath while the allow screen is prepared", () => {
  /** Answers the check's consent read, then never answers the screen's. */
  const stallingActor = () => {
    let numReads = 0;
    return {
      notification_consent_granted: () => {
        numReads += 1;
        return numReads === 1
          ? Promise.resolve(true)
          : new Promise<boolean>(() => {});
      },
    } as unknown as ActorSubclass<_SERVICE>;
  };
  const repairStalling = () =>
    repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor: stallingActor(),
      browserActor: () => Promise.resolve(silentBrowser),
    });

  beforeEach(() => {
    vi.useFakeTimers();
    signedIn.set({ identityNumber: IDENTITY_NUMBER });
  });
  afterEach(() => {
    vi.useRealTimers();
    notificationConsentStore.clear();
  });

  it("lets the sign-in go on when what the screen shows never loads", async () => {
    const repaired = repairStalling();

    await vi.advanceTimersByTimeAsync(PAST_THE_CHECK_DEADLINE_MS);

    await expect(repaired).resolves.toBe("done");
    expect(get(notificationConsentStore)).toBeUndefined();
  });

  it("tells the sign-in the identity changed when the user switches while the screen loads", async () => {
    const repaired = repairStalling();
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });

    await expect(repaired).resolves.toBe("identity-changed");
  });
});

describe("repairNotificationPath on an iPhone", () => {
  const originalAgent = Object.getOwnPropertyDescriptor(
    window.navigator,
    "userAgent",
  );
  beforeEach(() => {
    vi.useFakeTimers();
    signedIn.set({ identityNumber: IDENTITY_NUMBER });
    Object.defineProperty(window.navigator, "userAgent", {
      configurable: true,
      value:
        "Mozilla/5.0 (iPhone; CPU iPhone OS 17_4 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.4 Mobile/15E148 Safari/604.1",
    });
  });
  afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
    localStorage.clear();
    notificationConsentStore.clear();
    notificationDeclinesStore.forget(IDENTITY_NUMBER, "https://app.example");
    if (originalAgent === undefined) {
      Reflect.deleteProperty(window.navigator, "userAgent");
    } else {
      Object.defineProperty(window.navigator, "userAgent", originalAgent);
    }
  });

  it("tells the sign-in the identity changed when the user switches on the allow screen", async () => {
    // Nothing installed, and ICP Alerts never answers its probe.
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor,
      browserActor: () => Promise.resolve(silentBrowser),
    });
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);
    expect(get(notificationConsentStore)?.isRepair).toBe(true);

    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });

    await expect(repaired).resolves.toBe("identity-changed");
  });

  it("tells the sign-in the identity changed when the user switches while stopping the checks never answers", async () => {
    const removeSubscription = vi.fn(() => new Promise<never>(() => {}));
    vi.mocked(currentBrowserId).mockResolvedValue(THIS_BROWSER_ID);
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor: {
        ...actor,
        remove_webpush_subscription: removeSubscription,
      } as unknown as ActorSubclass<_SERVICE>,
      browserActor: () => Promise.resolve(silentBrowser),
    });
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);
    notificationConsentStore.settle(get(notificationConsentStore), "declined");
    await vi.advanceTimersByTimeAsync(0);
    expect(removeSubscription).toHaveBeenCalledOnce();

    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });

    await expect(repaired).resolves.toBe("identity-changed");
  });

  it("closes the screen at the press on Not now, and stays declined when stopping the checks then fails", async () => {
    let failRemoval: (error: Error) => void = () => {};
    const removeSubscription = vi.fn(
      () =>
        new Promise<never>((_, reject) => {
          failRemoval = reject;
        }),
    );
    vi.mocked(currentBrowserId).mockResolvedValue(THIS_BROWSER_ID);
    const logError = vi.spyOn(console, "error").mockImplementation(() => {});
    const triggerEvent = vi.spyOn(browserNotificationsFunnel, "trigger");
    const repaired = repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp: false,
      actor: {
        ...actor,
        remove_webpush_subscription: removeSubscription,
      } as unknown as ActorSubclass<_SERVICE>,
      browserActor: () => Promise.resolve(silentBrowser),
    });
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);
    const context = get(notificationConsentStore);
    expect(context).toMatchObject({
      isRepair: true,
      disabledInstalledApps: undefined,
    });

    notificationConsentStore.settle(context, "declined");
    await vi.advanceTimersByTimeAsync(0);

    expect(removeSubscription).toHaveBeenCalledOnce();
    expect(get(notificationConsentStore)).toBeUndefined();

    const removalError = new Error("the removal failed");
    failRemoval(removalError);

    await expect(repaired).resolves.toBe("declined");
    expect(logError).toHaveBeenCalledWith(removalError);
    await vi.waitFor(() =>
      expect(showRepairFailure).toHaveBeenCalledWith(removalError),
    );
    expect(
      JSON.parse(localStorage.getItem("ii-notification-diagnostics") ?? "{}"),
    ).toMatchObject({
      lastFailure: {
        reason: "subscribe-failed",
        message: "the removal failed",
      },
    });
    expect(triggerEvent).not.toHaveBeenCalled();
  });
});

describe("repairNotificationPath from an installed web app its app disabled", () => {
  /** The installed web app this sign-in comes from shares this browser's entry, and the
   *  app disabled it. */
  const disabledHere: BrowserCalls = {
    ...silentInstalledApp,
    get_notification_path_status: ({ path }) =>
      Promise.resolve({
        Ok: {
          subscriptions:
            "ThisBrowser" in path
              ? []
              : [
                  {
                    unanswered_pushes: [],
                    probe_sent_at_ns: [],
                    has_probe_had_its_answer_time: false,
                    is_disabled: [true],
                  },
                ],
        },
      }),
  };
  const removeSubscription = vi.fn(() => Promise.resolve({ Ok: null }));
  const repairDisabled = (isInstalledApp: boolean) =>
    repairNotificationPath({
      identityNumber: IDENTITY_NUMBER,
      origin: "https://app.example",
      frontendOrigin: "https://app.example",
      accountPrincipal: Principal.fromText("2vxsx-fae"),
      isInstalledApp,
      actor: {
        ...actor,
        remove_webpush_subscription: removeSubscription,
      } as unknown as ActorSubclass<_SERVICE>,
      browserActor: () => Promise.resolve(disabledHere),
    });

  beforeEach(() => {
    vi.useFakeTimers();
    vi.mocked(currentBrowserId).mockResolvedValue(THIS_BROWSER_ID);
    removeSubscription.mockClear();
    signedIn.set({ identityNumber: IDENTITY_NUMBER });
    notificationDeclinesStore.forget(IDENTITY_NUMBER, "https://app.example");
  });
  afterEach(() => {
    vi.useRealTimers();
    notificationConsentStore.clear();
    authorizationStore.setFlow({ type: "regular" });
  });

  it("asks only to remove the mute where the app already holds consent", async () => {
    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    expect(get(notificationConsentStore)).toMatchObject({
      device: { source: "installed-app" },
      isTurnedOn: true,
      disabledInstalledApps: { anchor_number: IDENTITY_NUMBER },
    });

    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });
    await expect(repaired).resolves.toBe("identity-changed");
  });

  it('keeps a "Not now" for the app\'s own request, over what was allowed before it', async () => {
    notificationDeclinesStore.allow(
      IDENTITY_NUMBER,
      "https://app.example",
      IDENTITY_NUMBER,
    );
    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    notificationConsentStore.settle(get(notificationConsentStore), "declined");

    await expect(repaired).resolves.toBe("declined");
    expect(
      notificationDeclinesStore.isDeclined(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(true);
    expect(
      notificationDeclinesStore.takeAllowed(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(false);
  });

  it('drops a "Not now" where the user switches right after it', async () => {
    notificationDeclinesStore.forget(IDENTITY_NUMBER, "https://app.example");
    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    notificationConsentStore.settle(get(notificationConsentStore), "declined");
    signedIn.set({ identityNumber: OTHER_IDENTITY_NUMBER });

    await expect(repaired).resolves.toBe("identity-changed");
    expect(
      notificationDeclinesStore.isDeclined(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(false);
  });

  it('asks nothing while a "Not now" is remembered', async () => {
    notificationDeclinesStore.decline(IDENTITY_NUMBER, "https://app.example");

    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    expect(get(notificationConsentStore)).toBeUndefined();
    await expect(repaired).resolves.toBe("done");
  });

  it('forgets a "Not now" of another sign-in once notifications are allowed', async () => {
    notificationDeclinesStore.decline(IDENTITY_NUMBER, "https://app.example");
    authorizationStore.setFlow({ type: "1-click-sso", domain: "sso.example" });
    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    notificationConsentStore.settle(get(notificationConsentStore), "enabled");

    await expect(repaired).resolves.toBe("asked");
    expect(
      notificationDeclinesStore.isDeclined(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(false);
  });

  it.each([
    { type: "1-click-openid", issuer: "https://issuer.example" },
    { type: "1-click-sso", domain: "sso.example" },
  ] as const)('keeps a "Not now" once in a $type sign-in', async (flow) => {
    notificationDeclinesStore.forget(IDENTITY_NUMBER, "https://app.example");
    authorizationStore.setFlow(flow);
    const repaired = repairDisabled(true);
    await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

    notificationConsentStore.settle(get(notificationConsentStore), "declined");

    await expect(repaired).resolves.toBe("declined");
    expect(
      notificationDeclinesStore.isDeclined(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(false);
    expect(
      notificationDeclinesStore.takeDeclinedOnce(
        IDENTITY_NUMBER,
        "https://app.example",
      ),
    ).toBe(true);
  });

  it.each([
    { answer: "declined", outcome: "declined" },
    { answer: "enabled", outcome: "asked" },
  ] as const)(
    "keeps this browser's registration, and tells the sign-in $outcome where the user's answer is $answer",
    async ({ answer, outcome }) => {
      const repaired = repairDisabled(true);
      await vi.advanceTimersByTimeAsync(WHILE_THE_PROBE_WAITS_MS);

      notificationConsentStore.settle(get(notificationConsentStore), answer);

      await expect(repaired).resolves.toBe(outcome);
      expect(removeSubscription).not.toHaveBeenCalled();
    },
  );
});
