import { beforeEach, describe, expect, it, vi } from "vitest";
import { Principal } from "@icp-sdk/core/principal";
import { RejectError, type Identity } from "@icp-sdk/core/agent";
import type { NotificationEvent } from "$lib/generated/internet_identity_types";
import { dataOf, tagOf } from "$lib/utils/notifications/worker/notificationRef";

const signing =
  vi.fn<() => Promise<{ identityNumber: bigint; identity: Identity }[]>>();
const loadPullIdentity = vi.fn<() => Promise<Identity | undefined>>();
const mintPullIdentity = vi.fn<() => Promise<Identity | undefined>>();
const fetchNotificationContent = vi.fn();
const reportNotificationReceived = vi.fn((_call: unknown) => Promise.resolve());
const fetchAppMetadata = vi.fn((): Promise<{ name?: string } | undefined> =>
  Promise.resolve(undefined),
);
const fetchAlternativeOrigins = vi.fn(() => Promise.resolve([] as string[]));
const shownRecently = vi.fn(() => Promise.resolve(false));

const createSync = vi.fn((_options: unknown) => ({}));

const AGENT_OPTIONS = {
  host: "http://127.0.0.1:4943",
  shouldFetchRootKey: true,
};

vi.mock("$lib/utils/notifications/signingIdentities", () => ({
  signingIdentities: () => signing(),
}));
vi.mock("$lib/utils/notifications/workerConfig", () => ({
  config: {
    canisterId: "rdmx6-jaaaa-aaaaa-aaadq-cai",
    agentOptions: AGENT_OPTIONS,
  },
}));
vi.mock("@icp-sdk/core/agent", async (importOriginal) => {
  const actual = await importOriginal<typeof import("@icp-sdk/core/agent")>();
  return {
    ...actual,
    Actor: {
      createActor: () => ({
        browser_get_notification: () =>
          Promise.resolve({ Ok: { notification: [] } }),
      }),
    },
    HttpAgent: { createSync: (options: unknown) => createSync(options) },
  };
});
vi.mock("$lib/utils/notifications/worker/pullDelegation", () => ({
  loadPullIdentity: () => loadPullIdentity(),
  mintPullIdentity: () => mintPullIdentity(),
}));
vi.mock("$lib/utils/notifications/worker/appNotifications", () => ({
  fetchNotificationContent: (call: unknown) => fetchNotificationContent(call),
  reportNotificationReceived: (call: unknown) =>
    reportNotificationReceived(call),
}));
vi.mock("$lib/utils/notifications/worker/recentlyShown", () => ({
  recordShown: () => Promise.resolve(),
  shownRecently: () => shownRecently(),
}));
vi.mock("$lib/utils/appMetadata", () => ({
  fetchAppMetadata: () => fetchAppMetadata(),
  logoAsDataUrl: () => Promise.resolve("data:image/webp;base64,AA=="),
}));
vi.mock(
  "$lib/utils/notifications/worker/notificationLink",
  async (importOriginal) => {
    const actual =
      await importOriginal<
        typeof import("$lib/utils/notifications/worker/notificationLink")
      >();
    return {
      ...actual,
      fetchAlternativeOrigins: () => fetchAlternativeOrigins(),
    };
  },
);

const { onWakeUp } = await import("$lib/utils/notifications/worker/wakeUp");

/** Replaces a notification under the same tag. */
const CHROME_AGENT =
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36";
/** Apple's WebKit, which shows a second notification under the same tag. */
const IPHONE_AGENT =
  "Mozilla/5.0 (iPhone; CPU iPhone OS 17_4 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.4 Mobile/15E148 Safari/604.1";
const userAgent = vi.spyOn(navigator, "userAgent", "get");

const IDENTITY = BigInt(10_000);
const ORIGIN = "https://app.example";
const SENDER = Principal.fromText("un4fu-tqaaa-aaaab-qadjq-cai");

const notification = {
  origin: [ORIGIN] as [] | [string],
  account_number: [] as [],
  canister_id: SENDER,
  id: BigInt(42),
  // Sent by an app, which is what the worker fetches text from.
  event: [] as [] | [NotificationEvent],
};

/** A registration that remembers what is on screen, as the browser would: one that
 *  replaces by tag where the agent is not Apple's WebKit. */
const registration = () => {
  const shown: {
    title: string;
    options: NotificationOptions;
    close: () => void;
  }[] = [];
  const self = {
    shown,
    showNotification: vi.fn((title: string, options: NotificationOptions) => {
      const entry = {
        title,
        options,
        close: vi.fn(() => {
          shown.splice(shown.indexOf(entry), 1);
        }),
      };
      if (navigator.userAgent === CHROME_AGENT) {
        const replaced = shown.findIndex(
          (existing) => existing.options.tag === options.tag,
        );
        if (replaced !== -1) {
          shown.splice(replaced, 1);
        }
      }
      shown.push(entry);
      return Promise.resolve();
    }),
    getNotifications: vi.fn(({ tag }: { tag?: string } = {}) =>
      Promise.resolve(
        shown
          .filter((entry) => tag === undefined || entry.options.tag === tag)
          .map((entry) => ({
            title: entry.title,
            body: entry.options.body ?? "",
            icon: entry.options.icon ?? "",
            tag: entry.options.tag,
            data: entry.options.data,
            close: entry.close,
          })),
      ),
    ),
  };
  return self as unknown as ServiceWorkerRegistration & typeof self;
};

/** The canister, answering with one notification until it is removed. */
const internetIdentity = (queue: (typeof notification)[]) => {
  const removed: unknown[] = [];
  const actor = {
    browser_get_notification: vi.fn(() =>
      Promise.resolve({
        Ok: { notification: queue.length === 0 ? [] : [queue[0]] },
      }),
    ),
    browser_remove_notification: vi.fn((request: unknown) => {
      removed.push(request);
      queue.shift();
      return Promise.resolve({ Ok: {} });
    }),
  };
  return {
    actor,
    removed,
    // eslint-disable-next-line @typescript-eslint/no-explicit-any
    factory: () => Promise.resolve(actor as any),
  };
};

const identity = {} as Identity;

/** What a wake-up names, as the push carries it. */
const NAMED = {
  anchorNumber: IDENTITY,
  browserId: 1,
  inboxNotificationId: BigInt(3),
};

/** The tag the notification of {@link NAMED} is shown under. */
const TAG = `${IDENTITY}|${ORIGIN}||${SENDER.toText()}|42`;

/** An entry this storage can sign for, as `signingIdentities` answers them. */
const signs = (identityNumber: bigint) => ({ identityNumber, identity });

beforeEach(() => {
  vi.clearAllMocks();
  userAgent.mockReturnValue(CHROME_AGENT);
  shownRecently.mockResolvedValue(false);
  signing.mockResolvedValue([signs(IDENTITY)]);
  loadPullIdentity.mockResolvedValue(identity);
  mintPullIdentity.mockResolvedValue(identity);
  fetchNotificationContent.mockResolvedValue({
    title: "New message",
    body: "See you at six",
    url: `${ORIGIN}/chats/7`,
    dismissed: false,
  });
});

describe("onWakeUp", () => {
  it("shows the app's content, tells the app, and removes the entry", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.showNotification).toHaveBeenCalledWith(
      "Example App · New message",
      {
        body: "See you at six",
        icon: undefined,
        tag: `${IDENTITY}|${ORIGIN}||${SENDER.toText()}|42`,
        data: expect.objectContaining({ url: `${ORIGIN}/chats/7` }),
      },
    );
    expect(reportNotificationReceived).toHaveBeenCalledOnce();
    expect(ii.removed).toHaveLength(1);
  });

  it("reaches Internet Identity the way the page said to reach it", async () => {
    // Every other case injects the actor, so this is the only cover for the one the
    // worker builds: without the page's options it would talk to mainnet's default
    // host and verify against the wrong root key.
    await onWakeUp({ registration: registration() }, NAMED);

    expect(createSync).toHaveBeenCalledWith(
      expect.objectContaining(AGENT_OPTIONS),
    );
  });

  it("asks the app that sent the notification", async () => {
    await onWakeUp(
      {
        registration: registration(),
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );

    expect(fetchNotificationContent).toHaveBeenCalledWith(
      expect.objectContaining({ appCanisterId: SENDER, id: BigInt(42) }),
    );
  });

  it("mints a delegation it holds none of and shows the app's text", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    loadPullIdentity.mockResolvedValue(undefined);
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(mintPullIdentity).toHaveBeenCalledOnce();
    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Example App · New message",
    ]);
    expect(ii.removed).toHaveLength(1);
  });

  it("shows the placeholder where the delegation does not arrive in time", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    loadPullIdentity.mockResolvedValue(undefined);
    // Answers only once the test says so, which is how the mint is still running while the screen is checked.
    let finishMint = (_identity: Identity | undefined) => undefined as void;
    mintPullIdentity.mockImplementation(
      () =>
        new Promise<Identity | undefined>((resolve) => {
          finishMint = resolve;
        }),
    );

    let returned = false;
    const wakeUp = onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    ).then(() => {
      returned = true;
    });
    // The placeholder is owed at the deadline rather than at the end of the wake-up.
    await vi.waitFor(
      () => expect(shown.shown[0]?.title).toBe("Internet Identity"),
      {
        timeout: 10_000,
        interval: 100,
      },
    );
    await new Promise((settle) => setTimeout(settle, 50));

    // Returning here would leave the delegation the still-running mint is about to answer with nowhere to be cached.
    expect(returned).toBe(false);
    finishMint(undefined);
    await wakeUp;
    expect(returned).toBe(true);

    expect(fetchNotificationContent).not.toHaveBeenCalled();
    // A wake-up that left its entry queued would put the queue one behind every
    // wake-up after it, so the entry is spent even though only the placeholder
    // could be shown for it.
    expect(ii.removed).toHaveLength(1);
  }, 15_000);

  it("replaces the placeholder with the app's own text when the mint lands late", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    loadPullIdentity.mockResolvedValue(undefined);
    let finishMint = (_identity: Identity | undefined) => undefined as void;
    mintPullIdentity.mockImplementation(
      () =>
        new Promise<Identity | undefined>((resolve) => {
          finishMint = resolve;
        }),
    );

    const wakeUp = onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    await vi.waitFor(
      () => expect(shown.shown[0]?.title).toBe("Internet Identity"),
      { timeout: 10_000, interval: 100 },
    );

    finishMint(identity);
    await wakeUp;

    // The placeholder carries this entry's own tag, so the app's text closes it.
    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Example App · New message",
    ]);
    expect(ii.removed).toHaveLength(1);
  }, 15_000);

  it("says the deadline ran out rather than that the mint failed", async () => {
    const logged = vi
      .spyOn(console, "error")
      .mockImplementation(() => undefined);
    loadPullIdentity.mockResolvedValue(undefined);
    let finishMint = (_identity: Identity | undefined) => undefined as void;
    mintPullIdentity.mockImplementation(
      () =>
        new Promise<Identity | undefined>((resolve) => {
          finishMint = resolve;
        }),
    );

    const wakeUp = onWakeUp(
      {
        registration: registration(),
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );
    await vi.waitFor(() => expect(logged).toHaveBeenCalled(), {
      timeout: 10_000,
      interval: 100,
    });

    expect(String(logged.mock.calls[0][0])).toContain("still being minted");
    finishMint(undefined);
    await wakeUp;
  }, 15_000);

  it("takes the placeholder off screen once the real text arrives", async () => {
    const shown = registration();
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([]).factory,
      },
      NAMED,
    );
    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Internet Identity",
    ]);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );

    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Example App · New message",
    ]);
  });

  it("shows what Internet Identity itself sent, without minting anything", async () => {
    const shown = registration();
    const ii = internetIdentity([
      {
        ...notification,
        event: [
          {
            NotificationsOn: {
              anchor_number: BigInt(10_000),
              name: ["Work"] as [string],
            },
          },
        ],
      },
    ]);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.shown[0].title).toBe("Notifications are on");
    // Named, because nobody recognises an identity by its number.
    expect(shown.shown[0].options.body).toContain("Work");
    // One notification, and no delegation minted for it.
    expect(shown.shown).toHaveLength(1);
    expect(mintPullIdentity).not.toHaveBeenCalled();
    // Taken off the queue, since it has been shown and nothing is coming back for it.
    expect(ii.removed).toHaveLength(1);
  });

  it("takes content the app no longer serves as a dismissal", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchNotificationContent.mockResolvedValue(undefined);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toHaveLength(1);
    expect(reportNotificationReceived).not.toHaveBeenCalled();
    expect(shown.shown).toEqual([]);
  });

  it("on WebKit, shows the placeholder for content the app no longer serves", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchNotificationContent.mockResolvedValue(undefined);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toHaveLength(1);
    expect(reportNotificationReceived).not.toHaveBeenCalled();
    // Nothing of the app's, and something to satisfy `userVisibleOnly`.
    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Internet Identity",
    ]);
  });

  it("takes content the app marks dismissed as a dismissal", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchNotificationContent.mockResolvedValue({
      title: "New message",
      body: "See you at six",
      url: `${ORIGIN}/chats/7`,
      dismissed: true,
    });

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toHaveLength(1);
    expect(reportNotificationReceived).not.toHaveBeenCalled();
    expect(shown.shown).toEqual([]);
  });

  it("on WebKit, shows a notification the app marks dismissed again, silently", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });
    fetchNotificationContent.mockResolvedValue({
      title: "New message",
      body: "See you at six",
      url: `${ORIGIN}/chats/7`,
      dismissed: true,
    });

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toHaveLength(1);
    expect(reportNotificationReceived).not.toHaveBeenCalled();
    expect(shown.shown).toEqual([
      expect.objectContaining({
        title: "Example App · New message",
        options: expect.objectContaining({ tag: TAG, silent: true }),
      }),
    ]);
  });

  it("updates its notification on screen in place, without closing it first", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    const [firstCopy] = shown.shown;

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );

    expect(firstCopy.close).not.toHaveBeenCalled();
    expect(shown.shown).toHaveLength(1);
    expect(shown.shown[0]).not.toBe(firstCopy);
  });

  it("on WebKit, closes its notification on screen before showing it again", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    const ii = internetIdentity([notification]);
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    const [firstCopy] = shown.shown;

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );

    expect(firstCopy.close).toHaveBeenCalledOnce();
    expect(shown.shown).toHaveLength(1);
    expect(shown.shown[0]).not.toBe(firstCopy);
  });

  it("shows its own notification on time while slow apps hold up the sweep", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    for (let id = 100; id < 110; id++) {
      const ref = {
        identityNumber: IDENTITY,
        origin: ORIGIN,
        appCanisterId: SENDER.toText(),
        id: BigInt(id),
      };
      await shown.showNotification(`Other ${id}`, {
        tag: tagOf(ref),
        data: dataOf(ref, ORIGIN, false),
      });
    }
    const ownContent = {
      title: "New message",
      body: "See you at six",
      url: `${ORIGIN}/chats/7`,
      dismissed: false,
    };
    // The apps behind the copies on screen never answer.
    let sweepCalls = 0;
    fetchNotificationContent.mockImplementation(({ id }: { id: bigint }) => {
      if (id === BigInt(42)) {
        return Promise.resolve(ownContent);
      }
      sweepCalls++;
      return new Promise(() => undefined);
    });

    const wakeUp = onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    await vi.waitFor(
      () =>
        expect(shown.shown.map((entry) => entry.options.tag)).toContain(TAG),
      { timeout: 500, interval: 20 },
    );

    expect(sweepCalls).toBe(4);
    await wakeUp;
    // An app that could not be asked closes nothing.
    expect(shown.shown).toHaveLength(11);
  }, 15_000);

  it("closes a copy whose app answers after its own notification is shown", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    const otherRef = {
      identityNumber: IDENTITY,
      origin: ORIGIN,
      appCanisterId: SENDER.toText(),
      id: BigInt(100),
    };
    await shown.showNotification("Other 100", {
      tag: tagOf(otherRef),
      data: dataOf(otherRef, ORIGIN, false),
    });
    const ownContent = {
      title: "New message",
      body: "See you at six",
      url: `${ORIGIN}/chats/7`,
      dismissed: false,
    };
    let answerOther = (_content: undefined) => undefined as void;
    fetchNotificationContent.mockImplementation(({ id }: { id: bigint }) =>
      id === BigInt(42)
        ? Promise.resolve(ownContent)
        : new Promise((resolve) => {
            answerOther = resolve;
          }),
    );

    const wakeUp = onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    await vi.waitFor(
      () =>
        expect(shown.shown.map((entry) => entry.options.tag)).toContain(TAG),
      { timeout: 500, interval: 20 },
    );
    expect(shown.shown).toHaveLength(2);

    answerOther(undefined);
    await wakeUp;

    expect(shown.shown.map((entry) => entry.options.tag)).toEqual([TAG]);
  });

  it("on WebKit, keeps the last copy on screen where its app answers late and the push shows nothing", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    const ii = internetIdentity([]);
    const otherRef = {
      identityNumber: IDENTITY,
      origin: ORIGIN,
      appCanisterId: SENDER.toText(),
      id: BigInt(100),
    };
    await shown.showNotification("Other 100", {
      tag: tagOf(otherRef),
      data: dataOf(otherRef, ORIGIN, false),
    });
    let answerOther = (_content: undefined) => undefined as void;
    fetchNotificationContent.mockImplementation(
      () =>
        new Promise((resolve) => {
          answerOther = resolve;
        }),
    );

    const wakeUp = onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    await vi.waitFor(
      () => expect(ii.actor.browser_get_notification).toHaveBeenCalled(),
      { timeout: 500, interval: 20 },
    );
    // Past the wake-up's own decision, which the copy on screen satisfied.
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(shown.shown.map((entry) => entry.title)).toEqual(["Other 100"]);

    const [firstCopy] = shown.shown;

    answerOther(undefined);
    await wakeUp;

    // Shown again under its own tag, silently, so the push called `showNotification`.
    expect(firstCopy.close).toHaveBeenCalledOnce();
    expect(shown.shown).toEqual([
      expect.objectContaining({
        title: "Other 100",
        options: expect.objectContaining({
          tag: tagOf(otherRef),
          silent: true,
        }),
      }),
    ]);
    expect(shown.shown[0]).not.toBe(firstCopy);
  });

  it("on WebKit, keeps one of the copies its apps dismissed on screen where the push shows nothing", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    const ii = internetIdentity([]);
    for (const id of [100, 101]) {
      const ref = {
        identityNumber: IDENTITY,
        origin: ORIGIN,
        appCanisterId: SENDER.toText(),
        id: BigInt(id),
      };
      await shown.showNotification(`Other ${id}`, {
        tag: tagOf(ref),
        data: dataOf(ref, ORIGIN, false),
      });
    }
    fetchNotificationContent.mockResolvedValue(undefined);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    // One of the app's own copies, rather than the placeholder, shown again silently.
    expect(shown.showNotification).toHaveBeenCalledTimes(3);
    expect(shown.shown).toEqual([
      expect.objectContaining({
        title: expect.stringMatching(/^Other 10[01]$/),
        options: expect.objectContaining({ silent: true }),
      }),
    ]);
  });

  it("on WebKit, shows the notification still on screen again, silently, when a second push has nothing to show", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );
    const [firstCopy] = shown.shown;
    expect(firstCopy.title).toBe("Example App · New message");

    // The second push names a notification its app no longer serves, while the app
    // behind the first still serves it.
    const secondNotification = { ...notification, id: BigInt(43) };
    fetchNotificationContent.mockImplementation(({ id }: { id: bigint }) =>
      Promise.resolve(
        id === BigInt(42)
          ? {
              title: "New message",
              body: "See you at six",
              url: `${ORIGIN}/chats/7`,
              dismissed: false,
            }
          : undefined,
      ),
    );
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([secondNotification]).factory,
      },
      { ...NAMED, inboxNotificationId: BigInt(4) },
    );

    expect(shown.showNotification).toHaveBeenCalledTimes(2);
    expect(firstCopy.close).toHaveBeenCalledOnce();
    expect(shown.shown).toEqual([
      expect.objectContaining({
        title: "Example App · New message",
        options: expect.objectContaining({ tag: TAG, silent: true }),
      }),
    ]);
  });

  it("on WebKit, shows the notification still on screen again, silently, when a second push finds the app unreachable", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    const shown = registration();
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );
    const [firstCopy] = shown.shown;

    fetchNotificationContent.mockRejectedValue(new Error("unreachable"));
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      NAMED,
    );

    expect(shown.showNotification).toHaveBeenCalledTimes(2);
    expect(firstCopy.close).toHaveBeenCalledOnce();
    expect(shown.shown).toEqual([
      expect.objectContaining({
        title: "Example App · New message",
        options: expect.objectContaining({ tag: TAG, silent: true }),
      }),
    ]);
  });

  it("on WebKit, shows the placeholder on an empty screen even right after showing something", async () => {
    userAgent.mockReturnValue(IPHONE_AGENT);
    shownRecently.mockResolvedValue(true);
    const shown = registration();

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      undefined,
    );

    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("elsewhere, shows nothing on an empty screen right after showing something", async () => {
    shownRecently.mockResolvedValue(true);
    const shown = registration();

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: internetIdentity([notification]).factory,
      },
      undefined,
    );

    expect(shown.showNotification).not.toHaveBeenCalled();
  });

  it("elsewhere, closes every copy its apps dismissed and shows the placeholder", async () => {
    const shown = registration();
    const ii = internetIdentity([]);
    for (const id of [100, 101]) {
      const ref = {
        identityNumber: IDENTITY,
        origin: ORIGIN,
        appCanisterId: SENDER.toText(),
        id: BigInt(id),
      };
      await shown.showNotification(`Other ${id}`, {
        tag: tagOf(ref),
        data: dataOf(ref, ORIGIN, false),
      });
    }
    fetchNotificationContent.mockResolvedValue(undefined);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Internet Identity",
    ]);
  });

  it("reports the app it could not ask as unreachable", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchNotificationContent.mockRejectedValue(new Error("unreachable"));

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toEqual([
      expect.objectContaining({ not_shown: [{ PayloadUnreachable: null }] }),
    ]);
    expect(reportNotificationReceived).not.toHaveBeenCalled();
    // `userVisibleOnly` still has to be satisfied.
    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Internet Identity",
    ]);
  });

  it("reports an app whose canister rejected the call as rejected", async () => {
    const ii = internetIdentity([notification]);
    fetchNotificationContent.mockRejectedValue(
      Object.create(RejectError.prototype),
    );

    await onWakeUp(
      {
        registration: registration(),
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.removed).toEqual([
      expect.objectContaining({ not_shown: [{ PayloadRejected: null }] }),
    ]);
  });

  it("leaves what is on screen alone where the app could not be asked", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    expect(shown.shown).toHaveLength(1);

    fetchNotificationContent.mockRejectedValue(new Error("unreachable"));
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.shown.map((entry) => entry.title)).toEqual([
      "Example App · New message",
    ]);
  });

  it("closes what an app has dismissed since it was shown", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    expect(shown.shown).toHaveLength(1);

    fetchNotificationContent.mockResolvedValue(undefined);
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("closes what an app has marked dismissed since it was shown", async () => {
    const shown = registration();
    const ii = internetIdentity([notification]);
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );
    expect(shown.shown).toHaveLength(1);

    fetchNotificationContent.mockResolvedValue({
      title: "New message",
      body: "See you at six",
      url: `${ORIGIN}/chats/7`,
      dismissed: true,
    });
    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("asks only the identity the wake-up names, for the entry it names", async () => {
    signing.mockResolvedValue([signs(BigInt(10_001)), signs(IDENTITY)]);
    const ii = internetIdentity([notification]);

    await onWakeUp(
      {
        registration: registration(),
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    expect(ii.actor.browser_get_notification).toHaveBeenCalledTimes(1);
    expect(ii.actor.browser_get_notification).toHaveBeenCalledWith({
      anchor_number: IDENTITY,
      browser_id: NAMED.browserId,
      inbox_notification_id: NAMED.inboxNotificationId,
    });
  });

  it("asks nobody where no key signs for the identity the wake-up names", async () => {
    signing.mockResolvedValue([signs(BigInt(10_001))]);
    const ii = internetIdentity([notification]);
    const shown = registration();

    await onWakeUp(
      { registration: shown, internetIdentity: ii.factory },
      NAMED,
    );

    expect(ii.actor.browser_get_notification).not.toHaveBeenCalled();
    // `userVisibleOnly` is still owed something.
    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("shows the placeholder where the push carried nothing", async () => {
    const ii = internetIdentity([notification]);
    const shown = registration();

    await onWakeUp(
      { registration: shown, internetIdentity: ii.factory },
      undefined,
    );

    expect(ii.actor.browser_get_notification).not.toHaveBeenCalled();
    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("spends the entry by the name the wake-up gave it", async () => {
    const ii = internetIdentity([notification]);
    fetchAppMetadata.mockResolvedValue({ name: "Example App" });

    await onWakeUp(
      { registration: registration(), internetIdentity: ii.factory },
      NAMED,
    );

    expect(ii.removed).toEqual([
      {
        anchor_number: IDENTITY,
        browser_id: NAMED.browserId,
        inbox_notification_id: NAMED.inboxNotificationId,
        not_shown: [],
      },
    ]);
  });

  it("removes an entry it was not given, so one asked for too late is counted", async () => {
    const ii = internetIdentity([]);
    const shown = registration();

    await onWakeUp(
      { registration: shown, internetIdentity: ii.factory },
      NAMED,
    );

    expect(ii.removed).toEqual([
      {
        anchor_number: IDENTITY,
        browser_id: NAMED.browserId,
        inbox_notification_id: NAMED.inboxNotificationId,
        not_shown: [],
      },
    ]);
    expect(shown.shown).toEqual([
      expect.objectContaining({ title: "Internet Identity" }),
    ]);
  });

  it("shows one notification per wake-up, whatever is waiting elsewhere", async () => {
    const shown = registration();
    signing.mockResolvedValue([signs(IDENTITY), signs(BigInt(10_001))]);
    const ii = internetIdentity([notification]);

    await onWakeUp(
      {
        registration: shown,
        internetIdentity: ii.factory,
      },
      NAMED,
    );

    // The canister queues a wake-up per notification, so the second identity's
    // turn comes with its own.
    expect(shown.showNotification).toHaveBeenCalledOnce();
    expect(reportNotificationReceived).toHaveBeenCalledOnce();
  });
});
