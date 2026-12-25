import { beforeEach, describe, expect, it, vi } from "vitest";
import { METHOD_NOT_FOUND_ERROR_CODE } from "$lib/utils/transport/utils";
import { get, type Writable } from "svelte/store";

const ORIGIN = "https://app.example.com";
const OTHER_ORIGIN = "https://other.example.com";

vi.mock("$lib/globals", async () => {
  const { Principal } = await import("@icp-sdk/core/principal");
  return {
    agentOptions: {},
    canisterId: Principal.fromText("rwlgt-iiaaa-aaaaa-aaaaa-cai"),
    backendCanisterConfig: { openid_configs: [] },
    frontendCanisterConfig: { related_origins: [], dev_csp: [] },
  };
});
vi.mock("$lib/state/featureFlags", async () => {
  const { writable } = await import("svelte/store");
  return { PUSH_NOTIFICATIONS: writable(true) };
});
vi.mock("$lib/utils/validateDerivationOrigin", () => ({
  validateDerivationOrigin: vi.fn(() => Promise.resolve({ result: "valid" })),
}));
/// The probe reads a service worker and an IndexedDB store this suite has neither
/// of. What it resolves to is this suite's subject: whether a question opens a
/// screen, and whether nothing to ask answers the app without one.
vi.mock("$lib/utils/notifications/notificationState", () => ({
  readBrowserPushState: vi.fn(() => Promise.resolve({})),
  readGranted: vi.fn(() => Promise.resolve(true)),
  resolveOptIn: vi.fn(() =>
    Promise.resolve({
      screen: "enable",
      state: {},
      consented: false,
      installFirst: false,
    }),
  ),
}));
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});

const setRequestOrigin = vi.fn();
vi.mock("$lib/stores/authorization.store", async () => {
  const { writable } = await import("svelte/store");
  return {
    authorizationStore: {
      setRequestOrigin: (...args: unknown[]) => setRequestOrigin(...args),
    },
    authorizedStore: writable<unknown>(undefined),
    authorizationPromptStore: writable<{ prompt?: string }>({}),
  };
});

import {
  handleNotificationConsentRequest,
  NOTIFICATION_CONSENT_METHOD,
} from "./notificationConsent";
import {
  notificationConsentStore,
  type NotificationConsentContext,
} from "$lib/stores/notificationConsent.store";
import { PUSH_NOTIFICATIONS } from "$lib/state/featureFlags";
import { INTERACTION_REQUIRED_ERROR_CODE } from "$lib/utils/transport/utils";
import { pendingScreenStore } from "$lib/stores/pendingScreen.store";
import { waitForStore } from "$lib/utils/utils";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import {
  readBrowserPushState,
  readGranted,
  resolveOptIn,
} from "$lib/utils/notifications/notificationState";
import type { Channel, JsonRequest } from "$lib/utils/transport/utils";
import { authorizedStore } from "$lib/stores/authorization.store";
import { receiveSignIn } from "$lib/stores/signInQuestions.store";

const consentStatus = vi.fn(() => Promise.resolve(true));

const signInAs = async (
  identityNumber = BigInt(10_000),
  actor: unknown = { notification_consent_granted: consentStatus },
) => {
  const { authenticationStore } =
    await import("$lib/stores/authentication.store");
  (authenticationStore as unknown as Writable<unknown>).set({
    identityNumber,
    // Stands in for the `identity` of this sign-in.
    identity: actor,
    actor,
  });
  (authorizedStore as unknown as Writable<unknown>).set({
    identity: actor,
    accountNumberPromise: Promise.resolve(undefined),
  });
};

/** Runs one request to completion, settling the consent screen if it opens. */
const run = async ({
  params = {},
  omitParams = false,
  method = NOTIFICATION_CONSENT_METHOD,
  settle = true,
  origin = ORIGIN,
}: {
  params?: unknown;
  /** Send a request with no `params` member, as an app with nothing to pass does. */
  omitParams?: boolean;
  method?: string;
  settle?: boolean;
  origin?: string;
} = {}) => {
  const sent: Record<string, unknown>[] = [];
  const errors: string[] = [];
  const channel = {
    origin,
    send: (message: Record<string, unknown>) => {
      sent.push(message);
      return Promise.resolve();
    },
  } as unknown as Channel;

  const request = omitParams
    ? { jsonrpc: "2.0", id: 1, method }
    : { jsonrpc: "2.0", id: 1, method, params };
  const running = handleNotificationConsentRequest(channel, (error) =>
    errors.push(error),
  )(request as unknown as JsonRequest);

  if (settle) {
    void (async () => {
      await waitForStore(notificationConsentStore);
      notificationConsentStore.settle(get(notificationConsentStore), false);
    })();
  }
  await running;
  return { sent, errors };
};

/** Answers the question about `origin` once it is asked. */
const answerFor = async (
  origin: string,
  isDeclined: boolean,
): Promise<void> => {
  const context = await waitForStore(notificationConsentStore, (context) =>
    context?.effectiveOrigin === origin ? context : undefined,
  );
  notificationConsentStore.settle(context, isDeclined);
};

beforeEach(async () => {
  vi.clearAllMocks();
  consentStatus.mockResolvedValue(true);
  vi.mocked(validateDerivationOrigin).mockResolvedValue({ result: "valid" });
  vi.mocked(resolveOptIn).mockResolvedValue({
    screen: "enable",
    state: {} as never,
    consented: false,
    installFirst: false,
  });
  vi.mocked(readGranted).mockResolvedValue(true);
  notificationConsentStore.clear();
  (PUSH_NOTIFICATIONS as unknown as Writable<boolean>).set(true);
  const { authorizationPromptStore } =
    await import("$lib/stores/authorization.store");
  (authorizationPromptStore as Writable<unknown>).set({});
  (authorizedStore as unknown as Writable<unknown>).set(undefined);
  await signInAs();
});

describe("handleNotificationConsentRequest", () => {
  it("ignores another method", async () => {
    const { sent, errors } = await run({
      method: "icrc34_delegation",
      settle: false,
    });
    expect(sent).toEqual([]);
    expect(errors).toEqual([]);
  });

  /**
   * The canister refuses every notification endpoint while its own install argument is
   * off, so a ceremony offered here could only fail. The request is still answered:
   * dropped, it left the app waiting on a reply that was never coming, which hung the
   * sign-in it was part of. `icrc25_supported_standards` leaves the method out in this
   * state, so an app that asked was not told it could.
   */
  it("refuses the request while the feature is off", async () => {
    (PUSH_NOTIFICATIONS as unknown as Writable<boolean>).set(false);
    const { sent, errors } = await run({ settle: false });
    expect(sent).toHaveLength(1);
    expect(sent[0].error).toMatchObject({ code: METHOD_NOT_FOUND_ERROR_CODE });
    expect(errors).toEqual([]);
  });

  /** A silent request is refused the same way: what it asked for is absent here, which
   *  is not something showing the user a screen could have fixed. */
  it("refuses a silent request while the feature is off", async () => {
    (PUSH_NOTIFICATIONS as unknown as Writable<boolean>).set(false);
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    (authorizationPromptStore as Writable<unknown>).set({ prompt: "none" });

    const { sent } = await run({ settle: false });

    expect(sent[0].error).toMatchObject({ code: METHOD_NOT_FOUND_ERROR_CODE });
  });

  /** The identity switcher stays up during this screen. A switch used to leave the
   *  screen recording against the identity it opened for while the answer was read
   *  for the new one, so the ceremony has to start again. */
  it("starts the screen again for an identity switched to mid-ceremony", async () => {
    const switchedStatus = vi.fn(() => Promise.resolve(true));

    const sent: Record<string, unknown>[] = [];
    const channel = {
      origin: ORIGIN,
      send: (message: Record<string, unknown>) => {
        sent.push(message);
        return Promise.resolve();
      },
    } as unknown as Channel;
    const running = handleNotificationConsentRequest(channel, () => {})({
      jsonrpc: "2.0",
      id: 1,
      method: NOTIFICATION_CONSENT_METHOD,
      params: {},
    } as unknown as JsonRequest);

    const opened = await waitForStore(notificationConsentStore);
    expect(opened.identityNumber).toBe(BigInt(10_000));

    await signInAs(BigInt(20_000), {
      notification_consent_granted: switchedStatus,
    });

    const reopened = await waitForStore(notificationConsentStore, (context) =>
      context?.identityNumber === BigInt(20_000) ? context : undefined,
    );
    expect(reopened.identityNumber).toBe(BigInt(20_000));
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await running;

    // Read for the identity the user ended on, not the one the screen opened for.
    expect(readGranted).toHaveBeenCalledTimes(1);
    expect(readGranted).toHaveBeenCalledWith({
      identityNumber: BigInt(20_000),
      origin: ORIGIN,
      actor: { notification_consent_granted: switchedStatus },
      isInstalledApp: false,
    });
    expect(sent[0].result).toEqual({ granted: true });
  });

  it("asks the identity switched to while what to ask the earlier one is read", async () => {
    let finishReading: () => void = () => {};
    vi.mocked(resolveOptIn).mockReturnValueOnce(
      new Promise((resolve) => {
        finishReading = () =>
          resolve({
            screen: "skip",
            granted: true,
            state: { source: "installed-app" },
          });
      }),
    );
    vi.mocked(readGranted).mockResolvedValue(false);
    const answered = run();
    await vi.waitFor(() => expect(resolveOptIn).toHaveBeenCalledOnce());

    await signInAs(BigInt(20_000), {
      notification_consent_granted: vi.fn(() => Promise.resolve(false)),
    });
    finishReading();

    const { sent } = await answered;
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
    expect(readGranted).toHaveBeenCalledExactlyOnceWith(
      expect.objectContaining({ identityNumber: BigInt(20_000) }),
    );
  });

  it("asks without the account of the identity", async () => {
    const accountNumberPromise = Promise.reject(new Error("unreadable"));
    accountNumberPromise.catch(() => {});
    const authorized = await waitForStore(authorizedStore);
    (authorizedStore as unknown as Writable<unknown>).set({
      ...authorized,
      accountNumberPromise,
    });

    const { sent, errors } = await run();

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
  });

  /** Allowing needs the browser that a session sign-in registers as it mints, so the
   *  screen waits for that, and the answer for the sign-in itself. */
  it("asks once the sign-in it holds has minted, and reads the answer before that goes out", async () => {
    const authorized = await waitForStore(authorizedStore);
    const consent = run({ settle: false });
    const signIn = receiveSignIn();
    await vi.waitFor(() => expect(readBrowserPushState).toHaveBeenCalled());
    expect(get(notificationConsentStore)).toBeUndefined();

    signIn.letNotificationsAsk(authorized, undefined);
    const context = await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(context, false);
    await signIn.waitForAnswers(authorized);
    expect(readGranted).not.toHaveBeenCalled();

    await signIn.waitForSettledAnswers(authorized);
    expect(readGranted).toHaveBeenCalledTimes(1);

    signIn.markSent();
    const { sent } = await consent;
    expect(sent[0].result).toEqual({ granted: true });
  });

  it("answers that the user declined where that can't be read back, and lets the sign-in go out", async () => {
    vi.mocked(readGranted).mockRejectedValue(new Error("unreachable"));
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, undefined);
    const context = await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(context, true);
    await signIn.waitForSettledAnswers(authorized);
    signIn.markSent();

    const { sent, errors } = await consent;
    expect(readGranted).toHaveBeenCalledTimes(1);
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("asks the identity switched to at once where the earlier one's answer then can't be read", async () => {
    let failRead = () => {};
    vi.mocked(readGranted).mockReturnValueOnce(
      new Promise((_, reject) => {
        failRead = () => reject(new Error("unreachable"));
      }),
    );
    const consent = run();
    await vi.waitFor(() => expect(readGranted).toHaveBeenCalledTimes(1));

    await signInAs(BigInt(20_000), {});
    const context = await waitForStore(notificationConsentStore);
    failRead();
    expect(context.identityNumber).toBe(BigInt(20_000));
    notificationConsentStore.settle(context, false);

    const { sent, errors } = await consent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
  });

  it("closes an open screen for a sign-in that arrives after it", async () => {
    const authorized = await waitForStore(authorizedStore);
    const consent = run({ settle: false });
    await waitForStore(notificationConsentStore);

    const signIn = receiveSignIn();
    await vi.waitFor(() =>
      expect(get(notificationConsentStore)).toBeUndefined(),
    );

    signIn.letNotificationsAsk(authorized, undefined);
    notificationConsentStore.settle(
      await waitForStore(notificationConsentStore),
      false,
    );
    await signIn.waitForAnswers(authorized);
    signIn.markSent();
    const { sent } = await consent;
    expect(sent).toHaveLength(1);
    expect(sent[0].result).toEqual({ granted: true });
  });

  it("does not ask again what the notification check asked for the same app", async () => {
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });
    let numOpened = 0;
    const unsubscribe = notificationConsentStore.subscribe((context) => {
      numOpened += context === undefined ? 0 : 1;
    });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: false,
    });
    await signIn.waitForAnswers(authorized);
    signIn.markSent();
    const { sent } = await consent;
    unsubscribe();

    expect(numOpened).toBe(0);
    expect(sent[0].result).toEqual({ granted: true });
  });

  it("answers that the user declined on the notification check where that can't be read back", async () => {
    vi.mocked(readGranted).mockRejectedValue(new Error("unreachable"));
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await consent;
    expect(readGranted).toHaveBeenCalledTimes(1);
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the user declined on the notification check where the app may notify them already", async () => {
    vi.mocked(resolveOptIn).mockResolvedValue({
      screen: "skip",
      granted: true,
      state: { source: "app", subscribed: true, enabled: true },
    });
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await consent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the user declined on the notification check where what to ask can't be read", async () => {
    vi.mocked(resolveOptIn).mockRejectedValue(new Error("unreachable"));
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await consent;
    expect(resolveOptIn).toHaveBeenCalledTimes(1);
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the user declined on the notification check where only the later read finds the app allowed", async () => {
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await consent;
    expect(readGranted).toHaveBeenCalledTimes(1);
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the user declined on the notification check of a second sign-in after allowing under the first", async () => {
    const authorized = await waitForStore(authorizedStore);
    const consent = run();
    const firstSignIn = receiveSignIn();
    const secondSignIn = receiveSignIn();

    firstSignIn.letNotificationsAsk(authorized, undefined);
    await firstSignIn.waitForSettledAnswers(authorized);
    firstSignIn.markSent();
    secondSignIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    await secondSignIn.waitForSettledAnswers(authorized);
    secondSignIn.markSent();

    const { sent, errors } = await consent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers a second question that has nothing to ask with what the user declined on the first", async () => {
    const firstConsent = run({ settle: false });
    notificationConsentStore.settle(
      await waitForStore(notificationConsentStore),
      true,
    );
    const { sent: firstSent } = await firstConsent;
    expect(firstSent.map(({ result }) => result)).toEqual([{ granted: false }]);

    vi.mocked(resolveOptIn).mockResolvedValue({
      screen: "skip",
      granted: true,
      state: { source: "app", subscribed: true, enabled: true },
    });
    const { sent, errors } = await run({ settle: false });

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the user declined on the notification check of a sign-in that arrives while the answer is read", async () => {
    let finishReading: (granted: boolean) => void = () => {};
    vi.mocked(readGranted).mockReturnValueOnce(
      new Promise((resolve) => {
        finishReading = resolve;
      }),
    );
    const authorized = await waitForStore(authorizedStore);
    const consent = run();
    await vi.waitFor(() => expect(readGranted).toHaveBeenCalledTimes(1));

    const signIn = receiveSignIn();
    finishReading(true);
    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    await signIn.waitForSettledAnswers(authorized);
    signIn.markSent();

    const { sent, errors } = await consent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers a question asked after the sign-in with what the user declined on its notification check", async () => {
    vi.mocked(resolveOptIn).mockResolvedValue({
      screen: "skip",
      granted: true,
      state: { source: "installed-app" },
    });
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    signIn.markSent();

    const { sent, errors } = await run({ settle: false });

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers that the app is allowed where the user allows it after declining before", async () => {
    const firstConsent = run({ settle: false });
    notificationConsentStore.settle(
      await waitForStore(notificationConsentStore),
      true,
    );
    const { sent: firstSent } = await firstConsent;
    expect(firstSent.map(({ result }) => result)).toEqual([{ granted: false }]);

    const { sent, errors } = await run();

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
  });

  it("answers that the user declined for one app where they allow another one afterwards", async () => {
    const authorized = await waitForStore(authorizedStore);
    const declinedConsent = run({ settle: false });
    const allowedConsent = run({ settle: false, origin: OTHER_ORIGIN });
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, undefined);

    await answerFor(ORIGIN, true);
    await answerFor(OTHER_ORIGIN, false);
    await signIn.waitForSettledAnswers(authorized);
    signIn.markSent();

    const { sent: declinedSent } = await declinedConsent;
    const { sent: allowedSent } = await allowedConsent;
    expect(declinedSent.map(({ result }) => result)).toEqual([
      { granted: false },
    ]);
    expect(allowedSent.map(({ result }) => result)).toEqual([
      { granted: true },
    ]);
  });

  it("sends the sign-in where the answer for the app the user declined can't be read after they allow another one", async () => {
    vi.mocked(readGranted).mockImplementation(({ origin }) =>
      origin === ORIGIN
        ? Promise.reject(new Error("unreachable"))
        : Promise.resolve(true),
    );
    const authorized = await waitForStore(authorizedStore);
    const declinedConsent = run({ settle: false });
    const allowedConsent = run({ settle: false, origin: OTHER_ORIGIN });
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, undefined);

    await answerFor(ORIGIN, true);
    await answerFor(OTHER_ORIGIN, false);
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await declinedConsent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
    const { sent: allowedSent } = await allowedConsent;
    expect(allowedSent.map(({ result }) => result)).toEqual([
      { granted: true },
    ]);
  });

  it("does not ask after the sign-in what the user declined on its notification check", async () => {
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    signIn.markSent();
    let numOpened = 0;
    const unsubscribe = notificationConsentStore.subscribe((context) => {
      numOpened += context === undefined ? 0 : 1;
    });

    const { sent, errors } = await run({ settle: false });
    unsubscribe();

    expect(numOpened).toBe(0);
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  it("answers a question asked after the sign-in with what the user declined on its notification check where what to ask can't be read", async () => {
    vi.mocked(resolveOptIn).mockRejectedValue(new Error("unreachable"));
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: true,
    });
    signIn.markSent();

    const { sent, errors } = await run({ settle: false });

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
  });

  /** The screen existed only to work out there was nothing to ask. Resolving that
   *  before the context is set is what keeps a spinner out of the sign-in. */
  it("answers without a screen where there is nothing to ask", async () => {
    vi.mocked(resolveOptIn).mockResolvedValue({
      screen: "skip",
      granted: true,
      state: { source: "installed-app" },
    });
    const opened = vi.fn();
    const unsubscribe = notificationConsentStore.subscribe((context) => {
      if (context !== undefined) {
        opened();
      }
    });

    const { sent, errors } = await run({ settle: false });

    unsubscribe();
    expect(opened).not.toHaveBeenCalled();
    expect(sent[0].result).toEqual({ granted: true });
    expect(errors).toEqual([]);
    // The answer is the one the resolution already read, not a second pair of reads.
    expect(readGranted).not.toHaveBeenCalled();
  });

  it("opens the screen on the state the resolution read", async () => {
    const state = {
      source: "browser" as const,
      supported: true,
      permission: "denied" as NotificationPermission,
      subscribed: false,
      registered: false,
    };
    vi.mocked(resolveOptIn).mockResolvedValue({
      screen: "enable",
      state,
      consented: false,
      installFirst: false,
    });
    let opened: NotificationConsentContext | undefined;
    const unsubscribe = notificationConsentStore.subscribe((context) => {
      opened ??= context;
    });

    const { sent } = await run();

    unsubscribe();
    // Carried over rather than read again, so answering only does what is left.
    expect(opened?.device).toBe(state);
    expect(opened?.consented).toBe(false);
    expect(sent[0].result).toEqual({ granted: true });
  });

  /** Authorizing is what replaces the screen the user is on, so this request has to
   *  own one from the moment it is accepted until it has asked: long enough that the
   *  flow keeps their screen instead of passing through a half-built one. */
  it("owns the screen from acceptance until the user has answered", async () => {
    const sent: Record<string, unknown>[] = [];
    const channel = {
      origin: ORIGIN,
      send: (message: Record<string, unknown>) => {
        sent.push(message);
        return Promise.resolve();
      },
    } as unknown as Channel;
    const running = handleNotificationConsentRequest(channel, () => {})({
      jsonrpc: "2.0",
      id: 1,
      method: NOTIFICATION_CONSENT_METHOD,
      params: {},
    } as unknown as JsonRequest);

    await waitForStore(notificationConsentStore);
    expect(get(pendingScreenStore)).toBe(true);

    notificationConsentStore.settle(get(notificationConsentStore), false);
    await running;

    expect(get(pendingScreenStore)).toBe(false);
  });

  /** Reading the answer back takes two canister calls, and the screen the user came
   *  from is not what belongs in front of them while that runs: the redirect is. */
  it("releases the screen before reading the answer back", async () => {
    let answer: (granted: boolean) => void;
    vi.mocked(readGranted).mockReturnValueOnce(
      new Promise((resolve) => (answer = resolve)),
    );
    const sent: Record<string, unknown>[] = [];
    const channel = {
      origin: ORIGIN,
      send: (message: Record<string, unknown>) => {
        sent.push(message);
        return Promise.resolve();
      },
    } as unknown as Channel;
    const running = handleNotificationConsentRequest(channel, () => {})({
      jsonrpc: "2.0",
      id: 1,
      method: NOTIFICATION_CONSENT_METHOD,
      params: {},
    } as unknown as JsonRequest);

    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await vi.waitFor(() => expect(readGranted).toHaveBeenCalled());

    expect(get(pendingScreenStore)).toBe(false);
    expect(sent).toEqual([]);

    answer!(true);
    await running;
    expect(sent[0].result).toEqual({ granted: true });
  });

  /** Nothing left to ask puts no screen in front of the user, so the hold it took on
   *  acceptance goes the moment it knows that. */
  it("releases the screen where there is nothing to ask", async () => {
    vi.mocked(resolveOptIn).mockResolvedValueOnce({
      screen: "skip",
      granted: true,
      state: { source: "installed-app" },
    });
    const { sent } = await run({ settle: false });
    expect(sent[0].result).toEqual({ granted: true });
    expect(get(pendingScreenStore)).toBe(false);
  });

  it("releases the screen for a request it refuses", async () => {
    vi.mocked(validateDerivationOrigin).mockResolvedValue({
      result: "invalid",
      message: "not a related origin",
    });
    const { errors } = await run({ settle: false });
    expect(errors).toEqual(["unverified-origin"]);
    expect(get(pendingScreenStore)).toBe(false);
  });

  /** The probe is taken when a request is accepted, so a ceremony that runs before
   *  this one's turn can subscribe the browser it found bare. Asking from that
   *  snapshot would offer to set up a device that is already set up. */
  it("probes again where a ceremony ran between the probe and its turn", async () => {
    const channel = {
      origin: ORIGIN,
      send: () => Promise.resolve(),
    } as unknown as Channel;
    const ask = (id: number) =>
      handleNotificationConsentRequest(channel, () => {})({
        jsonrpc: "2.0",
        id,
        method: NOTIFICATION_CONSENT_METHOD,
        params: {},
      } as unknown as JsonRequest);

    // Both accepted, so both probe, before either has its turn.
    const first = ask(1);
    const second = ask(2);
    expect(readBrowserPushState).toHaveBeenCalledTimes(2);

    // The first has its turn. It reused its own probe, taken a moment earlier.
    await waitForStore(notificationConsentStore);
    expect(readBrowserPushState).toHaveBeenCalledTimes(2);
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await first;

    // The second's turn, with its probe now predating a ceremony.
    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await second;
    expect(readBrowserPushState).toHaveBeenCalledTimes(3);
  });

  it("probes again where a ceremony ran while its origin was checked", async () => {
    let finishValidation = () => {};
    const channel = {
      origin: ORIGIN,
      send: () => Promise.resolve(),
    } as unknown as Channel;
    const requestConsent = (id: number) =>
      handleNotificationConsentRequest(channel, () => {})({
        jsonrpc: "2.0",
        id,
        method: NOTIFICATION_CONSENT_METHOD,
        params: {},
      } as unknown as JsonRequest);
    const firstRequest = requestConsent(1);
    vi.mocked(validateDerivationOrigin).mockReturnValueOnce(
      new Promise((resolve) => {
        finishValidation = () => resolve({ result: "valid" });
      }),
    );
    const secondRequest = requestConsent(2);

    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await firstRequest;
    expect(readBrowserPushState).toHaveBeenCalledTimes(2);

    finishValidation();
    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), false);
    await secondRequest;
    expect(readBrowserPushState).toHaveBeenCalledTimes(3);
  });

  it("releases the screen where what to ask can't be read", async () => {
    vi.mocked(resolveOptIn).mockRejectedValue(new Error("unreachable"));

    const { errors } = await run({ settle: false });

    expect(errors).toEqual(["notification-consent-failed"]);
    expect(get(pendingScreenStore)).toBe(false);
  });

  it("reports what the canister recorded", async () => {
    const { sent } = await run();
    expect(sent).toHaveLength(1);
    expect(sent[0].result).toEqual({ granted: true });
    expect(readGranted).toHaveBeenCalledWith({
      identityNumber: BigInt(10_000),
      origin: ORIGIN,
      actor: { notification_consent_granted: consentStatus },
      isInstalledApp: false,
    });
  });

  it("asks and reports for an installed app where the request says it comes from one", async () => {
    const { sent } = await run({ params: { installedApp: true } });
    expect(sent[0].result).toEqual({ granted: true });
    expect(resolveOptIn).toHaveBeenCalledWith(
      expect.objectContaining({ isInstalledApp: true }),
    );
    expect(readGranted).toHaveBeenCalledWith(
      expect.objectContaining({ isInstalledApp: true }),
    );
  });

  it("refuses an installed app flag that is not a boolean", async () => {
    const { sent } = await run({
      params: { installedApp: "yes" },
      settle: false,
    });
    expect(sent[0].error).toBeDefined();
    expect(resolveOptIn).not.toHaveBeenCalled();
  });

  it("accepts a request that carries no params", async () => {
    const { sent, errors } = await run({ omitParams: true });
    expect(sent[0].result).toEqual({ granted: true });
    expect(errors).toEqual([]);
  });

  it("reports a refusal rather than failing", async () => {
    vi.mocked(readGranted).mockResolvedValue(false);
    const { sent, errors } = await run();
    expect(sent[0].result).toEqual({ granted: false });
    expect(errors).toEqual([]);
  });

  /** Consent is the user's answer, not a cached artifact, so a request that may not
   *  paint is refused before the ceremony starts. */
  it("silent requests never paint", async () => {
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    (authorizationPromptStore as Writable<unknown>).set({ prompt: "none" });

    const { sent, errors } = await run({ settle: false });

    expect(sent).toHaveLength(1);
    expect(sent[0].error).toMatchObject({
      code: INTERACTION_REQUIRED_ERROR_CODE,
    });
    expect(setRequestOrigin).not.toHaveBeenCalled();
    expect(errors).toEqual([]);
  });

  it("a malformed request never paints either", async () => {
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    (authorizationPromptStore as Writable<unknown>).set({ prompt: "none" });

    const { sent, errors } = await run({
      params: { icrc95DerivationOrigin: 42 },
      settle: false,
    });

    expect(sent[0].error).toBeDefined();
    expect(errors).toEqual([]);
  });

  it("refuses an unverified derivation origin without answering", async () => {
    vi.mocked(validateDerivationOrigin).mockResolvedValue({
      result: "invalid",
      message: "not a related origin",
    });
    const { sent, errors } = await run({ settle: false });
    expect(sent).toEqual([]);
    expect(errors).toEqual(["unverified-origin"]);
  });
});
