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
vi.mock("$lib/utils/notifications/enableNotifications", () => ({
  turnOnNotifications: vi.fn(() => Promise.resolve({ status: "enabled" })),
  turnsOnWithoutPress: vi.fn(() => true),
}));
vi.mock("$lib/utils/analytics/analytics", () => ({
  analytics: { event: vi.fn() },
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
    isOneClickStore: writable(false),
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
  type NotificationConsentOutcome,
} from "$lib/stores/notificationConsent.store";
import { notificationDeclinesStore } from "$lib/stores/notificationDeclines.store";
import {
  turnOnNotifications,
  turnsOnWithoutPress,
} from "$lib/utils/notifications/enableNotifications";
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
import { authenticationStore } from "$lib/stores/authentication.store";
import {
  authorizedStore,
  isOneClickStore,
} from "$lib/stores/authorization.store";
import { analytics } from "$lib/utils/analytics/analytics";
import { receiveSignIn } from "$lib/stores/signInQuestions.store";

const consentStatus = vi.fn(() => Promise.resolve(true));

const signInAs = (
  identityNumber = BigInt(10_000),
  actor: unknown = { notification_consent_granted: consentStatus },
) => {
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
  outcome = "enabled",
  origin = ORIGIN,
}: {
  params?: unknown;
  /** Send a request with no `params` member, as an app with nothing to pass does. */
  omitParams?: boolean;
  method?: string;
  settle?: boolean;
  outcome?: NotificationConsentOutcome;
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
      notificationConsentStore.settle(get(notificationConsentStore), outcome);
    })();
  }
  await running;
  return { sent, errors };
};

/** Answers the question about `origin` once it is asked. */
const answerFor = async (
  origin: string,
  outcome: NotificationConsentOutcome,
): Promise<void> => {
  const context = await waitForStore(notificationConsentStore, (context) =>
    context?.effectiveOrigin === origin ? context : undefined,
  );
  notificationConsentStore.settle(context, outcome);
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
  vi.mocked(readBrowserPushState).mockResolvedValue({
    supported: true,
    permission: "default",
  });
  vi.mocked(readGranted).mockResolvedValue(true);
  vi.mocked(turnOnNotifications).mockResolvedValue({ status: "enabled" });
  vi.mocked(turnsOnWithoutPress).mockReturnValue(true);
  notificationConsentStore.clear();
  notificationDeclinesStore.forget(BigInt(10_000), ORIGIN);
  notificationDeclinesStore.forget(BigInt(20_000), ORIGIN);
  notificationDeclinesStore.takeAllowed(BigInt(10_000), ORIGIN);
  (PUSH_NOTIFICATIONS as unknown as Writable<boolean>).set(true);
  const { authorizationPromptStore } =
    await import("$lib/stores/authorization.store");
  (authorizationPromptStore as Writable<unknown>).set({});
  (isOneClickStore as unknown as Writable<boolean>).set(false);
  (authorizedStore as unknown as Writable<unknown>).set(undefined);
  signInAs();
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

    signInAs(BigInt(20_000), { notification_consent_granted: switchedStatus });

    const reopened = await waitForStore(notificationConsentStore, (context) =>
      context?.identityNumber === BigInt(20_000) ? context : undefined,
    );
    expect(reopened.identityNumber).toBe(BigInt(20_000));
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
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
    const answered = run({ outcome: "declined" });
    await vi.waitFor(() => expect(resolveOptIn).toHaveBeenCalledOnce());

    signInAs(BigInt(20_000), { notification_consent_granted: consentStatus });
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
    (authorizedStore as unknown as Writable<unknown>).set({
      identity: get(authenticationStore)?.identity,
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
    await new Promise((resolve) => setTimeout(resolve));
    expect(get(notificationConsentStore)).toBeUndefined();

    signIn.letNotificationsAsk(authorized, undefined);
    const context = await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(context, "enabled");
    await signIn.waitForAnswers(authorized);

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
    notificationConsentStore.settle(context, "declined");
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
    notificationConsentStore.settle(context, "enabled");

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
      "enabled",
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

  it("reads the answer again where allowing on the notification check is not visible yet", async () => {
    vi.mocked(readGranted).mockResolvedValueOnce(false);
    const authorized = await waitForStore(authorizedStore);
    const signIn = receiveSignIn();
    const consent = run({ settle: false });

    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: false,
    });
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent } = await consent;
    expect(readGranted).toHaveBeenCalledTimes(2);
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

  it("answers that the user declined at an earlier sign-in where what to ask can't be read", async () => {
    vi.mocked(resolveOptIn).mockRejectedValue(new Error("unreachable"));
    notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);

    const { sent, errors } = await run({ settle: false });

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
      "declined",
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

  it("does not ask again what the user allowed on the notification check of a sign-in that arrives while what to ask is read", async () => {
    let finishResolving: () => void = () => {};
    vi.mocked(resolveOptIn).mockReturnValueOnce(
      new Promise((resolve) => {
        finishResolving = () =>
          resolve({
            screen: "enable",
            state: { source: "installed-app" },
            consented: false,
            installFirst: false,
          });
      }),
    );
    const opened = vi.fn();
    const unsubscribe = notificationConsentStore.subscribe((context) => {
      if (context !== undefined) {
        opened();
      }
    });
    const authorized = await waitForStore(authorizedStore);
    const consent = run({ settle: false });
    await vi.waitFor(() => expect(resolveOptIn).toHaveBeenCalledTimes(1));

    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, {
      origin: ORIGIN,
      isDeclined: false,
    });
    finishResolving();
    await signIn.waitForSettledAnswers(authorized);
    signIn.markSent();

    const { sent, errors } = await consent;
    unsubscribe();
    expect(opened).not.toHaveBeenCalled();
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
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
      "declined",
    );
    const { sent: firstSent } = await firstConsent;
    expect(firstSent.map(({ result }) => result)).toEqual([{ granted: false }]);

    notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
    const { sent, errors } = await run({ settle: false });

    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
  });

  it("answers that the user declined for one app where they allow another one afterwards", async () => {
    const authorized = await waitForStore(authorizedStore);
    const declinedConsent = run({ settle: false });
    const allowedConsent = run({ settle: false, origin: OTHER_ORIGIN });
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, undefined);

    await answerFor(ORIGIN, "declined");
    await answerFor(OTHER_ORIGIN, "enabled");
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

    await answerFor(ORIGIN, "declined");
    await answerFor(OTHER_ORIGIN, "enabled");
    void signIn.waitForSettledAnswers(authorized).then(signIn.markSent);

    const { sent, errors } = await declinedConsent;
    expect(errors).toEqual([]);
    expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
    const { sent: allowedSent } = await allowedConsent;
    expect(allowedSent.map(({ result }) => result)).toEqual([
      { granted: true },
    ]);
  });

  it("fails where the answer can't be read after the user declined one question and allowed the next in a 1-click sign-in", async () => {
    (isOneClickStore as unknown as Writable<boolean>).set(true);
    vi.mocked(readGranted).mockRejectedValueOnce(new Error("no replica"));
    const authorized = await waitForStore(authorizedStore);
    const declinedConsent = run({ settle: false });
    const allowedConsent = run({ settle: false });
    const signIn = receiveSignIn();
    signIn.letNotificationsAsk(authorized, undefined);

    const declinedContext = await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(declinedContext, "declined");
    const allowedContext = await waitForStore(
      notificationConsentStore,
      (context) => (context !== declinedContext ? context : undefined),
    );
    notificationConsentStore.settle(allowedContext, "enabled");
    void signIn.waitForSettledAnswers(authorized);

    const { sent, errors } = await declinedConsent;
    expect(sent).toEqual([]);
    expect(errors).toEqual(["notification-consent-failed"]);

    signIn.markSent();
    await allowedConsent;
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

    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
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
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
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
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
    await first;

    // The second's turn, with its probe now predating a ceremony.
    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
    await second;
    expect(readBrowserPushState).toHaveBeenCalledTimes(3);
  });

  it("reads the answer again where turning notifications on is not visible yet", async () => {
    vi.mocked(readGranted).mockResolvedValueOnce(false);

    const { sent } = await run();

    expect(readGranted).toHaveBeenCalledTimes(2);
    expect(sent[0].result).toEqual({ granted: true });
  });

  it("tells the app no where turning notifications on never becomes visible", async () => {
    vi.useFakeTimers();
    try {
      vi.mocked(readGranted).mockResolvedValue(false);

      const answered = run();
      await vi.advanceTimersByTimeAsync(10_000);
      const { sent, errors } = await answered;

      expect(readGranted).toHaveBeenCalledTimes(4);
      expect(sent[0].result).toEqual({ granted: false });
      expect(errors).toEqual([]);
    } finally {
      vi.useRealTimers();
    }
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
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
    await firstRequest;
    expect(readBrowserPushState).toHaveBeenCalledTimes(2);

    finishValidation();
    await waitForStore(notificationConsentStore);
    notificationConsentStore.settle(get(notificationConsentStore), "enabled");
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

  it("reports a refusal rather than failing, read once", async () => {
    vi.mocked(readGranted).mockResolvedValue(false);
    const { sent, errors } = await run({ outcome: "unfinished" });
    expect(readGranted).toHaveBeenCalledTimes(1);
    expect(sent[0].result).toEqual({ granted: false });
    expect(errors).toEqual([]);
  });

  describe('after a "Not now"', () => {
    const countScreens = () => {
      const opened = vi.fn();
      const unsubscribe = notificationConsentStore.subscribe((context) => {
        if (context !== undefined) {
          opened();
        }
      });
      return { opened, unsubscribe };
    };

    it("tells the app no without asking again", async () => {
      vi.mocked(readGranted).mockResolvedValue(false);
      await run({ outcome: "declined" });
      const { opened, unsubscribe } = countScreens();

      const { sent, errors } = await run({ settle: false });

      unsubscribe();
      expect(opened).not.toHaveBeenCalled();
      expect(sent[0].result).toEqual({ granted: false });
      expect(errors).toEqual([]);
      expect(get(pendingScreenStore)).toBe(false);
    });

    it("keeps none given in a 1-click sign-in", async () => {
      (isOneClickStore as unknown as Writable<boolean>).set(true);
      vi.mocked(readGranted).mockResolvedValue(false);

      const { sent } = await run({ outcome: "declined" });

      expect(sent[0].result).toEqual({ granted: false });
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        false,
      );
    });

    it("answers one request in a 1-click sign-in where it was given just before", async () => {
      (isOneClickStore as unknown as Writable<boolean>).set(true);
      notificationDeclinesStore.declineOnce(BigInt(10_000), ORIGIN);
      vi.mocked(readGranted).mockResolvedValueOnce(false);
      const { opened, unsubscribe } = countScreens();

      const { sent } = await run({ settle: false });

      expect(sent[0].result).toEqual({ granted: false });
      expect(opened).not.toHaveBeenCalled();

      await run();

      unsubscribe();
      expect(opened).toHaveBeenCalledTimes(1);
    });

    it("asks in a 1-click sign-in where it was given on another sign-in", async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      (isOneClickStore as unknown as Writable<boolean>).set(true);
      const { opened, unsubscribe } = countScreens();

      const { sent } = await run();

      unsubscribe();
      expect(opened).toHaveBeenCalledTimes(1);
      expect(sent[0].result).toEqual({ granted: true });
    });

    it('asks again after an answer that was not a "Not now"', async () => {
      await run({ outcome: "unfinished" });
      const { opened, unsubscribe } = countScreens();

      await run();

      unsubscribe();
      expect(opened).toHaveBeenCalledTimes(1);
    });

    it("forgets it once the app may notify", async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      vi.mocked(resolveOptIn).mockResolvedValueOnce({
        screen: "skip",
        granted: true,
        state: { source: "installed-app" },
      });

      const { sent } = await run({ settle: false });

      expect(sent[0].result).toEqual({ granted: true });
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        false,
      );
    });

    it("forgets it where the app may notify by the time the answer is read back", async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      vi.mocked(readGranted).mockResolvedValue(true);

      const { sent } = await run({ settle: false });

      expect(sent[0].result).toEqual({ granted: true });
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        false,
      );
    });

    it("forgets it where the sign-in before the request repaired this device", async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      const { opened, unsubscribe } = countScreens();

      const { sent } = await run({ settle: false });

      unsubscribe();
      expect(opened).not.toHaveBeenCalled();
      expect(sent[0].result).toEqual({ granted: true });
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        false,
      );
    });

    it("keeps it where the browser can't notify", async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      vi.mocked(resolveOptIn).mockResolvedValueOnce({
        screen: "skip",
        granted: false,
        state: { source: "installed-app" },
      });

      const { sent } = await run({ settle: false });

      expect(sent[0].result).toEqual({ granted: false });
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        true,
      );
    });

    it("does not keep what was allowed on the Continue screen for a later request", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      vi.mocked(resolveOptIn).mockResolvedValueOnce({
        screen: "skip",
        granted: true,
        state: { source: "installed-app" },
      });
      await run({ settle: false });
      const { opened, unsubscribe } = countScreens();

      await run();

      unsubscribe();
      expect(opened).toHaveBeenCalledTimes(1);
      expect(turnOnNotifications).not.toHaveBeenCalled();
    });

    it("does not keep what was allowed on the Continue screen where the request fails", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      vi.mocked(resolveOptIn).mockRejectedValueOnce(new Error("offline"));

      const { sent, errors } = await run({ settle: false });

      expect(sent).toEqual([]);
      expect(errors).toEqual(["notification-consent-failed"]);
      expect(
        notificationDeclinesStore.takeAllowed(BigInt(10_000), ORIGIN),
      ).toBe(false);
    });

    it("does not keep what was allowed on the Continue screen where the derivation origin is refused", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      vi.mocked(validateDerivationOrigin).mockResolvedValueOnce({
        result: "invalid",
        message: "not listed",
      });

      const { errors } = await run({ settle: false });

      expect(errors).toEqual(["unverified-origin"]);
      expect(
        notificationDeclinesStore.takeAllowed(BigInt(10_000), ORIGIN),
      ).toBe(false);
    });

    it.each([
      {
        during: "the app's state is read",
        arrange: (switchIdentity: () => void) => {
          notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
          vi.mocked(resolveOptIn).mockImplementationOnce(() => {
            switchIdentity();
            return Promise.resolve({
              screen: "enable",
              state: { source: "installed-app" },
              consented: false,
              installFirst: false,
            });
          });
        },
      },
      {
        during: "notifications are turned on",
        arrange: (switchIdentity: () => void) => {
          notificationDeclinesStore.allow(
            BigInt(10_000),
            ORIGIN,
            BigInt(10_000),
          );
          vi.mocked(turnOnNotifications).mockImplementationOnce(() => {
            switchIdentity();
            return Promise.resolve({ status: "enabled" });
          });
        },
      },
    ])("asks the identity switched to while $during", async ({ arrange }) => {
      arrange(() => signInAs(BigInt(20_000), {}));
      const asked: bigint[] = [];
      const unsubscribe = notificationConsentStore.subscribe((context) => {
        if (context !== undefined) {
          asked.push(context.identityNumber);
        }
      });

      const { sent } = await run();

      unsubscribe();
      expect(asked).toEqual([BigInt(20_000)]);
      expect(readGranted).toHaveBeenCalledTimes(1);
      expect(readGranted).toHaveBeenCalledWith(
        expect.objectContaining({ identityNumber: BigInt(20_000) }),
      );
      expect(sent[0].result).toEqual({ granted: true });
    });

    it.each([
      {
        where: "on the Continue screen",
        arrange: () =>
          notificationDeclinesStore.allow(
            BigInt(10_000),
            ORIGIN,
            BigInt(10_000),
          ),
        numScreens: 0,
      },
      {
        where: "on the consent screen",
        arrange: () => undefined,
        numScreens: 1,
      },
    ])(
      "answers for the identity switched to while what was allowed $where is read back",
      async ({ arrange, numScreens }) => {
        notificationDeclinesStore.decline(BigInt(20_000), ORIGIN);
        vi.mocked(readGranted).mockResolvedValue(false);
        arrange();
        vi.mocked(readGranted).mockImplementationOnce(() => {
          signInAs(BigInt(20_000), {});
          return Promise.resolve(true);
        });
        const { opened, unsubscribe } = countScreens();

        const { sent } = await run({ settle: numScreens > 0 });

        unsubscribe();
        expect(opened).toHaveBeenCalledTimes(numScreens);
        expect(sent).toHaveLength(1);
        expect(sent[0].result).toEqual({ granted: false });
      },
    );

    it.each([
      {
        during: "what was allowed on the consent screen is read back",
        arrange: (switchIdentity: () => void) => {
          vi.mocked(readGranted).mockImplementationOnce(() => {
            switchIdentity();
            return Promise.resolve(true);
          });
        },
        numScreens: 1,
      },
      {
        during: "what was allowed on the Continue screen is read back",
        arrange: (switchIdentity: () => void) => {
          notificationDeclinesStore.allow(
            BigInt(10_000),
            ORIGIN,
            BigInt(10_000),
          );
          vi.mocked(readGranted).mockImplementationOnce(() => {
            switchIdentity();
            return Promise.resolve(true);
          });
        },
        numScreens: 0,
      },
      {
        during: "notifications are turned on without a screen",
        arrange: (switchIdentity: () => void) => {
          notificationDeclinesStore.allow(
            BigInt(10_000),
            ORIGIN,
            BigInt(10_000),
          );
          vi.mocked(turnOnNotifications).mockImplementationOnce(() => {
            switchIdentity();
            return Promise.resolve({ status: "enabled" });
          });
        },
        numScreens: 0,
      },
    ])(
      "answers from the browser as it is now for the identity switched to while $during",
      async ({ arrange, numScreens }) => {
        // This identity may notify already, on a browser the first identity subscribes.
        notificationDeclinesStore.decline(BigInt(20_000), ORIGIN);
        vi.mocked(resolveOptIn).mockImplementation(async ({ browser }) => {
          const isSubscribed = (await browser)?.endpoint !== undefined;
          return isSubscribed
            ? {
                screen: "skip",
                granted: true,
                state: { source: "installed-app" },
              }
            : {
                screen: "enable",
                state: { source: "installed-app" },
                consented: false,
                installFirst: false,
              };
        });
        arrange(() => {
          vi.mocked(readBrowserPushState).mockResolvedValue({
            supported: true,
            permission: "granted",
            endpoint: "https://push.example.com/subscription",
          });
          signInAs(BigInt(20_000), {});
        });
        const { opened, unsubscribe } = countScreens();

        const { sent } = await run({ settle: numScreens > 0 });

        unsubscribe();
        expect(sent).toHaveLength(1);
        expect(sent[0].result).toEqual({ granted: true });
        expect(opened).toHaveBeenCalledTimes(numScreens);
        expect(readBrowserPushState).toHaveBeenCalledTimes(2);
        expect(resolveOptIn).toHaveBeenLastCalledWith(
          expect.objectContaining({ identityNumber: BigInt(20_000) }),
        );
      },
    );

    it("does not keep what an identity allowed once the user switched to another", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      vi.mocked(resolveOptIn).mockImplementationOnce(() => {
        signInAs(BigInt(20_000), {});
        return Promise.resolve({
          screen: "enable",
          state: { source: "installed-app" },
          consented: false,
          installFirst: false,
        });
      });
      await run();

      expect(
        notificationDeclinesStore.takeAllowed(BigInt(10_000), ORIGIN),
      ).toBe(false);
    });

    it('follows the "Not now" of the identity switched to where the earlier one\'s notifications are turned on after it', async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      let finishTurningOn: () => void = () => {};
      vi.mocked(turnOnNotifications).mockReturnValueOnce(
        new Promise((resolve) => {
          finishTurningOn = () => resolve({ status: "enabled" });
        }),
      );
      let finishReading: (granted: boolean) => void = () => {};
      vi.mocked(readGranted).mockReturnValueOnce(
        new Promise((resolve) => {
          finishReading = resolve;
        }),
      );
      const consent = run({ outcome: "declined" });
      await vi.waitFor(() => expect(turnOnNotifications).toHaveBeenCalled());

      signInAs(BigInt(20_000), {});
      await vi.waitFor(() => expect(readGranted).toHaveBeenCalled());
      finishTurningOn();
      await new Promise((resolve) => setTimeout(resolve));
      finishReading(true);

      const { sent } = await consent;
      expect(sent[0].result).toEqual({ granted: false });
    });

    it("answers that the user declined on the notification check of a sign-in that arrives while what they allowed is turned on", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      let finishTurningOn: () => void = () => {};
      vi.mocked(turnOnNotifications).mockReturnValueOnce(
        new Promise((resolve) => {
          finishTurningOn = () => resolve({ status: "enabled" });
        }),
      );
      const authorized = await waitForStore(authorizedStore);
      const consent = run({ settle: false });
      await vi.waitFor(() => expect(turnOnNotifications).toHaveBeenCalled());

      const signIn = receiveSignIn();
      signIn.letNotificationsAsk(authorized, {
        origin: ORIGIN,
        isDeclined: true,
      });
      finishTurningOn();
      await signIn.waitForSettledAnswers(authorized);
      signIn.markSent();

      const { sent, errors } = await consent;
      expect(errors).toEqual([]);
      expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
    });

    it("does not keep what an identity allowed where the user switched to another before the app asked", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      signInAs(BigInt(20_000), {});

      const { sent } = await run();

      expect(sent[0].result).toEqual({ granted: true });
      expect(
        notificationDeclinesStore.takeAllowed(BigInt(10_000), ORIGIN),
      ).toBe(false);
    });

    it("leaves the notification check open for a sign-in that arrives while turning on what the user allowed fails", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      let failTurningOn: () => void = () => {};
      vi.mocked(turnOnNotifications).mockReturnValueOnce(
        new Promise((_, reject) => {
          failTurningOn = () => reject(new Error("offline"));
        }),
      );
      const authorized = await waitForStore(authorizedStore);
      const consent = run({ settle: false });
      await vi.waitFor(() => expect(turnOnNotifications).toHaveBeenCalled());

      const signIn = receiveSignIn();
      const checkContext: NotificationConsentContext = {
        effectiveOrigin: ORIGIN,
        identityNumber: BigInt(10_000),
        actor: {} as never,
        device: { source: "installed-app" },
        consented: true,
        installFirst: false,
        isRepair: true,
        disabledInstalledApps: undefined,
        isTurnedOn: false,
      };
      notificationConsentStore.setContext(checkContext);
      failTurningOn();
      await new Promise((resolve) => setTimeout(resolve));
      expect(get(notificationConsentStore)).toEqual(checkContext);

      notificationConsentStore.clear();
      signIn.letNotificationsAsk(authorized, undefined);
      notificationConsentStore.settle(
        await waitForStore(notificationConsentStore),
        "enabled",
      );
      await signIn.waitForSettledAnswers(authorized);
      signIn.markSent();
      const { sent } = await consent;
      expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
    });

    it("turns notifications on without a screen where the user allowed them on the Continue screen", async () => {
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
      const { opened, unsubscribe } = countScreens();

      const { sent } = await run({ settle: false });

      unsubscribe();
      expect(opened).not.toHaveBeenCalled();
      expect(turnOnNotifications).toHaveBeenCalledTimes(1);
      expect(sent[0].result).toEqual({ granted: true });
    });

    it.each([
      {
        reason: "the browser's prompt needs a press",
        arrange: () => vi.mocked(turnsOnWithoutPress).mockReturnValue(false),
        attempts: 0,
      },
      {
        reason: "ICP Alerts has to be installed",
        arrange: () =>
          vi.mocked(resolveOptIn).mockResolvedValue({
            screen: "enable",
            state: { source: "app", subscribed: false, enabled: false },
            consented: false,
            installFirst: true,
          }),
        attempts: 0,
      },
      {
        reason: "ICP Alerts turns out to be gone",
        arrange: () =>
          vi
            .mocked(turnOnNotifications)
            .mockResolvedValue({ status: "install-required" }),
        attempts: 1,
      },
      {
        reason: "turning them on fails",
        arrange: () =>
          vi
            .mocked(turnOnNotifications)
            .mockRejectedValue(new Error("offline")),
        attempts: 1,
      },
    ])(
      "opens the screen for an app allowed on the Continue screen where $reason",
      async ({ arrange, attempts }) => {
        arrange();
        notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));
        const { opened, unsubscribe } = countScreens();

        const { sent } = await run();

        unsubscribe();
        expect(turnOnNotifications).toHaveBeenCalledTimes(attempts);
        expect(opened).toHaveBeenCalledTimes(1);
        expect(sent[0].result).toEqual({ granted: true });
      },
    );
  });

  describe("on a switch of identity whose account is still being read", () => {
    /** Signs in as the other identity, which is authorized once the returned function is
     *  called, on the regular flow as `authorizationStore.authorize` sets it. */
    const startSwitch = (): (() => void) => {
      const identity = {};
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber: BigInt(20_000),
        identity,
        actor: {},
      });
      return () => {
        (isOneClickStore as unknown as Writable<boolean>).set(false);
        (authorizedStore as unknown as Writable<unknown>).set({
          identity,
          accountNumberPromise: Promise.resolve(undefined),
        });
      };
    };

    /** Records which identities the screen opens for from now on, and answers "Not now" to
     *  each. */
    const declineEveryQuestion = () => {
      const openContext = get(notificationConsentStore);
      const askedIdentityNumbers: bigint[] = [];
      const unsubscribe = notificationConsentStore.subscribe((context) => {
        if (context !== undefined && context !== openContext) {
          askedIdentityNumbers.push(context.identityNumber);
          queueMicrotask(() =>
            notificationConsentStore.settle(context, "declined"),
          );
        }
      });
      return { askedIdentityNumbers, unsubscribe };
    };

    const waitUntilAsked = () => waitForStore(notificationConsentStore);

    it('keeps a "Not now" given after switching from a 1-click sign-in', async () => {
      (isOneClickStore as unknown as Writable<boolean>).set(true);
      vi.mocked(readGranted).mockResolvedValue(false);
      const answered = run({ settle: false });
      await waitUntilAsked();

      const finishSwitch = startSwitch();
      const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
      await new Promise((resolve) => setTimeout(resolve));
      expect(askedIdentityNumbers).toEqual([]);

      finishSwitch();
      const { sent } = await answered;

      unsubscribe();
      expect(askedIdentityNumbers).toEqual([BigInt(20_000)]);
      expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
      expect(notificationDeclinesStore.isDeclined(BigInt(20_000), ORIGIN)).toBe(
        true,
      );
    });

    it('follows the "Not now" kept for the identity switched to from a 1-click sign-in', async () => {
      (isOneClickStore as unknown as Writable<boolean>).set(true);
      notificationDeclinesStore.decline(BigInt(20_000), ORIGIN);
      vi.mocked(readGranted).mockResolvedValue(false);
      const answered = run({ settle: false });
      await waitUntilAsked();

      const finishSwitch = startSwitch();
      const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
      await new Promise((resolve) => setTimeout(resolve));
      finishSwitch();
      const { sent } = await answered;

      unsubscribe();
      expect(askedIdentityNumbers).toEqual([]);
      expect(sent.map(({ result }) => result)).toEqual([{ granted: false }]);
    });

    describe.each([
      {
        answer: 'a kept "Not now"',
        arrange: () =>
          notificationDeclinesStore.decline(BigInt(10_000), ORIGIN),
      },
      {
        answer: "what was allowed on the Continue screen",
        arrange: () =>
          notificationDeclinesStore.allow(
            BigInt(10_000),
            ORIGIN,
            BigInt(10_000),
          ),
      },
      {
        answer: "what was allowed on the notifications screen",
        arrange: () => {
          void waitForStore(notificationConsentStore).then((context) =>
            notificationConsentStore.settle(context, "enabled"),
          );
        },
      },
    ])("while $answer is read back", ({ arrange }) => {
      it("holds the screen again at once", async () => {
        arrange();
        vi.mocked(readGranted).mockReturnValueOnce(new Promise(() => {}));
        const answered = run({ settle: false });
        await vi.waitFor(() => expect(readGranted).toHaveBeenCalledOnce());
        expect(get(pendingScreenStore)).toBe(false);

        const finishSwitch = startSwitch();
        await vi.waitFor(() => expect(get(pendingScreenStore)).toBe(true));
        const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
        finishSwitch();
        await answered;

        unsubscribe();
        expect(askedIdentityNumbers).toEqual([BigInt(20_000)]);
        expect(get(pendingScreenStore)).toBe(false);
      });

      it("drops a failure to read it", async () => {
        arrange();
        let failRead: (error: Error) => void = () => {};
        vi.mocked(readGranted).mockReturnValueOnce(
          new Promise((_resolve, reject) => (failRead = reject)),
        );
        const answered = run({ settle: false });
        await vi.waitFor(() => expect(readGranted).toHaveBeenCalledOnce());

        const finishSwitch = startSwitch();
        failRead(new Error("offline"));
        const { unsubscribe } = declineEveryQuestion();
        finishSwitch();
        const { sent, errors } = await answered;

        unsubscribe();
        expect(errors).toEqual([]);
        expect(sent).toHaveLength(1);
      });
    });

    it('keeps the "Not now" of the earlier identity where its answer arrives as the user switches', async () => {
      notificationDeclinesStore.decline(BigInt(10_000), ORIGIN);
      let finishRead: (granted: boolean) => void = () => {};
      vi.mocked(readGranted).mockReturnValueOnce(
        new Promise((resolve) => (finishRead = resolve)),
      );
      const answered = run({ settle: false });
      await vi.waitFor(() => expect(readGranted).toHaveBeenCalledOnce());

      finishRead(true);
      const finishSwitch = startSwitch();
      const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
      finishSwitch();
      const { sent } = await answered;

      unsubscribe();
      expect(askedIdentityNumbers).toEqual([BigInt(20_000)]);
      expect(sent).toHaveLength(1);
      expect(notificationDeclinesStore.isDeclined(BigInt(10_000), ORIGIN)).toBe(
        true,
      );
    });

    it("drops a failure to read what to ask the earlier identity", async () => {
      let failRead: (error: Error) => void = () => {};
      vi.mocked(resolveOptIn).mockReturnValueOnce(
        new Promise((_resolve, reject) => (failRead = reject)),
      );
      const answered = run();
      await vi.waitFor(() => expect(resolveOptIn).toHaveBeenCalledOnce());

      const finishSwitch = startSwitch();
      failRead(new Error("offline"));
      finishSwitch();
      const { sent, errors } = await answered;

      expect(errors).toEqual([]);
      expect(sent.map(({ result }) => result)).toEqual([{ granted: true }]);
    });

    it("asks without waiting for what to ask the earlier identity", async () => {
      vi.mocked(resolveOptIn).mockReturnValueOnce(new Promise(() => {}));
      const answered = run({ settle: false });
      await vi.waitFor(() => expect(resolveOptIn).toHaveBeenCalledOnce());

      const finishSwitch = startSwitch();
      const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
      finishSwitch();
      const { sent } = await answered;

      unsubscribe();
      expect(askedIdentityNumbers).toEqual([BigInt(20_000)]);
      expect(sent).toHaveLength(1);
    });

    it("asks only the new identity where the user switches as soon as the earlier one is authorized", async () => {
      (authorizedStore as unknown as Writable<unknown>).set(undefined);
      const answered = run({ settle: false });
      await new Promise((resolve) => setTimeout(resolve));

      signInAs();
      const finishSwitch = startSwitch();
      const { askedIdentityNumbers, unsubscribe } = declineEveryQuestion();
      await new Promise((resolve) => setTimeout(resolve));
      expect(resolveOptIn).not.toHaveBeenCalled();
      finishSwitch();
      const { sent } = await answered;

      unsubscribe();
      expect(askedIdentityNumbers).toEqual([BigInt(20_000)]);
      expect(sent).toHaveLength(1);
    });

    it("stops reading back what the earlier identity allowed", async () => {
      vi.useFakeTimers();
      try {
        vi.mocked(readGranted).mockResolvedValue(false);
        const answered = run();
        await vi.advanceTimersByTimeAsync(0);
        expect(readGranted).toHaveBeenCalledOnce();

        const finishSwitch = startSwitch();
        const { unsubscribe } = declineEveryQuestion();
        finishSwitch();
        await vi.advanceTimersByTimeAsync(10_000);
        await answered;

        unsubscribe();
        expect(
          vi
            .mocked(readGranted)
            .mock.calls.map(([{ identityNumber }]) => identityNumber),
        ).toEqual([BigInt(10_000), BigInt(20_000)]);
      } finally {
        vi.useRealTimers();
      }
    });
  });

  describe("counts what was allowed on the Continue screen", () => {
    const browserState = {
      source: "browser" as const,
      supported: true,
      permission: "granted" as NotificationPermission,
      subscribed: false,
      registered: false,
    };
    const appState = {
      source: "app" as const,
      subscribed: true,
      enabled: false,
    };

    const countedEvents = () =>
      vi.mocked(analytics.event).mock.calls.map(([name]) => name);

    it.each([
      { state: browserState, funnelName: "browser-notifications" },
      { state: appState, funnelName: "icp-alerts" },
    ])(
      "as enabled in the $funnelName funnel",
      async ({ state, funnelName }) => {
        vi.mocked(resolveOptIn).mockResolvedValue({
          screen: "enable",
          state,
          consented: false,
          installFirst: false,
        });
        notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));

        await run({ settle: false });

        expect(countedEvents()).toEqual([
          `start-${funnelName}`,
          `${funnelName}--enable-pressed`,
          `${funnelName}--enabled`,
          `end-${funnelName}`,
        ]);
        expect(analytics.event).toHaveBeenCalledWith(`start-${funnelName}`, {
          source: "authorize",
        });
      },
    );

    it("as failed, without an end, where turning them on fails", async () => {
      vi.mocked(resolveOptIn).mockResolvedValue({
        screen: "enable",
        state: browserState,
        consented: false,
        installFirst: false,
      });
      vi.mocked(turnOnNotifications).mockRejectedValue(new Error("offline"));
      notificationDeclinesStore.allow(BigInt(10_000), ORIGIN, BigInt(10_000));

      await run();

      expect(countedEvents()).toEqual([
        "start-browser-notifications",
        "browser-notifications--enable-pressed",
        "browser-notifications--failed",
      ]);
    });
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
