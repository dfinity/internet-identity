import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import type {
  NotificationAppInfo,
  NotificationAppStatus,
} from "$lib/generated/internet_identity_types";
import { turnOnAndProve } from "./turnOnAndProve";

/** The identity that switches notifications on. */
const IDENTITY_NUMBER = BigInt(10_000);
/** When the app last called the canister before notifications are switched on. */
const LAST_SEEN_BEFORE_PROBE_NS = BigInt(1);
/** When the app calls the canister to answer the probe. */
const ANSWERED_PROBE_NS = BigInt(2);
/** Just before the wait for an answer ends at 6 seconds. */
const LATE_ANSWER_MS = 5_999;
/** From {@link LATE_ANSWER_MS} to the end of the wait. */
const REST_OF_THE_WAIT_MS = 1;
/** Just before the canister is first asked for the answer at 3 seconds. */
const BEFORE_FIRST_POLL_MS = 2_999;
/** From {@link BEFORE_FIRST_POLL_MS} to that first poll. */
const REST_UNTIL_FIRST_POLL_MS = 1;

/** What the canister holds about the app this browser points at. */
const canister = vi.hoisted(
  (): {
    app: NotificationAppInfo;
    /** Answers the next status query in place of `app`, once. */
    nextStatus: NotificationAppStatus | undefined;
  } => ({
    app: { subscribed: true, enabled: false, last_seen_ns: BigInt(0) },
    nextStatus: undefined,
  }),
);

vi.mock("$lib/utils/notifications/browserActor", () => ({
  UnregisteredBrowserError: class extends Error {},
  browserKeyActor: () =>
    Promise.resolve({
      get_notification_app_status: () => {
        const status = canister.nextStatus ?? { Linked: { ...canister.app } };
        canister.nextStatus = undefined;
        return Promise.resolve(status);
      },
      enable_notification_app: () => {
        canister.app.enabled = true;
        return Promise.resolve({ Ok: BigInt(1) });
      },
      disable_notification_app: () => {
        canister.app.enabled = false;
        return Promise.resolve({ Ok: null });
      },
    }),
}));

describe("turnOnAndProve", () => {
  beforeEach(() => {
    vi.useFakeTimers();
    canister.app = {
      subscribed: true,
      enabled: false,
      last_seen_ns: LAST_SEEN_BEFORE_PROBE_NS,
    };
    canister.nextStatus = undefined;
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("keeps notifications on for an app that answers after the first poll", async () => {
    const proof = turnOnAndProve(IDENTITY_NUMBER);
    await vi.advanceTimersByTimeAsync(LATE_ANSWER_MS);
    expect(canister.app.enabled).toBe(true);

    canister.app.last_seen_ns = ANSWERED_PROBE_NS;
    await vi.advanceTimersByTimeAsync(REST_OF_THE_WAIT_MS);

    await expect(proof).resolves.toBe(true);
    expect(canister.app.enabled).toBe(true);
  });

  it("switches notifications off again for an app that never answers", async () => {
    const proof = turnOnAndProve(IDENTITY_NUMBER);
    await vi.advanceTimersByTimeAsync(LATE_ANSWER_MS);
    expect(canister.app.enabled).toBe(true);

    await vi.advanceTimersByTimeAsync(REST_OF_THE_WAIT_MS);

    await expect(proof).resolves.toBe(false);
    expect(canister.app.enabled).toBe(false);
  });

  it("does not count an app installed after the asked one was gone as its answer", async () => {
    const proof = turnOnAndProve(IDENTITY_NUMBER);
    await vi.advanceTimersByTimeAsync(BEFORE_FIRST_POLL_MS);
    expect(canister.app.enabled).toBe(true);

    canister.nextStatus = { AwaitingInstall: BigInt(1) };
    canister.app.last_seen_ns = ANSWERED_PROBE_NS;
    await vi.advanceTimersByTimeAsync(REST_UNTIL_FIRST_POLL_MS);

    await expect(proof).resolves.toBe(false);
    expect(canister.app.enabled).toBe(false);
  });
});
