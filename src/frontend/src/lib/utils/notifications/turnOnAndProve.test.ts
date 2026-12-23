import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import type { NotificationAppInfo } from "$lib/generated/internet_identity_types";
import { turnOnAndProve } from "./turnOnAndProve";

const IDENTITY_NUMBER = BigInt(10_000);
/** When the app last called the canister before notifications are switched on. */
const LAST_SEEN_BEFORE_PROBE_NS = BigInt(1);
/** When the app calls the canister to answer the probe. */
const ANSWERED_PROBE_NS = BigInt(2);
/** After the first poll at 3 seconds, before the wait ends at 6. */
const LATE_ANSWER_MS = 4_000;
/** Longer than the wait for an answer. */
const PAST_THE_PROBE_WAIT_MS = 20_000;

/** What the canister holds about the app this browser points at. */
const canister = vi.hoisted((): { app: NotificationAppInfo } => ({
  app: { subscribed: true, enabled: false, last_seen_ns: BigInt(0) },
}));

vi.mock("$lib/utils/notifications/browserActor", () => ({
  UnregisteredBrowserError: class extends Error {},
  browserKeyActor: () =>
    Promise.resolve({
      get_notification_app_status: () =>
        Promise.resolve({ Linked: { ...canister.app } }),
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
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("keeps notifications on for an app that answers after the first poll", async () => {
    const proven = turnOnAndProve(IDENTITY_NUMBER);
    await vi.advanceTimersByTimeAsync(LATE_ANSWER_MS);
    expect(canister.app.enabled).toBe(true);

    canister.app.last_seen_ns = ANSWERED_PROBE_NS;
    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    await expect(proven).resolves.toBe(true);
    expect(canister.app.enabled).toBe(true);
  });

  it("switches notifications off again for an app that never answers", async () => {
    const proven = turnOnAndProve(IDENTITY_NUMBER);
    await vi.advanceTimersByTimeAsync(LATE_ANSWER_MS);
    expect(canister.app.enabled).toBe(true);

    await vi.advanceTimersByTimeAsync(PAST_THE_PROBE_WAIT_MS);

    await expect(proven).resolves.toBe(false);
    expect(canister.app.enabled).toBe(false);
  });
});
