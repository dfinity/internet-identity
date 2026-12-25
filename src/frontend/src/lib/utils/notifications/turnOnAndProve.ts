import { POLL_INTERVAL_MS } from "$lib/constants/polling.constants";
import {
  browserAppStatus,
  enableApp,
} from "$lib/utils/notifications/appStatus";
import { disableApp } from "./appEnabled";
import { watchProbe } from "$lib/utils/notifications/watchProbe";

/** Two polls. Nothing tells a canister that a Home Screen app was deleted, so the only
 *  answer is the app's own: one interval would call a live app dead whenever the worker
 *  is slow to wake, and a cold mint on a phone takes about as long as one. An app that
 *  answers inside the window ends the wait there, so this is a ceiling, not a delay. */
export const PROBE_WAIT_MS = 2 * POLL_INTERVAL_MS;

/** How the wait for the app's answer ended: `gone` is this browser no longer pointing at
 *  the app, `timed-out` is {@link PROBE_WAIT_MS} passing without either. */
type WaitOutcome = "answered" | "gone" | "timed-out";

/**
 * Switches delivery on, and answers whether the app this browser points at took it.
 *
 * `subscribed` outlives the app: deleting it from the Home Screen tells the canister
 * nothing, so an entry can say it delivers for ever while nothing is there to deliver
 * to. Only the app moving its own stamp answers. The switch and the probe go in one
 * call, which is also the one notification the device gets for the press.
 *
 * A probe the canister could not send says the entry has no wake-up address left, which
 * is the app being gone rather than a network that might come back: queuing one makes no
 * outcall, so there is nothing transient to wait out, and the canister leaves the switch
 * off. A probe it did send and nothing answered is the other way an app turns out to be
 * gone, and there the switch did go on: it comes back off here, because an entry that
 * delivers for nobody must not read as delivering.
 */
export const turnOnAndProve = async (
  identityNumber: bigint,
): Promise<boolean> => {
  const before = await browserAppStatus(identityNumber);
  if (before.kind !== "app") {
    return false;
  }
  const since = before.app.last_seen_ns;

  const probe = await enableApp(identityNumber);
  switch (probe.kind) {
    case "no-app":
      return false;
    case "not-sent":
      // Nowhere to send it: the record names a subscription the push service no longer
      // has, or none at all. Either way nothing on this device can answer.
      console.error(`the app could not be probed: ${probe.reason}`);
      return false;
    case "sent":
      break;
  }

  const outcome = await new Promise<WaitOutcome>((resolve) => {
    const settle = (waitOutcome: WaitOutcome) => {
      clearTimeout(timer);
      stop();
      resolve(waitOutcome);
    };
    const stop = watchProbe(identityNumber, {
      since,
      onAnswered: () => settle("answered"),
      onGone: () => settle("gone"),
    });
    const timer = setTimeout(() => settle("timed-out"), PROBE_WAIT_MS);
  });

  switch (outcome) {
    case "answered":
      return true;
    case "timed-out": {
      // `watchProbe` waits a whole interval after each reply, so its second poll falls due
      // just after the wait ends and an answer that came after the first is only read here.
      const finalStatus = await browserAppStatus(identityNumber);
      if (finalStatus.kind === "app" && finalStatus.app.last_seen_ns > since) {
        return true;
      }
      break;
    }
    case "gone":
      break;
  }

  await disableApp(identityNumber);
  return false;
};
