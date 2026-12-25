/**
 * The funnel events of allowing an app's notifications while signing in, whether the user
 * pressed Allow on the notifications screen or ticked "Allow notifications" on the Continue
 * screen, so both count the same way.
 */
import type {
  DeviceNotificationState,
  OptInResolution,
} from "$lib/utils/notifications/notificationState";
import type { EnableNotificationsResult } from "$lib/utils/notifications/enableNotifications";
import {
  BrowserNotificationsEvents,
  browserNotificationsFunnel,
} from "$lib/utils/analytics/browserNotificationsFunnel";
import { icpAlertsFunnel } from "$lib/utils/analytics/icpAlertsFunnel";
import { isCanisterError } from "$lib/utils/utils";

/** The funnel of where a device's notifications arrive. */
export type NotificationsOptInFunnel =
  typeof icpAlertsFunnel | typeof browserNotificationsFunnel;

/**
 * Which story `device` is in follows from where its notifications arrive; `installFirst`
 * where allowing sends the user to install ICP Alerts.
 *
 * None for an installed web app: it subscribes in its own page, after the sign-in, so
 * allowing records only the consent, and either funnel would count a device step that
 * never happens here.
 */
export const notificationsOptInFunnelOf = (
  device: DeviceNotificationState,
  installFirst: boolean,
): NotificationsOptInFunnel | undefined => {
  switch (device.source) {
    case "app":
      return icpAlertsFunnel;
    case "browser":
      return installFirst ? icpAlertsFunnel : browserNotificationsFunnel;
    case "installed-app":
      return undefined;
  }
};

/** Records in `funnel` how turning notifications on ended. An install that is still to be
 *  done records nothing: the funnel goes on with it. */
export const triggerNotificationsOptInResult = (
  funnel: NotificationsOptInFunnel | undefined,
  result: EnableNotificationsResult,
): void => {
  switch (result.status) {
    case "enabled":
      funnel?.trigger(BrowserNotificationsEvents.Enabled);
      return;
    case "denied":
      funnel?.trigger(BrowserNotificationsEvents.PermissionDenied);
      return;
    case "dismissed":
      funnel?.trigger(BrowserNotificationsEvents.PermissionDismissed);
      return;
    case "unanswered":
      funnel?.trigger(BrowserNotificationsEvents.Failed, {
        reason: "unanswered",
      });
      return;
    case "install-required":
      return;
  }
};

/** Records in `funnel` that turning notifications on failed with `error`. */
export const triggerNotificationsOptInFailure = (
  funnel: NotificationsOptInFunnel | undefined,
  error: unknown,
): void => {
  funnel?.trigger(BrowserNotificationsEvents.Failed, {
    reason: isCanisterError(error) ? "canister-error" : "browser-error",
  });
};

/** Runs `turnOn`, which turns notifications on without a screen for the device in
 *  `resolution`, and counts it as pressing Allow on the notifications screen is. A failed
 *  attempt leaves the funnel open. */
export const countNotificationsOptIn = async (
  { state, installFirst }: Extract<OptInResolution, { screen: "enable" }>,
  turnOn: () => Promise<EnableNotificationsResult>,
): Promise<EnableNotificationsResult> => {
  const funnel = notificationsOptInFunnelOf(state, installFirst);
  funnel?.init({ source: "authorize" });
  funnel?.trigger(BrowserNotificationsEvents.EnablePressed);

  try {
    const result = await turnOn();
    triggerNotificationsOptInResult(funnel, result);
    if (result.status === "enabled") {
      funnel?.close();
    }
    return result;
  } catch (error) {
    triggerNotificationsOptInFailure(funnel, error);
    throw error;
  }
};
