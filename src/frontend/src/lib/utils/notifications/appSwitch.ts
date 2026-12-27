// The switch an app has in ICP Alerts' own list on this phone, as seen from the browser
// ICP Alerts was installed from.

import { describeBrowser } from "$lib/utils/describeBrowser";
import { throwCanisterError } from "$lib/utils/utils";
import { identityFrom, type AlertsApp } from "./alertsApps";
import { browserKeyActor } from "./browserActor";

/**
 * Whether the user switched the app at `origin` off, going by `apps`, the ones ICP Alerts
 * lists for an identity on this phone, with nothing else that may be notifying for it here.
 * `undefined` where it is not listed: it isn't allowed, or was only just.
 *
 * `false` too where the app's own Home Screen app notifies here, or may, also once it is
 * signed in again: switching it off is how the user stops getting its notifications twice.
 */
export const isSwitchedOffIn = (
  apps: AlertsApp[],
  origin: string,
): boolean | undefined => {
  const app = apps.find((listedApp) => listedApp.origin === origin);
  if (app === undefined) {
    return undefined;
  }
  switch (app.delivery) {
    case "icp-alerts":
      return app.isMuted && !app.maybeNotifiesTwice && !app.hasSignedOutOwnApp;
    case "own-app":
      return false;
    case "own-app-off":
      return app.isMuted;
  }
  return app.delivery satisfies never;
};

/** {@link isSwitchedOffIn} for what ICP Alerts lists on this phone. Rejects where the list
 *  can't be read, also where ICP Alerts is off for the identity `identityNumber`. */
export const isAppSwitchedOff = async (
  identityNumber: bigint,
  origin: string,
): Promise<boolean | undefined> => {
  const [actor, thisDevice] = await Promise.all([
    browserKeyActor(identityNumber),
    describeBrowser(),
  ]);
  const applications = await actor
    .list_notification_app_applications({ anchor_number: identityNumber })
    .then(throwCanisterError);
  const { apps } = identityFrom(identityNumber, applications, thisDevice);
  return isSwitchedOffIn(apps, origin);
};

/** Switches the app at `origin` on in ICP Alerts on this phone, which changes nothing for
 *  an app that is on already. */
export const switchAppOn = async (
  identityNumber: bigint,
  origin: string,
): Promise<void> => {
  const actor = await browserKeyActor(identityNumber);
  await actor
    .set_notification_app_application_muted({
      anchor_number: identityNumber,
      origin,
      muted: false,
    })
    .then(throwCanisterError);
};
