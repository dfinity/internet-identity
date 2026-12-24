// The switch an app has in ICP Alerts' own list on this phone, as seen from the browser
// ICP Alerts was installed from.

import { describeBrowser } from "$lib/utils/describeBrowser";
import { throwCanisterError } from "$lib/utils/utils";
import { readAlertsApps, type AlertsIdentity } from "./alertsApps";
import { browserKeyActor } from "./browserActor";

/**
 * Whether ICP Alerts does not notify for the app at `origin`, going by `identities`, with
 * nothing else that may be notifying for it on this phone: the user switched it off, or it
 * is not listed at all.
 *
 * An app whose own Home Screen app notifies here, or may, is not one: switching it off is
 * how the user stops getting its notifications twice.
 */
export const isSwitchedOffIn = (
  identities: AlertsIdentity[],
  origin: string,
): boolean => {
  const app = identities
    .flatMap(({ apps }) => apps)
    .find((listedApp) => listedApp.origin === origin);
  if (app === undefined) {
    return true;
  }
  switch (app.delivery) {
    case "icp-alerts":
      return app.isMuted && !app.maybeNotifiesTwice;
    case "own-app":
      return false;
    case "own-app-off":
      return app.isMuted;
  }
};

/** {@link isSwitchedOffIn} for what ICP Alerts lists on this phone. Rejects where the list
 *  can't be read. */
export const isAppSwitchedOff = async (
  identityNumber: bigint,
  origin: string,
): Promise<boolean> => {
  const [actor, thisDevice] = await Promise.all([
    browserKeyActor(identityNumber),
    describeBrowser(),
  ]);
  const identities = await readAlertsApps(actor, [identityNumber], thisDevice);
  return isSwitchedOffIn(identities, origin);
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
