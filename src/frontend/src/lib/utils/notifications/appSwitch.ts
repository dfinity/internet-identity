// The switch an app has in ICP Alerts' own list on this phone, as seen from the browser
// ICP Alerts was installed from.

import { describeBrowser } from "$lib/utils/describeBrowser";
import { throwCanisterError } from "$lib/utils/utils";
import { readAlertsApps, type AlertsIdentity } from "./alertsApps";
import { browserKeyActor } from "./browserActor";

/**
 * Whether the app at `origin` is switched off in `identities`, with nothing else that may
 * be notifying for it on this phone.
 *
 * An app whose own Home Screen app may be notifying here is not one: switching it off is
 * how the user stops getting its notifications twice.
 */
export const isSwitchedOffIn = (
  identities: AlertsIdentity[],
  origin: string,
): boolean =>
  identities.some(({ apps }) =>
    apps.some(
      (app) => app.origin === origin && app.isMuted && !app.maybeNotifiesTwice,
    ),
  );

/** {@link isSwitchedOffIn} for what ICP Alerts lists on this phone. A list that could not
 *  be read counts as switched off, so the user is asked rather than the app told that it
 *  notifies. */
export const isAppSwitchedOff = async (
  identityNumber: bigint,
  origin: string,
): Promise<boolean> => {
  try {
    const [actor, thisDevice] = await Promise.all([
      browserKeyActor(identityNumber),
      describeBrowser(),
    ]);
    const identities = await readAlertsApps(
      actor,
      [identityNumber],
      thisDevice,
    );
    return isSwitchedOffIn(identities, origin);
  } catch (error) {
    console.error(error);
    return true;
  }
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
