import type {
  BrowserDescription,
  ListNotificationAppApplicationsError,
  ListNotificationAppApplicationsRequest,
  NotificationAppApplication,
  NotificationAppApplicationDelivery,
  NotificationAppApplications,
} from "$lib/generated/internet_identity_types";
import { nanosToMillis } from "$lib/utils/time";
import {
  isCanisterError,
  retryFor,
  throwCanisterError,
} from "$lib/utils/utils";

/** How often the list is read right after a switch, over about six seconds: the query can
 *  reach a replica that has yet to apply it. */
const READ_ATTEMPTS_AFTER_SWITCH = 4;

/** What notifies on this phone for an app that ICP Alerts lists. */
export type AlertsAppDelivery =
  /** ICP Alerts notifies for it here, unless it is switched off. */
  | "icp-alerts"
  /** Its own Home Screen app notifies on this phone instead. */
  | "own-app"
  /** Its own Home Screen app turned its notifications off, so nothing notifies here. */
  | "own-app-off";

/** An app the identity allows to notify it, as ICP Alerts lists it on this phone. */
export interface AlertsApp {
  origin: string;
  /** When it last notified the identity, or `undefined` where it never has. */
  lastNotifiedMillis: number | undefined;
  /** Switched off in ICP Alerts on this phone. */
  isMuted: boolean;
  delivery: AlertsAppDelivery;
  /** Its own Home Screen app notifies on a device like this one, which may be this one. */
  maybeNotifiesTwice: boolean;
  /** Its own Home Screen app on a device like this one, which may be this one, is signed out
   *  with its notifications still set up. */
  hasSignedOutOwnApp: boolean;
}

/** An identity ICP Alerts notifies on this phone, with its apps. */
export interface AlertsIdentity {
  identityNumber: bigint;
  name: string | undefined;
  createdAtMillis: number | undefined;
  apps: AlertsApp[];
}

/** An app on the list, switched for one identity. */
export interface AppSwitch {
  identityNumber: bigint;
  origin: string;
  isMuted: boolean;
}

/** `name` in the form that is the same for every name that differs from it only in capitals,
 *  spaces or invisible characters. Empty where `name` has no visible character. Lowercased
 *  before it is uppercased, as "ẞ" only becomes the "SS" that "ß" does by way of "ß". */
const comparableName = (name: string): string =>
  name
    .normalize("NFKC")
    .replace(/[\s\p{Default_Ignorable_Code_Point}]/gu, "")
    .toLowerCase()
    .toUpperCase();

/** What to call an app at `hostname` whose own name is `name`: its hostname where it has no
 *  name, or one without a visible character. */
export const nameOrHostname = (
  name: string | undefined,
  hostname: string,
): string =>
  name === undefined || comparableName(name) === "" ? hostname : name;

/** The origins of the `apps` whose name another one also goes by. An app chooses its own
 *  name, so capitals, spaces and invisible characters tell none apart. */
export const originsSharingAName = (
  apps: { origin: string; name: string }[],
): Set<string> => {
  const names = apps.map(({ name }) => comparableName(name));
  return new Set(
    apps
      .filter(
        ({ name }) =>
          names.filter((otherName) => otherName === comparableName(name))
            .length > 1,
      )
      .map(({ origin }) => origin),
  );
};

/** What tells `identity` apart from the others among `identities` with its name: what
 *  `createdLabelOf` says of when it was created, or its number where that is unknown or reads
 *  the same for two of them. `undefined` where its name is its own, or where it has none and
 *  goes by its number already. */
export const distinctionOf = (
  identity: AlertsIdentity,
  identities: AlertsIdentity[],
  createdLabelOf: (identity: AlertsIdentity) => string | undefined,
): string | undefined => {
  const namesakes = identities.filter(({ name }) => name === identity.name);
  if (identity.name === undefined || namesakes.length === 1) {
    return undefined;
  }
  const labels = namesakes.map(createdLabelOf);
  const isDistinct =
    new Set(labels).size === labels.length && !labels.includes(undefined);
  return isDistinct
    ? createdLabelOf(identity)
    : identity.identityNumber.toString();
};

const isSameVariant = (a: object, b: object): boolean =>
  Object.keys(a)[0] === Object.keys(b)[0];

/** Compared on what a browser and a Home Screen app on one phone both report: the brand
 *  differs between the two. */
const isDeviceLike = (a: BrowserDescription, b: BrowserDescription): boolean =>
  isSameVariant(a.os, b.os) && isSameVariant(a.form_factor, b.form_factor);

const deliveryFrom = (
  delivery: NotificationAppApplicationDelivery,
): AlertsAppDelivery => {
  if ("NotificationApp" in delivery) {
    return "icp-alerts";
  }
  if ("InstalledApp" in delivery) {
    return "own-app";
  }
  if ("InstalledAppDisabled" in delivery) {
    return "own-app-off";
  }
  return delivery satisfies never;
};

const appFrom = (
  application: NotificationAppApplication,
  thisDevice: BrowserDescription,
): AlertsApp => {
  const delivery = deliveryFrom(application.delivery);
  const [lastNotified] = application.last_notified;
  const [signedOutDevices = []] = application.signed_out_installed_apps;
  return {
    origin: application.origin,
    lastNotifiedMillis:
      lastNotified !== undefined ? nanosToMillis(lastNotified) : undefined,
    isMuted: application.muted,
    delivery,
    maybeNotifiesTwice:
      delivery === "icp-alerts" &&
      application.unlinked_installed_apps.some((device) =>
        isDeviceLike(device, thisDevice),
      ),
    hasSignedOutOwnApp: signedOutDevices.some((device) =>
      isDeviceLike(device, thisDevice),
    ),
  };
};

/** Apps that are on and may notify twice first, because those are the ones to do something
 *  about, then the ones that notified most recently. */
const byAttention = (a: AlertsApp, b: AlertsApp): number => {
  const isADuplicate = a.maybeNotifiesTwice && !a.isMuted;
  const isBDuplicate = b.maybeNotifiesTwice && !b.isMuted;
  if (isADuplicate !== isBDuplicate) {
    return isADuplicate ? -1 : 1;
  }
  const timeDifference =
    (b.lastNotifiedMillis ?? -1) - (a.lastNotifiedMillis ?? -1);
  return timeDifference !== 0
    ? timeDifference
    : a.origin.localeCompare(b.origin);
};

export const identityFrom = (
  identityNumber: bigint,
  {
    identity_name,
    identity_created_at,
    applications,
  }: NotificationAppApplications,
  thisDevice: BrowserDescription,
): AlertsIdentity => {
  const [name] = identity_name;
  const [createdAt] = identity_created_at;
  return {
    identityNumber,
    name,
    createdAtMillis:
      createdAt !== undefined ? nanosToMillis(createdAt) : undefined,
    apps: applications
      .map((application) => appFrom(application, thisDevice))
      .sort(byAttention),
  };
};

/** The identities with an app to show, in the order of their first apps. */
export const sortIdentities = (
  identities: AlertsIdentity[],
): AlertsIdentity[] =>
  identities
    .filter(({ apps }) => apps.length > 0)
    .sort((a, b) => {
      const [firstAppOfA] = a.apps;
      const [firstAppOfB] = b.apps;
      return byAttention(firstAppOfA, firstAppOfB);
    });

/** The one canister method the list is read with. */
interface AppsReader {
  list_notification_app_applications: (
    request: ListNotificationAppApplicationsRequest,
  ) => Promise<
    | { Ok: NotificationAppApplications }
    | { Err: ListNotificationAppApplicationsError }
  >;
}

/** `undefined` for an identity that signed out on this phone or switched ICP Alerts off
 *  since the app asked which ones it serves: nothing notifies it here. */
const readIdentity = async (
  actor: AppsReader,
  identityNumber: bigint,
  thisDevice: BrowserDescription,
): Promise<AlertsIdentity | undefined> => {
  try {
    const applications = await actor
      .list_notification_app_applications({ anchor_number: identityNumber })
      .then(throwCanisterError);
    return identityFrom(identityNumber, applications, thisDevice);
  } catch (error) {
    if (isCanisterError<ListNotificationAppApplicationsError>(error)) {
      switch (error.type) {
        case "NoNotificationApp":
        case "InvalidBrowserKey":
          return undefined;
        case "InternalCanisterError":
          throw error;
      }
    }
    throw error;
  }
};

const readIdentities = async (
  actor: AppsReader,
  identityNumbers: bigint[],
  thisDevice: BrowserDescription,
): Promise<AlertsIdentity[]> => {
  const identities = await Promise.all(
    identityNumbers.map((identityNumber) =>
      readIdentity(actor, identityNumber, thisDevice),
    ),
  );
  return sortIdentities(
    identities.filter((identity) => identity !== undefined),
  );
};

/** Whether `identities`, as the canister listed them, agree with `appSwitch`. They do too
 *  where they offer no switch for its app: the app may no longer notify the identity, or
 *  its own Home Screen app decides instead. */
const isSwitchListed = (
  identities: AlertsIdentity[],
  { identityNumber, origin, isMuted }: AppSwitch,
): boolean => {
  const app = identities
    .find((identity) => identity.identityNumber === identityNumber)
    ?.apps.find((listedApp) => listedApp.origin === origin);
  return (
    app === undefined ||
    app.delivery !== "icp-alerts" ||
    app.isMuted === isMuted
  );
};

/** What ICP Alerts lists on this phone, for the identities it serves.
 *
 *  Read again until it shows `storedSwitches`, the switches the canister stored since the
 *  list was last read. Where the last read still doesn't, something else switched the app
 *  since, so the list is right. Rejects where the last read failed, and as soon as `signal`
 *  is aborted. */
export const readAlertsApps = async (
  actor: AppsReader,
  identityNumbers: bigint[],
  thisDevice: BrowserDescription,
  storedSwitches: AppSwitch[],
  signal: AbortSignal,
): Promise<AlertsIdentity[]> => {
  const lastReadList: { identities?: AlertsIdentity[] } = {};
  const numAttempts =
    storedSwitches.length > 0 ? READ_ATTEMPTS_AFTER_SWITCH : 1;
  try {
    return await retryFor(
      numAttempts,
      async () => {
        lastReadList.identities = undefined;
        const identities = await readIdentities(
          actor,
          identityNumbers,
          thisDevice,
        );
        lastReadList.identities = identities;
        if (
          !storedSwitches.every((appSwitch) =>
            isSwitchListed(identities, appSwitch),
          )
        ) {
          throw new Error("The list does not show every stored switch yet");
        }
        return identities;
      },
      signal,
    );
  } catch (error) {
    signal.throwIfAborted();
    if (lastReadList.identities === undefined) {
      throw error;
    }
    return lastReadList.identities;
  }
};

/** `items` in the order of `shownItems`, matched by `keyOf`, with the ones that are not
 *  among them at the end. */
const sortAsShown = <Item, Key>(
  items: Item[],
  shownItems: Item[],
  keyOf: (item: Item) => Key,
): Item[] => {
  const shownKeys = shownItems.map(keyOf);
  const positionOf = (item: Item): number => {
    const position = shownKeys.indexOf(keyOf(item));
    return position === -1 ? shownKeys.length : position;
  };
  return [...items].sort((a, b) => positionOf(a) - positionOf(b));
};

/** `identities` and their apps in the order `shownIdentities` has them, so a row doesn't
 *  move after the press that switched it. */
export const withShownOrder = (
  identities: AlertsIdentity[],
  shownIdentities: AlertsIdentity[],
): AlertsIdentity[] =>
  sortAsShown(
    identities,
    shownIdentities,
    ({ identityNumber }) => identityNumber,
  ).map((identity) => {
    const shownIdentity = shownIdentities.find(
      ({ identityNumber }) => identityNumber === identity.identityNumber,
    );
    return {
      ...identity,
      apps: sortAsShown(
        identity.apps,
        shownIdentity?.apps ?? [],
        ({ origin }) => origin,
      ),
    };
  });

/** `identities` with the app at `origin` of `identityNumber` switched. The order stays,
 *  so a row never moves under the finger that switched it. */
export const withAppMuted = (
  identities: AlertsIdentity[],
  { identityNumber, origin, isMuted }: AppSwitch,
): AlertsIdentity[] =>
  identities.map((identity) =>
    identity.identityNumber !== identityNumber
      ? identity
      : {
          ...identity,
          apps: identity.apps.map((app) =>
            app.origin === origin ? { ...app, isMuted } : app,
          ),
        },
  );
