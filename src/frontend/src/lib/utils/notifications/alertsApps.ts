import type { ActorSubclass } from "@icp-sdk/core/agent";
import type {
  _SERVICE,
  BrowserDescription,
  ListNotificationAppApplicationsError,
  NotificationAppApplication,
  NotificationAppApplicationDelivery,
  NotificationAppApplications,
} from "$lib/generated/internet_identity_types";
import { nanosToMillis } from "$lib/utils/time";
import { isCanisterError, throwCanisterError } from "$lib/utils/utils";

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
}

/** An identity ICP Alerts notifies on this phone, with its apps. */
export interface AlertsIdentity {
  identityNumber: bigint;
  name: string | undefined;
  createdAtMillis: number | undefined;
  apps: AlertsApp[];
}

/** The origins of the `apps` whose name another one also goes by. An app chooses its own
 *  name, so capitals and spaces around it tell none apart. */
export const originsSharingAName = (
  apps: { origin: string; name: string }[],
): Set<string> => {
  const comparable = (name: string) => name.trim().toLowerCase();
  const names = apps.map(({ name }) => comparable(name));
  return new Set(
    apps
      .filter(
        ({ name }) =>
          names.filter((otherName) => otherName === comparable(name)).length >
          1,
      )
      .map(({ origin }) => origin),
  );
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
  const byTime = (b.lastNotifiedMillis ?? -1) - (a.lastNotifiedMillis ?? -1);
  return byTime !== 0 ? byTime : a.origin.localeCompare(b.origin);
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
      const [firstOfA] = a.apps;
      const [firstOfB] = b.apps;
      return byAttention(firstOfA, firstOfB);
    });

/** `undefined` for an identity that signed out on this phone or switched ICP Alerts off
 *  since the app asked which ones it serves: nothing notifies it here. */
const readIdentity = async (
  actor: ActorSubclass<_SERVICE>,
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

/** What ICP Alerts lists on this phone, for the identities it serves. */
export const readAlertsApps = async (
  actor: ActorSubclass<_SERVICE>,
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

/** `identities` with the app at `origin` of `identityNumber` switched. The order stays,
 *  so a row never moves under the finger that switched it. */
export const withAppMuted = (
  identities: AlertsIdentity[],
  identityNumber: bigint,
  origin: string,
  isMuted: boolean,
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
