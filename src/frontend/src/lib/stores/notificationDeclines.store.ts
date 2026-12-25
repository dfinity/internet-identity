/**
 * The apps each identity said "Not now" to on this browser.
 *
 * An app may ask to notify at every sign-in, so a "Not now" is kept for a while and
 * answers the app without asking the user again. The Continue screen offers "Allow
 * notifications" for such an app, which is how the user changes their mind. That choice is
 * kept in memory only: it answers the request the user is signing in for.
 *
 * A 1-click OpenID or SSO sign-in never shows the Continue screen, so there a "Not now" is
 * neither kept nor answers for the user, and the app may ask again. One given before the
 * app asked still answers its next request, from memory.
 */
import { get, type Readable } from "svelte/store";
import { z } from "zod";
import { storeLocalStorageKey } from "$lib/constants/store.constants";
import { lastUsedIdentitiesStore } from "./last-used-identities.store";
import { writableStored } from "./writable.store";

/** The stored form of {@link NotificationDeclines}. */
const NotificationDeclinesSchema = z.record(
  z.string(),
  z.record(z.string(), z.number()),
);

/** When an app was declined, in milliseconds since the epoch, by identity number and then
 *  by the app's origin. */
export type NotificationDeclines = z.infer<typeof NotificationDeclinesSchema>;

/** How long a "Not now" answers for the user: as long as details they shared with an app
 *  are shared again without asking. */
export const DECLINE_LIFETIME_MILLIS = 30 * 24 * 60 * 60 * 1000;

const declinesStore = writableStored<NotificationDeclines>({
  key: storeLocalStorageKey.NotificationDeclines,
  defaultValue: {},
  version: 1,
  schema: NotificationDeclinesSchema,
});

/** The apps allowed on the Continue screen whose request has yet to be answered. */
const allowedApps = new Set<string>();

/** The apps declined in a 1-click sign-in before their own request. */
const appsDeclinedOnce = new Set<string>();

/** Starts every {@link pendingAnswerKey} of `identityNumber`, and of no other identity. */
const pendingAnswerKeyPrefix = (identityNumber: bigint): string =>
  `${identityNumber} `;

/** What {@link allowedApps} and {@link appsDeclinedOnce} hold an app at `origin` as. */
const pendingAnswerKey = (identityNumber: bigint, origin: string): string =>
  `${pendingAnswerKeyPrefix(identityNumber)}${origin}`;

/** The identities removed from this browser since the page opened. */
const removedIdentities = new Set<bigint>();

/** Whether `identityNumber` was removed from this browser and not added again. Missing from
 *  {@link lastUsedIdentitiesStore} is not enough: a 1-click SSO sign-in never adds its
 *  identity there. */
const isRemoved = (identityNumber: bigint): boolean =>
  removedIdentities.has(identityNumber) &&
  get(lastUsedIdentitiesStore).identities[identityNumber.toString()] ===
    undefined;

const isRecent = (declinedAtMillis: number): boolean =>
  Date.now() - declinedAtMillis < DECLINE_LIFETIME_MILLIS;

/** Whether `declines` holds a "Not now" from `identityNumber` to the app at `origin` that
 *  still answers for them. */
export const isDeclinedIn = (
  declines: NotificationDeclines,
  identityNumber: bigint,
  origin: string,
): boolean => {
  const declinedAtMillis = declines[identityNumber.toString()]?.[origin];
  return declinedAtMillis !== undefined && isRecent(declinedAtMillis);
};

/** `declines` without the ones that no longer answer, whichever identity they are from. */
const withoutExpiredDeclines = (
  declines: NotificationDeclines,
): NotificationDeclines =>
  Object.fromEntries(
    Object.entries(declines)
      .map(([identityNumber, declinedApps]) => [
        identityNumber,
        Object.fromEntries(
          Object.entries(declinedApps).filter(([, declinedAtMillis]) =>
            isRecent(declinedAtMillis),
          ),
        ),
      ])
      .filter(([, recentApps]) => Object.keys(recentApps).length > 0),
  );

const forgetDecline = (identityNumber: bigint, origin: string): void => {
  declinesStore.update((declines) => {
    const { [origin]: declinedAtMillis, ...otherApps } =
      declines[identityNumber.toString()] ?? {};
    if (declinedAtMillis === undefined) {
      return declines;
    }
    return { ...declines, [identityNumber.toString()]: otherApps };
  });
};

export const notificationDeclinesStore: Readable<NotificationDeclines> & {
  isDeclined: (identityNumber: bigint, origin: string) => boolean;
  /** Keeps a "Not now", which also takes back an {@link allow} no request has used yet,
   *  and drops every one that no longer answers. One from an identity that was removed
   *  while the question was open is not kept. */
  decline: (identityNumber: bigint, origin: string) => void;
  /** Lets a "Not now" answer the app's next request without keeping it. */
  declineOnce: (identityNumber: bigint, origin: string) => void;
  /** Whether {@link declineOnce} was called for this app since the last time this was asked. */
  takeDeclinedOnce: (identityNumber: bigint, origin: string) => boolean;
  forget: (identityNumber: bigint, origin: string) => void;
  /** Forgets every "Not now" of an identity that is removed from this browser, and every
   *  {@link allow} and {@link declineOnce} of it no request has used yet. */
  forgetIdentity: (identityNumber: bigint) => void;
  /** The user ticked "Allow notifications" for `identityNumber` and the app they are
   *  signing in to. Does nothing where `signedInIdentityNumber` is another identity. */
  allow: (
    identityNumber: bigint,
    origin: string,
    signedInIdentityNumber: bigint | undefined,
  ) => void;
  /** Whether {@link allow} was called for this app since the last time this was asked. */
  takeAllowed: (identityNumber: bigint, origin: string) => boolean;
  /** Takes back every {@link allow} and {@link declineOnce} for the app at `origin`,
   *  whichever identity it is from: the request it was for is answered. */
  forgetPendingAnswers: (origin: string) => void;
} = {
  subscribe: declinesStore.subscribe,
  isDeclined: (identityNumber, origin) =>
    isDeclinedIn(get(declinesStore), identityNumber, origin),
  decline: (identityNumber, origin) => {
    allowedApps.delete(pendingAnswerKey(identityNumber, origin));
    if (isRemoved(identityNumber)) {
      return;
    }
    declinesStore.update((declines) => {
      const recentDeclines = withoutExpiredDeclines(declines);
      return {
        ...recentDeclines,
        [identityNumber.toString()]: {
          ...recentDeclines[identityNumber.toString()],
          [origin]: Date.now(),
        },
      };
    });
  },
  declineOnce: (identityNumber, origin) => {
    appsDeclinedOnce.add(pendingAnswerKey(identityNumber, origin));
  },
  takeDeclinedOnce: (identityNumber, origin) =>
    appsDeclinedOnce.delete(pendingAnswerKey(identityNumber, origin)),
  forget: forgetDecline,
  forgetIdentity: (identityNumber) => {
    removedIdentities.add(identityNumber);
    declinesStore.update((declines) => {
      const { [identityNumber.toString()]: _, ...otherIdentities } = declines;
      return otherIdentities;
    });
    const keyPrefix = pendingAnswerKeyPrefix(identityNumber);
    for (const pendingApps of [allowedApps, appsDeclinedOnce]) {
      for (const appKey of pendingApps) {
        if (appKey.startsWith(keyPrefix)) {
          pendingApps.delete(appKey);
        }
      }
    }
  },
  allow: (identityNumber, origin, signedInIdentityNumber) => {
    if (identityNumber !== signedInIdentityNumber) {
      return;
    }
    forgetDecline(identityNumber, origin);
    allowedApps.add(pendingAnswerKey(identityNumber, origin));
  },
  takeAllowed: (identityNumber, origin) =>
    allowedApps.delete(pendingAnswerKey(identityNumber, origin)),
  forgetPendingAnswers: (origin) => {
    for (const pendingApps of [allowedApps, appsDeclinedOnce]) {
      for (const appKey of pendingApps) {
        if (appKey.endsWith(` ${origin}`)) {
          pendingApps.delete(appKey);
        }
      }
    }
  },
};
