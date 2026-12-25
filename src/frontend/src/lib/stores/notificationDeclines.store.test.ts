import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { lastUsedIdentitiesStore } from "./last-used-identities.store";
import { notificationDeclinesStore } from "./notificationDeclines.store";

vi.mock("$app/environment", () => ({ browser: true }));

const IDENTITY = BigInt(10_000);
const OTHER_IDENTITY = BigInt(20_000);
/** Its number starts with the digits of {@link IDENTITY}. */
const LONGER_IDENTITY = BigInt(100_001);
/** Signed in with 1-click SSO, which never adds it to the last used identities. */
const UNTRACKED_IDENTITY = BigInt(30_000);
const APP = "https://app.example.com";
const OTHER_APP = "https://other.example.com";
const DAY_MILLIS = 86_400_000;

const {
  isDeclined,
  decline,
  forget,
  forgetIdentity,
  allow,
  takeAllowed,
  declineOnce,
  takeDeclinedOnce,
  forgetPendingAnswers,
} = notificationDeclinesStore;

const addToBrowser = (identityNumber: bigint) =>
  lastUsedIdentitiesStore.addLastUsedIdentity({
    identityNumber,
    authMethod: { passkey: { credentialId: new Uint8Array() } },
  });

const removeFromBrowser = (identityNumber: bigint) => {
  lastUsedIdentitiesStore.removeIdentity(identityNumber);
  forgetIdentity(identityNumber);
};

beforeEach(() => {
  vi.useFakeTimers();
  for (const identityNumber of [IDENTITY, OTHER_IDENTITY, LONGER_IDENTITY]) {
    addToBrowser(identityNumber);
    for (const origin of [APP, OTHER_APP]) {
      forget(identityNumber, origin);
      takeAllowed(identityNumber, origin);
    }
  }
});

afterEach(() => {
  vi.useRealTimers();
});

describe("notificationDeclinesStore", () => {
  it("keeps a decline for that identity and app only", () => {
    decline(IDENTITY, APP);

    expect(isDeclined(IDENTITY, APP)).toBe(true);
    expect(isDeclined(IDENTITY, OTHER_APP)).toBe(false);
    expect(isDeclined(OTHER_IDENTITY, APP)).toBe(false);
  });

  it("keeps a decline for 30 days", () => {
    decline(IDENTITY, APP);

    vi.advanceTimersByTime(30 * DAY_MILLIS - 1);
    expect(isDeclined(IDENTITY, APP)).toBe(true);
    vi.advanceTimersByTime(1);
    expect(isDeclined(IDENTITY, APP)).toBe(false);
  });

  it("drops every identity's declines that no longer answer from storage", () => {
    decline(IDENTITY, APP);
    decline(OTHER_IDENTITY, APP);
    vi.advanceTimersByTime(30 * DAY_MILLIS);
    decline(IDENTITY, OTHER_APP);

    const stored = localStorage.getItem("ii-notification-declines");
    expect(stored).toContain(OTHER_APP);
    expect(stored).not.toContain(APP);
    expect(stored).not.toContain(OTHER_IDENTITY.toString());
  });

  it("forgets one app and leaves the others", () => {
    decline(IDENTITY, APP);
    decline(IDENTITY, OTHER_APP);

    forget(IDENTITY, APP);

    expect(isDeclined(IDENTITY, APP)).toBe(false);
    expect(isDeclined(IDENTITY, OTHER_APP)).toBe(true);
  });

  it("forgets every app of an identity and leaves the other identities", () => {
    decline(IDENTITY, APP);
    decline(IDENTITY, OTHER_APP);
    decline(OTHER_IDENTITY, APP);

    forgetIdentity(IDENTITY);

    expect(isDeclined(IDENTITY, APP)).toBe(false);
    expect(isDeclined(IDENTITY, OTHER_APP)).toBe(false);
    expect(isDeclined(OTHER_IDENTITY, APP)).toBe(true);
  });

  it("keeps no decline of an identity removed while it was asked", () => {
    removeFromBrowser(IDENTITY);

    decline(IDENTITY, APP);
    decline(OTHER_IDENTITY, APP);

    expect(isDeclined(IDENTITY, APP)).toBe(false);
    expect(isDeclined(OTHER_IDENTITY, APP)).toBe(true);
    expect(localStorage.getItem("ii-notification-declines")).not.toContain(
      IDENTITY.toString(),
    );
  });

  it("keeps a decline of an identity that was never a last used one", () => {
    decline(UNTRACKED_IDENTITY, APP);

    expect(isDeclined(UNTRACKED_IDENTITY, APP)).toBe(true);
  });

  it("keeps a decline of an identity added again after it was removed", () => {
    removeFromBrowser(IDENTITY);
    addToBrowser(IDENTITY);

    decline(IDENTITY, APP);

    expect(isDeclined(IDENTITY, APP)).toBe(true);
  });

  it("takes back what every identity allowed for an app whose request is answered", () => {
    allow(IDENTITY, APP, IDENTITY);
    allow(OTHER_IDENTITY, APP, OTHER_IDENTITY);
    allow(IDENTITY, OTHER_APP, IDENTITY);

    forgetPendingAnswers(APP);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(OTHER_IDENTITY, APP)).toBe(false);
    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(true);
  });

  it("forgets a one-time decline once the request is answered or the identity is removed", () => {
    declineOnce(IDENTITY, APP);
    declineOnce(IDENTITY, OTHER_APP);
    declineOnce(LONGER_IDENTITY, OTHER_APP);

    forgetPendingAnswers(APP);

    expect(takeDeclinedOnce(IDENTITY, APP)).toBe(false);

    forgetIdentity(IDENTITY);

    expect(takeDeclinedOnce(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeDeclinedOnce(LONGER_IDENTITY, OTHER_APP)).toBe(true);
  });

  it("takes back every app an identity was allowed on the Continue screen once it is forgotten", () => {
    allow(IDENTITY, APP, IDENTITY);
    allow(IDENTITY, OTHER_APP, IDENTITY);
    allow(LONGER_IDENTITY, APP, LONGER_IDENTITY);

    forgetIdentity(IDENTITY);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeAllowed(LONGER_IDENTITY, APP)).toBe(true);
  });

  it("takes back what was allowed on the Continue screen on a later decline", () => {
    allow(IDENTITY, APP, IDENTITY);

    decline(IDENTITY, APP);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(isDeclined(IDENTITY, APP)).toBe(true);
  });

  it("allows nothing where another identity signed in than the one it was ticked for", () => {
    decline(IDENTITY, APP);

    allow(IDENTITY, APP, OTHER_IDENTITY);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(OTHER_IDENTITY, APP)).toBe(false);
    expect(isDeclined(IDENTITY, APP)).toBe(true);
  });

  it("allows the app it was ticked for where that identity signed in", () => {
    decline(IDENTITY, APP);

    allow(IDENTITY, APP, IDENTITY);

    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeAllowed(IDENTITY, APP)).toBe(true);
    expect(isDeclined(IDENTITY, APP)).toBe(false);
  });

  it("answers one request for an app allowed on the Continue screen", () => {
    decline(IDENTITY, APP);

    allow(IDENTITY, APP, IDENTITY);

    expect(isDeclined(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(OTHER_IDENTITY, APP)).toBe(false);
    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeAllowed(IDENTITY, APP)).toBe(true);
    expect(takeAllowed(IDENTITY, APP)).toBe(false);
  });
});
