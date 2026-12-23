import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { notificationDeclinesStore } from "./notificationDeclines.store";

vi.mock("$app/environment", () => ({ browser: true }));

const IDENTITY = BigInt(10_000);
const OTHER_IDENTITY = BigInt(20_000);
/** Its number starts with the digits of {@link IDENTITY}. */
const LONGER_IDENTITY = BigInt(100_001);
const APP = "https://app.example.com";
const OTHER_APP = "https://other.example.com";
const DAY_MILLIS = 86_400_000;

const { isDeclined, decline, forget, forgetIdentity, allow, takeAllowed } =
  notificationDeclinesStore;

beforeEach(() => {
  vi.useFakeTimers();
  for (const identityNumber of [IDENTITY, OTHER_IDENTITY, LONGER_IDENTITY]) {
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

  it("takes back every app an identity was allowed on the Continue screen once it is forgotten", () => {
    allow(IDENTITY, APP);
    allow(IDENTITY, OTHER_APP);
    allow(LONGER_IDENTITY, APP);

    forgetIdentity(IDENTITY);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeAllowed(LONGER_IDENTITY, APP)).toBe(true);
  });

  it("takes back what was allowed on the Continue screen on a later decline", () => {
    allow(IDENTITY, APP);

    decline(IDENTITY, APP);

    expect(takeAllowed(IDENTITY, APP)).toBe(false);
    expect(isDeclined(IDENTITY, APP)).toBe(true);
  });

  it("answers one request for an app allowed on the Continue screen", () => {
    decline(IDENTITY, APP);

    allow(IDENTITY, APP);

    expect(isDeclined(IDENTITY, APP)).toBe(false);
    expect(takeAllowed(OTHER_IDENTITY, APP)).toBe(false);
    expect(takeAllowed(IDENTITY, OTHER_APP)).toBe(false);
    expect(takeAllowed(IDENTITY, APP)).toBe(true);
    expect(takeAllowed(IDENTITY, APP)).toBe(false);
  });
});
