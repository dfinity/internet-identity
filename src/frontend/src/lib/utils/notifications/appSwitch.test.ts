import { describe, expect, it, vi } from "vitest";
vi.mock("./browserActor", () => ({
  browserKeyActor: () =>
    Promise.resolve({
      list_notification_app_applications: () =>
        Promise.resolve({ Err: { NoNotificationApp: null } }),
    }),
}));
import type { AlertsApp } from "./alertsApps";
import { isAppSwitchedOff, isSwitchedOffIn } from "./appSwitch";

const ORIGIN = "https://app.example";

const listedApps = (app: Partial<AlertsApp>): AlertsApp[] => [
  {
    origin: ORIGIN,
    lastNotifiedMillis: undefined,
    isMuted: true,
    delivery: "icp-alerts",
    maybeNotifiesTwice: false,
    hasSignedOutOwnApp: false,
    ...app,
  },
];

describe("isSwitchedOffIn", () => {
  it("is true for an app the user switched off", () => {
    expect(isSwitchedOffIn(listedApps({}), ORIGIN)).toBe(true);
  });

  it("is false for an app that is on", () => {
    expect(isSwitchedOffIn(listedApps({ isMuted: false }), ORIGIN)).toBe(false);
  });

  it("is false where the app's own Home Screen app may notify instead", () => {
    expect(
      isSwitchedOffIn(listedApps({ maybeNotifiesTwice: true }), ORIGIN),
    ).toBe(false);
  });

  it("is false where the app's own Home Screen app may only be signed out", () => {
    expect(
      isSwitchedOffIn(listedApps({ hasSignedOutOwnApp: true }), ORIGIN),
    ).toBe(false);
  });

  it("is false where the app's own Home Screen app notifies instead", () => {
    expect(isSwitchedOffIn(listedApps({ delivery: "own-app" }), ORIGIN)).toBe(
      false,
    );
  });

  it("is true for an app that is off in its own Home Screen app too", () => {
    expect(
      isSwitchedOffIn(listedApps({ delivery: "own-app-off" }), ORIGIN),
    ).toBe(true);
    expect(
      isSwitchedOffIn(
        listedApps({ delivery: "own-app-off", isMuted: false }),
        ORIGIN,
      ),
    ).toBe(false);
  });

  it("is undefined for an app that is not listed", () => {
    expect(
      isSwitchedOffIn(
        listedApps({ origin: "https://other.example", isMuted: false }),
        ORIGIN,
      ),
    ).toBeUndefined();
    expect(isSwitchedOffIn([], ORIGIN)).toBeUndefined();
  });
});

describe("isAppSwitchedOff", () => {
  it("rejects where ICP Alerts is off for the identity", async () => {
    await expect(
      isAppSwitchedOff(BigInt(10_000), ORIGIN),
    ).rejects.toMatchObject({ type: "NoNotificationApp" });
  });
});
