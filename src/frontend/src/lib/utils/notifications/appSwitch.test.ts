import { describe, expect, it } from "vitest";
import type { AlertsApp, AlertsIdentity } from "./alertsApps";
import { isSwitchedOffIn } from "./appSwitch";

const ORIGIN = "https://app.example";

const listing = (app: Partial<AlertsApp>): AlertsIdentity[] => [
  {
    identityNumber: BigInt(10_000),
    name: undefined,
    createdAtMillis: undefined,
    apps: [
      {
        origin: ORIGIN,
        lastNotifiedMillis: undefined,
        isMuted: true,
        delivery: "icp-alerts",
        maybeNotifiesTwice: false,
        ...app,
      },
    ],
  },
];

describe("isSwitchedOffIn", () => {
  it("is true for an app the user switched off", () => {
    expect(isSwitchedOffIn(listing({}), ORIGIN)).toBe(true);
  });

  it("is false for an app that is on", () => {
    expect(isSwitchedOffIn(listing({ isMuted: false }), ORIGIN)).toBe(false);
  });

  it("is false where the app's own Home Screen app may notify instead", () => {
    expect(isSwitchedOffIn(listing({ maybeNotifiesTwice: true }), ORIGIN)).toBe(
      false,
    );
  });

  it("is false where only another app is switched off", () => {
    expect(
      isSwitchedOffIn(listing({ origin: "https://other.example" }), ORIGIN),
    ).toBe(false);
  });
});
