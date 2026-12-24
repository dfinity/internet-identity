import { describe, expect, it, vi } from "vitest";
vi.mock("./browserActor", () => ({ browserKeyActor: vi.fn() }));
import type { ActorSubclass } from "@icp-sdk/core/agent";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import type { AlertsApp } from "./alertsApps";
import { isAppSwitchedOff, isSwitchedOffIn } from "./appSwitch";
import { browserKeyActor } from "./browserActor";

const ORIGIN = "https://app.example";

const listing = (app: Partial<AlertsApp>): AlertsApp[] => [
  {
    origin: ORIGIN,
    lastNotifiedMillis: undefined,
    isMuted: true,
    delivery: "icp-alerts",
    maybeNotifiesTwice: false,
    ...app,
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

  it("is false where the app's own Home Screen app notifies instead", () => {
    expect(isSwitchedOffIn(listing({ delivery: "own-app" }), ORIGIN)).toBe(
      false,
    );
  });

  it("is true for an app that is off in its own Home Screen app too", () => {
    expect(isSwitchedOffIn(listing({ delivery: "own-app-off" }), ORIGIN)).toBe(
      true,
    );
    expect(
      isSwitchedOffIn(
        listing({ delivery: "own-app-off", isMuted: false }),
        ORIGIN,
      ),
    ).toBe(false);
  });

  it("is undefined for an app that is not listed", () => {
    expect(
      isSwitchedOffIn(
        listing({ origin: "https://other.example", isMuted: false }),
        ORIGIN,
      ),
    ).toBeUndefined();
    expect(isSwitchedOffIn([], ORIGIN)).toBeUndefined();
  });
});

describe("isAppSwitchedOff", () => {
  it("rejects where ICP Alerts is off for the identity", async () => {
    vi.mocked(browserKeyActor).mockResolvedValue({
      list_notification_app_applications: () =>
        Promise.resolve({ Err: { NoNotificationApp: null } }),
    } as unknown as ActorSubclass<_SERVICE>);

    await expect(
      isAppSwitchedOff(BigInt(10_000), ORIGIN),
    ).rejects.toMatchObject({ type: "NoNotificationApp" });
  });
});
