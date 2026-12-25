import { describe, expect, it } from "vitest";
import type {
  BrowserDescription,
  NotificationAppApplication,
  NotificationAppApplications,
} from "$lib/generated/internet_identity_types";
import {
  identityFrom,
  originsSharingAName,
  sortIdentities,
  withAppMuted,
} from "./alertsApps";

const device = (
  os: BrowserDescription["os"],
  form_factor: BrowserDescription["form_factor"],
): BrowserDescription => ({
  brand: { Safari: null },
  os,
  form_factor,
  model: [],
});

const IPHONE = device({ Ios: null }, { Mobile: null });
const IPAD = device({ Ipados: null }, { Tablet: null });
const MAC = device({ Macos: null }, { Desktop: null });

const application = (
  origin: string,
  overrides: Partial<NotificationAppApplication> = {},
): NotificationAppApplication => ({
  origin,
  last_notified: [],
  muted: false,
  delivery: { NotificationApp: null },
  unlinked_installed_apps: [],
  ...overrides,
});

const listed = (
  ...applications: NotificationAppApplication[]
): NotificationAppApplications => ({
  identity_name: ["Alex"],
  identity_created_at: [],
  applications,
});

const notifiedAt = (millis: number): [bigint] => [
  BigInt(millis) * BigInt(1_000_000),
];

const appsOf = (...applications: NotificationAppApplication[]) =>
  identityFrom(BigInt(10_000), listed(...applications), IPHONE).apps;

describe("identityFrom", () => {
  it("lists apps that are on and may notify twice first, then the most recently notifying", () => {
    expect(
      appsOf(
        application("https://never.example"),
        application("https://older.example", {
          last_notified: notifiedAt(1_000),
        }),
        application("https://newer.example", {
          last_notified: notifiedAt(5_000),
        }),
        application("https://off.example", {
          muted: true,
          unlinked_installed_apps: [IPHONE],
        }),
        application("https://twice.example", {
          unlinked_installed_apps: [IPHONE],
        }),
      ).map(({ origin }) => origin),
    ).toEqual([
      "https://twice.example",
      "https://newer.example",
      "https://older.example",
      "https://never.example",
      "https://off.example",
    ]);
  });

  it("takes an app installed on another kind of device for no duplicate", () => {
    expect(
      appsOf(
        application("https://a.example", {
          unlinked_installed_apps: [MAC, IPAD],
        }),
        application("https://b.example", {
          unlinked_installed_apps: [MAC, IPHONE],
        }),
      ).map(({ origin, maybeNotifiesTwice }) => [origin, maybeNotifiesTwice]),
    ).toEqual([
      ["https://b.example", true],
      ["https://a.example", false],
    ]);
  });

  it("takes an app its own app already notifies for on this phone for no duplicate", () => {
    expect(
      appsOf(
        application("https://a.example", {
          delivery: { InstalledApp: null },
          unlinked_installed_apps: [IPHONE],
        }),
        application("https://b.example", {
          delivery: { InstalledAppDisabled: null },
          unlinked_installed_apps: [IPHONE],
        }),
      ).map(({ delivery, maybeNotifiesTwice }) => [
        delivery,
        maybeNotifiesTwice,
      ]),
    ).toEqual([
      ["own-app", false],
      ["own-app-off", false],
    ]);
  });
});

describe("sortIdentities", () => {
  it("orders identities by their first apps and leaves out those without apps", () => {
    const identity = (
      identityNumber: number,
      ...applications: NotificationAppApplication[]
    ) => identityFrom(BigInt(identityNumber), listed(...applications), IPHONE);

    expect(
      sortIdentities([
        identity(1),
        identity(
          2,
          application("https://a.example", {
            last_notified: notifiedAt(5_000),
          }),
        ),
        identity(
          3,
          application("https://a.example", {
            unlinked_installed_apps: [IPHONE],
          }),
        ),
      ]).map(({ identityNumber }) => identityNumber),
    ).toEqual([BigInt(3), BigInt(2)]);
  });
});

describe("withAppMuted", () => {
  it("switches only that app of only that identity", () => {
    const identities = [BigInt(1), BigInt(2)].map((identityNumber) =>
      identityFrom(
        identityNumber,
        listed(
          application("https://a.example"),
          application("https://b.example"),
        ),
        IPHONE,
      ),
    );

    expect(
      withAppMuted(identities, BigInt(2), "https://a.example", true).map(
        ({ apps }) => apps.map(({ isMuted }) => isMuted),
      ),
    ).toEqual([
      [false, false],
      [true, false],
    ]);
  });
});

describe("originsSharingAName", () => {
  it("finds the apps another one goes by the name of, whatever its capitals and spaces", () => {
    expect(
      originsSharingAName([
        { origin: "https://wallet.example", name: "Wallet" },
        { origin: "https://other.example", name: "Other" },
        { origin: "https://look-alike.example", name: " wallet " },
      ]),
    ).toEqual(
      new Set(["https://wallet.example", "https://look-alike.example"]),
    );
  });

  it("finds none where every name is one app's own", () => {
    expect(
      originsSharingAName([
        { origin: "https://wallet.example", name: "Wallet" },
        { origin: "https://other.example", name: "Wallet Pro" },
      ]),
    ).toEqual(new Set());
  });
});
