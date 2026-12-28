import { beforeEach, describe, expect, it, onTestFinished, vi } from "vitest";
import type {
  BrowserDescription,
  NotificationAppApplication,
  NotificationAppApplications,
} from "$lib/generated/internet_identity_types";
import {
  distinctionOf,
  identityFrom,
  nameOrHostname,
  originsSharingAName,
  readAlertsApps,
  sortIdentities,
  withAppMuted,
  withShownOrder,
  type AlertsIdentity,
  type AppSwitch,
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
  signed_out_installed_apps: [[]],
  ...overrides,
});

const listedApplications = (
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
  identityFrom(BigInt(10_000), listedApplications(...applications), IPHONE)
    .apps;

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

  it("finds a signed-out app of its own only on this kind of device, and no duplicate in it", () => {
    expect(
      appsOf(
        application("https://a.example", {
          signed_out_installed_apps: [[MAC, IPHONE]],
        }),
        application("https://b.example", {
          signed_out_installed_apps: [[MAC, IPAD]],
        }),
        application("https://c.example", { signed_out_installed_apps: [[]] }),
      ).map(({ hasSignedOutOwnApp, maybeNotifiesTwice }) => [
        hasSignedOutOwnApp,
        maybeNotifiesTwice,
      ]),
    ).toEqual([
      [true, false],
      [false, false],
      [false, false],
    ]);
  });

  it("finds no signed-out app where the canister does not say", () => {
    expect(
      appsOf(
        application("https://a.example", { signed_out_installed_apps: [] }),
      ).map(({ hasSignedOutOwnApp }) => hasSignedOutOwnApp),
    ).toEqual([false]);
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
    ) =>
      identityFrom(
        BigInt(identityNumber),
        listedApplications(...applications),
        IPHONE,
      );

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
        listedApplications(
          application("https://a.example"),
          application("https://b.example"),
        ),
        IPHONE,
      ),
    );

    expect(
      withAppMuted(identities, {
        identityNumber: BigInt(2),
        origin: "https://a.example",
        isMuted: true,
      }).map(({ apps }) => apps.map(({ isMuted }) => isMuted)),
    ).toEqual([
      [false, false],
      [true, false],
    ]);
  });
});

describe("withShownOrder", () => {
  it("keeps identities and apps where they are shown, with new ones at the end", () => {
    const identity = (identityNumber: number, ...origins: string[]) =>
      identityFrom(
        BigInt(identityNumber),
        listedApplications(...origins.map((origin) => application(origin))),
        IPHONE,
      );
    const shownIdentities = [
      identity(2, "https://a.example"),
      identity(1, "https://a.example"),
    ].map((shownIdentity) => ({
      ...shownIdentity,
      apps: ["https://c.example", "https://a.example"].map((origin) => {
        const [app] = appsOf(application(origin));
        return app;
      }),
    }));

    expect(
      withShownOrder(
        [
          identity(3, "https://a.example"),
          identity(
            1,
            "https://a.example",
            "https://b.example",
            "https://c.example",
          ),
          identity(2, "https://a.example"),
        ],
        shownIdentities,
      ).map(({ identityNumber, apps }) => [
        identityNumber,
        apps.map(({ origin }) => origin),
      ]),
    ).toEqual([
      [BigInt(2), ["https://a.example"]],
      [
        BigInt(1),
        ["https://c.example", "https://a.example", "https://b.example"],
      ],
      [BigInt(3), ["https://a.example"]],
    ]);
  });
});

describe("readAlertsApps", () => {
  const ORIGIN = "https://a.example";
  const IDENTITY = BigInt(10_000);
  const SWITCHED_OFF: AppSwitch = {
    identityNumber: IDENTITY,
    origin: ORIGIN,
    isMuted: true,
  };

  /** Reads the list from a canister that gives `answers` in turn, and the last one from
   *  then on. Answers the apps it ends on and how often it asked. */
  const readFrom = async (
    answers: NotificationAppApplication[][],
    storedSwitches: AppSwitch[],
  ) => {
    let numReads = 0;
    const reading = readAlertsApps(
      {
        list_notification_app_applications: () => {
          const applications = answers.at(
            Math.min(numReads, answers.length - 1),
          );
          numReads += 1;
          return Promise.resolve({
            Ok: listedApplications(...(applications ?? [])),
          });
        },
      },
      [IDENTITY],
      IPHONE,
      storedSwitches,
      new AbortController().signal,
    );
    await vi.runAllTimersAsync();
    const identities = await reading;
    return { apps: identities.flatMap(({ apps }) => apps), numReads };
  };

  beforeEach(() => {
    vi.useFakeTimers();
    onTestFinished(() => {
      vi.useRealTimers();
    });
  });

  it("reads again while the list does not show a switch the canister stored", async () => {
    const { apps, numReads } = await readFrom(
      [[application(ORIGIN)], [application(ORIGIN, { muted: true })]],
      [SWITCHED_OFF],
    );

    expect(apps.map(({ isMuted }) => isMuted)).toEqual([true]);
    expect(numReads).toBe(2);
  });

  it("reads once where no switch was stored", async () => {
    const { apps, numReads } = await readFrom([[application(ORIGIN)]], []);

    expect(apps.map(({ isMuted }) => isMuted)).toEqual([false]);
    expect(numReads).toBe(1);
  });

  it("goes by the list where it offers no switch for the app any more", async () => {
    const goneList = await readFrom([[]], [SWITCHED_OFF]);
    expect(goneList).toEqual({ apps: [], numReads: 1 });

    const ownAppList = await readFrom(
      [[application(ORIGIN, { delivery: { InstalledApp: null } })]],
      [SWITCHED_OFF],
    );
    expect(ownAppList.apps.map(({ delivery }) => delivery)).toEqual([
      "own-app",
    ]);
    expect(ownAppList.numReads).toBe(1);
  });

  /** Reads the list as long as `answerRead`, which is given how many reads came before,
   *  answers one that does not show the app switched off. */
  const readUnswitched = (
    signal: AbortSignal,
    answerRead: (numEarlierReads: number) => Promise<void>,
  ) => {
    const listApplications = vi.fn(async () => {
      await answerRead(listApplications.mock.calls.length - 1);
      return { Ok: listedApplications(application(ORIGIN)) };
    });
    const reading = readAlertsApps(
      { list_notification_app_applications: listApplications },
      [IDENTITY],
      IPHONE,
      [SWITCHED_OFF],
      signal,
    );
    return { reading, listApplications };
  };

  it("stops waiting to read again as soon as it is aborted", async () => {
    const controller = new AbortController();
    const { reading, listApplications } = readUnswitched(
      controller.signal,
      () => Promise.resolve(),
    );
    const refusal = expect(reading).rejects.toThrow(/abort/);
    await vi.advanceTimersByTimeAsync(500);
    expect(listApplications).toHaveBeenCalledOnce();

    controller.abort();
    await vi.advanceTimersByTimeAsync(0);

    expect(vi.getTimerCount()).toBe(0);
    await refusal;
    expect(listApplications).toHaveBeenCalledOnce();
  });

  it("answers no list without the stored switch where the last read failed", async () => {
    const { reading, listApplications } = readUnswitched(
      new AbortController().signal,
      (numEarlierReads) =>
        numEarlierReads === 0
          ? Promise.resolve()
          : Promise.reject(new Error("offline")),
    );
    const refusal = expect(reading).rejects.toThrow("offline");
    await vi.runAllTimersAsync();

    await refusal;
    expect(listApplications).toHaveBeenCalledTimes(4);
  });

  it("goes by the list where it still shows something else after four reads", async () => {
    const { apps, numReads } = await readFrom(
      [[application(ORIGIN)]],
      [SWITCHED_OFF],
    );

    expect(apps.map(({ isMuted }) => isMuted)).toEqual([false]);
    expect(numReads).toBe(4);
  });
});

describe("nameOrHostname", () => {
  it.each([
    { name: "Wallet", shownName: "Wallet" },
    { name: undefined, shownName: "wallet.example" },
    { name: "\u2060", shownName: "wallet.example" },
  ])("calls an app named $name $shownName", ({ name, shownName }) => {
    expect(nameOrHostname(name, "wallet.example")).toBe(shownName);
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

  it("finds apps whose names differ only in spaces or invisible characters", () => {
    expect(
      originsSharingAName([
        { origin: "https://a.example", name: "Wallet Pro" },
        { origin: "https://b.example", name: "Wallet\u00A0 Pro" },
        { origin: "https://c.example", name: "Wal\u200Blet\u2060Pro\u3164" },
        { origin: "https://d.example", name: "Wallet" },
      ]),
    ).toEqual(
      new Set(["https://a.example", "https://b.example", "https://c.example"]),
    );
  });

  it("finds apps whose names differ only in the width of a letter", () => {
    expect(
      originsSharingAName([
        { origin: "https://a.example", name: "Wallet" },
        { origin: "https://b.example", name: "\uFF37allet" },
      ]),
    ).toEqual(new Set(["https://a.example", "https://b.example"]));
  });

  it.each([
    ["Straße", "STRASSE", "STRAẞE"],
    ["ΟΔΟΣ", "οδος", "οδοσ"],
  ])("finds apps called %s, %s and %s by the same name", (...names) => {
    const apps = names.map((name, index) => ({
      origin: `https://app-${index}.example`,
      name,
    }));

    expect(originsSharingAName(apps)).toEqual(
      new Set(apps.map(({ origin }) => origin)),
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

describe("distinctionOf", () => {
  const identity = (
    identityNumber: number,
    name: string | undefined,
    createdAtMillis: number | undefined,
  ): AlertsIdentity => ({
    identityNumber: BigInt(identityNumber),
    name,
    createdAtMillis,
    apps: [],
  });
  const createdLabelOf = ({
    createdAtMillis,
  }: AlertsIdentity): string | undefined =>
    createdAtMillis !== undefined
      ? `Created on day ${Math.floor(createdAtMillis / 1_000)}`
      : undefined;
  const distinctionsOf = (...identities: AlertsIdentity[]) =>
    identities.map((listedIdentity) =>
      distinctionOf(listedIdentity, identities, createdLabelOf),
    );

  it("adds nothing to a name of its own, or to an identity without a name", () => {
    expect(
      distinctionsOf(
        identity(10_000, "Alex", 1_000),
        identity(10_001, "Sam", 2_000),
        identity(10_002, undefined, 3_000),
        identity(10_003, undefined, 4_000),
      ),
    ).toEqual([undefined, undefined, undefined, undefined]);
  });

  it("tells namesakes apart by when they were created", () => {
    expect(
      distinctionsOf(
        identity(10_000, "Alex", 1_000),
        identity(10_001, "Alex", 2_000),
      ),
    ).toEqual(["Created on day 1", "Created on day 2"]);
  });

  it("tells namesakes apart by number where that reads the same", () => {
    expect(
      distinctionsOf(
        identity(10_000, "Alex", 1_000),
        identity(10_001, "Alex", 1_500),
      ),
    ).toEqual(["10000", "10001"]);
  });

  it("tells namesakes apart by number where it is unknown for one of them", () => {
    expect(
      distinctionsOf(
        identity(10_000, "Alex", 1_000),
        identity(10_001, "Alex", undefined),
      ),
    ).toEqual(["10000", "10001"]);
  });
});
