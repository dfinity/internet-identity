import { expect, it, vi } from "vitest";
import { AlertsAppsFlow } from "./alertsAppsFlow.svelte";
import { listApps, switchApp, type AppsScreen } from "./screen";

vi.mock("$lib/components/utils/error", () => ({ handleError: vi.fn() }));
vi.mock("./screen", () => ({ listApps: vi.fn(), switchApp: vi.fn() }));

const IDENTITY_NUMBER = BigInt(10_000);
const ORIGIN = "https://app.example";

const appsScreen = (isMuted: boolean): AppsScreen => ({
  kind: "apps",
  identities: [
    {
      identityNumber: IDENTITY_NUMBER,
      name: "Alex",
      createdAtMillis: undefined,
      apps: [
        {
          origin: ORIGIN,
          lastNotifiedMillis: undefined,
          isMuted,
          delivery: "icp-alerts",
          maybeNotifiesTwice: false,
          hasSignedOutOwnApp: false,
        },
      ],
    },
  ],
});

it("keeps an app switched off when a list from before the switch arrives after it", async () => {
  let answerList: (screen: AppsScreen) => void = () => {};
  vi.mocked(listApps).mockReturnValueOnce(
    new Promise((resolve) => {
      answerList = resolve;
    }),
  );
  vi.mocked(switchApp).mockReturnValueOnce(new Promise(() => {}));
  const page: ConstructorParameters<typeof AlertsAppsFlow>[0] = {
    launch: () =>
      Promise.resolve({
        kind: "ready",
        inTheApp: true,
        identityNumbers: [IDENTITY_NUMBER],
      }),
    screen: appsScreen(false),
    isSetupUnderway: false,
  };
  const flow = new AlertsAppsFlow(page);

  const refreshed = flow.refresh();
  await vi.waitFor(() => expect(listApps).toHaveBeenCalledOnce());
  void flow.switchApp(IDENTITY_NUMBER, ORIGIN, true);
  expect(page.screen).toEqual(appsScreen(true));

  answerList(appsScreen(false));
  await refreshed;
  expect(page.screen).toEqual(appsScreen(true));
});

it("launches again after a switch where the launch before it failed", async () => {
  vi.mocked(listApps).mockReset().mockResolvedValue(appsScreen(true));
  vi.mocked(switchApp).mockReset().mockResolvedValue("switched");
  const launch = vi
    .fn()
    .mockResolvedValueOnce({ kind: "failed", reason: "offline" })
    .mockResolvedValue({
      kind: "ready",
      inTheApp: true,
      identityNumbers: [IDENTITY_NUMBER],
    });
  const page: ConstructorParameters<typeof AlertsAppsFlow>[0] = {
    launch,
    screen: appsScreen(false),
    isSetupUnderway: false,
  };
  const flow = new AlertsAppsFlow(page);
  await flow.refresh();
  expect(launch).toHaveBeenCalledOnce();

  await flow.switchApp(IDENTITY_NUMBER, ORIGIN, true);

  expect(launch).toHaveBeenCalledTimes(2);
});
