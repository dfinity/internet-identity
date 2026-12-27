import { expect, it, vi } from "vitest";
import { AlertsAppsFlow } from "./alertsAppsFlow.svelte";
import { listApps, switchApp, type AppsScreen } from "./screen";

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
