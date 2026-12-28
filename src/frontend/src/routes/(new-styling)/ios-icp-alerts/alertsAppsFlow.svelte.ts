import { TransportError } from "@icp-sdk/core/agent";
import { handleError } from "$lib/components/utils/error";
import { toaster } from "$lib/components/utils/toaster";
import { t } from "$lib/stores/locale.store";
import {
  withAppMuted,
  withShownOrder,
  type AppSwitch,
} from "$lib/utils/notifications/alertsApps";
import { listApps, switchApp, type AppsScreen, type Screen } from "./screen";

/** Shows `title` where `error` says the canister could not be reached, and any other
 *  `error` as the general error message. */
const showAppsError = (title: string, error: unknown) => {
  if (!(error instanceof TransportError)) {
    handleError(error);
    return;
  }
  console.error(error);
  toaster.error({
    title,
    description: t`Check your connection and try again.`,
  });
};

/** Answers the screen to show next, and stops once `signal` is aborted. */
type LoadScreen = (signal: AbortSignal) => Promise<Screen>;

/** What the flow shares with the page of ICP Alerts. */
interface AlertsPage {
  /** What a launch settles before the apps are listed. Throws where it fails while the
   *  list of apps is on screen, and once its signal is aborted. */
  launch: LoadScreen;
  /** The screen the page shows. */
  screen: Screen;
  /** The page has seen setup left to do, such as a permission still to grant. */
  isSetupUnderway: boolean;
}

/** Decides what ICP Alerts shows while its list of apps loads, is switched in and loads
 *  again. Loads and switches overlap, as the user can switch an app or come back to
 *  ICP Alerts at any moment, so only the newest of them may change the screen. */
export class AlertsAppsFlow {
  #page: AlertsPage;

  /** "Manage apps" was pressed, and its list is on the way. */
  isOpeningApps = $state(false);
  /** What is loading the next screen, while its answer is on its way. */
  #currentLoad:
    { loadScreen: LoadScreen; controller: AbortController } | undefined;
  /** How many switches the canister has yet to answer. */
  #numPendingSwitches = 0;
  /** A launch has yet to run again: a switch was refused because the list is outdated,
   *  a launch failed or something else stopped it, or the user came back while a switch
   *  was pending. */
  #isRefreshOwed = false;
  /** The last switch the canister stored for each app since the list was last read. */
  #storedSwitches: AppSwitch[] = [];

  constructor(page: AlertsPage) {
    this.#page = page;
  }

  /** Launches, and shows where that lands. */
  launch = async (): Promise<void> => {
    await this.load(this.#launchAndListApps);
  };

  /** Stops what is loading without running it again, for a page that goes away. */
  abortCurrentLoad = (): void => {
    this.#currentLoad?.controller.abort();
  };

  /** Launches, and lists the apps where setup is done. */
  #launchAndListApps: LoadScreen = async (signal) => {
    const landedScreen = await this.#page.launch(signal);
    if (
      landedScreen.kind === "ready" &&
      landedScreen.inTheApp &&
      !this.#page.isSetupUnderway
    ) {
      try {
        return await listApps(
          landedScreen.identityNumbers,
          this.#storedSwitches,
          signal,
        );
      } catch (error) {
        if (this.#page.screen.kind === "apps") {
          throw error;
        }
        // The setup is fine, so this is the screen that offers the list again.
        if (!signal.aborted) {
          showAppsError(t`Couldn't load your apps`, error);
        }
        return landedScreen;
      }
    }
    return landedScreen;
  };

  /** `appsScreen` with its apps in the order they are on screen in, so a row stays where
   *  it was pressed. */
  #keepShownOrder = (appsScreen: AppsScreen): AppsScreen =>
    this.#page.screen.kind === "apps"
      ? {
          ...appsScreen,
          identities: withShownOrder(
            appsScreen.identities,
            this.#page.screen.identities,
          ),
        }
      : appsScreen;

  #keepStoredSwitch = (appSwitch: AppSwitch) => {
    this.#storedSwitches = [
      ...this.#storedSwitches.filter(
        ({ identityNumber, origin }) =>
          identityNumber !== appSwitch.identityNumber ||
          origin !== appSwitch.origin,
      ),
      appSwitch,
    ];
  };

  #showSwitch = (appSwitch: AppSwitch) => {
    if (this.#page.screen.kind === "apps") {
      this.#page.screen = {
        kind: "apps",
        identities: withAppMuted(this.#page.screen.identities, appSwitch),
      };
    }
  };

  /** Launches again behind the list of apps, with the apps where they are shown. */
  #launchInShownOrder: LoadScreen = async (signal) => {
    const landedScreen = await this.#launchAndListApps(signal);
    return landedScreen.kind === "apps"
      ? this.#keepShownOrder(landedScreen)
      : landedScreen;
  };

  #isLaunch = (loadScreen: LoadScreen): boolean =>
    loadScreen === this.#launchAndListApps ||
    loadScreen === this.#launchInShownOrder;

  /** Stops what is loading. A launch also registers this app for notifications, so one that
   *  is stopped has yet to run again. */
  #stopCurrentLoad = () => {
    if (this.#currentLoad === undefined) {
      return;
    }
    this.#currentLoad.controller.abort();
    this.#isRefreshOwed ||= this.#isLaunch(this.#currentLoad.loadScreen);
  };

  /**
   * Shows what `loadScreen` loads, unless another load or a switch took over meanwhile: an
   * older answer may have been read before that switch was stored. Answers whether it is
   * shown. A load that throws leaves what is on screen up, and so does one that fails while
   * that is the list of apps. Only a launch that is shown settles a refresh that is owed.
   */
  load = async (loadScreen: LoadScreen): Promise<boolean> => {
    this.#stopCurrentLoad();
    const controller = new AbortController();
    this.#currentLoad = { loadScreen, controller };
    let loadedScreen: Screen;
    try {
      loadedScreen = await loadScreen(controller.signal);
    } catch (error) {
      if (!controller.signal.aborted) {
        showAppsError(t`Couldn't load your apps`, error);
        this.#isRefreshOwed ||= this.#isLaunch(loadScreen);
      }
      return false;
    } finally {
      if (this.#currentLoad?.controller === controller) {
        this.#currentLoad = undefined;
      }
    }
    if (controller.signal.aborted) {
      return false;
    }
    if (loadedScreen.kind === "failed" && this.#page.screen.kind === "apps") {
      handleError(new Error(loadedScreen.reason));
      this.#isRefreshOwed ||= this.#isLaunch(loadScreen);
      return false;
    }
    if (loadedScreen.kind === "apps") {
      this.#storedSwitches = [];
    }
    this.#page.screen = loadedScreen;
    if (this.#isLaunch(loadScreen)) {
      this.#isRefreshOwed = false;
    }
    return true;
  };

  openApps = async (identityNumbers: bigint[]) => {
    this.isOpeningApps = true;
    try {
      const isLoaded = await this.load((signal) =>
        listApps(identityNumbers, this.#storedSwitches, signal),
      );
      if (!isLoaded) {
        return;
      }
      // The setup ends where its apps are listed.
      this.#page.isSetupUnderway = false;
    } finally {
      this.isOpeningApps = false;
    }
    if (this.#isRefreshOwed) {
      void this.load(this.#launchInShownOrder);
    }
  };

  /** Launches again behind what is on screen. */
  refresh = async (): Promise<void> => {
    if (this.#numPendingSwitches > 0) {
      this.#isRefreshOwed = true;
      return;
    }
    await this.load(this.#launchAndListApps);
  };

  /** Lists the apps again after a switch: what the canister stored can differ from it, and
   *  an app may no longer notify the identity. */
  #reloadApps = async (): Promise<void> => {
    if (this.#page.screen.kind !== "apps") {
      return;
    }
    const { identities } = this.#page.screen;
    await this.load(async (signal) => {
      const appsScreen = await listApps(
        identities.map(({ identityNumber }) => identityNumber),
        this.#storedSwitches,
        signal,
      );
      return this.#keepShownOrder(appsScreen);
    });
  };

  /** Shown at once and taken back where the canister did not take it. The list is read
   *  again behind it once the last pending switch is answered. */
  switchApp = async (
    identityNumber: bigint,
    origin: string,
    isMuted: boolean,
  ) => {
    this.#stopCurrentLoad();
    this.#showSwitch({ identityNumber, origin, isMuted });
    this.#numPendingSwitches += 1;
    try {
      const outcome = await switchApp(identityNumber, origin, isMuted);
      if (outcome === "list-outdated") {
        this.#showSwitch({ identityNumber, origin, isMuted: !isMuted });
        this.#isRefreshOwed = true;
      } else {
        this.#keepStoredSwitch({ identityNumber, origin, isMuted });
      }
    } catch (error) {
      this.#showSwitch({ identityNumber, origin, isMuted: !isMuted });
      showAppsError(t`Couldn't switch this app`, error);
    } finally {
      this.#numPendingSwitches -= 1;
    }
    if (this.#numPendingSwitches > 0) {
      return;
    }
    if (this.#isRefreshOwed) {
      void this.load(this.#launchInShownOrder);
    } else if (this.#storedSwitches.length > 0) {
      void this.#reloadApps();
    }
  };
}
