/**
 * The screen the `/authorize` page shows.
 *
 * An app's requests arrive together or one after another, and each finds out in its own
 * time whether it has something to ask. What is on screen follows from all of them at
 * once: a question stays until it is answered, the next one that is ready takes over, and
 * while a request is still working out whether it has one, the screen the user last saw
 * stays up without taking another answer. Only when no request is left to wait for does
 * the redirect animation show.
 *
 * The last screen is part of that state, so it is kept here and not by the page: a
 * request that holds the screen cannot know what was on it, and a screen that was
 * answered cannot come back by being the first one whose condition matches.
 */
import { derived, type Readable } from "svelte/store";
import {
  attributeConsentResolvedStore,
  attributeConsentResultStore,
  attributeConsentStore,
  type AttributeConsentContext,
} from "$lib/stores/attributeConsent.store";
import { authorizedStore } from "$lib/stores/authorization.store";
import {
  notificationConsentSettledStore,
  notificationConsentStore,
  type NotificationConsentContext,
} from "$lib/stores/notificationConsent.store";
import { notificationProbeStore } from "$lib/stores/notificationProbe.store";
import { pendingScreenStore } from "$lib/stores/pendingScreen.store";
import { isIdentitySwitchableStore } from "$lib/stores/signInQuestions.store";

/** What the user is looking at. */
type AuthorizeStep =
  /** Choosing who to sign in as, which the page has several screens for. */
  | { type: "sign-in" }
  | {
      type: "attributes";
      context: Promise<AttributeConsentContext>;
      /** The question is being read again, for the identity the user switched to while
       *  it was on screen. */
      isLoading: boolean;
    }
  | { type: "notifications"; context: NotificationConsentContext }
  | { type: "notification-check" }
  | { type: "redirect" };

export type AuthorizeScreen = AuthorizeStep & {
  /** The user is done with this screen, and it stays up only until a request that is
   *  still working out what to show has decided. It takes no more input. */
  isHeld: boolean;
  /** Whether the header has the identity switcher. */
  isIdentitySwitchable: boolean;
};

/** What the requests in flight have to show, as their stores hold it. */
export interface AuthorizeScreenState {
  isAuthorized: boolean;
  /** The attributes question that waits for an answer. */
  attributes:
    | { context: Promise<AttributeConsentContext>; isResolved: boolean }
    | undefined;
  /** The notifications question that waits for an answer. */
  notifications: NotificationConsentContext | undefined;
  isCheckingNotifications: boolean;
  /** Whether a request is still working out what to show. */
  isScreenClaimed: boolean;
  /** Whether the user can still choose which identity the app is signed in as. */
  isIdentitySwitchable: boolean;
}

/** The screen that follows `screen` once the requests are in `state`. */
export const nextAuthorizeScreen = (
  screen: AuthorizeScreen,
  state: AuthorizeScreenState,
): AuthorizeScreen => {
  const { attributes, notifications, isIdentitySwitchable } = state;
  if (!state.isAuthorized) {
    return { type: "sign-in", isHeld: false, isIdentitySwitchable };
  }

  if (!screen.isHeld) {
    if (screen.type === "attributes" && attributes !== undefined) {
      return {
        type: "attributes",
        context: attributes.context,
        isLoading: !attributes.isResolved,
        isHeld: false,
        isIdentitySwitchable,
      };
    }
    if (screen.type === "notifications" && notifications === screen.context) {
      return { ...screen, isIdentitySwitchable };
    }
    if (screen.type === "notification-check" && state.isCheckingNotifications) {
      return { ...screen, isIdentitySwitchable };
    }
  }

  if (attributes?.isResolved === true) {
    return {
      type: "attributes",
      context: attributes.context,
      isLoading: false,
      isHeld: false,
      isIdentitySwitchable,
    };
  }
  if (notifications !== undefined) {
    return {
      type: "notifications",
      context: notifications,
      isHeld: false,
      isIdentitySwitchable,
    };
  }
  if (state.isCheckingNotifications) {
    return { type: "notification-check", isHeld: false, isIdentitySwitchable };
  }
  if (state.isScreenClaimed) {
    return { ...screen, isHeld: true };
  }
  return { type: "redirect", isHeld: false, isIdentitySwitchable };
};

/** What every request store holds, read as one value. */
const authorizeScreenState: Readable<AuthorizeScreenState> = derived(
  [
    authorizedStore,
    attributeConsentStore,
    attributeConsentResolvedStore,
    attributeConsentResultStore,
    notificationConsentStore,
    notificationConsentSettledStore,
    notificationProbeStore,
    pendingScreenStore,
    isIdentitySwitchableStore,
  ],
  ([
    authorized,
    attributesContext,
    isAttributesResolved,
    attributesResult,
    notificationsContext,
    isNotificationsSettled,
    isCheckingNotifications,
    isScreenClaimed,
    isIdentitySwitchable,
  ]) => ({
    isAuthorized: authorized !== undefined,
    attributes:
      attributesContext !== undefined && attributesResult === undefined
        ? { context: attributesContext, isResolved: isAttributesResolved }
        : undefined,
    notifications:
      isNotificationsSettled === undefined ? notificationsContext : undefined,
    isCheckingNotifications,
    isScreenClaimed,
    isIdentitySwitchable,
  }),
);

/** What the page opens on: nobody has signed in yet. */
const INITIAL_SCREEN: AuthorizeScreen = {
  type: "sign-in",
  isHeld: false,
  isIdentitySwitchable: true,
};

/** The screen to show now. The page picks between its sign-in screens itself. */
export const authorizeScreenStore = derived<
  typeof authorizeScreenState,
  AuthorizeScreen
>(
  authorizeScreenState,
  (state, _set, update) => {
    update((screen) => nextAuthorizeScreen(screen, state));
  },
  INITIAL_SCREEN,
);
