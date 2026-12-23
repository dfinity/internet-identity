import { describe, expect, it } from "vitest";
import {
  nextAuthorizeScreen,
  type AuthorizeScreen,
  type AuthorizeScreenState,
} from "$lib/stores/authorizeScreen.store";
import type { ActorSubclass } from "@icp-sdk/core/agent";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import type { AttributeConsentContext } from "$lib/stores/attributeConsent.store";
import type { NotificationConsentContext } from "$lib/stores/notificationConsent.store";

const newAttributesContext = (): Promise<AttributeConsentContext> =>
  Promise.resolve({
    groups: [],
    ssoNames: {},
    effectiveOrigin: "https://app.example",
    requestedKeys: ["email"],
    recoveryAddresses: [],
    verifiedAddresses: [],
    openidAddresses: [],
  });

const attributesContext = newAttributesContext();

const notificationsContext: NotificationConsentContext = {
  effectiveOrigin: "https://app.example",
  identityNumber: BigInt(10_000),
  actor: {} as ActorSubclass<_SERVICE>,
  device: { source: "app", subscribed: false, enabled: false },
  consented: false,
  installFirst: false,
  isRepair: false,
  disabledInstalledApps: undefined,
  isTurnedOn: false,
};

const IDLE_STATE: AuthorizeScreenState = {
  isAuthorized: true,
  attributes: undefined,
  notifications: undefined,
  isCheckingNotifications: false,
  isScreenClaimed: false,
};

const SIGN_IN: AuthorizeScreen = { type: "sign-in", isHeld: false };
const REDIRECT: AuthorizeScreen = { type: "redirect", isHeld: false };
const CHECK: AuthorizeScreen = { type: "notification-check", isHeld: false };
const NOTIFICATIONS: AuthorizeScreen = {
  type: "notifications",
  context: notificationsContext,
  isHeld: false,
};
const ATTRIBUTES: AuthorizeScreen = {
  type: "attributes",
  context: attributesContext,
  isLoading: false,
  isHeld: false,
};

describe("nextAuthorizeScreen", () => {
  it("shows the sign-in screens until someone is authorized, whatever is asked", () => {
    expect(
      nextAuthorizeScreen(SIGN_IN, {
        ...IDLE_STATE,
        isAuthorized: false,
        attributes: { context: attributesContext, isResolved: true },
        notifications: notificationsContext,
        isScreenClaimed: true,
      }),
    ).toEqual(SIGN_IN);
  });

  it.each([SIGN_IN, ATTRIBUTES, NOTIFICATIONS, CHECK])(
    "keeps the $type screen, held, while a request still works out what to show",
    (screen) => {
      expect(
        nextAuthorizeScreen(screen, { ...IDLE_STATE, isScreenClaimed: true }),
      ).toEqual({ ...screen, isHeld: true });
    },
  );

  it.each([SIGN_IN, ATTRIBUTES, NOTIFICATIONS, CHECK])(
    "goes from the $type screen to the redirect animation when no request is left",
    (screen) => {
      expect(nextAuthorizeScreen(screen, IDLE_STATE)).toEqual(REDIRECT);
      expect(
        nextAuthorizeScreen({ ...screen, isHeld: true }, IDLE_STATE),
      ).toEqual(REDIRECT);
    },
  );

  it("asks for attributes, then notifications, then runs the notification check", () => {
    const heldScreen: AuthorizeScreen = { ...SIGN_IN, isHeld: true };
    const checkState = { ...IDLE_STATE, isCheckingNotifications: true };
    const notificationsState = {
      ...checkState,
      notifications: notificationsContext,
    };
    const attributesState = {
      ...notificationsState,
      attributes: { context: attributesContext, isResolved: true },
    };

    expect(nextAuthorizeScreen(heldScreen, attributesState)).toEqual(
      ATTRIBUTES,
    );
    expect(nextAuthorizeScreen(heldScreen, notificationsState)).toEqual(
      NOTIFICATIONS,
    );
    expect(nextAuthorizeScreen(heldScreen, checkState)).toEqual(CHECK);
  });

  it.each([NOTIFICATIONS, CHECK])(
    "keeps the open $type screen when an attributes question becomes ready",
    (screen) => {
      expect(
        nextAuthorizeScreen(screen, {
          ...IDLE_STATE,
          attributes: { context: attributesContext, isResolved: true },
          notifications: notificationsContext,
          isCheckingNotifications: true,
        }),
      ).toEqual(screen);
    },
  );

  it("does not show an attributes question before it is known", () => {
    expect(
      nextAuthorizeScreen(SIGN_IN, {
        ...IDLE_STATE,
        attributes: { context: attributesContext, isResolved: false },
        isScreenClaimed: true,
      }),
    ).toEqual({ ...SIGN_IN, isHeld: true });
  });

  it("shows an open attributes question loading while it is read for another identity", () => {
    const context = newAttributesContext();

    const screen = nextAuthorizeScreen(ATTRIBUTES, {
      ...IDLE_STATE,
      attributes: { context, isResolved: false },
      isScreenClaimed: true,
    });

    expect(screen).toMatchObject({ isLoading: true, isHeld: false });
    expect("context" in screen && screen.context).toBe(context);
  });
});
