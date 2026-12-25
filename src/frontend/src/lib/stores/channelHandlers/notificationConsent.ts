import type { Channel, JsonRequest } from "$lib/utils/transport/utils";
import {
  INTERACTION_REQUIRED_ERROR_CODE,
  INVALID_PARAMS_ERROR_CODE,
  METHOD_NOT_FOUND_ERROR_CODE,
  OriginSchema,
} from "$lib/utils/transport/utils";
import {
  authorizationPromptStore,
  authorizationStore,
  isOneClickStore,
} from "$lib/stores/authorization.store";
import {
  authorizedIdentityStore,
  isSuperseded,
} from "$lib/stores/authorizedIdentity.store";
import {
  notificationConsentSettledStore,
  notificationConsentStore,
  type NotificationConsentOutcome,
} from "$lib/stores/notificationConsent.store";
import {
  readBrowserPushState,
  readGranted,
  resolveOptIn,
  type BrowserPushState,
  type OptInResolution,
} from "$lib/utils/notifications/notificationState";
import {
  turnOnNotifications,
  turnsOnWithoutPress,
} from "$lib/utils/notifications/enableNotifications";
import {
  notificationsOptInFunnelOf,
  triggerNotificationsOptInFailure,
  triggerNotificationsOptInResult,
} from "$lib/utils/analytics/notificationsOptIn";
import { BrowserNotificationsEvents } from "$lib/utils/analytics/browserNotificationsFunnel";
import { notificationDeclinesStore } from "$lib/stores/notificationDeclines.store";
import { claimScreen } from "$lib/stores/pendingScreen.store";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { retryFor, waitForStore } from "$lib/utils/utils";
import {
  serializeAuthorizationRequest,
  signInWaitingStore,
} from "$lib/stores/channelHandlers/serialize";
import { get } from "svelte/store";
import type { ActorSubclass } from "@icp-sdk/core/agent";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import { PUSH_NOTIFICATIONS } from "$lib/state/featureFlags";
import { z } from "zod";
import type { ChannelError } from "$lib/stores/channelStore";

export const NOTIFICATION_CONSENT_METHOD = "ii_notification_consent";

/**
 * Ceremonies that have run.
 *
 * A request probes this browser as soon as it is accepted, which is a head start and
 * not a cache: a ceremony ahead of it in the queue can subscribe the browser its probe
 * found without a subscription, and the screen would then ask for a device that is
 * already set up. Counting them is what tells the two apart. Only a ceremony can come
 * between a probe and its use, because the queue runs them one at a time.
 */
let ceremoniesRun = 0;

const NotificationConsentParamsCodec = z.object({
  icrc95DerivationOrigin: z.optional(OriginSchema),
  /** The app asks from its installed web app, which subscribes for itself. */
  installedApp: z.optional(z.boolean()),
});

/**
 * Asks the user whether this app may notify them, and registers this browser for Web
 * Push if they agree.
 *
 * A method of its own rather than a flag on the sign-in request, so an app can ask at a
 * moment the user can make sense of. Unreachable on the legacy transport, which emits
 * one `icrc34_delegation` request under a fixed id and rejects any other response.
 */
export const handleNotificationConsentRequest =
  (channel: Channel, onError: (error: ChannelError) => void) =>
  async (request: JsonRequest) => {
    if (
      request.id === undefined ||
      request.method !== NOTIFICATION_CONSENT_METHOD
    ) {
      return;
    }
    const requestId = request.id;

    // Answered rather than dropped. This deployment notifies for nothing at all, so
    // the method is one it does not have, which is what the code says; an app that
    // asked anyway gets that back instead of waiting on a reply that never comes.
    // Ahead of the silent check, because a request that cannot be served is not a
    // request that needed the user.
    if (!get(PUSH_NOTIFICATIONS)) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: METHOD_NOT_FOUND_ERROR_CODE,
          message: "This Internet Identity does not send notifications",
        },
      });
      return;
    }

    const isSilent = get(authorizationPromptStore).prompt === "none";

    // Every member is optional, so an app with nothing to pass sends no `params`
    // at all. The codec rejects `undefined` but accepts `{}`.
    const parsed = NotificationConsentParamsCodec.safeParse(
      request.params ?? {},
    );
    if (!parsed.success) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INVALID_PARAMS_ERROR_CODE,
          message: z.prettifyError(parsed.error),
        },
      });
      // A malformed request is a protocol error rather than a denial, so the code
      // stays INVALID_PARAMS. A silent request still must not render, however it fails.
      if (!isSilent) {
        onError("invalid-request");
      }
      return;
    }

    // Consent is the user's answer, not a cached artifact, so a request that may not
    // paint is refused before anything else happens.
    if (isSilent) {
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        error: {
          code: INTERACTION_REQUIRED_ERROR_CODE,
          message: "Interaction required",
        },
      });
      return;
    }

    // Started here rather than from the screen: it needs no identity, so it runs
    // while this request waits its turn behind a sign-in instead of after one.
    // Answers rather than rejects, so a request that returns below only drops it.
    const browser = readBrowserPushState();

    const probedAt = ceremoniesRun;

    // Held from here until this request has answered for itself, so authorizing does
    // not take the screen the user is on before we know whether we need it.
    let releaseScreen = claimScreen();

    // A sign-in queued behind this request is handed the turn, and an identity switch
    // ends it, so the request is queued again until it has answered.
    for (;;) {
      const outcome = await serializeAuthorizationRequest(async () => {
        const outcome = await answerConsent(
          channel,
          onError,
          requestId,
          parsed.data,
          browser,
          probedAt,
          releaseScreen,
        );
        if (outcome === "answered") {
          releaseScreen();
          notificationConsentStore.clear();
        }
        return outcome;
      });
      if (outcome === "answered") {
        return;
      }
      // The turn may have let go of the screen to read its answer back, and the next one
      // may ask on it.
      const releaseEndedTurnScreen = releaseScreen;
      releaseScreen = claimScreen();
      releaseEndedTurnScreen();
    }
  };

/** Whether a turn answered the app, or ended without an answer, so that the request is
 *  asked again: to hand the queue to a sign-in, or because the user switched identity. */
type TurnOutcome = "answered" | "yielded";

const answerConsent = async (
  channel: Channel,
  onError: (error: ChannelError) => void,
  requestId: NonNullable<JsonRequest["id"]>,
  params: z.infer<typeof NotificationConsentParamsCodec>,
  browser: Promise<BrowserPushState | undefined>,
  probedAt: number,
  releaseScreen: () => void,
): Promise<TurnOutcome> => {
  const effectiveOrigin = remapToLegacyDomain(
    params.icrc95DerivationOrigin ?? channel.origin,
  );
  try {
    const validation = await validateDerivationOrigin({
      requestOrigin: channel.origin,
      derivationOrigin: params.icrc95DerivationOrigin,
    });
    if (validation.result === "invalid") {
      notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);
      onError("unverified-origin");
      return "answered";
    }

    const granted = await runConsentCeremony(
      effectiveOrigin,
      params.installedApp === true,
      browser,
      probedAt,
      releaseScreen,
    );
    if (granted === "yielded") {
      return "yielded";
    }
    notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);

    await channel.send({
      jsonrpc: "2.0",
      id: requestId,
      result: { granted },
    });
    return "answered";
  } catch (error) {
    console.error(error);
    notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);
    onError("notification-consent-failed");
    return "answered";
  }
};

/**
 * Authenticates the identity, runs the consent screen, then asks the canister what was
 * actually recorded, which keeps the answer to the app from drifting from the stored
 * state and covers an app that was already allowed.
 *
 * `authorizedStore` is not evidence of a session at the app: two of the three paths that
 * set it write nothing to the canister. The grant handles that itself, signing in when
 * the canister reports there is nowhere to record a consent.
 */
const runConsentCeremony = async (
  effectiveOrigin: string,
  isInstalledApp: boolean,
  probedBrowser: Promise<BrowserPushState | undefined>,
  probedAt: number,
  releaseScreen: () => void,
): Promise<boolean | "yielded"> => {
  // The probe stands only where no ceremony has run since it was taken. Read again
  // rather than ask about a browser one of them may have set up in the meantime.
  const browser =
    probedAt === ceremoniesRun ? probedBrowser : readBrowserPushState();

  authorizationStore.setRequestOrigin(effectiveOrigin);
  try {
    return await askAuthorizedIdentity(
      effectiveOrigin,
      isInstalledApp,
      browser,
      releaseScreen,
    );
  } finally {
    // Whatever came of it, a ceremony that has run is one that may have subscribed
    // this browser, so every probe taken before now is suspect.
    ceremoniesRun += 1;
  }
};

/**
 * Asks the identity the user has authorized as. A switch of identity ends it at any point:
 * nothing that was read, or failed to be, for the identity the user left is answered,
 * remembered or reported.
 */
const askAuthorizedIdentity = async (
  effectiveOrigin: string,
  isInstalledApp: boolean,
  browser: Promise<BrowserPushState | undefined>,
  releaseScreen: () => void,
): Promise<boolean | "yielded"> => {
  // The user has to have chosen an identity before a screen can ask them about notifying
  // it. A sign-in waiting behind this takes the turn instead: it carries the app's
  // requested session duration for the screen the user signs in on, and it registers
  // this browser, which allowing needs.
  const authorizedIdentity = await Promise.race([
    waitForStore(authorizedIdentityStore),
    waitForStore(signInWaitingStore, (waiting) =>
      waiting ? ("yielded" as const) : undefined,
    ),
  ]);
  if (authorizedIdentity === "yielded" || get(signInWaitingStore)) {
    return "yielded";
  }
  const { identityNumber, actor } = authorizedIdentity.authenticated;

  const switchController = new AbortController();
  const { signal } = switchController;
  const stopWatching = authorizedIdentityStore.subscribe(() => {
    if (isSuperseded(authorizedIdentity)) {
      switchController.abort();
    }
  });
  try {
    const granted = await askIdentity({
      identityNumber,
      origin: effectiveOrigin,
      actor,
      isInstalledApp,
      browser,
      releaseScreen,
      signal,
    });
    return signal.aborted ? "yielded" : granted;
  } catch (error) {
    if (signal.aborted) {
      return "yielded";
    }
    throw error;
  } finally {
    stopWatching();
    if (signal.aborted) {
      // Allowed for this request, which is now answered for another identity.
      notificationDeclinesStore.takeAllowed(identityNumber, effectiveOrigin);
    }
  }
};

/** What the steps of asking one identity about the app at `origin` need. */
interface IdentityQuestion {
  identityNumber: bigint;
  origin: string;
  actor: ActorSubclass<_SERVICE>;
  /** Aborted once the user has switched from this identity. */
  signal: AbortSignal;
}

/** Resolves with whether the app may notify the identity, asking the user where neither
 *  the canister nor an earlier answer of theirs settles it. */
const askIdentity = async ({
  isInstalledApp,
  browser,
  releaseScreen,
  ...question
}: IdentityQuestion & {
  isInstalledApp: boolean;
  browser: Promise<BrowserPushState | undefined>;
  /** Called as soon as this request will put nothing more on screen, which is
   *  before the answer is read back: the redirect is what belongs on screen for
   *  that, not the screen the user came from. */
  releaseScreen: () => void;
}): Promise<boolean | "yielded"> => {
  const { identityNumber, origin, actor, signal } = question;

  // Resolved before the context is set, so the screen opens on the question it
  // will ask. Nothing left to ask answers from what this already read, and puts
  // no screen between the sign-in and the app.
  const resolution = await resolveOptIn({
    identityNumber,
    origin,
    actor,
    browser,
    isInstalledApp,
  });
  if (signal.aborted) {
    return "yielded";
  }
  if (resolution.screen === "skip") {
    releaseScreen();
    if (resolution.granted) {
      notificationDeclinesStore.forget(identityNumber, origin);
    }
    return resolution.granted;
  }
  // Signed in already, but the sign-in that registers this browser has yet to run.
  if (get(signInWaitingStore)) {
    return "yielded";
  }

  const earlierOutcome = await applyEarlierAnswer(question, resolution);
  if (signal.aborted) {
    return "yielded";
  }
  const outcome = earlierOutcome ?? (await askOnScreen(question, resolution));
  if (outcome === "yielded") {
    return "yielded";
  }
  releaseScreen();

  // What the app is told is read back rather than reported from what the user pressed,
  // and it is both halves: the consent this identity holds, and a browser that delivers.
  const read = () =>
    readGranted({ identityNumber, origin, actor, isInstalledApp });
  const granted = await Promise.race([
    outcome === "enabled" ? readUntilGranted(read, signal) : read(),
    waitForSwitch(signal),
  ]);
  if (granted === true && earlierOutcome === "declined") {
    notificationDeclinesStore.forget(identityNumber, origin);
  }
  return granted;
};

/** Resolves once `signal` is aborted, which is when the user switches identity. */
const waitForSwitch = (signal: AbortSignal): Promise<"yielded"> =>
  new Promise((resolve) => {
    signal.addEventListener("abort", () => resolve("yielded"), { once: true });
  });

/**
 * The answer the user gave before the app asked: "Allow notifications" on the Continue
 * screen, which is carried out here, or a "Not now". `undefined` where the screen has to
 * ask. A 1-click sign-in has no Continue screen to take a kept "Not now" back on, so there
 * only one given just before counts.
 */
const applyEarlierAnswer = async (
  { identityNumber, origin, actor }: IdentityQuestion,
  resolution: Extract<OptInResolution, { screen: "enable" }>,
): Promise<"enabled" | "declined" | undefined> => {
  if (notificationDeclinesStore.takeAllowed(identityNumber, origin)) {
    const isTurnedOn = await turnOnWithoutScreen({
      identityNumber,
      origin,
      actor,
      resolution,
    });
    return isTurnedOn ? "enabled" : undefined;
  }

  const isDeclined = get(isOneClickStore)
    ? notificationDeclinesStore.takeDeclinedOnce
    : notificationDeclinesStore.isDeclined;
  return isDeclined(identityNumber, origin) ? "declined" : undefined;
};

/** Opens the screen until the user answers on it, and remembers a "Not now". */
const askOnScreen = async (
  { identityNumber, origin, actor, signal }: IdentityQuestion,
  resolution: Extract<OptInResolution, { screen: "enable" }>,
): Promise<NotificationConsentOutcome | "yielded"> => {
  notificationConsentStore.setContext({
    effectiveOrigin: origin,
    identityNumber,
    actor,
    device: resolution.state,
    consented: resolution.consented,
    installFirst: resolution.installFirst,
    isRepair: false,
    disabledInstalledApps: undefined,
    isTurnedOn: false,
  });

  const outcome = await Promise.race([
    waitForStore(notificationConsentSettledStore),
    waitForSwitch(signal),
    // A sign-in that arrives while the screen waits still registers this browser
    // for the allowing to land on, so the screen steps aside until it has.
    waitForStore(signInWaitingStore, (waiting) =>
      waiting ? ("yielded" as const) : undefined,
    ),
  ]);
  if (outcome === "yielded" || signal.aborted) {
    // Until it is asked again the screen takes no answer.
    notificationConsentStore.clear();
    return "yielded";
  }

  if (outcome !== "declined") {
    notificationDeclinesStore.forget(identityNumber, origin);
  } else if (!get(isOneClickStore)) {
    notificationDeclinesStore.decline(identityNumber, origin);
  }
  return outcome;
};

/**
 * Does what pressing Allow on the screen does, for an app the user allowed on the Continue
 * screen. Answers whether notifications are on now.
 *
 * Where it answers no the screen opens after all, with Allow in front of the user: an
 * install and the browser's own prompt each need a press of their own, and a failure is
 * reported by the press that repeats it.
 */
const turnOnWithoutScreen = async ({
  identityNumber,
  origin,
  actor,
  resolution,
}: {
  identityNumber: bigint;
  origin: string;
  actor: ActorSubclass<_SERVICE>;
  resolution: Extract<OptInResolution, { screen: "enable" }>;
}): Promise<boolean> => {
  if (resolution.installFirst || !turnsOnWithoutPress(resolution.state)) {
    return false;
  }

  const funnel = notificationsOptInFunnelOf(
    resolution.state,
    resolution.installFirst,
  );
  funnel?.init({ source: "authorize" });
  funnel?.trigger(BrowserNotificationsEvents.EnablePressed);
  try {
    const result = await turnOnNotifications({
      identityNumber,
      origin,
      actor,
      device: resolution.state,
      consented: resolution.consented,
    });
    triggerNotificationsOptInResult(funnel, result);
    if (result.status !== "enabled") {
      return false;
    }
    funnel?.close();
    return true;
  } catch (error) {
    console.error(error);
    triggerNotificationsOptInFailure(funnel, error);
    return false;
  }
};

/** How often {@link readUntilGranted} reads: over about six seconds, while the user waits
 *  on the redirect. */
const GRANTED_READ_ATTEMPTS = 4;

/** `read` for notifications that were just turned on, repeated while it answers no: the
 *  query can reach a replica that has yet to apply what turned them on. Reads no more once
 *  `signal` is aborted. */
const readUntilGranted = async (
  read: () => Promise<boolean>,
  signal: AbortSignal,
): Promise<boolean> => {
  let isGranted = false;
  const readOnce = async () => {
    if (signal.aborted) {
      return;
    }
    isGranted = await read();
    if (!isGranted) {
      throw new NotGrantedYetError();
    }
  };
  await retryFor(GRANTED_READ_ATTEMPTS, readOnce).catch((error: unknown) => {
    if (!(error instanceof NotGrantedYetError)) {
      throw error;
    }
  });
  return isGranted;
};

/** Thrown inside {@link readUntilGranted} to have the read repeated. */
class NotGrantedYetError extends Error {}
