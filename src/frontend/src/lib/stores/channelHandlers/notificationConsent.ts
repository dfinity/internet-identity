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
  type AuthorizedIdentity,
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
import { notificationDeclinesStore } from "$lib/stores/notificationDeclines.store";
import { selectAppAccount } from "$lib/stores/appAccount.store";
import { claimScreen } from "$lib/stores/pendingScreen.store";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { retryFor, waitForStore } from "$lib/utils/utils";
import {
  getLastNotificationsChoice,
  type Question,
  receiveQuestion,
  setLastNotificationsChoice,
} from "$lib/stores/signInQuestions.store";
import { get } from "svelte/store";
import type { ActorSubclass } from "@icp-sdk/core/agent";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import { PUSH_NOTIFICATIONS } from "$lib/state/featureFlags";
import { z } from "zod";
import type { ChannelError } from "$lib/stores/channelStore";
import { countNotificationsOptIn } from "$lib/utils/analytics/notificationsOptIn";

export const NOTIFICATION_CONSENT_METHOD = "ii_notification_consent";

/**
 * How many times the question was answered or its screen closed.
 *
 * A request probes this browser as soon as it is accepted, which is a head start and
 * not a cache: an answer to an earlier question can subscribe the browser its probe
 * found without a subscription, and the screen would then ask for a device that is
 * already set up. Counting them is what tells the two apart.
 */
let numAnswers = 0;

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

    const effectiveOrigin = remapToLegacyDomain(
      parsed.data.icrc95DerivationOrigin ?? channel.origin,
    );

    // Started here rather than from the screen: it needs no identity, so it runs
    // while this request waits its turn behind a sign-in instead of after one.
    // Answers rather than rejects, so a request that returns below only drops it.
    const browser = readBrowserPushState();
    const numAnswersAtProbe = numAnswers;

    // Held from here until this request has answered for itself, so authorizing does
    // not take the screen the user is on before we know whether we need it.
    const releaseScreen = claimScreen();
    const question = receiveQuestion("notifications");
    try {
      const validation = await validateDerivationOrigin({
        requestOrigin: channel.origin,
        derivationOrigin: parsed.data.icrc95DerivationOrigin,
      });
      if (validation.result === "invalid") {
        notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);
        onError("unverified-origin");
        return;
      }

      // A sign-in selects the account for its own origin, which can be another one.
      if (!question.isSignInPending()) {
        await selectAppAccount(effectiveOrigin, channel.isAnsweredByRedirect);
      }

      const granted = await askUntilReleased({
        question,
        effectiveOrigin,
        isInstalledApp: parsed.data.installedApp === true,
        browser,
        numAnswersAtProbe,
        releaseScreen,
      });
      notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        result: { granted },
      });
    } catch (error) {
      console.error(error);
      notificationDeclinesStore.forgetPendingAnswers(effectiveOrigin);
      onError("notification-consent-failed");
    } finally {
      question.close();
      releaseScreen();
    }
  };

/**
 * Asks each identity the user settles on, until the answer of one is released. Resolves
 * with what the canister recorded rather than with what was pressed, which keeps the
 * answer to the app from drifting from the stored state and covers an app that was
 * already allowed. The exception is a user whose last choice for this app in this window,
 * on a question or on the notification check, was to decline: that is answered as not
 * granted, whatever the canister recorded. Declining on the check also means that this
 * question isn't asked. Nothing that was read, or failed to be, for an identity the user
 * left is answered, remembered or reported.
 */
const askUntilReleased = async ({
  question,
  effectiveOrigin,
  isInstalledApp,
  browser,
  numAnswersAtProbe,
  releaseScreen,
}: {
  question: Question;
  effectiveOrigin: string;
  isInstalledApp: boolean;
  /** This browser as it was when the request arrived. */
  browser: Promise<BrowserPushState | undefined>;
  /** What `numAnswers` was then. */
  numAnswersAtProbe: number;
  /** Called as soon as this request will put nothing more on screen, which is before
   *  the answer is read back: the redirect is what belongs on screen for that, not the
   *  screen the user came from. */
  releaseScreen: () => void;
}): Promise<boolean> => {
  let earlierIdentityNumber: bigint | undefined;
  for (;;) {
    const releasePassScreen = claimScreen();
    releaseScreen();
    releaseScreen = releasePassScreen;

    // A sign-in that is on its way sets the origin it signs in at itself, and has to be
    // approved for that one.
    if (!question.isSignInPending()) {
      authorizationStore.setRequestOrigin(effectiveOrigin);
    }
    await question.waitForTurn();
    const authorizedIdentity = await waitForStore(authorizedIdentityStore);
    const { authenticated, authorized } = authorizedIdentity;
    const { identityNumber, actor } = authenticated;
    if (
      earlierIdentityNumber !== undefined &&
      earlierIdentityNumber !== identityNumber
    ) {
      // Allowed for this request, which is now answered for another identity.
      notificationDeclinesStore.takeAllowed(
        earlierIdentityNumber,
        effectiveOrigin,
      );
    }
    earlierIdentityNumber = identityNumber;
    const isDeclined = (isDeclinedBefore = false) =>
      getLastNotificationsChoice(authorized, effectiveOrigin)?.isDeclined ??
      isDeclinedBefore;

    // Resolved before the context is set, so the screen opens on the question it
    // will ask. Nothing left to ask answers from what this already read, and puts
    // no screen between the sign-in and the app.
    const resolution = await readUnlessSwitched(authorizedIdentity, () =>
      resolveOptIn({
        identityNumber,
        origin: effectiveOrigin,
        actor,
        browser:
          numAnswers === numAnswersAtProbe ? browser : readBrowserPushState(),
        isInstalledApp,
      }),
    ).catch((error: unknown) => {
      // A failure for a question that has to be asked again is not this answer's.
      if (!question.hasTurn(authorized)) {
        return undefined;
      }
      // Declining never keeps the sign-in back. A kept "Not now" doesn't count in a
      // 1-click sign-in, which has no Continue screen to take it back on.
      const isDeclinedBefore =
        !get(isOneClickStore) &&
        notificationDeclinesStore.isDeclined(identityNumber, effectiveOrigin);
      if (isDeclined(isDeclinedBefore)) {
        return { screen: "skip" as const, granted: false };
      }
      releaseScreen();
      throw error;
    });
    if (
      resolution === undefined ||
      resolution === "switched" ||
      !question.hasTurn(authorized)
    ) {
      continue;
    }

    let outcome: NotificationConsentOutcome | undefined;
    if (resolution.screen === "enable") {
      const answer = await getAnswer({
        question,
        authorizedIdentity,
        origin: effectiveOrigin,
        resolution,
      });
      numAnswers += 1;
      if (answer === "lost-turn") {
        continue;
      }
      outcome = answer;
    }
    releaseScreen();

    if ((await question.waitForSignIn(authorized)) === "switched") {
      continue;
    }
    // What the app is told is both halves: the consent this identity holds, and a
    // browser that delivers.
    const readGrantedState = () =>
      readGranted({
        identityNumber,
        origin: effectiveOrigin,
        actor,
        isInstalledApp,
      });
    const granted =
      resolution.screen === "skip"
        ? resolution.granted
        : await readUnlessSwitched(authorizedIdentity, (signal) =>
            outcome === "enabled" || outcome === undefined
              ? readUntilGranted(readGrantedState, signal)
              : readGrantedState(),
          ).catch((error: unknown) => {
            // Declining never keeps the sign-in back.
            if (isDeclined(outcome === "declined")) {
              return false;
            }
            throw error;
          });
    if (granted === "switched") {
      continue;
    }
    if (granted && !isDeclined()) {
      notificationDeclinesStore.forget(identityNumber, effectiveOrigin);
    }
    if ((await question.settle(authorized)) === "released") {
      return granted && !isDeclined();
    }
  }
};

/** Resolves as what `read` resolves with, or with `"switched"` as soon as the user is no
 *  longer authorized as `authorizedIdentity`, which also aborts the signal `read` is given.
 *  Unlike `resolveUnlessSwitched` it doesn't wait for who the user is authorized as next, so
 *  the screen is held again before the redirect can leave. A failure from then on is
 *  dropped. */
const readUnlessSwitched = async <T>(
  authorizedIdentity: AuthorizedIdentity,
  read: (signal: AbortSignal) => Promise<T>,
): Promise<T | "switched"> => {
  const switchController = new AbortController();
  const { signal } = switchController;
  const switched = new Promise<"switched">((resolve) => {
    signal.addEventListener("abort", () => resolve("switched"), { once: true });
  });
  const stopWatching = authorizedIdentityStore.subscribe(() => {
    if (isSuperseded(authorizedIdentity)) {
      switchController.abort();
    }
  });
  try {
    const result = await Promise.race([read(signal), switched]);
    return signal.aborted ? "switched" : result;
  } catch (error) {
    if (signal.aborted) {
      return "switched";
    }
    throw error;
  } finally {
    stopWatching();
  }
};

/** What the question is asked about, for one identity. */
interface IdentityQuestion {
  question: Question;
  authorizedIdentity: AuthorizedIdentity;
  origin: string;
  resolution: Extract<OptInResolution, { screen: "enable" }>;
}

/** What the user answers, asked on the screen only where they gave no answer before.
 *  `undefined` where the notification check of the sign-in asked them and they didn't
 *  decline, or `"lost-turn"` where the question may no longer be asked for this identity. */
const getAnswer = async (
  identityQuestion: IdentityQuestion,
): Promise<NotificationConsentOutcome | "lost-turn" | undefined> => {
  const { question, authorizedIdentity, origin } = identityQuestion;
  const earlierOutcome = await readUnlessSwitched(authorizedIdentity, () =>
    applyEarlierAnswer(identityQuestion),
  );
  if (earlierOutcome === "switched") {
    return "lost-turn";
  }
  if (earlierOutcome !== undefined) {
    return earlierOutcome;
  }
  const lastChoice = getLastNotificationsChoice(
    authorizedIdentity.authorized,
    origin,
  );
  if (lastChoice?.isMadeOnCheck === true && lastChoice.isDeclined) {
    return "declined";
  }
  if (question.getCheckAnswer(origin) !== undefined) {
    return undefined;
  }
  // A sign-in that arrived meanwhile can have a screen of its own open.
  if (!question.hasTurn(authorizedIdentity.authorized)) {
    return "lost-turn";
  }
  return askOnScreen(identityQuestion);
};

/**
 * The answer the user gave before the app asked: "Allow notifications" on the Continue
 * screen, which is carried out here, or a "Not now". `undefined` where the screen has to
 * ask. A 1-click sign-in has no Continue screen to take a kept "Not now" back on, so there
 * only one given just before counts.
 */
const applyEarlierAnswer = async ({
  authorizedIdentity,
  origin,
  resolution,
}: IdentityQuestion): Promise<"enabled" | "declined" | undefined> => {
  const { authenticated, authorized } = authorizedIdentity;
  const { identityNumber, actor } = authenticated;
  if (notificationDeclinesStore.takeAllowed(identityNumber, origin)) {
    const earlierChoice = getLastNotificationsChoice(authorized, origin);
    const isTurnedOn = await turnOnWithoutScreen({
      identityNumber,
      origin,
      actor,
      resolution,
    });
    if (!isTurnedOn || isSuperseded(authorizedIdentity)) {
      return undefined;
    }
    // The check of a sign-in that arrived meanwhile can have asked the user again.
    const lastChoice = getLastNotificationsChoice(authorized, origin);
    if (lastChoice !== earlierChoice && lastChoice?.isDeclined === true) {
      return "declined";
    }
    setLastNotificationsChoice(origin, {
      authorized,
      isDeclined: false,
      isMadeOnCheck: false,
    });
    return "enabled";
  }

  const isDeclined = get(isOneClickStore)
    ? notificationDeclinesStore.takeDeclinedOnce
    : notificationDeclinesStore.isDeclined;
  return isDeclined(identityNumber, origin) ? "declined" : undefined;
};

/** Opens the screen until the user answers on it, and remembers a "Not now". */
const askOnScreen = async ({
  question,
  authorizedIdentity: { authenticated, authorized },
  origin,
  resolution,
}: IdentityQuestion): Promise<NotificationConsentOutcome | "lost-turn"> => {
  const { identityNumber, actor } = authenticated;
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
  const raceController = new AbortController();
  const { signal } = raceController;
  const outcome = await Promise.race([
    waitForStore(notificationConsentSettledStore, undefined, signal),
    question
      .waitForLostTurn(authorized, signal)
      .then(() => "lost-turn" as const),
  ]).finally(() => raceController.abort());
  // Until it is asked again the screen takes no answer.
  notificationConsentStore.clear();
  if (outcome === "lost-turn" || !question.hasTurn(authorized)) {
    return "lost-turn";
  }

  setLastNotificationsChoice(origin, {
    authorized,
    isDeclined: outcome === "declined",
    isMadeOnCheck: false,
  });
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
  try {
    const { status } = await countNotificationsOptIn(resolution, () =>
      turnOnNotifications({
        identityNumber,
        origin,
        actor,
        device: resolution.state,
        consented: resolution.consented,
      }),
    );
    return status === "enabled";
  } catch (error) {
    console.error(error);
    return false;
  }
};

/** How often {@link readUntilGranted} reads: over about six seconds, while the user waits
 *  on the redirect. */
const GRANTED_READ_ATTEMPTS = 4;

/** `readGrantedState` for notifications that were just turned on, repeated while it
 *  answers no: the query can reach a replica that has yet to apply what turned them on.
 *  Rejects once `signal` is aborted. */
const readUntilGranted = async (
  readGrantedState: () => Promise<boolean>,
  signal: AbortSignal,
): Promise<boolean> => {
  let isGranted = false;
  const readOnce = async () => {
    isGranted = await readGrantedState();
    if (!isGranted) {
      throw new NotGrantedYetError();
    }
  };
  await retryFor(GRANTED_READ_ATTEMPTS, readOnce, signal).catch(
    (error: unknown) => {
      if (!(error instanceof NotGrantedYetError)) {
        throw error;
      }
    },
  );
  return isGranted;
};

/** Thrown inside {@link readUntilGranted} to have the read repeated. */
class NotGrantedYetError extends Error {}
