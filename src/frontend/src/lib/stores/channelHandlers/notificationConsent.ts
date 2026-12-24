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
} from "$lib/stores/authorization.store";
import {
  authorizedIdentityStore,
  isSuperseded,
} from "$lib/stores/authorizedIdentity.store";
import {
  notificationConsentSettledStore,
  notificationConsentStore,
} from "$lib/stores/notificationConsent.store";
import {
  readBrowserPushState,
  readGranted,
  resolveOptIn,
  type BrowserPushState,
} from "$lib/utils/notifications/notificationState";
import { selectAppAccount } from "$lib/stores/appAccount.store";
import { claimScreen } from "$lib/stores/pendingScreen.store";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";
import { waitForStore } from "$lib/utils/utils";
import {
  getLastNotificationsChoice,
  type Question,
  receiveQuestion,
  resolveUnlessSwitched,
  setLastNotificationsChoice,
} from "$lib/stores/signInQuestions.store";
import { get } from "svelte/store";
import { PUSH_NOTIFICATIONS } from "$lib/state/featureFlags";
import { z } from "zod";
import type { ChannelError } from "$lib/stores/channelStore";

export const NOTIFICATION_CONSENT_METHOD = "ii_notification_consent";

/**
 * How many times the user has answered the question.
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
        onError("unverified-origin");
        return;
      }

      const effectiveOrigin = remapToLegacyDomain(
        parsed.data.icrc95DerivationOrigin ?? channel.origin,
      );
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
      await channel.send({
        jsonrpc: "2.0",
        id: requestId,
        result: { granted },
      });
    } catch (error) {
      console.error(error);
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
 * question isn't asked.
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
    const checkAnswer = question.getCheckAnswer(effectiveOrigin);
    const lastChoice = () =>
      getLastNotificationsChoice(authorized, effectiveOrigin);
    const isDeclined = () => lastChoice()?.isDeclined === true;

    // Resolved before the context is set, so the screen opens on the question it
    // will ask. Nothing left to ask answers from what this already read, and puts
    // no screen between the sign-in and the app.
    const resolution = await resolveOptIn({
      identityNumber,
      origin: effectiveOrigin,
      actor,
      browser:
        numAnswers === numAnswersAtProbe ? browser : readBrowserPushState(),
      isInstalledApp,
    }).catch((error: unknown) => {
      // A failure for an identity the user has left is not this question's.
      if (isSuperseded(authorizedIdentity) || !question.hasTurn(authorized)) {
        return undefined;
      }
      // Declining never keeps the sign-in back.
      if (isDeclined()) {
        return { screen: "skip" as const, granted: false };
      }
      releaseScreen();
      throw error;
    });
    if (
      resolution === undefined ||
      isSuperseded(authorizedIdentity) ||
      !question.hasTurn(authorized)
    ) {
      continue;
    }

    const isDeclinedOnCheck =
      isDeclined() && lastChoice()?.isMadeOnCheck === true;
    const isAsked =
      resolution.screen === "enable" &&
      checkAnswer === undefined &&
      !isDeclinedOnCheck;
    if (isAsked) {
      notificationConsentStore.setContext({
        effectiveOrigin,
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
      if (outcome === "lost-turn") {
        continue;
      }
      setLastNotificationsChoice(effectiveOrigin, {
        authorized,
        isDeclined: outcome,
        isMadeOnCheck: false,
      });
      numAnswers += 1;
    }
    releaseScreen();

    if ((await question.waitForSignIn(authorized)) === "switched") {
      continue;
    }
    // What the app is told is both halves: the consent this identity holds, and a
    // browser that delivers.
    const granted =
      resolution.screen === "skip"
        ? resolution.granted
        : await resolveUnlessSwitched(
            authorizedIdentity,
            readGranted({
              identityNumber,
              origin: effectiveOrigin,
              actor,
              isInstalledApp,
            }),
          ).catch((error: unknown) => {
            // Declining never keeps the sign-in back.
            if (isDeclined()) {
              return false;
            }
            throw error;
          });
    if (
      granted !== "switched" &&
      (await question.settle(authorized)) === "released"
    ) {
      return granted && !isDeclined();
    }
  }
};
