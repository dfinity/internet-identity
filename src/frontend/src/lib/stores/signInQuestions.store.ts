/**
 * Which questions a sign-in waits for, and which question may be asked now.
 *
 * An app's sign-in and its questions (attributes, notifications) arrive in any order.
 * Switching identity on a question only makes sense while the app has not been signed in
 * yet, so the user's continuing with the sign-in divides them. A question received before
 * it holds the sign-in: the answers and the sign-in go out together, all for the identity
 * the user ends on. One received after it waits until the sign-in is sent, and is asked
 * for the identity the app was signed in with.
 *
 * A sign-in that arrives when the user has authorized already has no such moment. It
 * takes the questions received until its notification check is done, so what an app sends
 * together is treated the same in every order.
 *
 * An answer that takes a call to the canister is made once every question is answered, and
 * the sign-in waits for it. Answers to questions of one kind are made one at a time, in
 * the order of the questions, so the canister remembers the user's last choice. Answers go
 * out once the sign-in they hold is sent. So the app gets neither where one of the two
 * fails.
 */
import { derived, get, type Readable, writable } from "svelte/store";
import {
  type Authorized,
  authorizedStore,
} from "$lib/stores/authorization.store";
import {
  type AuthorizedIdentity,
  authorizedIdentityStore,
  isSuperseded,
} from "$lib/stores/authorizedIdentity.store";
import { appAccountStore } from "$lib/stores/appAccount.store";
import { waitForStore } from "$lib/utils/utils";

/** How many sign-ins and questions of the app may wait in this window at once. A sign-in
 *  keeps a list of the questions it waits for, so this bounds the memory both take. An app
 *  needs a handful: an attributes request counts three times, once for each handler that
 *  takes it in. */
const MAX_WAITING_REQUESTS = 100;

/** What a question of the app asks the user for: details to share, or permission to
 *  notify. */
type QuestionKind = "attributes" | "notifications";

/** The user's answer on the screen of II's own notification check. */
export interface CheckAnswer {
  /** The app the check asked about. */
  origin: string;
  isDeclined: boolean;
}

/** What the user chose about notifications for one app. */
interface NotificationsChoice {
  /** The authorization the user chose as. It doesn't count for another one. */
  authorized: Authorized;
  isDeclined: boolean;
  /** Whether the user chose on II's own notification check, not on the app's question. */
  isMadeOnCheck: boolean;
}

/** A question of the app that waits for the user or for a sign-in. */
interface QuestionState {
  kind: QuestionKind;
  /** The authorization the user answered as. Another one asks again. */
  answeredAs: Authorized | undefined;
  /** The authorization the answer to the app is made for. */
  settledAs: Authorized | undefined;
}

/** A sign-in of the app that has not been sent. */
interface SignInState {
  /** The questions this sign-in is held for. */
  questions: QuestionState[];
  isTakingQuestions: boolean;
  /** The authorization notifications may be asked about, once its credentials are
   *  minted: a session sign-in registers this browser, which allowing them needs. */
  notificationsReadyAs: Authorized | undefined;
  /** What the user answered on the notification check for that authorization. */
  checkAnswer: CheckAnswer | undefined;
  /** The authorization every question is answered as, once the sign-in only waits for
   *  the answers to be made. */
  readyAs: Authorized | undefined;
}

/** Everything the app asked for in this window and still waits for. */
interface RequestsState {
  /** Received and not released yet, oldest first. */
  questions: QuestionState[];
  /** Received and not sent yet, oldest first. */
  signIns: SignInState[];
  isSignInSent: boolean;
  hasFailedRequest: boolean;
}

const requestsInternal = writable<RequestsState>({
  questions: [],
  signIns: [],
  isSignInSent: false,
  hasFailedRequest: false,
});

/** Whether more sign-ins and questions wait than may at once. */
export const isRequestLimitExceeded = (): boolean => {
  const { questions, signIns } = get(requestsInternal);
  return questions.length + signIns.length > MAX_WAITING_REQUESTS;
};

/** The last choice the user made about notifications for each origin in this window. */
const lastNotificationsChoices = new Map<string, NotificationsChoice>();

export const setLastNotificationsChoice = (
  origin: string,
  choice: NotificationsChoice,
): void => {
  lastNotificationsChoices.set(origin, choice);
};

/** The last choice the user made in this window about notifications for `origin`, signed
 *  in as `authorized`. */
export const getLastNotificationsChoice = (
  authorized: Authorized,
  origin: string,
): NotificationsChoice | undefined => {
  const choice = lastNotificationsChoices.get(origin);
  return choice?.authorized === authorized ? choice : undefined;
};

/** Keeps every sign-in whose answers aren't all settled yet from going out, where a
 *  question ended in the error screen without an answer to the app. That includes a
 *  sign-in that doesn't wait for that question. */
export const holdSignIns = (): void =>
  requestsInternal.update((requests) => ({
    ...requests,
    hasFailedRequest: true,
  }));

const requestsStore = derived(
  [requestsInternal, authorizedIdentityStore],
  ([requests, authorizedIdentity]) => ({
    ...requests,
    authorized: authorizedIdentity?.authorized,
  }),
);
/** The waiting requests, with who the user is authorized as now, `undefined` before that and
 *  during a switch of identity. */
type Requests = RequestsState & { authorized: Authorized | undefined };

/** Whether the user can still choose an identity for the app: while a sign-in is on its
 *  way, and in a window without one where it is not known which one the app is using. */
export const isIdentitySwitchableStore: Readable<boolean> = derived(
  [requestsInternal, appAccountStore],
  ([{ signIns, isSignInSent }, appAccount]) =>
    signIns.length > 0 || (!isSignInSent && appAccount === undefined),
);

const isAnswered = (
  { authorized }: Requests,
  { answeredAs }: QuestionState,
): boolean => authorized !== undefined && answeredAs === authorized;

/** Whether `question` may be asked now: one of each kind at a time, oldest first, and
 *  notifications after attributes. */
const hasTurn = (requests: Requests, question: QuestionState): boolean => {
  const [signIn] = requests.signIns;
  const waitingQuestions = (signIn ?? requests).questions.filter(
    (heldQuestion) => !isAnswered(requests, heldQuestion),
  );
  if (question.kind === "notifications") {
    if (requests.authorized === undefined) {
      return false;
    }
    if (
      signIn !== undefined &&
      (signIn.notificationsReadyAs !== requests.authorized ||
        waitingQuestions.some(({ kind }) => kind === "attributes"))
    ) {
      return false;
    }
  }
  return (
    waitingQuestions.find(({ kind }) => kind === question.kind) === question
  );
};

/** Resolves once `isDone`, with whether the user switched away from `authorized`. */
const waitUnlessSwitched = (
  authorized: Authorized,
  isDone: (requests: Requests) => boolean,
  signal?: AbortSignal,
): Promise<"done" | "switched"> =>
  waitForStore(
    requestsStore,
    (requests) => {
      // Managing another identity signs in as that one for a moment, and then puts this
      // authorization back.
      if (requests.authorized === undefined) {
        return undefined;
      }
      if (requests.authorized !== authorized) {
        return "switched";
      }
      return isDone(requests) ? "done" : undefined;
    },
    signal,
  );

/** Resolves as `resultPromise`, which reads or makes something for `authorizedIdentity`,
 *  or with `"switched"` as soon as the user is authorized as another identity. A failure
 *  for an identity the user has left resolves with `"switched"` too. */
export const resolveUnlessSwitched = <T>(
  authorizedIdentity: AuthorizedIdentity,
  resultPromise: Promise<T>,
): Promise<T | "switched"> => {
  const raceController = new AbortController();
  return Promise.race([
    resultPromise.catch((error: unknown) => {
      if (isSuperseded(authorizedIdentity)) {
        return "switched" as const;
      }
      throw error;
    }),
    waitUnlessSwitched(
      authorizedIdentity.authorized,
      () => false,
      raceController.signal,
    ).then(() => "switched" as const),
  ]).finally(() => raceController.abort());
};

/** What the handler of a question uses to ask it in turn and to release its answer. */
export interface Question {
  /** Resolves once the question may be asked, and drops an answer given before. Rejects
   *  once `signal` is aborted. */
  waitForTurn: (signal?: AbortSignal) => Promise<void>;
  /** Resolves once a question asked as `authorized` may no longer be: the user switched
   *  identity, or a sign-in that has to go first arrived. Rejects once `signal` is
   *  aborted. */
  waitForLostTurn: (
    authorized: Authorized,
    signal: AbortSignal,
  ) => Promise<void>;
  /** Whether the question may still be asked as `authorized`. */
  hasTurn: (authorized: Authorized) => boolean;
  /** Whether a sign-in is on its way to the app. */
  isSignInPending: () => boolean;
  /** Returns what the user answered about notifications for `origin` on the notification
   *  check of the sign-in this question holds, or `undefined` where it didn't ask. */
  getCheckAnswer: (origin: string) => CheckAnswer | undefined;
  /** Whether the answers to earlier questions of this kind are made for `authorized`, so
   *  the canister remembers every choice the user made on them. */
  areEarlierAnswersMade: (authorized: Authorized) => boolean;
  /** Reports that the user answered as `authorized`, and resolves once the answer to the
   *  app may be made: `"ready"` once nothing else has to be asked before the sign-in goes
   *  out and the answers to earlier questions of this kind are made, or `"switched"` where
   *  the user switched identity first and has to be asked again. */
  waitForSignIn: (authorized: Authorized) => Promise<"ready" | "switched">;
  /** Reports that the answer for `authorized` is made, and resolves once it may go to the
   *  app: `"released"`, or `"switched"` where the user switched identity first and
   *  has to be asked again. */
  settle: (authorized: Authorized) => Promise<"released" | "switched">;
  /** Gives the question up, or does nothing where its answer was released. */
  close: () => void;
}

/** Takes in a question the moment its request is received. */
export const receiveQuestion = (kind: QuestionKind): Question => {
  const question: QuestionState = {
    kind,
    answeredAs: undefined,
    settledAs: undefined,
  };
  requestsInternal.update((requests) => {
    requests.signIns
      .filter(({ isTakingQuestions }) => isTakingQuestions)
      .forEach((signIn) => signIn.questions.push(question));
    return { ...requests, questions: [...requests.questions, question] };
  });

  const isAskable = (requests: Requests, authorized: Authorized): boolean =>
    requests.authorized === authorized && hasTurn(requests, question);
  const close = () =>
    requestsInternal.update((requests) => {
      const isKept = (waitingQuestion: QuestionState) =>
        waitingQuestion !== question;
      requests.signIns.forEach((signIn) => {
        signIn.questions = signIn.questions.filter(isKept);
      });
      return { ...requests, questions: requests.questions.filter(isKept) };
    });
  const holds = ({ questions }: SignInState) => questions.includes(question);
  const isFirstUnsettled = (
    { questions }: RequestsState,
    authorized: Authorized,
  ): boolean =>
    questions.find(
      ({ kind, settledAs }) =>
        kind === question.kind && settledAs !== authorized,
    ) === question;
  return {
    waitForTurn: async (signal) => {
      question.answeredAs = undefined;
      question.settledAs = undefined;
      requestsInternal.update((requests) => ({ ...requests }));
      // Another question can take the turn between the store's change and this resuming.
      while (!hasTurn(get(requestsStore), question)) {
        await waitForStore(
          requestsStore,
          (requests) => hasTurn(requests, question) || undefined,
          signal,
        );
      }
    },
    waitForLostTurn: async (authorized, signal) => {
      await waitForStore(
        requestsStore,
        (requests) => !isAskable(requests, authorized) || undefined,
        signal,
      );
    },
    hasTurn: (authorized) => isAskable(get(requestsStore), authorized),
    isSignInPending: () => get(requestsInternal).signIns.length > 0,
    getCheckAnswer: (origin) =>
      get(requestsInternal).signIns.find(
        (signIn) => holds(signIn) && signIn.checkAnswer?.origin === origin,
      )?.checkAnswer,
    areEarlierAnswersMade: (authorized) =>
      isFirstUnsettled(get(requestsInternal), authorized),
    waitForSignIn: async (authorized) => {
      question.answeredAs = authorized;
      requestsInternal.update((requests) => ({ ...requests }));
      const outcome = await waitUnlessSwitched(authorized, (requests) => {
        const signIn = requests.signIns.find(holds);
        return (
          (signIn === undefined || signIn.readyAs === authorized) &&
          isFirstUnsettled(requests, authorized)
        );
      });
      return outcome === "switched" ? outcome : "ready";
    },
    settle: async (authorized) => {
      question.answeredAs = authorized;
      question.settledAs = authorized;
      requestsInternal.update((requests) => ({ ...requests }));
      const outcome = await waitUnlessSwitched(
        authorized,
        ({ signIns }) => !signIns.some(holds),
      );
      if (outcome === "switched") {
        return outcome;
      }
      close();
      return "released";
    },
    close,
  };
};

/** What the handler of a sign-in uses to wait for its questions and to release their
 *  answers. */
export interface SignIn {
  /** Resolves once every question this sign-in is held for, or every one of `kind`, is
   *  answered as `authorized`, or once the user switched to another authorization. */
  waitForAnswers: (
    authorized: Authorized,
    kind?: QuestionKind,
  ) => Promise<void>;
  /** Lets the answers of this sign-in's questions be made for `authorized`, and resolves
   *  once they are, or once the user switched to another authorization. */
  waitForSettledAnswers: (authorized: Authorized) => Promise<void>;
  hasUnansweredQuestions: () => boolean;
  /** Lets this sign-in's notification questions be asked as `authorized`, with what the
   *  user answered on the notification check, if it asked. That answer is also kept as
   *  the user's last choice, for the questions the app asks later in this window. */
  letNotificationsAsk: (
    authorized: Authorized,
    checkAnswer: CheckAnswer | undefined,
  ) => void;
  /** Reports that the sign-in was sent, which releases the answers no other sign-in is
   *  held for. */
  markSent: () => void;
}

/** Takes in a sign-in the moment its request is received. */
export const receiveSignIn = (): SignIn => {
  const signIn: SignInState = {
    questions: [...get(requestsInternal).questions],
    isTakingQuestions: true,
    notificationsReadyAs: undefined,
    checkAnswer: undefined,
    readyAs: undefined,
  };
  requestsInternal.update((requests) => ({
    ...requests,
    signIns: [...requests.signIns, signIn],
  }));
  if (get(authorizedStore) === undefined) {
    void waitForStore(authorizedStore).then(() => {
      signIn.isTakingQuestions = false;
    });
  }

  return {
    waitForAnswers: async (authorized, kind) => {
      await waitUnlessSwitched(
        authorized,
        (requests) =>
          !requests.hasFailedRequest &&
          signIn.questions
            .filter((question) => kind === undefined || question.kind === kind)
            .every((question) => isAnswered(requests, question)),
      );
    },
    waitForSettledAnswers: async (authorized) => {
      signIn.readyAs = authorized;
      requestsInternal.update((requests) => ({ ...requests }));
      await waitUnlessSwitched(
        authorized,
        (requests) =>
          !requests.hasFailedRequest &&
          signIn.questions.every(({ settledAs }) => settledAs === authorized),
      );
    },
    hasUnansweredQuestions: () => {
      const requests = get(requestsStore);
      return signIn.questions.some(
        (question) => !isAnswered(requests, question),
      );
    },
    letNotificationsAsk: (authorized, checkAnswer) => {
      signIn.isTakingQuestions = false;
      signIn.notificationsReadyAs = authorized;
      signIn.checkAnswer = checkAnswer;
      if (checkAnswer !== undefined) {
        setLastNotificationsChoice(checkAnswer.origin, {
          authorized,
          isDeclined: checkAnswer.isDeclined,
          isMadeOnCheck: true,
        });
      }
      requestsInternal.update((requests) => ({ ...requests }));
    },
    markSent: () => {
      requestsInternal.update((requests) => ({
        ...requests,
        signIns: requests.signIns.filter(
          (waitingSignIn) => waitingSignIn !== signIn,
        ),
        isSignInSent: true,
      }));
    },
  };
};
