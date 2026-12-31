/**
 * The account the app is using, as far as this window can tell, which the sign-in screens
 * open on.
 *
 * It saves the user from picking the identity themselves, and from picking another one
 * than the app is using. It proves nothing, so the user still signs in. It comes from:
 *
 * - The principal the app opened the window with, its hint.
 * - Over the redirect transport, the sign-in this tab answered just before. Every request
 *   is a page load of its own there, and a client sends all of them to the URL its flow
 *   started with, so the hint is still the one from before that sign-in.
 * - In a pop-up, the sign-in it answered itself.
 */
import { get, type Readable, writable } from "svelte/store";
import { z } from "zod";
import { storeSessionStorageKey } from "$lib/constants/store.constants";
import {
  appAccountsForOrigin,
  rememberPrimaryAccountNumber,
} from "$lib/stores/app-session.store";
import type { AccountInfo } from "$lib/generated/internet_identity_types";
import {
  type Authenticated,
  authenticationStore,
} from "$lib/stores/authentication.store";
import {
  type AuthorizationFlow,
  authorizationPromptStore,
  authorizationStore,
} from "$lib/stores/authorization.store";
import { lastUsedIdentitiesStore } from "$lib/stores/last-used-identities.store";
import { sessionStore } from "$lib/stores/session.store";
import type { Channel } from "$lib/utils/transport/utils";
import { throwCanisterError, waitForStore } from "$lib/utils/utils";

/** An account of an identity at an app. */
export interface AppAccount {
  identityNumber: bigint;
  /** `undefined` for the identity's primary account at the app. */
  accountNumber: bigint | undefined;
}

/** How long a question still belongs to the sign-in before it, and how long the answers of
 *  silent 1-click windows are compared with the last one: as long as the flows of
 *  `@icp-sdk/signer`'s URL transport last, after which a client starts another one. */
const ANSWER_LIFETIME_MS = 10 * 60 * 1000;

/** An identity or account number, stored as decimal text because JSON has no `bigint`. */
const NumberTextSchema = z.string().regex(/^\d+$/).transform(BigInt);

/** The last answer this tab gave each app at each origin that principals are derived for: a
 *  sign-in, or details in a silent 1-click window. */
const AccountAnswersSchema = z.array(
  z.object({
    /** The origin of the app that got the answer. */
    appOrigin: z.string(),
    effectiveOrigin: z.string(),
    identityNumber: NumberTextSchema,
    accountNumber: NumberTextSchema.optional(),
    /** Whether the app got a sign-in, and not only details. */
    isSignIn: z.boolean(),
    /** The hint in the URL of that request. */
    hint: z.string().optional(),
    /** A pop-up starts with a copy of the storage of the tab that opened it, so its own
     *  answers are told apart from those that tab gave over the redirect transport. */
    isAnsweredByRedirect: z.boolean(),
    answeredAtMillis: z.number(),
  }),
);

/** What the age of an answer is measured against, so a page that stays open for longer than
 *  `ANSWER_LIFETIME_MS` still knows what it answered. */
const pageLoadedAtMillis = Date.now();

const readAccountAnswers = (): z.infer<typeof AccountAnswersSchema> => {
  try {
    const storedText = sessionStorage.getItem(
      storeSessionStorageKey.SignedInAccounts,
    );
    return storedText !== null
      ? AccountAnswersSchema.parse(JSON.parse(storedText)).filter(
          ({ answeredAtMillis }) =>
            pageLoadedAtMillis - answeredAtMillis < ANSWER_LIFETIME_MS,
        )
      : [];
  } catch {
    return [];
  }
};

/** An answer to the app at the other end of `channel`, for `account` at `effectiveOrigin`. */
interface AccountAnswer {
  channel: Pick<Channel, "origin" | "isAnsweredByRedirect">;
  effectiveOrigin: string;
  account: AppAccount;
  /** Whether it signs the app in, and doesn't only share details. */
  isSignIn: boolean;
}

/** Stores an answer in this tab, in place of the earlier one to that app for
 *  `effectiveOrigin` and of those it got over the same transport with another hint: that
 *  user is gone, also where the hint comes back later. Returns whether the browser stored
 *  it, and leaves the earlier answers as they are where it didn't. */
const storeAnswer = ({
  channel,
  effectiveOrigin,
  account,
  isSignIn,
}: AccountAnswer): boolean => {
  const { hint } = get(authorizationPromptStore);
  const accountAnswers = [
    ...readAccountAnswers().filter(
      (earlierAnswer) =>
        earlierAnswer.appOrigin !== channel.origin ||
        (earlierAnswer.effectiveOrigin !== effectiveOrigin &&
          (earlierAnswer.isAnsweredByRedirect !==
            channel.isAnsweredByRedirect ||
            earlierAnswer.hint === hint)),
    ),
    {
      ...account,
      appOrigin: channel.origin,
      effectiveOrigin,
      isSignIn,
      hint,
      isAnsweredByRedirect: channel.isAnsweredByRedirect,
      answeredAtMillis: Date.now(),
    },
  ];
  try {
    sessionStorage.setItem(
      storeSessionStorageKey.SignedInAccounts,
      JSON.stringify(accountAnswers, (_, value: unknown) =>
        typeof value === "bigint" ? value.toString() : value,
      ),
    );
    return true;
  } catch {
    return false;
  }
};

/** Remembers an answer that is sent to the app in any case. Where the browser can't store
 *  it, the earlier answers are forgotten too, so none stays in its place: the next question
 *  then opens on the account the hint names, or else on the identity used last. */
export const rememberAnswer = (answer: AccountAnswer): void => {
  if (storeAnswer(answer)) {
    return;
  }
  try {
    sessionStorage.removeItem(storeSessionStorageKey.SignedInAccounts);
  } catch {
    // A browser that refuses its storage has no earlier answers either.
  }
};

/** The answers this tab gave the app at the other end of `channel` over the same transport,
 *  with the hint it sends now: another hint stands for another user. */
const findEarlierAnswers = ({
  origin,
  isAnsweredByRedirect,
}: AccountAnswer["channel"]): z.infer<typeof AccountAnswersSchema> => {
  const { hint } = get(authorizationPromptStore);
  return readAccountAnswers().filter(
    (earlierAnswer) =>
      earlierAnswer.appOrigin === origin &&
      earlierAnswer.isAnsweredByRedirect === isAnsweredByRedirect &&
      earlierAnswer.hint === hint,
  );
};

/** The account this tab signed the app at the other end of `channel` in with at
 *  `effectiveOrigin`. */
const findSignedInAccount = (
  channel: AccountAnswer["channel"],
  effectiveOrigin: string,
): AppAccount | undefined => {
  const signIn = findEarlierAnswers(channel).find(
    (earlierAnswer) =>
      earlierAnswer.isSignIn &&
      earlierAnswer.effectiveOrigin === effectiveOrigin,
  );
  return signIn !== undefined
    ? {
        identityNumber: signIn.identityNumber,
        accountNumber: signIn.accountNumber,
      }
    : undefined;
};

/** The account `hint` names, or `undefined` where it names none. An identity's primary
 *  account gets a number once it has a name, and keeps its principal, so both of its
 *  records can match: only the numbered one still names an account then. */
const findHintedAccount = async (
  effectiveOrigin: string,
  hint: string | undefined,
): Promise<AppAccount | undefined> => {
  if (hint === undefined) {
    return undefined;
  }
  const hintedAccounts = (await appAccountsForOrigin(effectiveOrigin))
    .filter(({ record }) => record.accountPrincipal === hint)
    .map(({ identityNumber, accountNumber }) => ({
      identityNumber,
      accountNumber,
    }));
  return (
    hintedAccounts.find(({ accountNumber }) => accountNumber !== undefined) ??
    hintedAccounts.at(0)
  );
};

const isKnownIdentity = (account: AppAccount | undefined): boolean =>
  account !== undefined &&
  get(lastUsedIdentitiesStore).identities[`${account.identityNumber}`] !==
    undefined;

const appAccountInternal = writable<AppAccount | undefined>();

/** `undefined` where this window cannot tell. On the regular sign-in screens it is only an
 *  account of an identity this browser knows. */
export const appAccountStore: Readable<AppAccount | undefined> = {
  subscribe: appAccountInternal.subscribe,
};

/** The account the user picked in this window, which can be one of another identity than
 *  the app's account. */
let pickedAccount: AppAccount | undefined;

/** Uses `account`, which the user picked, for its identity from now on. It replaces the
 *  app's account where that is of the same identity. */
export const pickAppAccount = (account: AppAccount): void => {
  pickedAccount = account;
  appAccountInternal.update((appAccount) =>
    appAccount?.identityNumber === account.identityNumber
      ? account
      : appAccount,
  );
};

/** A change the user made to one of their accounts, with the canister's own answer to it. */
interface AccountUpdate {
  identityNumber: bigint;
  effectiveOrigin: string;
  /** `undefined` for a primary account that had no number before this update. */
  previousAccountNumber: bigint | undefined;
  account: AccountInfo;
  /** Whether the account is the default one since. */
  isDefault: boolean;
}

/** What the user changed in this window, the last change of an account only, oldest first.
 *  An identity can have only a few accounts at an app, which bounds it. */
let accountUpdates: AccountUpdate[] = [];

const findAccountUpdates = (
  identityNumber: bigint,
  effectiveOrigin: string,
): AccountUpdate[] =>
  accountUpdates.filter(
    (update) =>
      update.identityNumber === identityNumber &&
      update.effectiveOrigin === effectiveOrigin,
  );

/** Remembers in this window what the user changed, for `readAccounts` and
 *  `readDefaultAccountNumber`. */
export const rememberAccountUpdate = (update: AccountUpdate): void => {
  const earlierUpdate = findAccountUpdates(
    update.identityNumber,
    update.effectiveOrigin,
  ).find(({ account }) =>
    [update.previousAccountNumber, update.account.account_number[0]].includes(
      account.account_number[0],
    ),
  );
  accountUpdates = [
    ...accountUpdates.filter(
      (accountUpdate) => accountUpdate !== earlierUpdate,
    ),
    {
      ...update,
      previousAccountNumber:
        earlierUpdate !== undefined
          ? earlierUpdate.previousAccountNumber
          : update.previousAccountNumber,
    },
  ];
};

/** Remembers a new name of an account, and the number the primary account gets with its
 *  first one, which the app's account then has too. */
export const rememberAccountRename = async (
  update: AccountUpdate,
): Promise<void> => {
  const { identityNumber, effectiveOrigin, previousAccountNumber } = update;
  const [accountNumber] = update.account.account_number;
  rememberAccountUpdate(update);
  const appAccount = get(appAccountInternal);
  if (
    appAccount?.identityNumber === identityNumber &&
    appAccount.accountNumber === previousAccountNumber
  ) {
    pickAppAccount({ identityNumber, accountNumber });
  }
  if (previousAccountNumber === undefined && accountNumber !== undefined) {
    await rememberPrimaryAccountNumber({
      identityNumber,
      accountNumber,
      origin: effectiveOrigin,
    });
  }
};

/** The number the primary account of `identityNumber` got with its name, `undefined` where
 *  neither this window nor a record in this browser tells. A number is never taken away, so
 *  a read that lists the account without one is from before. */
export const findPrimaryAccountNumber = async (
  identityNumber: bigint,
  effectiveOrigin: string,
): Promise<bigint | undefined> => {
  const accountRecords = (await appAccountsForOrigin(effectiveOrigin)).filter(
    (accountRecord) => accountRecord.identityNumber === identityNumber,
  );
  const primaryPrincipal = accountRecords.find(
    ({ accountNumber }) => accountNumber === undefined,
  )?.record.accountPrincipal;
  const primaryUpdate = findAccountUpdates(
    identityNumber,
    effectiveOrigin,
  ).find(({ previousAccountNumber }) => previousAccountNumber === undefined);
  return (
    primaryUpdate?.account.account_number[0] ??
    accountRecords.find(
      ({ accountNumber, record }) =>
        accountNumber !== undefined &&
        record.accountPrincipal === primaryPrincipal,
    )?.accountNumber
  );
};

/** The accounts the identity has at `effectiveOrigin`, with what the user changed in this
 *  window: the replica that answers may not have applied that yet. */
export const readAccounts = async (
  { identityNumber, actor }: Pick<Authenticated, "identityNumber" | "actor">,
  effectiveOrigin: string,
): Promise<AccountInfo[]> => {
  const accounts = await actor
    .get_accounts(identityNumber, effectiveOrigin)
    .then(throwCanisterError);
  const primaryAccountNumber = await findPrimaryAccountNumber(
    identityNumber,
    effectiveOrigin,
  );
  const withCurrentNumber = (account: AccountInfo): AccountInfo =>
    account.account_number[0] === undefined &&
    primaryAccountNumber !== undefined
      ? { ...account, account_number: [primaryAccountNumber] }
      : account;
  const updatedAccounts = findAccountUpdates(
    identityNumber,
    effectiveOrigin,
  ).map(({ account }) => withCurrentNumber(account));
  return [
    ...accounts
      .map(withCurrentNumber)
      .filter(
        ({ account_number }) =>
          !updatedAccounts.some(
            (updatedAccount) =>
              updatedAccount.account_number[0] === account_number[0],
          ),
      ),
    ...updatedAccounts,
  ];
};

/** The number of the default account the identity has at `effectiveOrigin`, `undefined`
 *  for its primary account without one, with what the user changed in this window as in
 *  `readAccounts`. */
export const readDefaultAccountNumber = async (
  { identityNumber, actor }: Pick<Authenticated, "identityNumber" | "actor">,
  effectiveOrigin: string,
): Promise<bigint | undefined> => {
  const defaultAccount = await actor
    .get_default_account(identityNumber, effectiveOrigin)
    .then(throwCanisterError);
  const primaryAccountNumber = await findPrimaryAccountNumber(
    identityNumber,
    effectiveOrigin,
  );
  const defaultUpdate = findAccountUpdates(identityNumber, effectiveOrigin)
    .filter(({ isDefault }) => isDefault)
    .at(-1);
  return (
    (defaultUpdate?.account ?? defaultAccount).account_number[0] ??
    primaryAccountNumber
  );
};

/** Uses the number that the app's account and the one the user picked have now, where they
 *  are of `identityNumber`, and forgets one that is not in `accounts`: the accounts that
 *  identity has at `effectiveOrigin`, read with `readAccounts`. A primary account named in
 *  another window has got a number, and is found by its principal, which it keeps. The
 *  canister gives no principals, so this takes a record of the numbered account in this
 *  browser. Changes nothing once `signal` is aborted. */
export const updateAppAccount = async ({
  identityNumber,
  accounts,
  effectiveOrigin,
  signal,
}: {
  identityNumber: bigint;
  accounts: AccountInfo[];
  effectiveOrigin: string;
  signal?: AbortSignal;
}): Promise<void> => {
  const accountRecords = (await appAccountsForOrigin(effectiveOrigin)).filter(
    (accountRecord) => accountRecord.identityNumber === identityNumber,
  );
  if (signal?.aborted === true) {
    return;
  }

  const hasAccount = (accountNumber: bigint | undefined) =>
    accounts.some(({ account_number }) => account_number[0] === accountNumber);
  const findExistingAccount = (
    account: AppAccount | undefined,
  ): AppAccount | undefined => {
    if (
      account?.identityNumber !== identityNumber ||
      hasAccount(account.accountNumber)
    ) {
      return account;
    }
    const accountPrincipal = accountRecords.find(
      ({ accountNumber }) => accountNumber === account.accountNumber,
    )?.record.accountPrincipal;
    const existingAccount = accountRecords.find(
      ({ accountNumber, record }) =>
        record.accountPrincipal === accountPrincipal &&
        hasAccount(accountNumber),
    );
    return existingAccount !== undefined
      ? { identityNumber, accountNumber: existingAccount.accountNumber }
      : undefined;
  };
  pickedAccount = findExistingAccount(pickedAccount);
  appAccountInternal.update(findExistingAccount);
};

/** The account to use at `effectiveOrigin` for the identity signed in: the one the user
 *  picked, or else the one the app is using. `undefined` where neither is known, is one of
 *  this identity, or still exists. */
export const refreshAppAccount = async (
  authenticated: Pick<Authenticated, "identityNumber" | "actor">,
  effectiveOrigin: string,
): Promise<AppAccount | undefined> => {
  const { identityNumber } = authenticated;
  const findAccount = () =>
    [pickedAccount, get(appAccountInternal)].find(
      (account) => account?.identityNumber === identityNumber,
    );
  if (findAccount() === undefined) {
    return undefined;
  }
  const accounts = await readAccounts(authenticated, effectiveOrigin);
  await updateAppAccount({ identityNumber, accounts, effectiveOrigin });
  return findAccount();
};

/** Authorizes the identity a 1-click sign-in signed in, with the account the app is
 *  using where that is one of this identity, and with its primary account otherwise. */
export const authorizeOneClick = (flow: AuthorizationFlow): void => {
  const accountNumberPromise = Promise.all([
    waitForStore(authenticationStore),
    waitForStore(authorizationStore, (context) => context?.effectiveOrigin),
  ]).then(
    async ([authenticated, origin]) =>
      (await refreshAppAccount(authenticated, origin))?.accountNumber ??
      (await findPrimaryAccountNumber(authenticated.identityNumber, origin)),
  );
  authorizationStore.setFlow(flow);
  // 1-click flow: no access-level toggle, always full access.
  authorizationStore.authorize(accountNumberPromise, "full-access");
};

/** Selects the identity of the app's account for the regular sign-in screens, or forgets
 *  that account where this browser does not know the identity. */
const selectAppIdentity = (): void => {
  const appAccount = get(appAccountInternal);
  if (appAccount === undefined) {
    return;
  }
  if (!isKnownIdentity(appAccount)) {
    appAccountInternal.set(undefined);
    return;
  }
  lastUsedIdentitiesStore.selectIdentity(appAccount.identityNumber);
};

/** Ends a 1-click sign-in that can't go on: the user signs in on the regular screens,
 *  which open on the account the app is using, and requests that wait for the flow are
 *  answered for that one. A partial sign-in is dropped, so Continue signs in as the
 *  identity shown. */
export const continueInRegularFlow = (): void => {
  authenticationStore.reset();
  sessionStore.reset();
  selectAppIdentity();
  authorizationStore.setFlow({ type: "regular" });
};

/** Whether a silent 1-click window, where a kept session and the sign-in at the provider can
 *  be of two accounts, may send `answer`. A sign-in and details have to be for one account,
 *  and for one identity where the app asks for them at two origins. Of what this tab
 *  answered the app before, the last answer at each origin counts too, until the app sends
 *  another hint. Always `true` in other windows. Remembers an answer that may be sent, in
 *  other windows only a sign-in. An `icrc34_delegation` is not checked here, and replaces
 *  the last answer like a sign-in with screens. Call it right before sending. */
export const claimSilentAnswer = (answer: AccountAnswer): boolean => {
  const { channel, effectiveOrigin, account, isSignIn } = answer;
  const { prompt, isOneClick } = get(authorizationPromptStore);
  if (prompt !== "none" || isOneClick !== true) {
    if (isSignIn) {
      rememberAnswer(answer);
    }
    return true;
  }

  // Details are only compared with sign-ins: an app that asks for nothing else can get those
  // of another identity the next time.
  const comparedAnswers = findEarlierAnswers(channel).filter(
    (earlierAnswer) => isSignIn || earlierAnswer.isSignIn,
  );
  const isForOneAccount = comparedAnswers.every(
    (earlierAnswer) =>
      earlierAnswer.identityNumber === account.identityNumber &&
      (earlierAnswer.effectiveOrigin !== effectiveOrigin ||
        earlierAnswer.accountNumber === account.accountNumber),
  );
  if (!isForOneAccount) {
    return false;
  }

  const shouldRememberAsSignIn =
    isSignIn ||
    comparedAnswers.some(
      (earlierAnswer) => earlierAnswer.effectiveOrigin === effectiveOrigin,
    );
  return storeAnswer({ ...answer, isSignIn: shouldRememberAsSignIn });
};

let accountSelection: Promise<void> | undefined;

/**
 * Selects the identity the app at `effectiveOrigin` is using, which has to be an origin
 * the requesting app may use. A request that comes without a sign-in passes its
 * `questionChannel`: the app may be asking about the sign-in this tab answered before.
 *
 * Call it before the request makes the sign-in screens render, so they open on that
 * identity. Only the window's first call selects anything: whoever the user picks
 * afterwards stays selected. A 1-click sign-in is for the identity its provider names, so
 * there it only finds the account, and `continueInRegularFlow` selects the identity once that
 * sign-in was canceled or failed.
 */
export const selectAppAccount = (
  effectiveOrigin: string,
  questionChannel?: AccountAnswer["channel"],
): Promise<void> => {
  accountSelection ??= (async () => {
    const { hint, isOneClick } = get(authorizationPromptStore);
    const isOneClickSignIn = () =>
      isOneClick === true && get(authorizationStore)?.flow?.type !== "regular";
    const signedInAccount =
      questionChannel !== undefined
        ? findSignedInAccount(questionChannel, effectiveOrigin)
        : undefined;
    const isUsable =
      isKnownIdentity(signedInAccount) ||
      (signedInAccount !== undefined && isOneClickSignIn());
    const appAccount = isUsable
      ? signedInAccount
      : await findHintedAccount(effectiveOrigin, hint).catch(
          // Without this browser's records the hint names nobody it knows.
          () => undefined,
        );
    appAccountInternal.set(appAccount);
    if (!isOneClickSignIn()) {
      selectAppIdentity();
    }
  })();
  return accountSelection;
};
