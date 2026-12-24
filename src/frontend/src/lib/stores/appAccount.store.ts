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
 */
import { get, type Readable, writable } from "svelte/store";
import { z } from "zod";
import { storeSessionStorageKey } from "$lib/constants/store.constants";
import { appAccountsForOrigin } from "$lib/stores/app-session.store";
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
import { throwCanisterError, waitForStore } from "$lib/utils/utils";

/** An account of an identity at an app. */
export interface AppAccount {
  identityNumber: bigint;
  /** `undefined` for the identity's primary account at the app. */
  accountNumber: bigint | undefined;
}

/** How long a question still belongs to the sign-in before it: as long as the flows of
 *  `@icp-sdk/signer`'s URL transport last, after which a client starts another one. */
const SIGNED_IN_ACCOUNT_LIFETIME_MS = 10 * 60 * 1000;

/** An identity or account number, stored as decimal text because JSON has no `bigint`. */
const NumberTextSchema = z.string().regex(/^\d+$/).transform(BigInt);

/** The accounts this tab signed apps in with over the redirect transport, by the origin
 *  their principals are derived for. */
const SignedInAccountsSchema = z.record(
  z.string(),
  z.object({
    identityNumber: NumberTextSchema,
    accountNumber: NumberTextSchema.optional(),
    /** The hint in the URL of that sign-in. */
    hint: z.string().optional(),
    signedInAtMillis: z.number(),
  }),
);

const readSignedInAccounts = (): z.infer<typeof SignedInAccountsSchema> => {
  try {
    const storedText = sessionStorage.getItem(
      storeSessionStorageKey.SignedInAccounts,
    );
    if (storedText === null) {
      return {};
    }
    const storedAccounts = SignedInAccountsSchema.parse(JSON.parse(storedText));
    return Object.fromEntries(
      Object.entries(storedAccounts).filter(
        ([, { signedInAtMillis }]) =>
          Date.now() - signedInAtMillis < SIGNED_IN_ACCOUNT_LIFETIME_MS,
      ),
    );
  } catch {
    return {};
  }
};

/** Remembers in this tab that the app at `effectiveOrigin` is signed in with `account`,
 *  in place of an earlier sign-in there. */
export const rememberSignedInAccount = (
  effectiveOrigin: string,
  account: AppAccount,
): void => {
  const signedInAccounts = {
    ...readSignedInAccounts(),
    [effectiveOrigin]: {
      ...account,
      hint: get(authorizationPromptStore).hint,
      signedInAtMillis: Date.now(),
    },
  };
  try {
    // Removed first, so an earlier sign-in never stays where this one can't be stored.
    sessionStorage.removeItem(storeSessionStorageKey.SignedInAccounts);
    sessionStorage.setItem(
      storeSessionStorageKey.SignedInAccounts,
      JSON.stringify(signedInAccounts, (_, value: unknown) =>
        typeof value === "bigint" ? value.toString() : value,
      ),
    );
  } catch {
    // The next question then opens on the account the hint names, or else on the identity
    // used last.
  }
};

/** The account of the sign-in before this page load, unless the app has changed its hint
 *  since, and so its user. */
const findSignedInAccount = (
  effectiveOrigin: string,
  hint: string | undefined,
): AppAccount | undefined => {
  const signedInAccount = new Map(Object.entries(readSignedInAccounts())).get(
    effectiveOrigin,
  );
  return signedInAccount !== undefined && signedInAccount.hint === hint
    ? {
        identityNumber: signedInAccount.identityNumber,
        accountNumber: signedInAccount.accountNumber,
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

/** Uses the number that the app's account and the one the user picked have now, where they
 *  are of `identityNumber`, and forgets one that is not in `accounts`: the accounts that
 *  identity has at `effectiveOrigin`. A primary account named in another window has got a
 *  number, and is found by its principal, which it keeps. The canister gives no principals,
 *  so this takes a record of the numbered account in this browser. A number is never taken
 *  away, so `accounts` was read before the account got its number where only its record
 *  without one matches. */
export const updateAppAccount = async ({
  identityNumber,
  accounts,
  effectiveOrigin,
}: {
  identityNumber: bigint;
  accounts: AccountInfo[];
  effectiveOrigin: string;
}): Promise<void> => {
  const accountRecords = (await appAccountsForOrigin(effectiveOrigin)).filter(
    (accountRecord) => accountRecord.identityNumber === identityNumber,
  );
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
      ? {
          identityNumber,
          accountNumber: existingAccount.accountNumber ?? account.accountNumber,
        }
      : undefined;
  };
  pickedAccount = findExistingAccount(pickedAccount);
  appAccountInternal.update(findExistingAccount);
};

/** The account to use at `effectiveOrigin` for the identity signed in: the one the user
 *  picked, or else the one the app is using. `undefined` where neither is known, is one of
 *  this identity, or still exists. */
export const refreshAppAccount = async (
  { identityNumber, actor }: Pick<Authenticated, "identityNumber" | "actor">,
  effectiveOrigin: string,
): Promise<AppAccount | undefined> => {
  const findAccount = () =>
    [pickedAccount, get(appAccountInternal)].find(
      (account) => account?.identityNumber === identityNumber,
    );
  if (findAccount() === undefined) {
    return undefined;
  }
  const accounts = await actor
    .get_accounts(identityNumber, effectiveOrigin)
    .then(throwCanisterError);
  await updateAppAccount({ identityNumber, accounts, effectiveOrigin });
  return findAccount();
};

/** Authorizes the identity a 1-click sign-in signed in, with the account the app is
 *  using where that is one of this identity. */
export const authorizeOneClick = (flow: AuthorizationFlow): void => {
  const accountNumberPromise = Promise.all([
    waitForStore(authenticationStore),
    waitForStore(authorizationStore, (context) => context?.effectiveOrigin),
  ])
    .then(([authenticated, origin]) => refreshAppAccount(authenticated, origin))
    .then((account) => account?.accountNumber);
  authorizationStore.setFlow(flow);
  // 1-click flow: no access-level toggle, always full access.
  authorizationStore.authorize(accountNumberPromise, "full-access");
};

/** Selects the identity of the app's account for the regular sign-in screens, or forgets
 *  that account where this browser does not know the identity. */
export const selectAppIdentity = (): void => {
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

let accountSelection: Promise<void> | undefined;

/**
 * Selects the identity the app at `effectiveOrigin` is using, which has to be an origin
 * the requesting app may use. `isAfterSignIn` tells that the app may be asking about the
 * sign-in this tab answered before: a request over the redirect transport that comes
 * without one.
 *
 * Call it before the request makes the sign-in screens render, so they open on that
 * identity. Only the window's first call selects anything: whoever the user picks
 * afterwards stays selected. A 1-click sign-in is for the identity its provider names, so
 * there it only finds the account, and `selectAppIdentity` selects the identity once that
 * sign-in was canceled or failed.
 */
export const selectAppAccount = (
  effectiveOrigin: string,
  isAfterSignIn: boolean,
): Promise<void> => {
  accountSelection ??= (async () => {
    const { hint, isOneClick } = get(authorizationPromptStore);
    const isOneClickSignIn = () =>
      isOneClick === true && get(authorizationStore)?.flow?.type !== "regular";
    const signedInAccount = isAfterSignIn
      ? findSignedInAccount(effectiveOrigin, hint)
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
