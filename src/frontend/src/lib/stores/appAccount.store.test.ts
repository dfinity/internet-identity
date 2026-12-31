import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import "fake-indexeddb/auto";
import { type ActorSubclass, AnonymousIdentity } from "@icp-sdk/core/agent";
import { get, type Writable } from "svelte/store";
import type {
  _SERVICE,
  AccountInfo,
} from "$lib/generated/internet_identity_types";

vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  const signedInStore = writable<unknown>(undefined);
  return {
    authenticationStore: {
      ...signedInStore,
      reset: () => signedInStore.set(undefined),
    },
  };
});
vi.mock("$lib/stores/session.store", () => ({
  sessionStore: { reset: vi.fn() },
}));

const ORIGIN = "https://app.example.com";
const OTHER_ORIGIN = "https://other.example.com";
/** The app, answered by redirecting this tab back to it. */
const REDIRECT = { origin: ORIGIN, isAnsweredByRedirect: true };
/** The app, answered in a window it opened. */
const POPUP = { origin: ORIGIN, isAnsweredByRedirect: false };
const HINT = "rwlgt-iiaaa-aaaaa-aaaaa-cai";
const OTHER_PRINCIPAL = "2vxsx-fae";
const KNOWN_IDENTITY = BigInt(10_000);
const LAST_USED_IDENTITY = BigInt(10_001);
const FORGOTTEN_IDENTITY = BigInt(10_002);

/** An account as the canister lists it, `undefined` for the primary account. */
const accountInfo = (accountNumber: number | undefined): AccountInfo => ({
  name: [],
  origin: ORIGIN,
  account_number: accountNumber === undefined ? [] : [BigInt(accountNumber)],
  last_used: [],
});

/** The stores of a new page load on a browser that knows two identities. */
const loadPage = async () => {
  vi.resetModules();
  const { lastUsedIdentitiesStore } =
    await import("$lib/stores/last-used-identities.store");
  lastUsedIdentitiesStore.reset();
  [KNOWN_IDENTITY, LAST_USED_IDENTITY].forEach((identityNumber) =>
    lastUsedIdentitiesStore.addLastUsedIdentity({
      identityNumber,
      authMethod: { passkey: { credentialId: new Uint8Array() } },
    }),
  );
  lastUsedIdentitiesStore.selectIdentity(LAST_USED_IDENTITY);
  const { authorizationPromptStore, authorizationStore } =
    await import("$lib/stores/authorization.store");
  const { authenticationStore } =
    await import("$lib/stores/authentication.store");
  // Mocked as a plain writable above, which outlives a module reset; only its real type
  // is in scope here.
  const signedInStore = authenticationStore as unknown as Writable<unknown>;
  signedInStore.set(undefined);
  const signInAs = (identityNumber: bigint) =>
    signedInStore.set({ identityNumber, identity: new AnonymousIdentity() });
  const { sessionStore } = await import("$lib/stores/session.store");
  const resetSession = vi.mocked(sessionStore.reset);
  resetSession.mockClear();
  const {
    appAccountsForOrigin,
    purgeAppSessions,
    rememberAppAccount,
    rememberPrimaryAccountNumber,
  } = await import("$lib/stores/app-session.store");
  await Promise.all(
    [KNOWN_IDENTITY, LAST_USED_IDENTITY, FORGOTTEN_IDENTITY].map(
      purgeAppSessions,
    ),
  );
  return {
    ...(await import("./appAccount.store")),
    isIdentitySwitchableStore: (await import("./signInQuestions.store"))
      .isIdentitySwitchableStore,
    receiveSignIn: (await import("./signInQuestions.store")).receiveSignIn,
    lastUsedIdentitiesStore,
    authorizationStore,
    authenticationStore,
    resetSession,
    signInAs,
    /** Signs in and authorizes the identity `identityNumber`. */
    authorizeAs: (identityNumber: bigint) => {
      signInAs(identityNumber);
      authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    },
    askSilentOneClick: (hint?: string) =>
      authorizationPromptStore.set({ prompt: "none", isOneClick: true, hint }),
    setHint: (hint: string | undefined, isOneClick = false) =>
      authorizationPromptStore.set({ hint, isOneClick }),
    appAccountsForOrigin,
    rememberAppAccount,
    rememberPrimaryAccountNumber,
    selectedIdentityNumber: () =>
      get(lastUsedIdentitiesStore).selected?.identityNumber,
  };
};

let app: Awaited<ReturnType<typeof loadPage>>;
beforeEach(async () => {
  sessionStorage.clear();
  app = await loadPage();
});

describe("selectAppAccount", () => {
  it("selects the identity and account the hint names", async () => {
    await app.rememberAppAccount(
      {
        identityNumber: KNOWN_IDENTITY,
        accountNumber: BigInt(7),
        origin: ORIGIN,
      },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);

    await app.selectAppAccount(ORIGIN);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
    expect(get(app.appAccountStore)).toEqual({
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
    });
  });

  it("selects the numbered account where the hint names a primary account from before and after it got a name", async () => {
    await Promise.all(
      [undefined, BigInt(7)].map((accountNumber) =>
        app.rememberAppAccount(
          { identityNumber: KNOWN_IDENTITY, accountNumber, origin: ORIGIN },
          { accountPrincipal: HINT },
        ),
      ),
    );
    app.setHint(HINT);

    await app.selectAppAccount(ORIGIN);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
    expect(get(app.appAccountStore)).toEqual({
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
    });
  });

  it("selects the hinted primary account by its number once the user has named it", async () => {
    await Promise.all([
      app.rememberAppAccount(
        { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
        { accountPrincipal: HINT },
      ),
      app.rememberAppAccount(
        { identityNumber: LAST_USED_IDENTITY, origin: ORIGIN },
        { accountPrincipal: OTHER_PRINCIPAL },
      ),
    ]);

    await app.rememberPrimaryAccountNumber({
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
      origin: ORIGIN,
    });
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);

    expect(get(app.appAccountStore)).toEqual({
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
    });
  });

  const unusableHints: {
    name: string;
    hint: string | undefined;
    accounts: {
      identityNumber: bigint;
      accountNumber?: bigint;
      origin: string;
    }[];
  }[] = [
    {
      name: "no hint",
      hint: undefined,
      accounts: [{ identityNumber: KNOWN_IDENTITY, origin: ORIGIN }],
    },
    {
      name: "a hint this browser never saw",
      hint: OTHER_PRINCIPAL,
      accounts: [{ identityNumber: KNOWN_IDENTITY, origin: ORIGIN }],
    },
    {
      name: "a hint for another app",
      hint: HINT,
      accounts: [{ identityNumber: KNOWN_IDENTITY, origin: OTHER_ORIGIN }],
    },
    {
      name: "a hint for an identity removed from this browser",
      hint: HINT,
      accounts: [{ identityNumber: FORGOTTEN_IDENTITY, origin: ORIGIN }],
    },
  ];
  it.each(unusableHints)(
    "leaves the last used identity selected for $name",
    async ({ hint, accounts }) => {
      await Promise.all(
        accounts.map((account) =>
          app.rememberAppAccount(account, { accountPrincipal: HINT }),
        ),
      );
      app.setHint(hint);

      await app.selectAppAccount(ORIGIN);

      expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
      expect(get(app.appAccountStore)).toBeUndefined();
      expect(get(app.isIdentitySwitchableStore)).toBe(true);
    },
  );

  it("keeps the app's account through its first name, and records its number", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);

    await app.rememberAccountRename({
      identityNumber: KNOWN_IDENTITY,
      effectiveOrigin: ORIGIN,
      previousAccountNumber: undefined,
      account: accountInfo(7),
      isDefault: true,
    });
    const namedAccount = {
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
    };
    expect(get(app.appAccountStore)).toEqual(namedAccount);
    await expect(app.appAccountsForOrigin(ORIGIN)).resolves.toContainEqual(
      expect.objectContaining(namedAccount),
    );
  });

  it("leaves the app's account alone where the user names another one", async () => {
    await app.rememberAppAccount(
      {
        identityNumber: KNOWN_IDENTITY,
        accountNumber: BigInt(7),
        origin: ORIGIN,
      },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);

    await app.rememberAccountRename({
      identityNumber: KNOWN_IDENTITY,
      effectiveOrigin: ORIGIN,
      previousAccountNumber: BigInt(8),
      account: accountInfo(8),
      isDefault: false,
    });

    expect(get(app.appAccountStore)?.accountNumber).toBe(BigInt(7));
  });

  it("keeps the identity the user picked when another request arrives", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);
    app.lastUsedIdentitiesStore.selectIdentity(LAST_USED_IDENTITY);

    await app.selectAppAccount(ORIGIN);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
  });

  it.each([
    { name: "still exists", accountNumbers: [undefined, 7], isKept: true },
    { name: "is gone", accountNumbers: [undefined, 8], isKept: false },
  ])(
    "keeps the app's account where it $name: $isKept",
    async ({ accountNumbers, isKept }) => {
      const account = {
        identityNumber: KNOWN_IDENTITY,
        accountNumber: BigInt(7),
      };
      await app.rememberAppAccount(
        { ...account, origin: ORIGIN },
        { accountPrincipal: HINT },
      );
      app.setHint(HINT);
      await app.selectAppAccount(ORIGIN);

      await app.updateAppAccount({
        identityNumber: KNOWN_IDENTITY,
        accounts: accountNumbers.map(accountInfo),
        effectiveOrigin: ORIGIN,
      });

      expect(get(app.appAccountStore)).toEqual(isKept ? account : undefined);
    },
  );

  it("keeps the app's account where the read is aborted", async () => {
    const account = {
      identityNumber: KNOWN_IDENTITY,
      accountNumber: BigInt(7),
    };
    await app.rememberAppAccount(
      { ...account, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);
    const controller = new AbortController();

    const updatePromise = app.updateAppAccount({
      identityNumber: KNOWN_IDENTITY,
      accounts: [accountInfo(undefined)],
      effectiveOrigin: ORIGIN,
      signal: controller.signal,
    });
    controller.abort();
    await updatePromise;

    expect(get(app.appAccountStore)).toEqual(account);
  });

  it("keeps the number a primary account just got where the canister still lists it without one", async () => {
    const primaryAccount = { identityNumber: KNOWN_IDENTITY, origin: ORIGIN };
    const accountNumber = BigInt(7);
    await app.rememberAppAccount(primaryAccount, { accountPrincipal: HINT });
    await app.rememberPrimaryAccountNumber({
      ...primaryAccount,
      accountNumber,
    });
    const account = { identityNumber: KNOWN_IDENTITY, accountNumber };
    app.pickAppAccount(account);

    const refreshedAccount = await app.refreshAppAccount(
      {
        identityNumber: KNOWN_IDENTITY,
        actor: {
          get_accounts: () => Promise.resolve({ Ok: [accountInfo(undefined)] }),
        } as unknown as ActorSubclass<_SERVICE>,
      },
      ORIGIN,
    );

    expect(refreshedAccount).toEqual(account);
  });

  it.each([
    {
      name: "uses the number it got",
      namedPrincipal: HINT,
      accountNumbers: [8, 7],
      accountNumber: BigInt(7),
    },
    {
      name: "forgets it where that number is gone too",
      namedPrincipal: HINT,
      accountNumbers: [8],
      accountNumber: undefined,
    },
    {
      name: "forgets it where this browser never saw it with a number",
      namedPrincipal: OTHER_PRINCIPAL,
      accountNumbers: [8, 7],
      accountNumber: undefined,
    },
  ])(
    "$name once the app's primary account is named in another window",
    async ({ namedPrincipal, accountNumbers, accountNumber }) => {
      await app.rememberAppAccount(
        { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
        { accountPrincipal: HINT },
      );
      app.setHint(HINT);
      await app.selectAppAccount(ORIGIN);
      expect(get(app.appAccountStore)).toEqual({
        identityNumber: KNOWN_IDENTITY,
        accountNumber: undefined,
      });
      await Promise.all([
        app.rememberAppAccount(
          {
            identityNumber: KNOWN_IDENTITY,
            accountNumber: BigInt(7),
            origin: ORIGIN,
          },
          { accountPrincipal: namedPrincipal },
        ),
        app.rememberAppAccount(
          {
            identityNumber: KNOWN_IDENTITY,
            accountNumber: BigInt(8),
            origin: ORIGIN,
          },
          { accountPrincipal: OTHER_PRINCIPAL },
        ),
      ]);

      await app.updateAppAccount({
        identityNumber: KNOWN_IDENTITY,
        accounts: accountNumbers.map(accountInfo),
        effectiveOrigin: ORIGIN,
      });

      expect(get(app.appAccountStore)).toEqual(
        accountNumber !== undefined
          ? { identityNumber: KNOWN_IDENTITY, accountNumber }
          : undefined,
      );
      expect(get(app.isIdentitySwitchableStore)).toBe(
        accountNumber === undefined,
      );
    },
  );

  it.each([
    { name: "no hint", hint: undefined },
    { name: "a hint for another identity", hint: HINT },
  ])(
    "keeps the account the user picked for its identity with $name, until it is gone",
    async ({ hint }) => {
      await app.rememberAppAccount(
        { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
        { accountPrincipal: HINT },
      );
      app.setHint(hint);
      await app.selectAppAccount(ORIGIN);
      const appAccount = get(app.appAccountStore);
      const pickedAccount = {
        identityNumber: LAST_USED_IDENTITY,
        accountNumber: BigInt(8),
      };
      const refreshAccountAs = (
        identityNumber: bigint,
        accountNumbers: number[],
      ) =>
        app.refreshAppAccount(
          {
            identityNumber,
            actor: {
              get_accounts: () =>
                Promise.resolve({
                  Ok: [undefined, ...accountNumbers].map(accountInfo),
                }),
            } as unknown as ActorSubclass<_SERVICE>,
          },
          ORIGIN,
        );

      app.pickAppAccount(pickedAccount);

      expect(await refreshAccountAs(KNOWN_IDENTITY, [])).toEqual(appAccount);
      expect(await refreshAccountAs(LAST_USED_IDENTITY, [8])).toEqual(
        pickedAccount,
      );
      expect(get(app.appAccountStore)).toEqual(appAccount);
      expect(await refreshAccountAs(LAST_USED_IDENTITY, [])).toBeUndefined();
    },
  );

  it("leaves the user a choice of identity only while a sign-in is on its way", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN);
    expect(get(app.isIdentitySwitchableStore)).toBe(false);

    app.receiveSignIn();

    expect(get(app.isIdentitySwitchableStore)).toBe(true);
  });

  describe("for a 1-click sign-in", () => {
    beforeEach(async () => {
      await app.rememberAppAccount(
        {
          identityNumber: KNOWN_IDENTITY,
          accountNumber: BigInt(7),
          origin: ORIGIN,
        },
        { accountPrincipal: HINT },
      );
      app.setHint(HINT, true);
    });

    it("finds the account and leaves the identity to the provider", async () => {
      await app.selectAppAccount(ORIGIN);

      expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
      expect(get(app.appAccountStore)).toEqual({
        identityNumber: KNOWN_IDENTITY,
        accountNumber: BigInt(7),
      });
    });

    it("finds the account of an identity this browser doesn't list", async () => {
      app.lastUsedIdentitiesStore.removeIdentity(KNOWN_IDENTITY);

      await app.selectAppAccount(ORIGIN);
      expect(get(app.appAccountStore)?.accountNumber).toBe(BigInt(7));

      app.continueInRegularFlow();
      expect(get(app.appAccountStore)).toBeUndefined();
      expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
    });

    it.each(["before", "after"])(
      "selects the identity where the sign-in is canceled %s the app's request",
      async (moment) => {
        if (moment === "before") {
          app.continueInRegularFlow();
        }
        await app.selectAppAccount(ORIGIN);
        if (moment === "after") {
          app.continueInRegularFlow();
        }

        expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
      },
    );

    it("drops a partial sign-in, so the regular screens sign in the identity they show", async () => {
      await app.selectAppAccount(ORIGIN);
      app.signInAs(LAST_USED_IDENTITY);

      app.continueInRegularFlow();

      expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
      expect(get(app.authenticationStore)).toBeUndefined();
      expect(app.resetSession).toHaveBeenCalledOnce();
      expect(get(app.authorizationStore)?.flow).toEqual({ type: "regular" });
    });

    it.each([
      { identity: "the app's", identityNumber: KNOWN_IDENTITY },
      { identity: "another", identityNumber: LAST_USED_IDENTITY },
    ])(
      "leaves the user no choice of identity once $identity identity signed in",
      async ({ identityNumber }) => {
        await app.selectAppAccount(ORIGIN);

        app.authorizeAs(identityNumber);

        expect(get(app.isIdentitySwitchableStore)).toBe(false);
      },
    );
  });
});

describe("a read from before a change the user made to their accounts", () => {
  /** Signs in where the canister still answers with `accountNumbers` and
   *  `defaultAccountNumber`. */
  const signInBefore = (
    accountNumbers: (number | undefined)[],
    defaultAccountNumber: number | undefined,
  ) => ({
    identityNumber: KNOWN_IDENTITY,
    actor: {
      get_accounts: () =>
        Promise.resolve({ Ok: accountNumbers.map(accountInfo) }),
      get_default_account: () =>
        Promise.resolve({ Ok: accountInfo(defaultAccountNumber) }),
    } as unknown as ActorSubclass<_SERVICE>,
  });
  const readAccountNumbers = async (
    authenticated: ReturnType<typeof signInBefore>,
  ) =>
    (await app.readAccounts(authenticated, ORIGIN)).map(
      ({ account_number }) => account_number[0],
    );
  const rememberUpdate = (
    previousAccountNumber: number | undefined,
    accountNumber: number | undefined,
    isDefault: boolean,
  ) =>
    app.rememberAccountUpdate({
      identityNumber: KNOWN_IDENTITY,
      effectiveOrigin: ORIGIN,
      previousAccountNumber:
        previousAccountNumber !== undefined
          ? BigInt(previousAccountNumber)
          : undefined,
      account: accountInfo(accountNumber),
      isDefault,
    });

  it.each([
    { name: "misses", accountNumbers: [undefined] },
    { name: "already has", accountNumbers: [8, undefined] },
  ])(
    "lists a created account once where it $name it, and keeps it picked",
    async ({ accountNumbers }) => {
      const authenticated = signInBefore(accountNumbers, undefined);
      rememberUpdate(8, 8, false);
      const account = {
        identityNumber: KNOWN_IDENTITY,
        accountNumber: BigInt(8),
      };
      app.pickAppAccount(account);

      expect(await readAccountNumbers(authenticated)).toEqual([
        undefined,
        BigInt(8),
      ]);
      expect(await app.refreshAppAccount(authenticated, ORIGIN)).toEqual(
        account,
      );
      expect(
        await app.readDefaultAccountNumber(authenticated, ORIGIN),
      ).toBeUndefined();
    },
  );

  it("uses the account the user last made the default", async () => {
    const authenticated = signInBefore([undefined, 7], undefined);
    rememberUpdate(8, 8, true);
    rememberUpdate(7, 7, true);
    rememberUpdate(8, 8, false);

    expect(await app.readDefaultAccountNumber(authenticated, ORIGIN)).toBe(
      BigInt(7),
    );
  });

  it("uses the number the primary account got with its name", async () => {
    const authenticated = signInBefore([undefined], undefined);
    rememberUpdate(undefined, undefined, true);
    rememberUpdate(undefined, 7, false);
    rememberUpdate(7, 7, false);

    expect(await readAccountNumbers(authenticated)).toEqual([BigInt(7)]);
    expect(await app.readDefaultAccountNumber(authenticated, ORIGIN)).toBe(
      BigInt(7),
    );
  });

  it("uses the number of the hinted primary account after a page load", async () => {
    const primaryAccount = { identityNumber: KNOWN_IDENTITY, origin: ORIGIN };
    await app.rememberAppAccount(primaryAccount, { accountPrincipal: HINT });
    await app.rememberPrimaryAccountNumber({
      ...primaryAccount,
      accountNumber: BigInt(7),
    });
    const authenticated = signInBefore([undefined], undefined);

    expect(await readAccountNumbers(authenticated)).toEqual([BigInt(7)]);
    expect(await app.readDefaultAccountNumber(authenticated, ORIGIN)).toBe(
      BigInt(7),
    );
  });

  it("changes nothing for another identity or app", async () => {
    const authenticated = signInBefore([undefined], undefined);
    rememberUpdate(8, 8, true);

    expect(await app.readAccounts(authenticated, OTHER_ORIGIN)).toEqual([
      accountInfo(undefined),
    ]);
    expect(
      await app.readAccounts(
        { ...authenticated, identityNumber: LAST_USED_IDENTITY },
        ORIGIN,
      ),
    ).toEqual([accountInfo(undefined)]);
  });
});

describe("a question that comes in a page load after the sign-in", () => {
  afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
  });

  const ACCOUNT = { identityNumber: KNOWN_IDENTITY, accountNumber: BigInt(7) };

  /** Answers a sign-in from a page opened with `hint`, and loads the next page with
   *  `nextHint`. */
  const signInThenLoadPage = async (
    hint: string | undefined,
    nextHint: string | undefined,
  ) => {
    app.setHint(hint);
    app.rememberAnswer({
      channel: REDIRECT,
      effectiveOrigin: ORIGIN,
      account: ACCOUNT,
      isSignIn: true,
    });
    app = await loadPage();
    app.setHint(nextHint);
  };

  it.each([
    { name: "the same hint", hint: OTHER_PRINCIPAL },
    { name: "no hint", hint: undefined },
  ])("selects the account signed in with for $name", async ({ hint }) => {
    await signInThenLoadPage(hint, hint);

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
    expect(get(app.appAccountStore)).toEqual(ACCOUNT);
    expect(get(app.isIdentitySwitchableStore)).toBe(false);
  });

  it("selects the account of the last sign-in", async () => {
    app.rememberAnswer({
      channel: REDIRECT,
      effectiveOrigin: ORIGIN,
      account: { identityNumber: LAST_USED_IDENTITY, accountNumber: undefined },
      isSignIn: true,
    });
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)).toEqual(ACCOUNT);
  });

  it("follows the hint instead where it changed since the sign-in", async () => {
    await signInThenLoadPage(undefined, HINT);
    await app.rememberAppAccount(
      { identityNumber: LAST_USED_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)?.identityNumber).toBe(LAST_USED_IDENTITY);
  });

  it.each([
    { name: "after ten minutes", ageMs: 10 * 60_000, isRemembered: false },
    { name: "until then", ageMs: 10 * 60_000 - 1, isRemembered: true },
  ])(
    "remembers the sign-in in a page loaded $name: $isRemembered",
    async ({ ageMs, isRemembered }) => {
      vi.useFakeTimers({ toFake: ["Date"] });
      await signInThenLoadPage(undefined, undefined);
      vi.setSystemTime(Date.now() + ageMs);
      app = await loadPage();

      await app.selectAppAccount(ORIGIN, REDIRECT);

      expect(get(app.appAccountStore) !== undefined).toBe(isRemembered);
    },
  );

  it("forgets the sign-in before where the browser can't store another one", async () => {
    app.rememberAnswer({
      channel: REDIRECT,
      effectiveOrigin: ORIGIN,
      account: { identityNumber: LAST_USED_IDENTITY, accountNumber: undefined },
      isSignIn: true,
    });
    vi.spyOn(Storage.prototype, "setItem").mockImplementationOnce(() => {
      throw new DOMException("full", "QuotaExceededError");
    });
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("opens on the identity used last where the browser refuses its storage", async () => {
    await signInThenLoadPage(undefined, undefined);
    vi.spyOn(Storage.prototype, "getItem").mockImplementationOnce(() => {
      throw new DOMException("denied", "SecurityError");
    });

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
  });

  it.each([
    {
      name: "a question for another origin",
      effectiveOrigin: OTHER_ORIGIN,
      channel: REDIRECT,
    },
    {
      name: "a question of another app for the same origin",
      effectiveOrigin: ORIGIN,
      channel: { ...REDIRECT, origin: OTHER_ORIGIN },
    },
  ])("ignores the sign-in for $name", async ({ effectiveOrigin, channel }) => {
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(effectiveOrigin, channel);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("selects in a pop-up the account it signed in with itself", async () => {
    app.rememberAnswer({
      channel: POPUP,
      effectiveOrigin: ORIGIN,
      account: ACCOUNT,
      isSignIn: true,
    });
    app = await loadPage();

    await app.selectAppAccount(ORIGIN, POPUP);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
    expect(get(app.appAccountStore)).toEqual(ACCOUNT);
  });

  it("ignores in a pop-up the sign-in of the tab that opened it", async () => {
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, POPUP);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores the sign-in for a request that may not be about it", async () => {
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores a sign-in of an identity removed from this browser", async () => {
    await signInThenLoadPage(undefined, undefined);
    app.lastUsedIdentitiesStore.removeIdentity(KNOWN_IDENTITY);

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores what it cannot read", async () => {
    sessionStorage.setItem("ii-signed-in-accounts", '{"broken":');

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)).toBeUndefined();
  });
});

describe("the answers of a silent 1-click window", () => {
  afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
  });

  const ACCOUNT = { identityNumber: KNOWN_IDENTITY, accountNumber: BigInt(7) };
  const PRIMARY_ACCOUNT = {
    identityNumber: KNOWN_IDENTITY,
    accountNumber: undefined,
  };
  const OTHER_IDENTITY_ACCOUNT = {
    identityNumber: LAST_USED_IDENTITY,
    accountNumber: undefined,
  };
  type Answer = Parameters<typeof app.claimSilentAnswer>[0];
  const signInAs = (
    account: Answer["account"],
    channel: Answer["channel"] = REDIRECT,
  ): Answer => ({ channel, effectiveOrigin: ORIGIN, account, isSignIn: true });
  const detailsOf = (
    account: Answer["account"],
    channel: Answer["channel"] = REDIRECT,
  ): Answer => ({ ...signInAs(account, channel), isSignIn: false });

  /** Loads the page anew, as every request over the redirect transport does. */
  const loadSilentPage = async (hint?: string) => {
    app = await loadPage();
    app.askSilentOneClick(hint);
  };

  it.each([
    {
      name: "details of another account of the identity signed in",
      earlierAnswer: signInAs(ACCOUNT),
      answer: detailsOf(PRIMARY_ACCOUNT),
      isAllowed: false,
    },
    {
      name: "details of the account signed in",
      earlierAnswer: signInAs(ACCOUNT),
      answer: detailsOf(ACCOUNT),
      isAllowed: true,
    },
    {
      name: "a sign-in of another account than the details",
      earlierAnswer: detailsOf(PRIMARY_ACCOUNT),
      answer: signInAs(ACCOUNT),
      isAllowed: false,
    },
    {
      name: "details of another identity than the details before",
      earlierAnswer: detailsOf(PRIMARY_ACCOUNT),
      answer: detailsOf(OTHER_IDENTITY_ACCOUNT),
      isAllowed: true,
    },
    {
      name: "details of another account at another origin of the app",
      earlierAnswer: signInAs(ACCOUNT),
      answer: { ...detailsOf(PRIMARY_ACCOUNT), effectiveOrigin: OTHER_ORIGIN },
      isAllowed: true,
    },
    {
      name: "details of another identity at another origin of the app",
      earlierAnswer: signInAs(ACCOUNT),
      answer: {
        ...detailsOf(OTHER_IDENTITY_ACCOUNT),
        effectiveOrigin: OTHER_ORIGIN,
      },
      isAllowed: false,
    },
    {
      name: "details of another identity for another app",
      earlierAnswer: signInAs(ACCOUNT),
      answer: {
        ...detailsOf(OTHER_IDENTITY_ACCOUNT, {
          ...REDIRECT,
          origin: OTHER_ORIGIN,
        }),
        effectiveOrigin: OTHER_ORIGIN,
      },
      isAllowed: true,
    },
    {
      name: "details of another identity in a pop-up of that tab",
      earlierAnswer: signInAs(ACCOUNT),
      answer: detailsOf(OTHER_IDENTITY_ACCOUNT, POPUP),
      isAllowed: true,
    },
  ])(
    "may be $name in the next page load: $isAllowed",
    async ({ earlierAnswer, answer, isAllowed }) => {
      await loadSilentPage();
      expect(app.claimSilentAnswer(earlierAnswer)).toBe(true);
      await loadSilentPage();

      expect(app.claimSilentAnswer(answer)).toBe(isAllowed);
    },
  );

  it("still have to be for the account signed in after details of it", async () => {
    await loadSilentPage();
    app.claimSilentAnswer(signInAs(ACCOUNT));
    app.claimSilentAnswer(detailsOf(ACCOUNT));
    await loadSilentPage();

    expect(app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT))).toBe(
      false,
    );
  });

  it("still have to be for the account signed in after another app was answered at the same origin", async () => {
    await loadSilentPage();
    app.claimSilentAnswer(signInAs(ACCOUNT));
    app.claimSilentAnswer(
      signInAs(OTHER_IDENTITY_ACCOUNT, { ...REDIRECT, origin: OTHER_ORIGIN }),
    );
    await loadSilentPage();

    expect(app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT))).toBe(
      false,
    );
  });

  it("are not compared with one from before another user, where the hint of that one comes back", async () => {
    await loadSilentPage(HINT);
    app.claimSilentAnswer(signInAs(ACCOUNT));
    await loadSilentPage(OTHER_PRINCIPAL);
    app.claimSilentAnswer({
      ...signInAs(OTHER_IDENTITY_ACCOUNT),
      effectiveOrigin: OTHER_ORIGIN,
    });
    await loadSilentPage(HINT);

    expect(app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT))).toBe(true);
  });

  it("can be tried again for the same account where the first one never reached the app", async () => {
    await loadSilentPage();
    app.claimSilentAnswer(signInAs(ACCOUNT));
    await loadSilentPage();

    expect(app.claimSilentAnswer(signInAs(ACCOUNT))).toBe(true);
  });

  it.each([
    { transport: "a redirect", channel: REDIRECT },
    { transport: "a pop-up that is used again", channel: POPUP },
  ])(
    "follow the user where they sign in as another identity on the screens of $transport",
    async ({ channel }) => {
      await loadSilentPage();
      app.claimSilentAnswer(signInAs(ACCOUNT, channel));
      app = await loadPage();
      app.setHint(undefined);
      app.rememberAnswer(signInAs(OTHER_IDENTITY_ACCOUNT, channel));
      await loadSilentPage();

      expect(
        app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT, channel)),
      ).toBe(true);
      expect(app.claimSilentAnswer(detailsOf(ACCOUNT, channel))).toBe(false);
    },
  );

  it.each([
    { name: "a window that stays open", isReloaded: false, isAllowed: false },
    { name: "a page loaded after that", isReloaded: true, isAllowed: true },
  ])(
    "may be for another identity after ten minutes in $name: $isAllowed",
    async ({ isReloaded, isAllowed }) => {
      vi.useFakeTimers({ toFake: ["Date"] });
      await loadSilentPage();
      app.claimSilentAnswer(signInAs(ACCOUNT));
      vi.setSystemTime(Date.now() + 10 * 60_000);
      if (isReloaded) {
        await loadSilentPage();
      }

      expect(app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT))).toBe(
        isAllowed,
      );
    },
  );

  it("are refused where the browser can't store who they are for", async () => {
    await loadSilentPage();
    vi.spyOn(Storage.prototype, "setItem").mockImplementation(() => {
      throw new DOMException("full", "QuotaExceededError");
    });

    expect(app.claimSilentAnswer(detailsOf(ACCOUNT))).toBe(false);
  });

  it("still have to be for the account signed in after one the browser couldn't store", async () => {
    await loadSilentPage();
    app.claimSilentAnswer(signInAs(ACCOUNT));
    vi.spyOn(Storage.prototype, "setItem").mockImplementationOnce(() => {
      throw new DOMException("full", "QuotaExceededError");
    });
    expect(app.claimSilentAnswer(detailsOf(ACCOUNT))).toBe(false);
    await loadSilentPage();

    expect(app.claimSilentAnswer(detailsOf(OTHER_IDENTITY_ACCOUNT))).toBe(
      false,
    );
    expect(app.claimSilentAnswer(detailsOf(ACCOUNT))).toBe(true);
  });

  it("don't decide which account a question opens on where they are only details", async () => {
    await loadSilentPage();
    app.claimSilentAnswer(detailsOf(ACCOUNT));
    app = await loadPage();
    app.setHint(undefined);

    await app.selectAppAccount(ORIGIN, REDIRECT);

    expect(get(app.appAccountStore)).toBeUndefined();
  });
});
