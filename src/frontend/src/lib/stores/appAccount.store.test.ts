import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import "fake-indexeddb/auto";
import { get } from "svelte/store";

const ORIGIN = "https://app.example.com";
const OTHER_ORIGIN = "https://other.example.com";
const HINT = "rwlgt-iiaaa-aaaaa-aaaaa-cai";
const OTHER_PRINCIPAL = "2vxsx-fae";
const KNOWN_IDENTITY = BigInt(10_000);
const LAST_USED_IDENTITY = BigInt(10_001);
const FORGOTTEN_IDENTITY = BigInt(10_002);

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
  const { authorizationPromptStore } =
    await import("$lib/stores/authorization.store");
  const { purgeAppSessions, rememberAppAccount } =
    await import("$lib/stores/app-session.store");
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
    setHint: (hint: string | undefined, isOneClick = false) =>
      authorizationPromptStore.set({ hint, isOneClick }),
    rememberAppAccount,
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

    await app.selectAppAccount(ORIGIN, false);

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

    await app.selectAppAccount(ORIGIN, false);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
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

      await app.selectAppAccount(ORIGIN, false);

      expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
      expect(get(app.appAccountStore)).toBeUndefined();
      expect(get(app.isIdentitySwitchableStore)).toBe(true);
    },
  );

  it("keeps the identity the user picked when another request arrives", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN, false);
    app.lastUsedIdentitiesStore.selectIdentity(LAST_USED_IDENTITY);

    await app.selectAppAccount(ORIGIN, false);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
  });

  it.each([
    { name: "is gone", accountNumbers: [undefined, 8], isKept: false },
    { name: "still exists", accountNumbers: [undefined, 7], isKept: true },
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
      await app.selectAppAccount(ORIGIN, false);

      app.forgetMissingAppAccount(
        KNOWN_IDENTITY,
        accountNumbers.map((accountNumber) => ({
          name: [],
          origin: ORIGIN,
          account_number:
            accountNumber === undefined ? [] : [BigInt(accountNumber)],
          last_used: [],
        })),
      );

      expect(get(app.appAccountStore)).toEqual(isKept ? account : undefined);
    },
  );

  it("leaves the user a choice of identity only while a sign-in is on its way", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT);
    await app.selectAppAccount(ORIGIN, false);
    expect(get(app.isIdentitySwitchableStore)).toBe(false);

    app.receiveSignIn();

    expect(get(app.isIdentitySwitchableStore)).toBe(true);
  });

  it("selects nothing for a 1-click sign-in", async () => {
    await app.rememberAppAccount(
      { identityNumber: KNOWN_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );
    app.setHint(HINT, true);

    await app.selectAppAccount(ORIGIN, true);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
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
    app.rememberSignedInAccount(ORIGIN, ACCOUNT);
    app = await loadPage();
    app.setHint(nextHint);
  };

  it.each([
    { name: "the same hint", hint: OTHER_PRINCIPAL },
    { name: "no hint", hint: undefined },
  ])("selects the account signed in with for $name", async ({ hint }) => {
    await signInThenLoadPage(hint, hint);

    await app.selectAppAccount(ORIGIN, true);

    expect(app.selectedIdentityNumber()).toBe(KNOWN_IDENTITY);
    expect(get(app.appAccountStore)).toEqual(ACCOUNT);
    expect(get(app.isIdentitySwitchableStore)).toBe(false);
  });

  it("selects the account of the last sign-in", async () => {
    app.rememberSignedInAccount(ORIGIN, {
      identityNumber: LAST_USED_IDENTITY,
      accountNumber: undefined,
    });
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, true);

    expect(get(app.appAccountStore)).toEqual(ACCOUNT);
  });

  it("follows the hint instead where it changed since the sign-in", async () => {
    await signInThenLoadPage(undefined, HINT);
    await app.rememberAppAccount(
      { identityNumber: LAST_USED_IDENTITY, origin: ORIGIN },
      { accountPrincipal: HINT },
    );

    await app.selectAppAccount(ORIGIN, true);

    expect(get(app.appAccountStore)?.identityNumber).toBe(LAST_USED_IDENTITY);
  });

  it.each([
    { name: "after ten minutes", ageMs: 10 * 60_000, isRemembered: false },
    { name: "until then", ageMs: 10 * 60_000 - 1, isRemembered: true },
  ])(
    "remembers the sign-in $name: $isRemembered",
    async ({ ageMs, isRemembered }) => {
      vi.useFakeTimers({ toFake: ["Date"] });
      await signInThenLoadPage(undefined, undefined);
      vi.setSystemTime(Date.now() + ageMs);

      await app.selectAppAccount(ORIGIN, true);

      expect(get(app.appAccountStore) !== undefined).toBe(isRemembered);
    },
  );

  it("forgets the sign-in before where the browser can't store another one", async () => {
    app.rememberSignedInAccount(ORIGIN, {
      identityNumber: LAST_USED_IDENTITY,
      accountNumber: undefined,
    });
    vi.spyOn(Storage.prototype, "setItem").mockImplementationOnce(() => {
      throw new DOMException("full", "QuotaExceededError");
    });
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, true);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("opens on the identity used last where the browser refuses its storage", async () => {
    await signInThenLoadPage(undefined, undefined);
    vi.spyOn(Storage.prototype, "getItem").mockImplementationOnce(() => {
      throw new DOMException("denied", "SecurityError");
    });

    await app.selectAppAccount(ORIGIN, true);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
  });

  it("does not tell another app about the sign-in", async () => {
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(OTHER_ORIGIN, true);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores the sign-in for a request that may not be about it", async () => {
    await signInThenLoadPage(undefined, undefined);

    await app.selectAppAccount(ORIGIN, false);

    expect(app.selectedIdentityNumber()).toBe(LAST_USED_IDENTITY);
    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores a sign-in of an identity removed from this browser", async () => {
    await signInThenLoadPage(undefined, undefined);
    app.lastUsedIdentitiesStore.removeIdentity(KNOWN_IDENTITY);

    await app.selectAppAccount(ORIGIN, true);

    expect(get(app.appAccountStore)).toBeUndefined();
  });

  it("ignores what it cannot read", async () => {
    sessionStorage.setItem("ii-signed-in-accounts", '{"broken":');

    await app.selectAppAccount(ORIGIN, true);

    expect(get(app.appAccountStore)).toBeUndefined();
  });
});
