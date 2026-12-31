import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import "fake-indexeddb/auto";
import { DelegationChain, ECDSAKeyIdentity } from "@icp-sdk/core/identity";
import { Principal } from "@icp-sdk/core/principal";
import type { Writable } from "svelte/store";

const CANISTER_ID_TEXT = "rwlgt-iiaaa-aaaaa-aaaaa-cai";
const ORIGIN = "https://app.example.com";

vi.mock("$lib/globals", async () => {
  const { Principal } = await import("@icp-sdk/core/principal");
  return {
    agentOptions: {},
    canisterId: Principal.fromText("rwlgt-iiaaa-aaaaa-aaaaa-cai"),
    backendCanisterConfig: { openid_configs: [] },
    frontendCanisterConfig: { related_origins: [], dev_csp: [] },
  };
});
vi.mock("$lib/utils/validateDerivationOrigin", () => ({
  validateDerivationOrigin: vi.fn(() => Promise.resolve({ result: "valid" })),
}));

const checkSession = vi.fn(() => Promise.resolve(true));
vi.mock("@icp-sdk/core/agent", async () => {
  const actual = await vi.importActual<typeof import("@icp-sdk/core/agent")>(
    "@icp-sdk/core/agent",
  );
  return {
    ...actual,
    HttpAgent: { ...actual.HttpAgent, createSync: () => ({}) },
    Actor: {
      ...actual.Actor,
      createActor: () => ({ check_session: checkSession }),
    },
  };
});
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/stores/browser-key.store", async (importOriginal) => ({
  ...(await importOriginal<typeof import("$lib/stores/browser-key.store")>()),
  withBrowserProof: (
    _identityNumber: bigint,
    _sessionKey: Uint8Array,
    _description: unknown,
    signIn: (proof: unknown) => Promise<unknown>,
  ) =>
    signIn({
      publicKey: new Uint8Array(),
      nextPublicKey: new Uint8Array(),
      signature: new Uint8Array(),
      nextSignature: new Uint8Array(),
      accept: () => Promise.resolve(),
    }),
}));
/** What the notification check answers, call by call, and what it does as it answers. */
const notificationCheck = vi.hoisted(() => {
  const state: {
    outcomes: ("done" | "asked" | "identity-changed")[];
    onIdentityChanged: () => void;
    /** Whether each check was told the sign-in came from an installed web app. */
    isInstalledAppByCheck: boolean[];
  } = { outcomes: [], onIdentityChanged: () => {}, isInstalledAppByCheck: [] };
  return state;
});
vi.mock("$lib/stores/channelHandlers/notificationRepair", () => ({
  repairNotificationPath: ({ isInstalledApp }: { isInstalledApp: boolean }) => {
    notificationCheck.isInstalledAppByCheck.push(isInstalledApp);
    const outcome = notificationCheck.outcomes.shift() ?? "done";
    if (outcome === "identity-changed") {
      notificationCheck.onIdentityChanged();
    }
    return Promise.resolve(outcome);
  },
}));
vi.mock("$lib/stores/channelHandlers/describeBrowser", () => ({
  describeBrowser: () => Promise.resolve("a browser"),
}));

const setRequestContext = vi.fn();
vi.mock("$lib/stores/authorization.store", async () => {
  const { writable } = await import("svelte/store");
  return {
    authorizationStore: {
      setRequestContext: (...args: unknown[]) => setRequestContext(...args),
    },
    authorizedStore: writable<unknown>(undefined),
    authorizationPromptStore: writable<{ prompt?: string; hint?: string }>({}),
  };
});

import {
  asBrowserKeyError,
  handleSessionDelegationRequest,
} from "./sessionDelegation";
import { StaleBrowserKeyError } from "$lib/stores/browser-key.store";
import { CanisterError, waitForStore } from "$lib/utils/utils";
import { receiveQuestion } from "$lib/stores/signInQuestions.store";
import {
  appAccountsForOrigin,
  appSessionsForOrigin,
  rememberAppAccount,
  purgeAppSessions,
  storeAppSession,
} from "$lib/stores/app-session.store";
import { INTERACTION_REQUIRED_ERROR_CODE } from "$lib/utils/transport/utils";

/** An actor answering for the canister as one identity, with a session chain of its
 *  own: `rootKey` is the public key of every chain built on it. Each session request is
 *  pushed to `prepared`, and `firstLifetimeMs` is how long the first one is valid for. */
const sessionActor = async (
  prepared: Record<string, unknown>[],
  firstLifetimeMs = 60 * 60 * 1000,
) => {
  const sessionKey = await ECDSAKeyIdentity.generate({ extractable: true });
  const expiration = BigInt(Date.now() + 60 * 60 * 1000) * BigInt(1_000_000);
  const chain = await DelegationChain.create(
    sessionKey,
    sessionKey.getPublicKey(),
    new Date(Number(expiration / BigInt(1_000_000))),
  );
  const signed = chain.delegations[0];
  const actor = {
    prepare_account_session: (request: Record<string, unknown>) => (
      prepared.push(request),
      Promise.resolve({
        Ok: {
          user_key: new Uint8Array(chain.publicKey),
          expiration:
            prepared.length === 1
              ? BigInt(Date.now() + firstLifetimeMs) * BigInt(1_000_000)
              : expiration,
          session_id: BigInt(1_000),
          account_principal: Principal.fromText("2vxsx-fae"),
          browser_id: BigInt(1),
        },
      })
    ),
    get_account_session: () =>
      Promise.resolve({
        Ok: {
          signed_delegation: {
            delegation: {
              pubkey: new Uint8Array(signed.delegation.pubkey),
              expiration: signed.delegation.expiration,
              targets: [],
            },
            signature: new Uint8Array(signed.signature),
          },
        },
      }),
  };
  return { actor, rootKey: new Uint8Array(chain.publicKey) };
};

/** Drives one ceremony to the point where the session it created is either kept or
 *  discarded, which is the whole of what `resumable` decides. `firstLifetimeMs` is how
 *  long the first session created is valid for, and `isAnsweredByRedirect` whether the
 *  app's request came over a redirect. */
const runCeremony = async (
  resumable?: boolean,
  extraParams: Record<string, unknown> = {},
  whileRunning?: () => Promise<void>,
  authorized?: bigint,
  firstLifetimeMs = 60 * 60 * 1000,
  isAnsweredByRedirect = false,
) => {
  const { authorizationPromptStore, authorizedStore } =
    await import("$lib/stores/authorization.store");
  authorizationPromptStore.set(resumable === undefined ? {} : { resumable });

  const identityNumber = BigInt(10_000);
  const prepared: Record<string, unknown>[] = [];
  const { actor } = await sessionActor(prepared, firstLifetimeMs);
  const { authenticationStore } =
    await import("$lib/stores/authentication.store");
  // Both stores are mocked as plain writables above; only their real types are in
  // scope here, and neither is writable or shaped like what the handler reads.
  (authenticationStore as unknown as Writable<unknown>).set({
    identityNumber,
    // An identity number stands in for the `identity` of its sign-in.
    identity: identityNumber,
    actor,
    authMethod: { passkey: { credentialId: new Uint8Array() } },
  });
  (authorizedStore as unknown as Writable<unknown>).set({
    identity: identityNumber,
    accountNumberPromise: Promise.resolve(undefined),
    accessLevel: "full-access",
    maxTimeToLive: authorized,
  });

  const { channel, sent } = channelWith();
  const pending = handleSessionDelegationRequest(
    { ...channel, isAnsweredByRedirect },
    vi.fn(),
  )({
    jsonrpc: "2.0",
    id: 1,
    method: "ii_session_delegation",
    params: { sessionPublicKey: await appKey(), ...extraParams },
  });
  if (whileRunning !== undefined) {
    await whileRunning();
  }
  await pending;
  return { sent, prepared };
};

const channelWith = () => {
  const sent: unknown[] = [];
  return {
    channel: {
      origin: ORIGIN,
      closed: false,
      resumeToken: "token",
      isAnsweredByRedirect: false,
      addEventListener: () => () => {},
      send: (response: unknown) => {
        sent.push(response);
        return Promise.resolve();
      },
      close: async () => {},
    },
    sent,
  };
};

const storedSession = async (identityNumber: bigint) => {
  const key = await ECDSAKeyIdentity.generate({ extractable: false });
  const root = await ECDSAKeyIdentity.generate({ extractable: true });
  const chain = await DelegationChain.create(
    root,
    key.getPublicKey(),
    new Date(Date.now() + 60 * 60 * 1000),
  );
  await rememberAppAccount(
    { identityNumber, origin: ORIGIN },
    { accountPrincipal: "2vxsx-fae" },
  );
  await storeAppSession(
    { identityNumber, origin: ORIGIN },
    {
      keyPair: key.getKeyPair(),
      chainJson: JSON.stringify(chain.toJSON()),
      expiresAtMillis: Date.now() + 60 * 60 * 1000,
      sessionId: BigInt(1_000),
      accessLevel: "full-access" as const,
    },
  );
};

const appKey = async () => {
  const identity = await ECDSAKeyIdentity.generate({ extractable: true });
  const der = new Uint8Array(identity.getPublicKey().toDer());
  return btoa(String.fromCharCode(...der));
};

describe("ii_session_delegation", () => {
  beforeEach(async () => {
    setRequestContext.mockClear();
    await purgeAppSessions(BigInt(10_000));
    await purgeAppSessions(BigInt(10_001));
  });

  it("ignores a request for another method", async () => {
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "icrc34_delegation",
    });

    expect(sent).toEqual([]);
    expect(onError).not.toHaveBeenCalled();
  });

  it("rejects params that carry no session key", async () => {
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: {},
    });

    expect(sent).toHaveLength(1);
    expect(sent[0]).toMatchObject({ id: 1, error: { code: -32602 } });
    expect(onError).toHaveBeenCalledWith("invalid-request");
  });

  /// A duration `BigInt` cannot read throws out of `safeParse`, which sits above the
  /// handler's `try`, so the app would be told nothing at all. The rest `BigInt` reads
  /// happily as something else: `""` and `" "` are `0n`, `"+1"` is `1n`, `"0x10"` is
  /// `16n`, and the nat64 bounds reject none of them — so the canister would clamp a
  /// number the app never meant to send.
  it.each(["not a number", "", " ", "+1", "0x10", "-1"])(
    "rejects %o as a duration",
    async (maxTimeToLive) => {
      const { channel, sent } = channelWith();
      const onError = vi.fn();

      await handleSessionDelegationRequest(
        channel,
        onError,
      )({
        jsonrpc: "2.0",
        id: 1,
        method: "ii_session_delegation",
        params: {
          sessionPublicKey: btoa("an app key"),
          maxTimeToLive,
        },
      });

      expect(sent).toHaveLength(1);
      expect(sent[0]).toMatchObject({ id: 1, error: { code: -32602 } });
      expect(onError).toHaveBeenCalledWith("invalid-request");
    },
  );

  it("answers a malformed silent request without rendering anything", async () => {
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    authorizationPromptStore.set({ prompt: "none" });
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: {},
    });

    expect(sent).toHaveLength(1);
    expect(sent[0]).toMatchObject({ id: 1, error: { code: -32602 } });
    expect(onError).not.toHaveBeenCalled();
  });

  it("re-issues from a held session when silence is asked for", async () => {
    await storedSession(BigInt(10_000));
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    authorizationPromptStore.set({ prompt: "none" });
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(onError).not.toHaveBeenCalled();
    expect(setRequestContext).not.toHaveBeenCalled();
    expect(sent).toHaveLength(1);
    const result = (sent[0] as { result: Record<string, unknown> }).result;
    // The chain is the whole answer: nothing else travels with it, and nothing has to be
    // attached to the calls the app makes with it.
    expect(Object.keys(result).sort()).toEqual([
      "publicKey",
      "signerDelegation",
    ]);
  });

  it("restricts the session chain to the II canister", async () => {
    await storedSession(BigInt(10_000));
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    authorizationPromptStore.set({ prompt: "none" });
    const { channel, sent } = channelWith();

    await handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    const result = (
      sent[0] as {
        result: { signerDelegation: { delegation: { targets?: string[] } }[] };
      }
    ).result;
    const targets = result.signerDelegation
      .map((signed) => signed.delegation.targets)
      .filter((value): value is string[] => value !== undefined);
    expect(targets).toEqual([[CANISTER_ID_TEXT]]);
  });

  it("answers a silent request it cannot satisfy without rendering", async () => {
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    authorizationPromptStore.set({ prompt: "none" });
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(setRequestContext).not.toHaveBeenCalled();
    expect(onError).not.toHaveBeenCalled();
    expect(sent[0]).toMatchObject({
      error: { code: 3002, data: { reason: "login_required" } },
    });
    authorizationPromptStore.set({});
  });
});

describe("a session the canister no longer holds", () => {
  const promptStore = async () =>
    (await import("$lib/stores/authorization.store")).authorizationPromptStore;

  beforeEach(async () => {
    checkSession.mockClear();
    checkSession.mockResolvedValue(true);
    await purgeAppSessions(BigInt(10_000));
    await purgeAppSessions(BigInt(10_001));
    (await promptStore()).set({});
  });

  it("denies a silent request when the canister no longer holds the session", async () => {
    checkSession.mockResolvedValueOnce(false);
    await storedSession(BigInt(10_000));
    const { channel, sent } = channelWith();
    (await promptStore()).set({ prompt: "none" });

    await handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(sent).toHaveLength(1);
    expect(sent[0]).toMatchObject({
      error: { code: INTERACTION_REQUIRED_ERROR_CODE },
    });
  });

  /// `check_session` is a query, so its reply is uncertified: anyone able to answer it
  /// can say no. Deleting on that would let a wrong no destroy a working session's key,
  /// which is an attacker-triggerable loss rather than a flake. The record stays, and a
  /// later attempt asks again.
  it("keeps the record, because a query reply is not proof", async () => {
    checkSession.mockResolvedValueOnce(false);
    await storedSession(BigInt(10_000));
    const { channel } = channelWith();
    (await promptStore()).set({ prompt: "none" });

    await handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(await appSessionsForOrigin(ORIGIN)).toHaveLength(1);
  });

  /// Two records, one of them ended from another browser. Counting the records rather
  /// than the live sessions made that an ambiguity and refused a request there was only
  /// one answer to.
  it("serves the one live session beside a record that was revoked elsewhere", async () => {
    await storedSession(BigInt(10_000));
    await storedSession(BigInt(10_001));
    // `appSessionsForOrigin` lists them in key order, so the first is 10_000's.
    checkSession.mockResolvedValueOnce(false).mockResolvedValueOnce(true);
    (await promptStore()).set({ prompt: "none" });

    const { channel, sent } = channelWith();
    await handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(sent[0]).toMatchObject({ result: {} });
  });

  /// The denial is a skip, not a verdict: the very next request finds the record still
  /// there and can succeed on it.
  it("serves the same record once the canister answers again", async () => {
    checkSession.mockResolvedValueOnce(false);
    await storedSession(BigInt(10_000));
    (await promptStore()).set({ prompt: "none" });
    const request = {
      jsonrpc: "2.0" as const,
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    };

    const denied = channelWith();
    await handleSessionDelegationRequest(denied.channel, vi.fn())(request);

    checkSession.mockResolvedValueOnce(true);
    const served = channelWith();
    await handleSessionDelegationRequest(served.channel, vi.fn())(request);

    expect(denied.sent[0]).toMatchObject({
      error: { code: INTERACTION_REQUIRED_ERROR_CODE },
    });
    expect(served.sent[0]).toMatchObject({ result: {} });
  });
});

describe("who a silent sign-in was for", () => {
  it.each([
    { transport: "redirect", isAnsweredByRedirect: true },
    { transport: "window", isAnsweredByRedirect: false },
  ])(
    "is remembered with the $transport transport it was sent over",
    async ({ isAnsweredByRedirect }) => {
      sessionStorage.clear();
      await purgeAppSessions(BigInt(10_000));
      await purgeAppSessions(BigInt(10_001));
      await storedSession(BigInt(10_000));
      const { authorizationPromptStore } =
        await import("$lib/stores/authorization.store");
      authorizationPromptStore.set({ prompt: "none" });
      const { channel, sent } = channelWith();

      await handleSessionDelegationRequest(
        { ...channel, isAnsweredByRedirect },
        vi.fn(),
      )({
        jsonrpc: "2.0",
        id: 1,
        method: "ii_session_delegation",
        params: { sessionPublicKey: await appKey() },
      });

      expect(sent[0]).toMatchObject({ result: {} });
      const storedAnswers: unknown = JSON.parse(
        sessionStorage.getItem("ii-signed-in-accounts") ?? "[]",
      );
      expect(storedAnswers).toEqual([
        expect.objectContaining({
          effectiveOrigin: ORIGIN,
          identityNumber: "10000",
          isAnsweredByRedirect,
        }),
      ]);
      authorizationPromptStore.set({});
    },
  );
});

describe("silent requests never paint", () => {
  const promptStore = async () =>
    (await import("$lib/stores/authorization.store")).authorizationPromptStore;

  it("answers rather than surfacing an unverified origin", async () => {
    const { validateDerivationOrigin } =
      await import("$lib/utils/validateDerivationOrigin");
    vi.mocked(validateDerivationOrigin).mockResolvedValueOnce({
      result: "invalid",
      message: "nope",
    });
    (await promptStore()).set({ prompt: "none" });
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });

    expect(onError).not.toHaveBeenCalled();
    expect(sent[0]).toMatchObject({ error: { code: 3002 } });
    (await promptStore()).set({});
  });

  it("runs a ceremony for prompt=login even when a session is held", async () => {
    await storedSession(BigInt(10_000));
    (await promptStore()).set({ prompt: "login" });
    const { channel } = channelWith();

    const handled = handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });
    await Promise.race([
      handled,
      new Promise((resolve) => setTimeout(resolve, 50)),
    ]);

    expect(setRequestContext).toHaveBeenCalled();
    (await promptStore()).set({});
  });
});

describe("recovering from a revoked session", () => {
  it("does not answer from a held record once the ceremony path is taken", async () => {
    await storedSession(BigInt(10_000));
    await storedSession(BigInt(10_001));
    const { channel } = channelWith();

    const handled = handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });
    await Promise.race([
      handled,
      new Promise((resolve) => setTimeout(resolve, 50)),
    ]);

    expect(setRequestContext).toHaveBeenCalled();
  });
});

// Ordered last: each leaves a ceremony pending, which holds the shared authorization queue.
describe("requests that fall through to a ceremony", () => {
  it("asks for a ceremony when more than one identity holds a session", async () => {
    await storedSession(BigInt(10_000));
    await storedSession(BigInt(10_001));
    const { channel } = channelWith();

    const handled = handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });
    await Promise.race([
      handled,
      new Promise((resolve) => setTimeout(resolve, 50)),
    ]);

    expect(setRequestContext).toHaveBeenCalledWith(ORIGIN, undefined);
  });

  it("runs the ceremony when silence was not asked for", async () => {
    await storedSession(BigInt(10_000));
    const { authorizationPromptStore } =
      await import("$lib/stores/authorization.store");
    authorizationPromptStore.set({});
    const { channel, sent } = channelWith();

    const handled = handleSessionDelegationRequest(
      channel,
      vi.fn(),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey() },
    });
    await Promise.race([
      handled,
      new Promise((resolve) => setTimeout(resolve, 50)),
    ]);

    // A held session is not handed back: the ceremony starts and nothing is answered from
    // local state, because silence is something an app has to ask for.
    expect(setRequestContext).toHaveBeenCalled();
    expect(sent).toEqual([]);
  });
});

describe("keeping a session for later", () => {
  beforeEach(async () => {
    await purgeAppSessions(BigInt(10_000));
    await purgeAppSessions(BigInt(10_001));
  });

  // Earlier tests in this file start a handler and only race it against a
  // timeout, so one can still be waiting on the auth stores when a later
  // fixture sets them — and then it prepares a session of its own. The TTL this
  // ceremony asks for is what picks its request out of the ones captured.
  const ourRequest = (
    prepared: Record<string, unknown>[],
    validForNs: bigint,
  ): Record<string, unknown> => {
    const found = prepared.find(
      (request) =>
        Array.isArray(request.valid_for) && request.valid_for[0] === validForNs,
    );
    expect(found, "this ceremony's prepare_account_session call").toBeDefined();
    return found as Record<string, unknown>;
  };

  /// The picker can be shown before the app's request is known, when a consent request
  /// opened the sign-in, and then offers the full 30 days.
  it("never asks for longer than the app requested, whatever was picked", async () => {
    const { sent, prepared } = await runCeremony(
      true,
      { maxTimeToLive: "3300000000000" },
      undefined,
      BigInt(30 * 24 * 3_600) * BigInt(1_000_000_000),
    );

    expect(sent).toHaveLength(1);
    ourRequest(prepared, BigInt(3_300_000_000_000));
  });

  it("carries the app's idle bound to the canister", async () => {
    const { sent, prepared } = await runCeremony(true, {
      maxTimeToLive: "3600000000000",
      maxTimeToIdle: "600000000000",
    });

    expect(sent).toHaveLength(1);
    expect(ourRequest(prepared, BigInt(3_600_000_000_000)).max_idle).toEqual([
      BigInt(600_000_000_000),
    ]);
  });

  it("leaves the bound to the canister when the app names none", async () => {
    // Absent rather than a number this frontend picked: the default belongs to
    // the canister, and sending one here would override it.
    const { prepared } = await runCeremony(true, {
      maxTimeToLive: "7200000000000",
    });

    expect(ourRequest(prepared, BigInt(7_200_000_000_000)).max_idle).toEqual(
      [],
    );
  });

  /// What the ceremony sends and what it keeps, neither of which the tests around this
  /// one reach: they locate the request by its TTL and then read only `max_idle`, and
  /// they check that a record exists without looking at what is in it.
  ///
  /// `session_id` earns its own assertion because nothing downstream would catch a wrong
  /// one here: `get_account_session` names the session by that id, so a record holding
  /// the wrong one is a session that cannot be resumed, and every other test in this
  /// file would still pass.
  it("asks for this identity at this origin, and keeps the session it is given", async () => {
    const { sent, prepared } = await runCeremony(true, {
      maxTimeToLive: "5400000000000",
    });

    expect(sent).toHaveLength(1);
    expect(ourRequest(prepared, BigInt(5_400_000_000_000))).toMatchObject({
      identity_number: BigInt(10_000),
      origin: ORIGIN,
      // The default account, which the consent resolved to no account number.
      account_number: [],
    });
    await expect(appSessionsForOrigin(ORIGIN)).resolves.toMatchObject([
      { identityNumber: BigInt(10_000), record: { sessionId: BigInt(1_000) } },
    ]);
  });

  it("keeps a session the app asked to be resumable", async () => {
    const { sent } = await runCeremony(true);

    expect(sent).toHaveLength(1);
    await expect(appSessionsForOrigin(ORIGIN)).resolves.toHaveLength(1);
  });

  it("answers without keeping a session the app did not ask to be resumable", async () => {
    const { sent } = await runCeremony();

    // The app is served either way: what `resumable` decides is only whether this
    // browser can answer the next request without another ceremony.
    expect(sent).toHaveLength(1);
    await expect(appSessionsForOrigin(ORIGIN)).resolves.toEqual([]);
  });

  it("remembers the account even when the session is not kept", async () => {
    await runCeremony();

    await expect(appAccountsForOrigin(ORIGIN)).resolves.toMatchObject([
      { record: { accountPrincipal: "2vxsx-fae" } },
    ]);
  });
});

describe("an installed web app signing in", () => {
  beforeEach(async () => {
    await purgeAppSessions(BigInt(10_000));
    notificationCheck.isInstalledAppByCheck = [];
  });

  it("tells the notification check the sign-in came from an installed web app", async () => {
    await runCeremony(true, { installedApp: true });

    expect(notificationCheck.isInstalledAppByCheck).toEqual([true]);
  });

  it("tells the notification check nothing came from an installed web app where the app does not say", async () => {
    await runCeremony(true);

    expect(notificationCheck.isInstalledAppByCheck).toEqual([false]);
  });

  it("rejects an installedApp that is not a boolean", async () => {
    const { channel, sent } = channelWith();
    const onError = vi.fn();

    await handleSessionDelegationRequest(
      channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii_session_delegation",
      params: { sessionPublicKey: await appKey(), installedApp: "yes" },
    });

    expect(sent).toHaveLength(1);
    expect(sent[0]).toMatchObject({ id: 1, error: { code: -32602 } });
    expect(onError).toHaveBeenCalledWith("invalid-request");
  });
});

describe("an identity change while notifications are checked", () => {
  beforeEach(async () => {
    await purgeAppSessions(BigInt(10_000));
    await purgeAppSessions(BigInt(10_001));
  });
  afterEach(() => {
    notificationCheck.outcomes = [];
    notificationCheck.onIdentityChanged = () => {};
  });

  it("answers the app with a session minted for the identity the user authorizes next", async () => {
    const { authorizedStore } = await import("$lib/stores/authorization.store");
    const { authenticationStore } =
      await import("$lib/stores/authentication.store");
    const preparedForSecond: Record<string, unknown>[] = [];
    const second = await sessionActor(preparedForSecond);
    notificationCheck.outcomes = ["identity-changed", "done"];
    // The user switches to another identity and authorizes again while the check runs.
    notificationCheck.onIdentityChanged = () => {
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber: BigInt(10_001),
        identity: BigInt(10_001),
        actor: second.actor,
        authMethod: { passkey: { credentialId: new Uint8Array() } },
      });
      (authorizedStore as unknown as Writable<unknown>).set({
        identity: BigInt(10_001),
        accountNumberPromise: Promise.resolve(undefined),
        accessLevel: "full-access",
        maxTimeToLive: undefined,
      });
    };

    const { sent, prepared } = await runCeremony(true);

    expect(prepared).toHaveLength(1);
    expect(preparedForSecond).toHaveLength(1);
    expect(sent).toHaveLength(1);
    expect(
      (sent[0] as { result: { publicKey: string } }).result.publicKey,
    ).toBe(btoa(String.fromCharCode(...second.rootKey)));
  });

  it("keeps only the session it answers with, for the identity switched to", async () => {
    const { authorizedStore } = await import("$lib/stores/authorization.store");
    const { authenticationStore } =
      await import("$lib/stores/authentication.store");
    notificationCheck.outcomes = ["identity-changed", "done"];
    // The user switches to another identity and authorizes again while the check runs.
    notificationCheck.onIdentityChanged = () => {
      const signedIn = authenticationStore as unknown as Writable<{
        identityNumber: bigint;
      }>;
      signedIn.update((current) => ({
        ...current,
        identityNumber: BigInt(10_001),
        identity: BigInt(10_001),
      }));
      (authorizedStore as unknown as Writable<unknown>).set({
        identity: BigInt(10_001),
        accountNumberPromise: Promise.resolve(undefined),
        accessLevel: "full-access",
        maxTimeToLive: undefined,
      });
    };

    await runCeremony(true);

    await expect(appSessionsForOrigin(ORIGIN)).resolves.toMatchObject([
      { identityNumber: BigInt(10_001) },
    ]);
  });
});

describe("a session created before the allow screen", () => {
  beforeEach(async () => {
    await purgeAppSessions(BigInt(10_000));
  });
  afterEach(() => {
    notificationCheck.outcomes = [];
  });

  it("is created again once when the screen left it less than a minute", async () => {
    notificationCheck.outcomes = ["done"];

    const { sent, prepared } = await runCeremony(
      true,
      {},
      undefined,
      undefined,
      30_000,
    );

    expect(prepared).toHaveLength(2);
    expect(sent).toHaveLength(1);
  });

  it("is created again once when the canister ended it while the screen was open", async () => {
    notificationCheck.outcomes = ["asked"];
    checkSession.mockResolvedValueOnce(false);

    const { sent, prepared } = await runCeremony(true);

    expect(prepared).toHaveLength(2);
    expect(sent).toHaveLength(1);
  });

  it("is handed over when it is still live after the screen", async () => {
    notificationCheck.outcomes = ["asked"];
    checkSession.mockResolvedValueOnce(true);

    const { sent, prepared } = await runCeremony(true);

    expect(prepared).toHaveLength(1);
    expect(sent).toHaveLength(1);
  });
});

describe("asBrowserKeyError", () => {
  it("names a retired browser key so the key store can promote its successor", () => {
    const stale = asBrowserKeyError(
      new CanisterError({ StaleBrowserKey: null }),
    );

    expect(stale).toBeInstanceOf(StaleBrowserKeyError);
  });

  it("leaves every other canister error alone", () => {
    const other = new CanisterError({ NoSuchAccount: null });

    expect(asBrowserKeyError(other)).toBe(other);
  });

  it("leaves a transport failure alone", () => {
    const network = new Error("network");

    expect(asBrowserKeyError(network)).toBe(network);
  });
});

describe("an identity switched while a question holds the sign-in", () => {
  it("mints for the identity the user switched to, not the one they left", async () => {
    const { authorizedStore } = await import("$lib/stores/authorization.store");
    const { authenticationStore } =
      await import("$lib/stores/authentication.store");
    const question = receiveQuestion("attributes");
    await question.waitForTurn();

    const { prepared } = await runCeremony(undefined, {}, async () => {
      // The same actor, so its calls are still the ones read below.
      (authenticationStore as unknown as Writable<object>).update(
        (authenticated) => ({
          ...authenticated,
          identityNumber: BigInt(10_001),
          identity: BigInt(10_001),
        }),
      );
      (authorizedStore as unknown as Writable<unknown>).set({
        identity: BigInt(10_001),
        accountNumberPromise: Promise.resolve(BigInt(7)),
        accessLevel: "full-access",
      });
      void question.settle(await waitForStore(authorizedStore));
    });

    expect(prepared).toHaveLength(1);
    expect(prepared[0].identity_number).toBe(BigInt(10_001));
    expect(prepared[0].account_number).toEqual([BigInt(7)]);
  });
});

describe("who a sign-in with screens was for", () => {
  afterEach(() => {
    vi.restoreAllMocks();
  });

  it.each([
    {
      outcome: "sent over a redirect",
      isKept: true,
      isAnsweredByRedirect: true,
    },
    {
      outcome: "sent to the window of the app",
      isKept: true,
      isAnsweredByRedirect: false,
    },
    {
      outcome: "not sent because its session can't be kept",
      isKept: false,
      isAnsweredByRedirect: true,
    },
  ])(
    "is remembered where the sign-in is $outcome: $isKept",
    async ({ isKept, isAnsweredByRedirect }) => {
      sessionStorage.clear();
      const putRecord = IDBObjectStore.prototype.put;
      vi.spyOn(IDBObjectStore.prototype, "put").mockImplementation(function (
        this: IDBObjectStore,
        value: unknown,
        key?: IDBValidKey,
      ) {
        if (!isKept && this.name === "sessions") {
          throw new DOMException("full", "QuotaExceededError");
        }
        return putRecord.call(this, value, key);
      });

      const { sent } = await runCeremony(
        true,
        {},
        undefined,
        undefined,
        undefined,
        isAnsweredByRedirect,
      );

      expect(sent).toHaveLength(isKept ? 1 : 0);
      const storedAnswers: unknown = JSON.parse(
        sessionStorage.getItem("ii-signed-in-accounts") ?? "[]",
      );
      expect(storedAnswers).toEqual(
        isKept
          ? [
              expect.objectContaining({
                effectiveOrigin: ORIGIN,
                identityNumber: "10000",
                isAnsweredByRedirect,
              }),
            ]
          : [],
      );
    },
  );
});
