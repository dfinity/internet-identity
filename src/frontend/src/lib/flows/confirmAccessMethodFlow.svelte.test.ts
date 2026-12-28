import { describe, it, expect, vi, beforeEach } from "vitest";

vi.mock("$app/environment", () => ({ browser: true }));

// Hand-rolled Svelte-store contract so vi.hoisted can construct it
// synchronously before the mock factory below runs.
const authStore = vi.hoisted(() => {
  let value: unknown = undefined;
  const subs = new Set<(v: unknown) => void>();
  return {
    subscribe: (fn: (v: unknown) => void) => {
      subs.add(fn);
      fn(value);
      return () => {
        subs.delete(fn);
      };
    },
    set: (v: unknown) => {
      value = v;
      subs.forEach((fn) => fn(value));
    },
  };
});

const createActor = vi.hoisted(() =>
  vi.fn<(agent: { identity: unknown }) => unknown>(),
);

vi.mock("@icp-sdk/core/agent", async (importOriginal) => {
  const original = await importOriginal<typeof import("@icp-sdk/core/agent")>();
  return {
    ...original,
    HttpAgent: {
      createSync: ({ identity }: { identity: unknown }) => ({
        identity,
        replaceIdentity(newIdentity: unknown) {
          this.identity = newIdentity;
        },
      }),
    },
    Actor: {
      ...original.Actor,
      createActor: (
        _idlFactory: unknown,
        { agent }: { agent: { identity: unknown } },
      ) => createActor(agent),
    },
  };
});

vi.mock("$lib/globals", () => ({
  agentOptions: {},
  canisterId: "rdmx6-jaaaa-aaaaa-aaadq-cai",
}));

vi.mock("$lib/stores/authentication.store", () => ({
  authenticatedStore: authStore,
  authenticationStore: authStore,
}));

import { ConfirmAccessMethodFlow } from "./confirmAccessMethodFlow.svelte";

/** Signs in as identity 1, whose calls are answered by `actor`. */
const signInWith = (actor: unknown) => {
  authStore.set({ identity: "identity 1", identityNumber: BigInt(1) });
  createActor.mockReturnValue(actor);
};

/** An hour from now, so a registration that expires then stays open for the whole test. */
const FAR_FUTURE_NS = BigInt(Date.now() + 3_600_000) * BigInt(1_000_000);

const makeActor = () => ({
  authn_method_registration_mode_exit: vi.fn(() =>
    Promise.resolve({ Ok: null }),
  ),
  authn_method_registration_mode_enter: vi.fn(() =>
    Promise.resolve({ Ok: { expiration: FAR_FUTURE_NS } }),
  ),
  // A device has joined, so the flow stops polling at its first read.
  identity_info: vi.fn(() =>
    Promise.resolve({
      Ok: {
        authn_method_registration: [
          { expiration: FAR_FUTURE_NS, session: ["session"] },
        ],
      },
    }),
  ),
});

describe("ConfirmAccessMethodFlow.enterRegistrationMode", () => {
  beforeEach(() => {
    signInWith(makeActor());
  });

  it("generates a fresh /pair#<id> link when called with no registrationId", async () => {
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    expect(flow.newDeviceLink).toBeDefined();
    expect(flow.newDeviceLink?.pathname).toBe("/pair");
    expect(flow.newDeviceLink?.hash).toMatch(/^#[0-9a-zA-Z]{5}$/);
  });

  it("does not generate a pairing link when called with an existing registrationId", async () => {
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode("abcde");

    expect(flow.newDeviceLink).toBeUndefined();
  });

  it("regenerates the pairing link on subsequent call with no arg", async () => {
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode("abcde");
    expect(flow.newDeviceLink).toBeUndefined();

    await flow.enterRegistrationMode();
    const firstHash = flow.newDeviceLink?.hash;
    expect(firstHash).toBeDefined();

    await flow.enterRegistrationMode();
    expect(flow.newDeviceLink).toBeDefined();
    expect(flow.newDeviceLink?.hash).not.toBe(firstHash);
  });
});

describe("ConfirmAccessMethodFlow.confirmDevice", () => {
  const passkey = (pubkeyByte: number) => ({
    authn_method: { PubKey: { pubkey: new Uint8Array([pubkeyByte]) } },
  });

  /**
   * An actor whose registration has a pending session while the identity has
   * `existingAuthnMethods`, then closes with `closedAuthnMethods`.
   */
  const makeConfirmingActor = (
    existingAuthnMethods: unknown[],
    closedAuthnMethods: unknown[],
  ) => {
    const identity_info = vi
      .fn()
      .mockResolvedValueOnce({
        Ok: {
          authn_methods: existingAuthnMethods,
          authn_method_registration: [
            { expiration: FAR_FUTURE_NS, session: ["session"] },
          ],
        },
      })
      .mockResolvedValueOnce({
        Ok: {
          authn_methods: existingAuthnMethods,
          authn_method_registration: [],
        },
      })
      .mockResolvedValueOnce({
        Ok: {
          authn_methods: closedAuthnMethods,
          authn_method_registration: [],
        },
      });
    return {
      ...makeActor(),
      authn_method_confirm: vi.fn(() => Promise.resolve({ Ok: null })),
      identity_info,
    };
  };

  it("completes when the closed registration added a passkey", async () => {
    signInWith(makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]));
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).resolves.toBe("confirmed");
  });

  it("fails when the registration closed without adding a passkey", async () => {
    signInWith(makeConfirmingActor([passkey(1)], [passkey(1)]));
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).rejects.toThrow(
      "Registration ended without adding a passkey",
    );
  });

  it("sends no confirmation when cancelled while reading the existing access methods", async () => {
    const actor = makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]);
    signInWith(actor);
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    const confirmation = flow.confirmDevice("123456");
    await flow.cancelRegistration();

    await expect(confirmation).resolves.toBe("cancelled");
    expect(actor.authn_method_confirm).not.toHaveBeenCalled();
  });

  it("reports cancellation, not the closed registration, when cancelled while confirming", async () => {
    const actor = {
      ...makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]),
      authn_method_confirm: vi.fn(() => {
        void flow.cancelRegistration();
        return Promise.resolve({ Err: { RegistrationModeOff: null } });
      }),
    };
    signInWith(actor);
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).resolves.toBe("cancelled");
  });

  it.each(["identity_info", "authn_method_confirm"])(
    "reports cancellation, not the failure, when %s fails after it was cancelled",
    async (method) => {
      const confirmingActor = makeConfirmingActor(
        [passkey(1)],
        [passkey(1), passkey(2)],
      );
      const actor = { ...confirmingActor };
      signInWith(actor);
      const flow = new ConfirmAccessMethodFlow();
      await flow.enterRegistrationMode();
      Object.assign(actor, {
        [method]: vi.fn(() => {
          void flow.cancelRegistration();
          return Promise.reject(new Error("Connection lost"));
        }),
      });

      await expect(flow.confirmDevice("123456")).resolves.toBe("cancelled");
    },
  );

  it("reports cancellation, not confirmation, when cancelled while waiting", async () => {
    const confirmingActor = makeConfirmingActor(
      [passkey(1)],
      [passkey(1), passkey(2)],
    );
    const actor = {
      ...confirmingActor,
      identity_info: vi.fn(() => {
        if (flow.view === "finishOnNewDevice") {
          void flow.cancelRegistration();
        }
        return confirmingActor.identity_info();
      }),
    };
    signInWith(actor);
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).resolves.toBe("cancelled");
  });

  it("fails when the registration closed because another passkey was replaced", async () => {
    signInWith(
      makeConfirmingActor([passkey(1), passkey(3)], [passkey(1), passkey(4)]),
    );
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).rejects.toThrow(
      "Registration ended without adding a passkey",
    );
  });
});

describe("ConfirmAccessMethodFlow registration closure", () => {
  /** An actor whose registration is open until `FAR_FUTURE_NS` but reads as closed. */
  const makeClosedRegistrationActor = () => ({
    ...makeActor(),
    identity_info: vi.fn(() =>
      Promise.resolve({ Ok: { authn_method_registration: [] } }),
    ),
  });

  it("fails when the registration closes before a new device joins", async () => {
    signInWith(makeClosedRegistrationActor());
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).rejects.toThrow(
      "Registration ended before a new device joined",
    );
  });

  it("fails when the registration expires before a new device joins", async () => {
    const actor = {
      ...makeClosedRegistrationActor(),
      authn_method_registration_mode_enter: vi.fn(() =>
        Promise.resolve({ Ok: { expiration: BigInt(0) } }),
      ),
    };
    signInWith(actor);

    await expect(
      new ConfirmAccessMethodFlow().enterRegistrationMode(),
    ).rejects.toThrow("Registration expired before a new device joined");
    expect(actor.authn_method_registration_mode_exit).toHaveBeenCalledTimes(2);
  });

  it("stops without failing when the registration is cancelled", async () => {
    const actor = {
      ...makeClosedRegistrationActor(),
      identity_info: vi.fn(() => {
        void flow.cancelRegistration();
        return Promise.resolve({ Ok: { authn_method_registration: [] } });
      }),
    };
    signInWith(actor);
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    expect(actor.identity_info).toHaveBeenCalledOnce();
  });

  it("opens no registration when cancelled while an earlier one is closed", async () => {
    const actor = {
      ...makeClosedRegistrationActor(),
      authn_method_registration_mode_exit: vi.fn(() => {
        void flow.cancelRegistration();
        return Promise.resolve({ Ok: null });
      }),
    };
    signInWith(actor);
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    expect(actor.authn_method_registration_mode_enter).not.toHaveBeenCalled();
  });

  it.each([
    "authn_method_registration_mode_exit",
    "authn_method_registration_mode_enter",
    "identity_info",
  ])(
    "stops without failing when %s fails after it was cancelled",
    async (method) => {
      const actor = {
        ...makeClosedRegistrationActor(),
        [method]: vi.fn().mockImplementationOnce(() => {
          void flow.cancelRegistration();
          return Promise.reject(new Error("Connection lost"));
        }),
      };
      signInWith(actor);
      const flow = new ConfirmAccessMethodFlow();

      await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    },
  );
});

describe("ConfirmAccessMethodFlow with a registration that opens late", () => {
  /**
   * A canister that holds one registration per identity, and refuses a call signed by
   * another identity than the one it is for. The first call that opens a registration
   * reaches it late, or gets its response late: once `releaseFirstEntry` is called.
   */
  const makeCanister = (late: "call" | "response") => {
    const registrationIds = new Map<bigint, string>();
    let releaseFirstEntry = (): void => undefined;
    let firstEntryRelease: Promise<void> | undefined = new Promise(
      (resolve) => {
        releaseFirstEntry = resolve;
      },
    );
    const enter = vi.fn(async (identityNumber: bigint, [id]: [string]) => {
      const release = firstEntryRelease;
      firstEntryRelease = undefined;
      if (late === "call") {
        await release;
      }
      if (registrationIds.has(identityNumber)) {
        return { Err: { AlreadyInProgress: null } };
      }
      registrationIds.set(identityNumber, id);
      if (late === "response") {
        await release;
      }
      return { Ok: { expiration: FAR_FUTURE_NS } };
    });

    const makeSignedActor = (agent: { identity: unknown }) => ({
      authn_method_registration_mode_enter: enter,
      authn_method_registration_mode_exit: (identityNumber: bigint) => {
        if (agent.identity !== `identity ${identityNumber}`) {
          return Promise.resolve({ Err: { Unauthorized: null } });
        }
        registrationIds.delete(identityNumber);
        return Promise.resolve({ Ok: null });
      },
      identity_info: (identityNumber: bigint) =>
        Promise.resolve({
          Ok: {
            authn_method_registration: registrationIds.has(identityNumber)
              ? [{ expiration: FAR_FUTURE_NS, session: ["session"] }]
              : [],
          },
        }),
    });

    return { registrationIds, enter, releaseFirstEntry, makeSignedActor };
  };

  /** Signs in as `identityNumber` on the one agent and actor the store shares. */
  const makeSignIn = (canister: ReturnType<typeof makeCanister>) => {
    const sharedAgent: { identity: unknown } = { identity: undefined };
    const sharedActor = canister.makeSignedActor(sharedAgent);
    createActor.mockImplementation(canister.makeSignedActor);
    return (identityNumber: bigint) => {
      const identity = `identity ${identityNumber}`;
      sharedAgent.identity = identity;
      authStore.set({ identity, identityNumber, actor: sharedActor });
    };
  };

  it("keeps the registration of a flow started before the response of a cancelled one arrives", async () => {
    const canister = makeCanister("response");
    makeSignIn(canister)(BigInt(1));
    const cancelledFlow = new ConfirmAccessMethodFlow();
    const cancelledEntry = cancelledFlow.enterRegistrationMode("first");
    await vi.waitFor(() => expect(canister.enter).toHaveBeenCalledOnce());

    const cancellation = cancelledFlow.cancelRegistration();
    const flow = new ConfirmAccessMethodFlow();
    const entry = flow.enterRegistrationMode("second");
    await new Promise((resolve) => setTimeout(resolve));
    canister.releaseFirstEntry();
    await Promise.all([cancelledEntry, cancellation, entry]);

    expect(canister.registrationIds).toEqual(new Map([[BigInt(1), "second"]]));
    expect(flow.view).toBe("enterConfirmationCode");
  });

  it("closes the late registration after the user has switched identity", async () => {
    const canister = makeCanister("call");
    const signIn = makeSignIn(canister);
    signIn(BigInt(1));
    const flow = new ConfirmAccessMethodFlow();
    const entry = flow.enterRegistrationMode("first");
    await vi.waitFor(() => expect(canister.enter).toHaveBeenCalledOnce());

    signIn(BigInt(2));
    canister.registrationIds.set(BigInt(2), "other");
    const cancellation = flow.cancelRegistration();
    canister.releaseFirstEntry();
    await Promise.all([entry, cancellation]);

    expect(canister.enter).toHaveBeenCalledOnce();
    expect(canister.registrationIds).toEqual(new Map([[BigInt(2), "other"]]));
  });

  it("ends its registration after the same identity has signed in again", async () => {
    const canister = makeCanister("response");
    const signIn = makeSignIn(canister);
    authStore.set({ identity: "expired", identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();
    canister.registrationIds.set(BigInt(1), "first");

    signIn(BigInt(1));
    await flow.cancelRegistration();

    expect(canister.registrationIds).toEqual(new Map());
  });

  it("opens a registration of another identity while the late one is still opening", async () => {
    const canister = makeCanister("call");
    const signIn = makeSignIn(canister);
    signIn(BigInt(1));
    const lateFlow = new ConfirmAccessMethodFlow();
    const lateEntry = lateFlow.enterRegistrationMode("first");
    await vi.waitFor(() => expect(canister.enter).toHaveBeenCalledOnce());
    const cancellation = lateFlow.cancelRegistration();

    signIn(BigInt(2));
    const flow = new ConfirmAccessMethodFlow();
    const entry = flow.enterRegistrationMode("second");
    await new Promise((resolve) => setTimeout(resolve));
    const registrationIdsBeforeRelease = new Map(canister.registrationIds);
    canister.releaseFirstEntry();
    await Promise.all([lateEntry, cancellation, entry]);

    expect(registrationIdsBeforeRelease).toEqual(
      new Map([[BigInt(2), "second"]]),
    );
    expect(canister.registrationIds).toEqual(new Map([[BigInt(2), "second"]]));
  });

  it("ends nothing more when cancelled a second time", async () => {
    const canister = makeCanister("response");
    makeSignIn(canister)(BigInt(1));
    canister.releaseFirstEntry();
    const cancelledFlow = new ConfirmAccessMethodFlow();
    await cancelledFlow.enterRegistrationMode("first");
    await cancelledFlow.cancelRegistration();
    await new ConfirmAccessMethodFlow().enterRegistrationMode("second");

    await cancelledFlow.cancelRegistration();

    expect(canister.registrationIds).toEqual(new Map([[BigInt(1), "second"]]));
  });
});
