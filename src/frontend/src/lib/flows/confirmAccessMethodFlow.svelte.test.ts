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

vi.mock("$lib/stores/authentication.store", () => ({
  authenticatedStore: authStore,
}));

import { ConfirmAccessMethodFlow } from "./confirmAccessMethodFlow.svelte";

/** An hour from now, so a registration that expires then stays open for the whole test. */
const FAR_FUTURE_NS = BigInt(Date.now() + 3_600_000) * BigInt(1_000_000);

const makeActor = () => ({
  authn_method_registration_mode_exit: vi.fn(() =>
    Promise.resolve({ Ok: null }),
  ),
  // expiration in the past => polling loop never executes
  authn_method_registration_mode_enter: vi.fn(() =>
    Promise.resolve({ Ok: { expiration: BigInt(0) } }),
  ),
  identity_info: vi.fn(() =>
    Promise.resolve({ Ok: { authn_method_registration: [] } }),
  ),
});

describe("ConfirmAccessMethodFlow.enterRegistrationMode", () => {
  beforeEach(() => {
    authStore.set({ actor: makeActor(), identityNumber: BigInt(1) });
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
      authn_method_registration_mode_enter: vi.fn(() =>
        Promise.resolve({ Ok: { expiration: FAR_FUTURE_NS } }),
      ),
      authn_method_confirm: vi.fn(() => Promise.resolve({ Ok: null })),
      identity_info,
    };
  };

  it("completes when the closed registration added a passkey", async () => {
    authStore.set({
      actor: makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]),
      identityNumber: BigInt(1),
    });
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).resolves.toBe("confirmed");
  });

  it("fails when the registration closed without adding a passkey", async () => {
    authStore.set({
      actor: makeConfirmingActor([passkey(1)], [passkey(1)]),
      identityNumber: BigInt(1),
    });
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).rejects.toThrow(
      "Registration ended without adding a passkey",
    );
  });

  it("sends no confirmation when cancelled while reading the existing access methods", async () => {
    const actor = makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]);
    authStore.set({ actor, identityNumber: BigInt(1) });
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
    authStore.set({ actor, identityNumber: BigInt(1) });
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
      authStore.set({ actor, identityNumber: BigInt(1) });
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
    authStore.set({ actor, identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    await expect(flow.confirmDevice("123456")).resolves.toBe("cancelled");
  });

  it("fails when the registration closed because another passkey was replaced", async () => {
    authStore.set({
      actor: makeConfirmingActor(
        [passkey(1), passkey(3)],
        [passkey(1), passkey(4)],
      ),
      identityNumber: BigInt(1),
    });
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
    authn_method_registration_mode_enter: vi.fn(() =>
      Promise.resolve({ Ok: { expiration: FAR_FUTURE_NS } }),
    ),
  });

  it("fails when the registration closes before a new device joins", async () => {
    authStore.set({
      actor: makeClosedRegistrationActor(),
      identityNumber: BigInt(1),
    });
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).rejects.toThrow(
      "Registration ended before a new device joined",
    );
  });

  it("stops without failing when the registration is cancelled", async () => {
    const actor = {
      ...makeClosedRegistrationActor(),
      identity_info: vi.fn(() => {
        void flow.cancelRegistration();
        return Promise.resolve({ Ok: { authn_method_registration: [] } });
      }),
    };
    authStore.set({ actor, identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    expect(actor.identity_info).toHaveBeenCalledOnce();
  });

  it("opens no registration when cancelled while an earlier one is closed", async () => {
    const actor = makeClosedRegistrationActor();
    authStore.set({ actor, identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();

    const registration = flow.enterRegistrationMode();
    await flow.cancelRegistration();

    await expect(registration).resolves.toBeUndefined();
    expect(actor.authn_method_registration_mode_enter).not.toHaveBeenCalled();
  });

  it("closes a registration that opens after it was cancelled", async () => {
    let isRegistrationOpen = false;
    const actor = {
      ...makeActor(),
      authn_method_registration_mode_enter: vi.fn(() => {
        void flow.cancelRegistration();
        isRegistrationOpen = true;
        return Promise.resolve({ Ok: { expiration: FAR_FUTURE_NS } });
      }),
      authn_method_registration_mode_exit: vi.fn(() => {
        isRegistrationOpen = false;
        return Promise.resolve({ Ok: null });
      }),
    };
    authStore.set({ actor, identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();

    await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    expect(isRegistrationOpen).toBe(false);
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
      authStore.set({ actor, identityNumber: BigInt(1) });
      const flow = new ConfirmAccessMethodFlow();

      await expect(flow.enterRegistrationMode()).resolves.toBeUndefined();
    },
  );

  it("closes a late registration for the identity it was opened for", async () => {
    const otherActor = makeActor();
    const actor = {
      ...makeActor(),
      authn_method_registration_mode_enter: vi.fn(() => {
        authStore.set({ actor: otherActor, identityNumber: BigInt(2) });
        void flow.cancelRegistration();
        actor.authn_method_registration_mode_exit.mockClear();
        return Promise.resolve({ Ok: { expiration: FAR_FUTURE_NS } });
      }),
    };
    authStore.set({ actor, identityNumber: BigInt(1) });
    const flow = new ConfirmAccessMethodFlow();

    await flow.enterRegistrationMode();

    expect(
      actor.authn_method_registration_mode_exit,
    ).toHaveBeenCalledExactlyOnceWith(BigInt(1), []);
    expect(
      otherActor.authn_method_registration_mode_exit,
    ).not.toHaveBeenCalled();
  });
});
