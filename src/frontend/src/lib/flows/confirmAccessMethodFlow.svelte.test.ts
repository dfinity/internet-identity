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
  const FAR_FUTURE_NS = BigInt(Date.now() + 3_600_000) * BigInt(1_000_000);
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

  it("reports cancellation, not confirmation, when cancelled while waiting", async () => {
    authStore.set({
      actor: makeConfirmingActor([passkey(1)], [passkey(1), passkey(2)]),
      identityNumber: BigInt(1),
    });
    const flow = new ConfirmAccessMethodFlow();
    await flow.enterRegistrationMode();

    const confirmation = flow.confirmDevice("123456");
    await flow.cancelRegistration();

    await expect(confirmation).resolves.toBe("cancelled");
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
  const FAR_FUTURE_NS = BigInt(Date.now() + 3_600_000) * BigInt(1_000_000);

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
    authStore.set({
      actor: makeClosedRegistrationActor(),
      identityNumber: BigInt(1),
    });
    const flow = new ConfirmAccessMethodFlow();

    const registration = flow.enterRegistrationMode();
    await flow.cancelRegistration();

    await expect(registration).resolves.toBeUndefined();
  });
});
