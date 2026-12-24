import { get } from "svelte/store";
import {
  authorizationContextStore,
  authorizationStore,
  authorizedStore,
  requestedMaxTimeToLiveStore,
} from "./authorization.store";

/** Stands in for what a sign-in leaves there. */
const signedIn = vi.hoisted(() => ({
  identityNumber: BigInt(10_000),
  identity: {},
}));
beforeEach(() => {
  signedIn.identity = {};
});
vi.mock("./authentication.store", async () => {
  const { readable } = await import("svelte/store");
  return { authenticationStore: readable(signedIn) };
});

describe("authorizationStore.authorize", () => {
  it("records the sign-in the user authorized with", () => {
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    expect(get(authorizedStore)?.identity).toBe(signedIn.identity);
  });

  it("records the granted access level alongside the account", async () => {
    const accountNumberPromise = Promise.resolve<bigint | undefined>(
      BigInt(42),
    );
    authorizationStore.authorize(accountNumberPromise, "read-only");

    const authorized = get(authorizedStore);
    expect(authorized).toBeDefined();
    expect(authorized?.accessLevel).toBe("read-only");
    await expect(authorized?.accountNumberPromise).resolves.toBe(BigInt(42));
  });

  it("overwrites a previous authorization's access level", () => {
    authorizationStore.authorize(Promise.resolve(undefined), "read-only");
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    expect(get(authorizedStore)?.accessLevel).toBe("full-access");
  });

  it("records the chosen session duration when provided", () => {
    const maxTimeToLive = BigInt(3600) * BigInt(1_000_000_000);
    authorizationStore.authorize(
      Promise.resolve(undefined),
      "full-access",
      maxTimeToLive,
    );
    expect(get(authorizedStore)?.maxTimeToLive).toBe(maxTimeToLive);
  });

  it("leaves the session duration unset when omitted", () => {
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    expect(get(authorizedStore)?.maxTimeToLive).toBeUndefined();
  });
});

describe("the flow after a switch of identity", () => {
  const oneClickFlow = {
    type: "1-click-openid",
    issuer: "https://issuer.example",
  } as const;

  beforeEach(() => {
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    authorizationStore.setFlow(oneClickFlow);
  });

  it("stays as it is while the same sign-in authorizes", () => {
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    expect(get(authorizationStore)?.flow).toEqual(oneClickFlow);
  });

  it("is regular once another sign-in is authorized", () => {
    signedIn.identity = {};
    expect(get(authorizationStore)?.flow).toEqual(oneClickFlow);
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    expect(get(authorizationStore)?.flow).toEqual({ type: "regular" });
  });

  it("is regular once the account of another sign-in can't be read", () => {
    signedIn.identity = {};
    authorizationStore.failAuthorization(new Error("unreadable account"));
    expect(get(authorizationStore)?.flow).toEqual({ type: "regular" });
  });
});

describe("requestedMaxTimeToLiveStore", () => {
  // Reading the requested duration must never throw the way
  // `authorizationContextStore` does before the effective origin is set —
  // the sign-in screen reads it synchronously at mount, and a throw there
  // crashes the page render (regression: a hung attribute-consent flow).
  it("does not throw before the effective origin is set", () => {
    expect(() => get(requestedMaxTimeToLiveStore)).not.toThrow();
    // Sanity check that the throwing store really does throw at this point,
    // so this test is guarding a real difference.
    expect(() => get(authorizationContextStore)).toThrow();
  });

  it("exposes the requested duration once the request context is set", () => {
    const maxTimeToLive = BigInt(3600) * BigInt(1_000_000_000);
    authorizationStore.setRequestContext("https://example.com", maxTimeToLive);
    expect(get(requestedMaxTimeToLiveStore)).toBe(maxTimeToLive);
  });

  it("is undefined when the app didn't request a duration", () => {
    authorizationStore.setRequestContext("https://example.com", undefined);
    expect(get(requestedMaxTimeToLiveStore)).toBeUndefined();
  });

  // A second request on the same channel names its own origin but says nothing
  // about duration, and the duration belongs to the request that asked for it.
  it("keeps the requested duration when a later request only sets an origin", () => {
    const maxTimeToLive = BigInt(3600) * BigInt(1_000_000_000);
    authorizationStore.setRequestContext("https://example.com", maxTimeToLive);
    authorizationStore.setRequestOrigin("https://other.example");
    expect(get(requestedMaxTimeToLiveStore)).toBe(maxTimeToLive);
  });
});

describe("authorizationStore.failAuthorization", () => {
  it("replaces the authorization with one whose account can't be read", async () => {
    authorizationStore.authorize(Promise.resolve(BigInt(42)), "read-only");
    const earlierAuthorized = get(authorizedStore);
    const error = new Error("unreadable account");

    authorizationStore.failAuthorization(error);

    const authorized = get(authorizedStore);
    expect(authorized).not.toBe(earlierAuthorized);
    expect(authorized?.accessLevel).toBe("read-only");
    await expect(authorized?.accountNumberPromise).rejects.toBe(error);
  });

  it("authorizes nothing before the user has", async () => {
    vi.resetModules();
    const { authorizationStore, authorizedStore } =
      await import("./authorization.store");

    authorizationStore.failAuthorization(new Error("unreadable account"));

    expect(get(authorizedStore)).toBeUndefined();
  });
});
