import { describe, it, expect, vi, afterEach } from "vitest";
import {
  DiscoverablePasskeyIdentity,
  creationOptions,
  requestOptions,
} from "$lib/utils/discoverablePasskeyIdentity";
import { WebAuthnCredentialMissingError } from "$lib/utils/webAuthnErrorUtils";

vi.mock("$lib/globals", () => ({
  getPrimaryOrigin: () => "https://id.ai",
}));

describe("DiscoverablePasskeyIdentity", () => {
  afterEach(() => {
    vi.unstubAllGlobals();
  });

  describe("sign", () => {
    it("aborts the ceremony still in flight when a new one starts", () => {
      const signals: (AbortSignal | undefined)[] = [];
      const get = vi.fn((options: CredentialRequestOptions) => {
        signals.push(options.signal);
        // A pending ceremony: the platform settles it once the user picks a
        // passkey, so nothing resolves this on its own.
        return new Promise<Credential | null>(() => {});
      });
      vi.stubGlobal("navigator", { credentials: { get } });
      const identity = new DiscoverablePasskeyIdentity({
        credentialRequestOptions: {
          publicKey: { userVerification: "required" },
        },
      });

      void identity.sign(new Uint8Array([1]));
      void identity.sign(new Uint8Array([2]));

      expect(signals).toHaveLength(2);
      expect(signals[0]?.aborted).toBe(true);
      expect(signals[1]?.aborted).toBe(false);
      expect(signals[1]).not.toBe(signals[0]);
    });

    // Regression: a `null` result (rather than a rejection) must surface as a
    // typed error carrying the ceremony and the origins it ran against, not as
    // a plain `Error`. See `WebAuthnCredentialMissingError`.
    it("throws a typed error with context when create returns no credential", async () => {
      const create = vi.fn(() => Promise.resolve<Credential | null>(null));
      vi.stubGlobal("navigator", {
        credentials: { create },
        userAgent: "test-user-agent",
      });
      vi.stubGlobal("location", { origin: "https://identity.ic0.app" });
      const identity = new DiscoverablePasskeyIdentity({
        credentialCreationOptions: creationOptions("Test passkey", "id.ai"),
      });

      const promise = identity.sign(new Uint8Array([1]));

      await expect(promise).rejects.toBeInstanceOf(
        WebAuthnCredentialMissingError,
      );
      await expect(promise).rejects.toMatchObject({
        context: {
          ceremony: "create",
          origin: "https://identity.ic0.app",
          rpId: "id.ai",
          primaryOrigin: "https://id.ai",
          userAgent: "test-user-agent",
        },
      });
    });

    it("throws a typed error with context when get returns no credential", async () => {
      const get = vi.fn(() => Promise.resolve<Credential | null>(null));
      vi.stubGlobal("navigator", {
        credentials: { get },
        userAgent: "test-user-agent",
      });
      vi.stubGlobal("location", { origin: "https://identity.ic0.app" });
      const identity = new DiscoverablePasskeyIdentity({
        credentialRequestOptions: requestOptions(
          [new Uint8Array([9])],
          "id.ai",
        ),
      });

      const promise = identity.sign(new Uint8Array([1]));

      await expect(promise).rejects.toBeInstanceOf(
        WebAuthnCredentialMissingError,
      );
      await expect(promise).rejects.toMatchObject({
        context: {
          ceremony: "get",
          origin: "https://identity.ic0.app",
          rpId: "id.ai",
          primaryOrigin: "https://id.ai",
          userAgent: "test-user-agent",
        },
      });
    });
  });
});
