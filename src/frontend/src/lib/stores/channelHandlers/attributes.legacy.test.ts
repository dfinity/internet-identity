import { handleLegacyAttributes } from "./attributes";
import { authenticationStore } from "$lib/stores/authentication.store";
import { authorizationStore } from "$lib/stores/authorization.store";
import type { Channel } from "$lib/utils/transport/utils";
import type { Writable } from "svelte/store";

vi.mock("$lib/globals", () => ({
  agentOptions: {},
  // Legacy attributes are only served to listed apps, or to any app in development.
  frontendCanisterConfig: { fetch_root_key: [true] },
  getPrimaryOrigin: () => undefined,
  getConfiguredFeatureFlag: () => undefined,
}));
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/utils/validateDerivationOrigin", () => ({
  validateDerivationOrigin: () => Promise.resolve({ result: "valid" }),
}));

const APP_ORIGIN = "https://app.example.com";
const ISSUER = "https://accounts.example.com";
const ACCOUNT_NUMBER = BigInt(7);

describe("handleLegacyAttributes", () => {
  it.each([
    {
      name: "the account of the sign-in",
      signInOrigin: APP_ORIGIN,
      accountNumberPromise: Promise.resolve(ACCOUNT_NUMBER),
      expectedAccount: [ACCOUNT_NUMBER],
    },
    {
      name: "the primary account where the sign-in is for another origin",
      signInOrigin: "https://other.example.com",
      accountNumberPromise: Promise.resolve(ACCOUNT_NUMBER),
      expectedAccount: [],
    },
    {
      name: "the primary account where the app asks for no sign-in",
      signInOrigin: undefined,
      accountNumberPromise: new Promise<undefined>(() => {}),
      expectedAccount: [],
    },
  ])(
    "certifies for $name",
    async ({ signInOrigin, accountNumberPromise, expectedAccount }) => {
      const actor = {
        prepare_attributes: vi.fn(() =>
          Promise.resolve({
            Ok: { attributes: [], issued_at_timestamp_ns: BigInt(1) },
          }),
        ),
        get_attributes: vi.fn(() =>
          Promise.resolve({
            Ok: {
              certified_attributes: [],
              expires_at_timestamp_ns: BigInt(2),
            },
          }),
        ),
      };
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber: BigInt(10_000),
        actor,
      });
      authorizationStore.setRequestContext(
        signInOrigin as unknown as string,
        undefined,
      );
      authorizationStore.setFlow({ type: "1-click-openid", issuer: ISSUER });
      authorizationStore.authorize(accountNumberPromise, "full-access");
      const channel = { origin: APP_ORIGIN, send: vi.fn() };
      const onError = vi.fn();

      await handleLegacyAttributes(
        channel as unknown as Channel,
        onError,
      )({
        jsonrpc: "2.0",
        id: 1,
        method: "ii_attributes",
        params: { attributes: [`openid:${ISSUER}:email`] },
      });

      expect(onError).not.toHaveBeenCalled();
      expect(channel.send).toHaveBeenCalledOnce();
      for (const method of [actor.prepare_attributes, actor.get_attributes]) {
        expect(method).toHaveBeenCalledExactlyOnceWith(
          expect.objectContaining({ account_number: expectedAccount }),
        );
      }
    },
  );
});
