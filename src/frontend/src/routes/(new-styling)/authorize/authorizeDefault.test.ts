import { get, type Writable } from "svelte/store";
import { handleError } from "$lib/components/utils/error";
import { authenticationStore } from "$lib/stores/authentication.store";
import {
  authorizationStore,
  authorizedStore,
} from "$lib/stores/authorization.store";
import { authorizeDefault } from "./authorizeDefault";

vi.mock("$lib/components/utils/error", () => ({ handleError: vi.fn() }));
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});

/** Signs in, with `readAccount` as what the canister says about the default account. */
const signIn = (readAccount: () => Promise<unknown>) =>
  (authenticationStore as unknown as Writable<unknown>).set({
    identityNumber: BigInt(10_000),
    identity: {},
    actor: { get_default_account: readAccount },
  });

const accountRead = (accountNumber: bigint) =>
  Promise.resolve({ Ok: { account_number: [accountNumber] } });

describe("authorizeDefault", () => {
  beforeEach(() => {
    vi.clearAllMocks();
    authorizationStore.setRequestOrigin("https://app.example");
  });

  it.each([
    { outcome: "ends", earlierRead: () => accountRead(BigInt(1)) },
    {
      outcome: "fails",
      earlierRead: () => Promise.reject(new Error("unreadable account")),
    },
  ])(
    "keeps the account of the latest sign-in where an earlier one's read $outcome later",
    async ({ earlierRead }) => {
      let finishReading: () => void = () => {};
      const reading = new Promise<void>((resolve) => (finishReading = resolve));
      signIn(() => reading.then(earlierRead));
      const earlier = authorizeDefault();
      signIn(() => accountRead(BigInt(2)));
      await authorizeDefault();
      const latestAuthorized = get(authorizedStore);

      finishReading();
      await earlier;

      expect(get(authorizedStore)).toBe(latestAuthorized);
      await expect(latestAuthorized?.accountNumberPromise).resolves.toBe(
        BigInt(2),
      );
      expect(handleError).not.toHaveBeenCalled();
    },
  );
});
