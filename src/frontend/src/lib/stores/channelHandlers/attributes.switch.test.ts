import {
  handleIcrc3ConsentAttributes,
  handleIcrc3OneClickOpenIdAttributes,
} from "./attributes";
import {
  attributeConsentResolvedStore,
  attributeConsentStore,
} from "$lib/stores/attributeConsent.store";
import { authenticationStore } from "$lib/stores/authentication.store";
import { authorizationStore } from "$lib/stores/authorization.store";
import { authorizedIdentityStore } from "$lib/stores/authorizedIdentity.store";
import { receiveSignIn } from "$lib/stores/signInQuestions.store";
import { pendingScreenStore } from "$lib/stores/pendingScreen.store";
import {
  INVALID_PARAMS_ERROR_CODE,
  type Channel,
} from "$lib/utils/transport/utils";
import { waitForStore } from "$lib/utils/utils";
import { derived, get, type Readable, type Writable } from "svelte/store";

vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});

const ISSUER = "https://accounts.google.com";

/** Returns a function that tells how many of the subscriptions to `store` made since are
 *  still there. */
const countSubscriptions = (store: Readable<unknown>): (() => number) => {
  const subscribe = store.subscribe;
  let numSubscriptions = 0;
  vi.spyOn(store, "subscribe").mockImplementation((run, invalidate) => {
    const unsubscribe = subscribe(run, invalidate);
    let isSubscribed = true;
    numSubscriptions += 1;
    return () => {
      numSubscriptions -= isSubscribed ? 1 : 0;
      isSubscribed = false;
      unsubscribe();
    };
  });
  return () => numSubscriptions;
};

const encoder = new TextEncoder();
const bytes = (text: string): Uint8Array => encoder.encode(text);

describe("an attributes request around a switch of identity", () => {
  const EMAIL_KEY = `openid:${ISSUER}:email`;

  /** Signs in as an identity whose email address and signed message are `name`. */
  const signInAs = (identityNumber: bigint, name: string) => {
    const actor = {
      list_available_attributes: vi.fn(() =>
        Promise.resolve({ Ok: [[EMAIL_KEY, bytes(name), []]] }),
      ),
      identity_info: () =>
        Promise.resolve({
          Ok: {
            email_recovery: [],
            verified_emails: [],
            openid_credentials: [],
          },
        }),
      prepare_icrc3_attributes: vi.fn(() =>
        Promise.resolve({ Ok: { message: bytes(name) } }),
      ),
      get_icrc3_attributes: () =>
        Promise.resolve({ Ok: { signature: bytes("signature") } }),
    };
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber,
      identity: {},
      actor,
    });
    return actor;
  };

  /** Authorizes the identity, whose user chose to be asked again. */
  const authorize = (accountNumber?: bigint) => {
    const shouldShareAsBefore = false;
    authorizationStore.authorize(
      Promise.resolve(accountNumber),
      "full-access",
      undefined,
      shouldShareAsBefore,
    );
  };

  const requestEmail = (key = EMAIL_KEY, id = 1) => {
    const channel = { origin: "https://app.example", send: vi.fn() };
    const onError = vi.fn();
    const handled = Promise.all(
      [handleIcrc3OneClickOpenIdAttributes, handleIcrc3ConsentAttributes].map(
        (handler) =>
          handler(
            channel as unknown as Channel,
            onError,
          )({
            jsonrpc: "2.0",
            id,
            method: "ii-icrc3-attributes",
            params: { keys: [key], nonce: btoa("n".repeat(32)) },
          }),
      ),
    );
    return { channel, onError, handled };
  };

  /** The email address the next question to open offers. */
  const askedEmail = async (): Promise<string | undefined> => {
    const context = await waitForStore(
      derived(
        [attributeConsentResolvedStore, attributeConsentStore],
        ([isResolved, context]) => (isResolved ? context : undefined),
      ),
    );
    return context.groups.at(0)?.options.at(0)?.displayValue;
  };

  const share = () =>
    attributeConsentStore.setConsent({ attributes: [], offeredAttributes: [] });

  const answerSignedBy = (name: string, id = 1) => ({
    jsonrpc: "2.0",
    id,
    result: { data: btoa(name), signature: btoa("signature") },
  });

  beforeEach(() => {
    attributeConsentStore.clear();
    authorizationStore.setFlow({ type: "regular" });
  });

  afterEach(() => {
    vi.restoreAllMocks();
  });

  it("stops watching for a switch once the question is answered", async () => {
    signInAs(BigInt(10_000), "email");
    authorize();
    const numSubscriptions = countSubscriptions(authenticationStore);
    const { channel, handled } = requestEmail();
    await askedEmail();
    share();
    await handled;

    expect(channel.send).toHaveBeenCalledOnce();
    expect(numSubscriptions()).toBe(0);
  });

  it("stops watching for a switch once a 1-click sign-in shares its details", async () => {
    signInAs(BigInt(10_000), "email");
    authorize();
    authorizationStore.setFlow({ type: "1-click-openid", issuer: ISSUER });
    const numSubscriptions = countSubscriptions(authorizationStore);
    const { channel, handled } = requestEmail();
    await handled;

    expect(channel.send).toHaveBeenCalledOnce();
    expect(numSubscriptions()).toBe(0);
  });

  it("asks the identity switched to last where an earlier one's details are read later", async () => {
    const earlier = signInAs(BigInt(10_000), "earlier");
    let finishReading: () => void = () => {};
    earlier.list_available_attributes.mockReturnValueOnce(
      new Promise((resolve) => {
        finishReading = () =>
          resolve({ Ok: [[EMAIL_KEY, bytes("earlier"), []]] });
      }),
    );
    authorize();
    const { channel, onError, handled } = requestEmail();
    await vi.waitFor(() =>
      expect(earlier.list_available_attributes).toHaveBeenCalled(),
    );

    signInAs(BigInt(10_001), "latest");
    authorize();
    finishReading();

    expect(await askedEmail()).toBe("latest");
    share();
    await handled;
    expect(onError).not.toHaveBeenCalled();
    expect(channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest"),
    );
  });

  it("asks the identity switched to at once where an outdated earlier answer is signed again", async () => {
    vi.useFakeTimers({ toFake: ["Date"] });
    onTestFinished(() => {
      vi.useRealTimers();
    });
    const earlierSignIn = signInAs(BigInt(10_000), "earlier");
    const signIn = receiveSignIn();
    const { channel, handled } = requestEmail();
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    const { authorized } = await waitForStore(authorizedIdentityStore);
    await signIn.waitForAnswers(authorized);
    earlierSignIn.prepare_icrc3_attributes.mockReturnValueOnce(
      new Promise(() => {}),
    );
    vi.setSystemTime(Date.now() + 2 * 60_000 + 1);
    void signIn.waitForSettledAnswers(authorized);
    await vi.waitFor(() =>
      expect(earlierSignIn.prepare_icrc3_attributes).toHaveBeenCalledTimes(2),
    );

    signInAs(BigInt(10_001), "latest");
    authorize();

    expect(await askedEmail()).toBe("latest");
    share();
    void signIn.waitForSettledAnswers(
      (await waitForStore(authorizedIdentityStore)).authorized,
    );
    await vi.waitFor(() => expect(get(attributeConsentStore)).toBeUndefined());
    signIn.markSent();
    await handled;
    expect(channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest"),
    );
  });

  it("asks an identity switched back to only once it is authorized again", async () => {
    signInAs(BigInt(10_000), "earlier");
    authorize(BigInt(1));
    const latest = signInAs(BigInt(10_000), "latest");
    const { channel, handled } = requestEmail();
    await new Promise((resolve) => setTimeout(resolve));
    expect(latest.list_available_attributes).not.toHaveBeenCalled();
    expect(get(pendingScreenStore)).toBe(true);

    authorize(BigInt(2));

    expect(await askedEmail()).toBe("latest");
    share();
    await handled;
    expect(latest.prepare_icrc3_attributes).toHaveBeenCalledExactlyOnceWith(
      expect.objectContaining({ account_number: [BigInt(2)] }),
    );
    expect(channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest"),
    );
  });

  it("asks where a 1-click sign-in is switched to another identity", async () => {
    signInAs(BigInt(10_000), "earlier");
    authorize();
    authorizationStore.setFlow({
      type: "1-click-openid",
      issuer: ISSUER,
    });
    const latest = signInAs(BigInt(10_001), "latest");
    const { channel, handled } = requestEmail();

    authorize();

    expect(await askedEmail()).toBe("latest");
    expect(latest.prepare_icrc3_attributes).not.toHaveBeenCalled();
    share();
    await handled;
    expect(channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest"),
    );
  });

  it("asks for details of a 1-click sign-in that wait behind another question at a switch", async () => {
    signInAs(BigInt(10_000), "earlier");
    authorize();
    authorizationStore.setFlow({ type: "1-click-openid", issuer: ISSUER });
    const askedRequest = requestEmail("email");
    const waitingRequest = requestEmail(EMAIL_KEY, 2);
    expect(await askedEmail()).toBe("earlier");

    signInAs(BigInt(10_001), "latest");
    authorize();
    await vi.waitFor(async () => expect(await askedEmail()).toBe("latest"));
    share();
    await askedRequest.handled;
    expect(waitingRequest.channel.send).not.toHaveBeenCalled();
    expect(await askedEmail()).toBe("latest");
    share();
    await waitingRequest.handled;

    expect(askedRequest.channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest"),
    );
    expect(waitingRequest.channel.send).toHaveBeenCalledExactlyOnceWith(
      answerSignedBy("latest", 2),
    );
  });

  it("fails an open question where the account switched to can't be read", async () => {
    signInAs(BigInt(10_000), "earlier");
    authorize();
    const { channel, onError, handled } = requestEmail();
    expect(await askedEmail()).toBe("earlier");

    signInAs(BigInt(10_001), "latest");
    authorizationStore.failAuthorization(new Error("unreadable account"));
    await handled;

    expect(onError).toHaveBeenCalledExactlyOnceWith("attributes-failed");
    expect(channel.send).not.toHaveBeenCalled();
    expect(get(pendingScreenStore)).toBe(false);
  });
});

describe("an invalid attributes request", () => {
  it("is refused without holding the screen", async () => {
    const channel = { origin: "https://app.example", send: vi.fn() };
    const handled = handleIcrc3ConsentAttributes(
      channel as unknown as Channel,
      vi.fn(),
    )({ jsonrpc: "2.0", id: 1, method: "ii-icrc3-attributes", params: {} });

    expect(get(pendingScreenStore)).toBe(false);
    await handled;
    expect(channel.send).toHaveBeenCalledExactlyOnceWith(
      expect.objectContaining({
        error: expect.objectContaining({ code: INVALID_PARAMS_ERROR_CODE }),
      }),
    );
  });
});
