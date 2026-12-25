import { beforeEach, describe, expect, it, vi } from "vitest";
import { AnonymousIdentity } from "@icp-sdk/core/agent";
import { get, type Writable } from "svelte/store";
import type { Authorized } from "$lib/stores/authorization.store";

vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/stores/authorization.store", async () => {
  const { writable } = await import("svelte/store");
  return { authorizedStore: writable<unknown>(undefined) };
});

/** The stores of a window in which nothing has happened yet. */
const openWindow = async () => {
  vi.resetModules();
  const { receiveQuestion, receiveSignIn, isIdentitySwitchableStore } =
    await import("./signInQuestions.store");
  const { authenticationStore } =
    await import("$lib/stores/authentication.store");
  const { authorizedStore } = await import("$lib/stores/authorization.store");
  // Mocked as plain writables above, which outlive a module reset; only their real types
  // are in scope here.
  const mockAuthenticationStore =
    authenticationStore as unknown as Writable<unknown>;
  const mockAuthorizedStore = authorizedStore as unknown as Writable<unknown>;
  mockAuthenticationStore.set(undefined);
  mockAuthorizedStore.set(undefined);
  return {
    receiveQuestion,
    receiveSignIn,
    isIdentitySwitchableStore,
    /** Signs in as another identity and back, as managing that one does. */
    manageAnotherIdentity: async () => {
      const authenticated = get(mockAuthenticationStore);
      mockAuthenticationStore.set({
        identityNumber: BigInt(10_002),
        identity: new AnonymousIdentity(),
      });
      await isSettled(Promise.resolve());
      mockAuthenticationStore.set(authenticated);
    },
    /** Signs in and authorizes the identity `identityNumber`. */
    authorizeAs: (identityNumber: bigint): Authorized => {
      const identity = new AnonymousIdentity();
      const authorized: Authorized = {
        identity,
        accountNumberPromise: Promise.resolve(undefined),
        accessLevel: "full-access",
        shouldShareAsBefore: true,
      };
      mockAuthenticationStore.set({ identityNumber, identity });
      mockAuthorizedStore.set(authorized);
      return authorized;
    },
  };
};

/** Whether `promise` has settled once everything already on its way has run. */
const isSettled = async (promise: Promise<unknown>): Promise<boolean> => {
  let hasSettled = false;
  void promise.then(() => (hasSettled = true));
  await new Promise((resolve) => setTimeout(resolve));
  return hasSettled;
};

let app: Awaited<ReturnType<typeof openWindow>>;
beforeEach(async () => {
  app = await openWindow();
});

describe("the questions a sign-in waits for", () => {
  it("holds the sign-in for a question received before it", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));

    const answers = signIn.waitForAnswers(authorized);
    expect(await isSettled(answers)).toBe(false);

    void question.settle(authorized);
    expect(await isSettled(answers)).toBe(true);
  });

  it("holds the sign-in for a question received later, until the user continues", async () => {
    const signIn = app.receiveSignIn();
    app.receiveQuestion("attributes");
    const authorized = app.authorizeAs(BigInt(10_000));

    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(false);
  });

  it("does not hold the sign-in for a question received after the user continued", async () => {
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    await isSettled(Promise.resolve());
    const question = app.receiveQuestion("attributes");

    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(true);
    expect(question.hasTurn(authorized)).toBe(false);

    signIn.markSent();
    expect(question.hasTurn(authorized)).toBe(true);
  });

  it("keeps a late question late when the user switches on an earlier one", async () => {
    const earlyQuestion = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    app.authorizeAs(BigInt(10_000));
    await isSettled(Promise.resolve());
    app.receiveQuestion("notifications");
    const authorized = app.authorizeAs(BigInt(10_001));

    void earlyQuestion.settle(authorized);

    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(true);
  });

  it("takes the questions a sign-in is sent together with once the user is authorized", async () => {
    const authorized = app.authorizeAs(BigInt(10_000));
    const signIn = app.receiveSignIn();
    app.receiveQuestion("notifications");
    signIn.letNotificationsAsk(authorized, undefined);

    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(false);
  });

  it("keeps waiting for the same answers when the user manages another identity meanwhile", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    const answers = signIn.waitForAnswers(authorized);
    const settledAnswers = signIn.waitForSettledAnswers(authorized);

    await app.manageAnotherIdentity();
    expect(await isSettled(answers)).toBe(false);
    expect(await isSettled(settledAnswers)).toBe(false);

    void question.settle(authorized);
    expect(await isSettled(answers)).toBe(true);
    expect(await isSettled(settledAnswers)).toBe(true);
  });

  it("does not wait for a question that was given up", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));

    question.close();

    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(true);
  });
});

describe("an answer", () => {
  it("is released once the sign-in it holds is sent", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));

    const outcome = question.settle(authorized);
    expect(await isSettled(outcome)).toBe(false);

    signIn.markSent();
    await expect(outcome).resolves.toBe("released");
  });

  it("is made once nothing else has to be asked, and the sign-in waits for it", async () => {
    const attributes = app.receiveQuestion("attributes");
    const notifications = app.receiveQuestion("notifications");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    const readiness = attributes.waitForSignIn(authorized);
    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(false);
    expect(await isSettled(readiness)).toBe(false);

    void notifications.settle(authorized);
    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(true);
    const settledAnswers = signIn.waitForSettledAnswers(authorized);
    expect(await readiness).toBe("ready");
    expect(await isSettled(settledAnswers)).toBe(false);

    void attributes.settle(authorized);
    expect(await isSettled(settledAnswers)).toBe(true);
  });

  it.each(["settled", "given up"])(
    "is made only once the one to an earlier question of its kind is %s",
    async (ending) => {
      const earlierQuestion = app.receiveQuestion("attributes");
      const laterQuestion = app.receiveQuestion("attributes");
      const signIn = app.receiveSignIn();
      const authorized = app.authorizeAs(BigInt(10_000));
      const earlierReadiness = earlierQuestion.waitForSignIn(authorized);
      const laterReadiness = laterQuestion.waitForSignIn(authorized);

      void signIn.waitForSettledAnswers(authorized);
      expect(await earlierReadiness).toBe("ready");
      expect(await isSettled(laterReadiness)).toBe(false);

      if (ending === "settled") {
        void earlierQuestion.settle(authorized);
      } else {
        earlierQuestion.close();
      }
      expect(await isSettled(laterReadiness)).toBe(true);
      expect(await laterReadiness).toBe("ready");
    },
  );

  it("stays held for a second sign-in once the first is sent", async () => {
    const question = app.receiveQuestion("attributes");
    const firstSignIn = app.receiveSignIn();
    const secondSignIn = app.receiveSignIn();
    const outcome = question.settle(app.authorizeAs(BigInt(10_000)));

    firstSignIn.markSent();
    expect(await isSettled(outcome)).toBe(false);

    secondSignIn.markSent();
    await expect(outcome).resolves.toBe("released");
  });

  it("stands when the user manages another identity meanwhile", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    const outcome = question.settle(authorized);

    await app.manageAnotherIdentity();
    expect(await isSettled(outcome)).toBe(false);
    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(true);

    signIn.markSent();
    await expect(outcome).resolves.toBe("released");
  });

  it("is released at once where no sign-in waits for it", async () => {
    const question = app.receiveQuestion("attributes");
    const authorized = app.authorizeAs(BigInt(10_000));

    await expect(question.settle(authorized)).resolves.toBe("released");
  });

  it("is dropped when the question is asked again", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    void question.settle(authorized);

    expect(await isSettled(question.waitForTurn())).toBe(true);
    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(false);
  });

  it("is asked for again when the user switches before the sign-in is sent", async () => {
    const question = app.receiveQuestion("attributes");
    const signIn = app.receiveSignIn();
    const outcome = question.settle(app.authorizeAs(BigInt(10_000)));

    const authorized = app.authorizeAs(BigInt(10_001));

    await expect(outcome).resolves.toBe("switched");
    expect(await isSettled(signIn.waitForAnswers(authorized))).toBe(false);
  });
});

describe("whose turn it is", () => {
  it("asks about notifications once attributes are answered and the sign-in lets it", () => {
    const attributes = app.receiveQuestion("attributes");
    const notifications = app.receiveQuestion("notifications");
    const signIn = app.receiveSignIn();
    const authorized = app.authorizeAs(BigInt(10_000));
    expect(attributes.hasTurn(authorized)).toBe(true);

    void attributes.settle(authorized);
    expect(notifications.hasTurn(authorized)).toBe(false);

    signIn.letNotificationsAsk(authorized, undefined);
    expect(notifications.hasTurn(authorized)).toBe(true);
  });

  it("asks questions of one kind in the order they were received", () => {
    const firstQuestion = app.receiveQuestion("attributes");
    const secondQuestion = app.receiveQuestion("attributes");
    const authorized = app.authorizeAs(BigInt(10_000));
    expect(secondQuestion.hasTurn(authorized)).toBe(false);

    void firstQuestion.settle(authorized);
    expect(secondQuestion.hasTurn(authorized)).toBe(true);
  });

  it("withdraws an open notifications question for a sign-in that arrives", async () => {
    const question = app.receiveQuestion("notifications");
    const authorized = app.authorizeAs(BigInt(10_000));
    const lostTurn = question.waitForLostTurn(
      authorized,
      new AbortController().signal,
    );
    expect(await isSettled(lostTurn)).toBe(false);

    app.receiveSignIn();

    expect(await isSettled(lostTurn)).toBe(true);
  });
});

describe("whether the user can choose the identity", () => {
  it("lets them until the sign-in is sent, and again from the next sign-in on", () => {
    app.receiveQuestion("notifications");
    const signIn = app.receiveSignIn();
    app.authorizeAs(BigInt(10_000));
    expect(get(app.isIdentitySwitchableStore)).toBe(true);

    signIn.markSent();
    expect(get(app.isIdentitySwitchableStore)).toBe(false);

    app.receiveSignIn();
    expect(get(app.isIdentitySwitchableStore)).toBe(true);
  });
});
