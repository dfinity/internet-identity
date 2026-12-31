import {
  afterAll,
  afterEach,
  beforeEach,
  describe,
  expect,
  it,
  vi,
} from "vitest";
import "fake-indexeddb/auto";
import { AnonymousIdentity } from "@icp-sdk/core/agent";
import { DelegationChain, ECDSAKeyIdentity } from "@icp-sdk/core/identity";
import { Principal } from "@icp-sdk/core/principal";
import { get, type Writable } from "svelte/store";
import type { PrepareIcrc3AttributeRequest } from "$lib/generated/internet_identity_types";
import type { AuthorizationFlow } from "$lib/stores/authorization.store";
import type { getChannelRequestHandlers } from "$lib/stores/channelStore";
import {
  INTERACTION_REQUIRED_ERROR_CODE,
  type JsonRequest,
  type JsonResponse,
} from "$lib/utils/transport/utils";
import { remapToLegacyDomain } from "$lib/utils/urlUtils";

vi.mock("$lib/globals", async () => {
  const { Principal } = await import("@icp-sdk/core/principal");
  return {
    agentOptions: {},
    canisterId: Principal.fromText("rwlgt-iiaaa-aaaaa-aaaaa-cai"),
    backendCanisterConfig: { openid_configs: [] },
    frontendCanisterConfig: {
      related_origins: [],
      dev_csp: [],
      // Legacy attributes are only served to listed apps, or to any app in development.
      fetch_root_key: [true],
    },
    getPrimaryOrigin: () => undefined,
    getConfiguredFeatureFlag: () => undefined,
    notificationsEnabled: () => true,
  };
});
/** The canister, asked with a kept session, which it still holds. */
vi.mock("@icp-sdk/core/agent", async (importOriginal) => {
  const actual = await importOriginal<typeof import("@icp-sdk/core/agent")>();
  return {
    ...actual,
    HttpAgent: { ...actual.HttpAgent, createSync: () => ({}) },
    Actor: {
      ...actual.Actor,
      createActor: () => ({ check_session: () => Promise.resolve(true) }),
    },
  };
});
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/utils/notifications/repairFailure", () => ({
  showRepairFailure: vi.fn(),
}));

const APP_ORIGIN = "https://app.example.com";
/** Another origin of the app, which lists `APP_ORIGIN` as one that may use it. */
const DERIVATION_ORIGIN = "https://rwlgt-iiaaa-aaaaa-aaaaa-cai.icp0.io";
/** A third origin of the app, which lists `APP_ORIGIN` too. */
const QUESTION_ORIGIN = "https://rrkah-fqaaa-aaaaa-aaaaq-cai.icp0.io";
const ISSUER = "https://accounts.example.com";
const SSO_DOMAIN = "example.org";
const IDENTITY_NUMBER = BigInt(10_000);
const OTHER_IDENTITY_NUMBER = BigInt(10_001);
/** An account that every identity has at the app, next to its first one. */
const SECOND_ACCOUNT_NUMBER = BigInt(7);
/** Where the app gets its answers over the redirect transport. */
const CALLBACK = `${APP_ORIGIN}/callback`;
/** The principal the app knows the user by. */
const HINT = "rwlgt-iiaaa-aaaaa-aaaaa-cai";
/** The principal of the first account, where `HINT` is that of the second one. */
const FIRST_ACCOUNT_PRINCIPAL = "rrkah-fqaaa-aaaaa-aaaaq-cai";
const NONCE = btoa("n".repeat(32));

const REGULAR: AuthorizationFlow = { type: "regular" };
const ONE_CLICK_OPENID: AuthorizationFlow = {
  type: "1-click-openid",
  issuer: ISSUER,
};
const ONE_CLICK_SSO: AuthorizationFlow = {
  type: "1-click-sso",
  domain: SSO_DOMAIN,
};
const EVERY_FLOW = [REGULAR, ONE_CLICK_OPENID, ONE_CLICK_SSO];

/** The questions an app's request can put to the user. */
type Question = "attributes" | "notifications";

/** A request that one handler takes, for the order tests below. */
interface OrderCase {
  method: string;
  params?: JsonRequest["params"];
  /** The kinds of sign-in at which the handler takes this request. */
  flows: AuthorizationFlow[];
  /** The question the user has to answer first. */
  question?: Question;
}

/** An app's public key, base64 DER encoded. */
const APP_PUBLIC_KEY = btoa(
  String.fromCharCode(
    ...new Uint8Array(
      (await ECDSAKeyIdentity.generate()).getPublicKey().toDer(),
    ),
  ),
);

/** One entry for every handler of the channel, so a handler without one doesn't type
 *  check. */
const ORDER_CASES: Record<
  keyof ReturnType<typeof getChannelRequestHandlers>,
  OrderCase
> = {
  supportedStandards: {
    method: "icrc25_supported_standards",
    flows: EVERY_FLOW,
  },
  permissions: { method: "icrc25_permissions", flows: EVERY_FLOW },
  delegation: {
    method: "icrc34_delegation",
    params: { publicKey: APP_PUBLIC_KEY },
    flows: EVERY_FLOW,
  },
  sessionDelegation: {
    method: "ii_session_delegation",
    params: { sessionPublicKey: APP_PUBLIC_KEY },
    flows: EVERY_FLOW,
  },
  notificationConsent: {
    method: "ii_notification_consent",
    params: { installedApp: true },
    flows: EVERY_FLOW,
    question: "notifications",
  },
  legacyAttributes: {
    method: "ii_attributes",
    params: { attributes: [`openid:${ISSUER}:email`] },
    flows: [ONE_CLICK_OPENID],
  },
  oneClickOpenIdAttributes: {
    method: "ii-icrc3-attributes",
    params: { keys: [`openid:${ISSUER}:email`], nonce: NONCE },
    flows: [ONE_CLICK_OPENID],
  },
  oneClickSsoAttributes: {
    method: "ii-icrc3-attributes",
    params: { keys: [`sso:${SSO_DOMAIN}:email`], nonce: NONCE },
    flows: [ONE_CLICK_SSO],
  },
  consentAttributes: {
    method: "ii-icrc3-attributes",
    params: { keys: ["email"], nonce: NONCE },
    flows: EVERY_FLOW,
    question: "attributes",
  },
};

/** An order case with the name of its handler, which is also the id of its request. */
type NamedCase = OrderCase & { name: string };

const NAMED_CASES: NamedCase[] = Object.entries(ORDER_CASES).map(
  ([name, orderCase]) => ({ name, ...orderCase }),
);

const casesAt = (flow: AuthorizationFlow): NamedCase[] =>
  NAMED_CASES.filter(({ flows }) => flows.includes(flow));

const requestOf = ({ name, method, params }: NamedCase): JsonRequest => ({
  jsonrpc: "2.0",
  id: name,
  method,
  params,
});

/** Answers for the canister as `IDENTITY_NUMBER`, which has an email address at every
 *  provider and has not allowed notifications. */
const createActor = async () => {
  const canisterKey = await ECDSAKeyIdentity.generate();
  const expiresAtMillis = Date.now() + 60 * 60 * 1000;
  const expiration = BigInt(expiresAtMillis) * BigInt(1_000_000);
  const chain = await DelegationChain.create(
    canisterKey,
    canisterKey.getPublicKey(),
    new Date(expiresAtMillis),
  );
  const user_key = new Uint8Array(chain.publicKey);
  const signed_delegation = {
    delegation: {
      pubkey: new Uint8Array(chain.delegations[0].delegation.pubkey),
      expiration,
      targets: [],
      permissions: [],
    },
    signature: new Uint8Array(chain.delegations[0].signature),
  };
  const email = new TextEncoder().encode("user@example.com");
  const respondWith = (value: unknown) => () => Promise.resolve({ Ok: value });

  return {
    get_accounts: respondWith(
      [[], [SECOND_ACCOUNT_NUMBER]].map((account_number) => ({
        name: [],
        origin: APP_ORIGIN,
        account_number,
        last_used: [],
      })),
    ),
    prepare_account_delegation: respondWith({ user_key, expiration }),
    get_account_delegation: respondWith(signed_delegation),
    prepare_account_session: respondWith({
      user_key,
      expiration,
      session_id: BigInt(1),
      account_principal: Principal.anonymous(),
      browser_id: BigInt(1),
    }),
    get_account_session: respondWith({ signed_delegation }),
    notification_consent_granted: () => Promise.resolve(false),
    prepare_attributes: respondWith({
      attributes: [],
      issued_at_timestamp_ns: BigInt(0),
    }),
    get_attributes: respondWith({
      certified_attributes: [],
      expires_at_timestamp_ns: expiration,
    }),
    list_available_attributes: respondWith(
      [`openid:${ISSUER}:email`, `sso:${SSO_DOMAIN}:email`].map((key) => [
        key,
        email,
        [],
      ]),
    ),
    identity_info: respondWith({
      email_recovery: [],
      verified_emails: [],
      openid_credentials: [],
    }),
    // Without a value it asks for the user's earlier choice, and there is none.
    prepare_icrc3_attributes: ({ attributes }: PrepareIcrc3AttributeRequest) =>
      Promise.resolve(
        attributes.some(({ value }) => value.length === 0)
          ? { Err: { ConsentRequired: null } }
          : { Ok: { message: new Uint8Array(1) } },
      ),
    get_icrc3_attributes: respondWith({ signature: new Uint8Array(1) }),
  };
};

/** Loads the `/authorize` modules anew, as opening the page does, with a window of the
 *  app next to it. `loadFirst` loads a module before all others. */
const openPage = async (loadFirst?: () => Promise<unknown>) => {
  vi.resetModules();
  await loadFirst?.();
  const { channelErrorStore, channelStore } =
    await import("$lib/stores/channelStore");
  const { authorizationPromptStore, authorizationStore } =
    await import("$lib/stores/authorization.store");
  const { appAccountStore, authorizeOneClick } =
    await import("$lib/stores/appAccount.store");
  const {
    purgeAppSessions,
    rememberAppAccount,
    rememberPrimaryAccountNumber,
    storeAppSession,
  } = await import("$lib/stores/app-session.store");
  const { lastUsedIdentitiesStore } =
    await import("$lib/stores/last-used-identities.store");
  const { authorizeScreenStore } =
    await import("$lib/stores/authorizeScreen.store");
  const { attributeConsentStore } =
    await import("$lib/stores/attributeConsent.store");
  const { notificationConsentStore } =
    await import("$lib/stores/notificationConsent.store");
  const { authenticationStore } =
    await import("$lib/stores/authentication.store");
  const { default: featureFlags } = await import("$lib/state/featureFlags");
  featureFlags.PUSH_NOTIFICATIONS.set(true);
  const signedInStore = authenticationStore as unknown as Writable<unknown>;
  signedInStore.set(undefined);

  const appWindow = document.body.appendChild(
    document.createElement("iframe"),
  ).contentWindow;
  if (appWindow === null) {
    throw new Error("The window of the app has no content");
  }
  const responses: JsonResponse[] = [];
  const steps: string[] = [];
  const detailsAccountNumbers: PrepareIcrc3AttributeRequest["account_number"][] =
    [];
  vi.spyOn(appWindow, "postMessage").mockImplementation(
    (response: JsonResponse) => {
      if (response.id !== "heartbeat") {
        responses.push(response);
        steps.push(`answer ${response.id}`);
      }
    },
  );
  const send = (request: JsonRequest) =>
    window.dispatchEvent(
      new MessageEvent("message", {
        data: request,
        origin: APP_ORIGIN,
        source: appWindow,
      }),
    );

  const errors: string[] = [];
  channelErrorStore.subscribe((error) => {
    if (error !== undefined) {
      errors.push(error);
    }
  });

  return {
    responses,
    errors,
    /** Opens the window with a 1-click sign-in in its URL. */
    askOneClick: () => authorizationPromptStore.set({ isOneClick: true }),
    /** The canister calls and the answers to the app, in the order they were made. */
    steps,
    /** The account of every details the canister was asked to certify. */
    detailsAccountNumbers,
    send,
    /** Opens the window with `prompt=none`, a 1-click sign-in and `hint`, if any, in its
     *  URL. */
    askSilentOneClick: (hint?: string) =>
      authorizationPromptStore.set({ prompt: "none", isOneClick: true, hint }),
    /** Opens the window with `hint`, in a browser that knows it as the user's first
     *  account at `origin`. */
    openWithHint: async (hint: string, origin: string) => {
      lastUsedIdentitiesStore.addLastUsedIdentity({
        identityNumber: IDENTITY_NUMBER,
        authMethod: { passkey: { credentialId: new Uint8Array() } },
      });
      await rememberAppAccount(
        {
          identityNumber: IDENTITY_NUMBER,
          origin: remapToLegacyDomain(origin),
        },
        { accountPrincipal: hint },
      );
      authorizationPromptStore.set({ hint });
    },
    /** Keeps a session of `identityNumber` at the app, and no other one, for its first
     *  account or the one with `accountNumber`. */
    keepSession: async (identityNumber: bigint, accountNumber?: bigint) => {
      await purgeAppSessions(IDENTITY_NUMBER);
      await purgeAppSessions(OTHER_IDENTITY_NUMBER);
      const sessionKey = await ECDSAKeyIdentity.generate();
      const expiresAtMillis = Date.now() + 60 * 60 * 1000;
      const chain = await DelegationChain.create(
        await ECDSAKeyIdentity.generate(),
        sessionKey.getPublicKey(),
        new Date(expiresAtMillis),
      );
      const account = { identityNumber, accountNumber, origin: APP_ORIGIN };
      await rememberAppAccount(account, { accountPrincipal: HINT });
      await storeAppSession(account, {
        keyPair: sessionKey.getKeyPair(),
        chainJson: JSON.stringify(chain.toJSON()),
        expiresAtMillis,
        sessionId: BigInt(1),
        accessLevel: "full-access",
      });
    },
    /** Records the first account of `IDENTITY_NUMBER` at the app without a number, as a
     *  sign-in before it got its name does. */
    rememberFirstAccount: (accountPrincipal: string) =>
      rememberAppAccount(
        { identityNumber: IDENTITY_NUMBER, origin: APP_ORIGIN },
        { accountPrincipal },
      ),
    /** Gives the first account of `IDENTITY_NUMBER` at the app `accountNumber`, as naming
     *  it does. */
    nameFirstAccount: (accountNumber: bigint) =>
      rememberPrimaryAccountNumber({
        identityNumber: IDENTITY_NUMBER,
        accountNumber,
        origin: APP_ORIGIN,
      }),
    appAccount: () => get(appAccountStore),
    /** The origin the sign-in screens are open for. */
    requestOrigin: () => get(authorizationStore)?.effectiveOrigin,
    silentOneClickOrigin: () => get(authorizationStore)?.silentOneClickOrigin,
    connect: () => {
      channelStore.establish();
      send({ jsonrpc: "2.0", id: "heartbeat", method: "icrc29_status" });
    },
    /** Loads the page with `requests` over the redirect transport, or without any as the
     *  provider's redirect back does. Returns the answers the app got, once it did. */
    visit: (requests?: JsonRequest[]) => {
      const assign = vi.fn<(url: string) => void>();
      const hash =
        requests !== undefined
          ? `#${new URLSearchParams({
              message: JSON.stringify(requests),
              callback: CALLBACK,
              state: "state",
            })}`
          : "";
      vi.stubGlobal("location", {
        href: `${window.origin}/authorize${hash}`,
        origin: window.origin,
        pathname: "/authorize",
        search: "",
        hash,
        assign,
      });
      // No app opened this page.
      vi.stubGlobal("opener", null);
      vi.stubGlobal("fetch", () =>
        Promise.resolve(Response.json({ callbacks: [CALLBACK] })),
      );
      const storedFlow = sessionStorage.getItem("ii-icrc167-url-flow");
      channelStore.establish(
        requests === undefined && storedFlow !== null
          ? {
              allowedOrigin: APP_ORIGIN,
              resumeToken: JSON.parse(storedFlow).resumeToken,
            }
          : undefined,
      );
      return (): JsonResponse[] => {
        const [deliveryUrl] = assign.mock.calls.flat();
        return deliveryUrl === undefined
          ? []
          : JSON.parse(
              new URLSearchParams(new URL(deliveryUrl).hash.slice(1)).get(
                "message",
              ) ?? "[]",
            );
      };
    },
    isConnected: () => get(channelStore) !== undefined,
    /** Signs in and continues to the app, as the user does at a sign-in of kind `flow`.
     *  The canister refuses `failingMethod`, if any. */
    continueToApp: async (
      flow: AuthorizationFlow,
      failingMethod?: keyof Awaited<ReturnType<typeof createActor>>,
    ) => {
      authorizationStore.setFlow(flow);
      signedInStore.set({
        identityNumber: IDENTITY_NUMBER,
        identity: new AnonymousIdentity(),
        actor: Object.fromEntries(
          Object.entries(await createActor()).map(([method, call]) => [
            method,
            (request: PrepareIcrc3AttributeRequest) => {
              steps.push(method);
              if (method === "prepare_icrc3_attributes") {
                detailsAccountNumbers.push(request.account_number);
              }
              return method === failingMethod
                ? Promise.reject(new Error("refused"))
                : call(request);
            },
          ]),
        ),
        authMethod: { passkey: { credentialId: new Uint8Array() } },
      });
      if (flow.type !== "regular") {
        authorizeOneClick(flow);
        return;
      }
      authorizationStore.authorize(
        Promise.resolve(undefined),
        "full-access",
        undefined,
        false,
      );
    },
    /** Signs in as another identity and back, as managing that one does. */
    manageAnotherIdentity: async () => {
      const authenticated = get(signedInStore);
      signedInStore.set({
        identityNumber: IDENTITY_NUMBER + BigInt(1),
        identity: new AnonymousIdentity(),
      });
      await new Promise((resolve) => setTimeout(resolve));
      signedInStore.set(authenticated);
    },
    /** Answers every question except `unansweredQuestion` as soon as it can be
     *  answered, and returns the ones that were asked. Notifications are neither turned
     *  on nor declined. */
    answerQuestions: (unansweredQuestion?: Question) => {
      const questions: Question[] = [];
      authorizeScreenStore.subscribe((screen) => {
        if (
          screen.isHeld ||
          (screen.type !== "attributes" && screen.type !== "notifications") ||
          (screen.type === "attributes" && screen.isLoading)
        ) {
          return;
        }
        questions.push(screen.type);
        if (screen.type === unansweredQuestion) {
          return;
        }
        if (screen.type === "attributes") {
          attributeConsentStore.setConsent({
            attributes: [],
            offeredAttributes: [],
          });
        } else {
          notificationConsentStore.settle(screen.context, "unfinished");
        }
      });
      return questions;
    },
  };
};

/** Resolves once `responses` holds a response to each of `cases`, and checks that there
 *  is exactly one for each and that it is not an error. */
const expectOneResultEach = async (
  responses: JsonResponse[],
  cases: NamedCase[],
) => {
  await vi.waitFor(() => {
    expect(new Set(responses.map(({ id }) => id)).size).toBe(cases.length);
  });
  expect(
    responses.map((response) => [response.id, "result" in response]).sort(),
  ).toEqual(cases.map(({ name }) => [name, true]).sort());
};

const questionsOf = (cases: NamedCase[]) =>
  cases.flatMap(({ question }) => question ?? []).sort();

/** The heartbeat of every opened page keeps a timer of up to 10 seconds running, which
 *  fails once the test environment has removed `window`. */
const timeoutCalls = vi.spyOn(globalThis, "setTimeout");
afterAll(() => {
  timeoutCalls.mock.results.forEach(({ value }) => clearTimeout(value));
});

describe("the order of an app's requests", () => {
  beforeEach(() => {
    vi.unstubAllGlobals();
    document.body.replaceChildren();
  });

  describe.each(NAMED_CASES)("$name", (orderCase) => {
    it.each(orderCase.flows)(
      "is answered once at a $type sign-in, sent before or after every other request",
      async (flow) => {
        const otherCases = casesAt(flow).filter(
          ({ name }) => name !== orderCase.name,
        );
        for (const cases of [
          [orderCase, ...otherCases],
          [...otherCases, orderCase],
        ]) {
          const page = await openPage();
          const questions = page.answerQuestions();

          page.connect();
          cases.map(requestOf).forEach(page.send);
          await page.continueToApp(flow);

          await expectOneResultEach(page.responses, cases);
          expect(questions.sort()).toEqual(questionsOf(cases));
          expect(page.errors).toEqual([]);
        }
      },
    );
  });

  it.each(EVERY_FLOW)(
    "is followed at a $type sign-in when each request is sent after the last answer",
    async (flow) => {
      const cases = casesAt(flow);
      const page = await openPage();
      const questions = page.answerQuestions();
      page.connect();
      await page.continueToApp(flow);

      for (const [index, orderCase] of cases.entries()) {
        page.send(requestOf(orderCase));
        await expectOneResultEach(page.responses, cases.slice(0, index + 1));
      }

      expect(questions.sort()).toEqual(questionsOf(cases));
      expect(page.errors).toEqual([]);
    },
  );

  it.each(["attributes", "notifications"] as const)(
    "lets only requests that need no sign-in be answered while the %s question is open",
    async (question) => {
      const page = await openPage();
      const questions = page.answerQuestions(question);
      const isStateless = ({ method }: NamedCase) =>
        method.startsWith("icrc25_");
      const statelessCases = NAMED_CASES.filter(isStateless);
      page.connect();
      casesAt(REGULAR)
        .filter((orderCase) => !isStateless(orderCase))
        .map(requestOf)
        .forEach(page.send);
      await page.continueToApp(REGULAR);
      await vi.waitFor(() => expect(questions).toContain(question));

      statelessCases.map(requestOf).forEach(page.send);

      await expectOneResultEach(page.responses, statelessCases);
    },
  );

  it.each(["notificationConsent", "consentAttributes"] as const)(
    "sends the sign-in where an invalid %s request is answered with an error",
    async (name) => {
      const page = await openPage();
      page.answerQuestions();
      page.connect();
      page.send({
        jsonrpc: "2.0",
        id: name,
        method: ORDER_CASES[name].method,
        params: { icrc95DerivationOrigin: "not an origin" },
      });
      page.send(requestOf({ name: "delegation", ...ORDER_CASES.delegation }));

      await page.continueToApp(REGULAR);

      await vi.waitFor(() => expect(page.responses).toHaveLength(2));
      expect(
        page.responses.map((response) => [response.id, "result" in response]),
      ).toEqual([
        [name, false],
        ["delegation", true],
      ]);
      expect(page.errors).toEqual([]);
    },
  );

  it.each(["notificationConsent", "consentAttributes"] as const)(
    "sends no sign-in where the app may not use the origin of its %s request",
    async (name) => {
      vi.stubGlobal("fetch", () => Promise.reject(new Error("not listed")));
      const page = await openPage();
      page.answerQuestions();
      page.connect();
      page.send({
        jsonrpc: "2.0",
        id: name,
        method: ORDER_CASES[name].method,
        params: {
          ...ORDER_CASES[name].params,
          icrc95DerivationOrigin: "https://other.example.com",
        },
      });
      page.send(requestOf({ name: "delegation", ...ORDER_CASES.delegation }));

      await page.continueToApp(REGULAR);
      await vi.waitFor(() => expect(page.errors).not.toEqual([]));
      await new Promise((resolve) => setTimeout(resolve, 50));

      expect(page.errors).toEqual(["unverified-origin"]);
      expect(page.responses).toEqual([]);
    },
  );

  const mint = ["prepare_account_delegation", "get_account_delegation"];
  const readDetails = ["identity_info", "list_available_attributes"];
  const signDetails = ["prepare_icrc3_attributes", "get_icrc3_attributes"];
  const stepsOfRequests: {
    flow: AuthorizationFlow;
    names: (keyof typeof ORDER_CASES)[];
    steps: string[];
  }[] = [
    {
      flow: REGULAR,
      names: ["delegation"],
      steps: [...mint, "answer delegation"],
    },
    {
      flow: REGULAR,
      names: ["sessionDelegation"],
      steps: [
        "prepare_account_session",
        "get_account_session",
        "answer sessionDelegation",
      ],
    },
    {
      flow: REGULAR,
      names: ["delegation", "notificationConsent"],
      steps: [...mint, "answer delegation", "answer notificationConsent"],
    },
    {
      flow: REGULAR,
      names: ["delegation", "consentAttributes"],
      steps: [
        ...readDetails,
        ...mint,
        ...signDetails,
        "answer delegation",
        "answer consentAttributes",
      ],
    },
    {
      flow: REGULAR,
      names: ["delegation", "consentAttributes", "notificationConsent"],
      steps: [
        ...readDetails,
        ...mint,
        ...signDetails,
        "answer delegation",
        "answer consentAttributes",
        "answer notificationConsent",
      ],
    },
    {
      flow: ONE_CLICK_OPENID,
      names: ["delegation"],
      steps: [...mint, "answer delegation"],
    },
    {
      flow: ONE_CLICK_OPENID,
      names: ["delegation", "oneClickOpenIdAttributes"],
      steps: [
        ...mint,
        "list_available_attributes",
        ...signDetails,
        "answer delegation",
        "answer oneClickOpenIdAttributes",
      ],
    },
  ];
  it.each(stepsOfRequests)(
    "takes the calls it needs in order at a $flow.type sign-in: $names",
    async ({ flow, names, steps }) => {
      const page = await openPage();
      page.answerQuestions();
      page.connect();
      names
        .map((name) => requestOf({ name, ...ORDER_CASES[name] }))
        .forEach(page.send);

      await page.continueToApp(flow);
      await vi.waitFor(() => expect(page.responses).toHaveLength(names.length));

      // Reads of the consent to notify are left out: the notification check gives up on
      // them after a while, so how many there are depends on time.
      expect(
        page.steps.filter((step) => step !== "notification_consent_granted"),
      ).toEqual(steps);
    },
  );

  it.each([
    { flow: REGULAR, name: "consentAttributes" },
    { flow: ONE_CLICK_OPENID, name: "oneClickOpenIdAttributes" },
    { flow: ONE_CLICK_SSO, name: "oneClickSsoAttributes" },
  ] as const)(
    "sends no sign-in of kind $flow.type where its details can't be signed",
    async ({ flow, name }) => {
      const page = await openPage();
      page.answerQuestions();
      page.connect();
      page.send(requestOf({ name, ...ORDER_CASES[name] }));
      page.send(requestOf({ name: "delegation", ...ORDER_CASES.delegation }));

      await page.continueToApp(flow, "prepare_icrc3_attributes");
      await vi.waitFor(() => expect(page.errors).not.toEqual([]));
      await new Promise((resolve) => setTimeout(resolve, 50));

      expect(page.errors).toEqual(["attributes-failed"]);
      expect(page.responses).toEqual([]);
    },
  );

  it("sends no sign-in where the answer about notifications can't be read", async () => {
    const page = await openPage();
    page.answerQuestions();
    page.connect();
    (["notificationConsent", "delegation"] as const)
      .map((name) => requestOf({ name, ...ORDER_CASES[name] }))
      .forEach(page.send);

    await page.continueToApp(REGULAR, "notification_consent_granted");
    await vi.waitFor(() => expect(page.errors).not.toEqual([]));
    await new Promise((resolve) => setTimeout(resolve, 50));

    expect(page.errors).toEqual(["notification-consent-failed"]);
    expect(page.responses).toEqual([]);
  });

  it("signs the sign-in once where the user manages another identity on a question", async () => {
    const page = await openPage();
    const questions = page.answerQuestions("notifications");
    page.connect();
    (["notificationConsent", "delegation"] as const)
      .map((name) => requestOf({ name, ...ORDER_CASES[name] }))
      .forEach(page.send);
    await page.continueToApp(REGULAR);
    await vi.waitFor(() => expect(questions).toEqual(["notifications"]));

    await page.manageAnotherIdentity();
    page.answerQuestions();

    await vi.waitFor(() => expect(page.responses).toHaveLength(2));
    expect(page.steps.filter((step) => mint.includes(step))).toEqual(mint);
    expect(page.errors).toEqual([]);
  });

  const oneClickDetails = [
    { flow: ONE_CLICK_OPENID, name: "oneClickOpenIdAttributes" },
    { flow: ONE_CLICK_SSO, name: "oneClickSsoAttributes" },
    { flow: ONE_CLICK_OPENID, name: "consentAttributes" },
    { flow: ONE_CLICK_SSO, name: "consentAttributes" },
  ] as const;
  it.each(oneClickDetails)(
    "answers $name asked for alone after a $flow.type sign-in",
    async ({ flow, name }) => {
      const page = await openPage();
      page.askOneClick();
      page.answerQuestions();
      page.connect();
      await page.continueToApp(flow);

      const orderCase = { name, ...ORDER_CASES[name] };
      page.send(requestOf(orderCase));

      await expectOneResultEach(page.responses, [orderCase]);
      expect(page.errors).toEqual([]);
    },
  );

  it.each(oneClickDetails.filter(({ name }) => name !== "consentAttributes"))(
    "answers $name asked for alone after a silent $flow.type sign-in",
    async ({ flow, name }) => {
      const page = await openPage();
      page.askSilentOneClick();
      page.answerQuestions();
      page.connect();
      const orderCase = { name, ...ORDER_CASES[name] };
      page.send(requestOf(orderCase));
      await page.continueToApp(flow);

      await expectOneResultEach(page.responses, [orderCase]);
      expect(page.errors).toEqual([]);
    },
  );

  it.each([
    { origin: "the app's own origin", icrc95DerivationOrigin: undefined },
    {
      origin: "another origin of the app",
      icrc95DerivationOrigin: DERIVATION_ORIGIN,
    },
  ])(
    "tells a silent 1-click sign-in that details are asked for $origin before it is done",
    async ({ icrc95DerivationOrigin }) => {
      vi.stubGlobal("fetch", () =>
        Promise.resolve(Response.json({ alternativeOrigins: [APP_ORIGIN] })),
      );
      const page = await openPage();
      page.askSilentOneClick();
      page.connect();
      const { params, ...orderCase } = ORDER_CASES.oneClickSsoAttributes;
      page.send(
        requestOf({
          name: "oneClickSsoAttributes",
          ...orderCase,
          params: { ...params, icrc95DerivationOrigin },
        }),
      );

      await vi.waitFor(() =>
        expect(page.silentOneClickOrigin()).toBe(
          remapToLegacyDomain(icrc95DerivationOrigin ?? APP_ORIGIN),
        ),
      );
      expect(page.requestOrigin()).toBeUndefined();
      expect(page.responses).toEqual([]);
    },
  );

  it.each([
    { flow: ONE_CLICK_OPENID, name: "consentAttributes" },
    { flow: ONE_CLICK_SSO, name: "consentAttributes" },
    { flow: REGULAR, name: "consentAttributes" },
    { flow: REGULAR, name: "oneClickOpenIdAttributes" },
    { flow: REGULAR, name: "oneClickSsoAttributes" },
  ] as const)(
    "refuses $name in a silent 1-click window that ends in a $flow.type sign-in",
    async ({ flow, name }) => {
      const page = await openPage();
      page.askSilentOneClick();
      const questions = page.answerQuestions();
      page.connect();
      page.send(requestOf({ name, ...ORDER_CASES[name] }));
      await page.continueToApp(flow);

      await vi.waitFor(() => expect(page.responses).toHaveLength(1));
      expect(page.responses).toEqual([
        expect.objectContaining({
          id: name,
          error: {
            code: INTERACTION_REQUIRED_ERROR_CODE,
            message: "Interaction required",
          },
        }),
      ]);
      expect(questions).toEqual([]);
      expect(page.requestOrigin()).toBeUndefined();
      expect(page.errors).toEqual([]);
    },
  );

  it("refuses an empty list of keys in a silent 1-click window that ends in a regular sign-in", async () => {
    const page = await openPage();
    page.askSilentOneClick();
    const questions = page.answerQuestions();
    page.connect();
    page.send(
      requestOf({
        name: "consentAttributes",
        ...ORDER_CASES.consentAttributes,
        params: { keys: [], nonce: NONCE },
      }),
    );
    await page.continueToApp(REGULAR);

    await vi.waitFor(() => expect(page.responses).toHaveLength(1));
    expect(page.responses).toEqual([
      expect.objectContaining({
        error: {
          code: INTERACTION_REQUIRED_ERROR_CODE,
          message: "Interaction required",
        },
      }),
    ]);
    expect(questions).toEqual([]);
    expect(page.requestOrigin()).toBeUndefined();
    expect(page.errors).toEqual([]);
  });

  it.each([
    {
      name: "oneClickSsoAttributes",
      outcome: "shows an error",
      responses: [],
      errors: ["unverified-origin"],
    },
    {
      name: "consentAttributes",
      outcome: "refuses the request",
      responses: [
        expect.objectContaining({
          error: {
            code: INTERACTION_REQUIRED_ERROR_CODE,
            message: "Interaction required",
          },
        }),
      ],
      errors: [],
    },
  ] as const)(
    "$outcome where $name is asked for an origin the app may not use in a silent 1-click window",
    async ({ name, responses, errors }) => {
      vi.stubGlobal("fetch", () =>
        Promise.resolve(Response.json({ alternativeOrigins: [] })),
      );
      const page = await openPage();
      page.askSilentOneClick();
      const questions = page.answerQuestions();
      page.connect();
      const { params, ...orderCase } = ORDER_CASES[name];
      page.send(
        requestOf({
          name,
          ...orderCase,
          params: { ...params, icrc95DerivationOrigin: DERIVATION_ORIGIN },
        }),
      );
      await page.continueToApp(ONE_CLICK_SSO);

      await vi.waitFor(() =>
        expect([...page.responses, ...page.errors]).toHaveLength(1),
      );
      expect(page.responses).toEqual(responses);
      expect(page.errors).toEqual(errors);
      expect(questions).toEqual([]);
      expect(page.silentOneClickOrigin()).toBeUndefined();
    },
  );

  it.each([ONE_CLICK_OPENID, ONE_CLICK_SSO])(
    "refuses details a silent $type sign-in doesn't approve, and still sends the sign-in the app asks for",
    async (flow) => {
      const page = await openPage();
      page.askSilentOneClick();
      const questions = page.answerQuestions();
      page.connect();
      for (const name of ["delegation", "consentAttributes"] as const) {
        page.send(requestOf({ name, ...ORDER_CASES[name] }));
      }
      await page.continueToApp(flow);

      await vi.waitFor(() => expect(page.responses).toHaveLength(2));
      expect(page.responses).toEqual(
        expect.arrayContaining([
          expect.objectContaining({
            id: "delegation",
            result: expect.anything(),
          }),
          expect.objectContaining({
            id: "consentAttributes",
            error: {
              code: INTERACTION_REQUIRED_ERROR_CODE,
              message: "Interaction required",
            },
          }),
        ]),
      );
      expect(questions).toEqual([]);
      expect(page.errors).toEqual([]);
    },
  );

  it.each(oneClickDetails)(
    "answers $name asked for alone where a $flow.type sign-in ends while the app's origin is checked",
    async ({ flow, name }) => {
      let allowOrigin = () => {};
      const fetchOrigins = vi.fn(
        () =>
          new Promise((resolve) => {
            allowOrigin = () =>
              resolve(Response.json({ alternativeOrigins: [APP_ORIGIN] }));
          }),
      );
      vi.stubGlobal("fetch", fetchOrigins);
      const page = await openPage();
      page.askOneClick();
      page.answerQuestions();
      page.connect();
      const orderCase = { name, ...ORDER_CASES[name] };
      page.send(
        requestOf({
          ...orderCase,
          params: {
            ...orderCase.params,
            icrc95DerivationOrigin: DERIVATION_ORIGIN,
          },
        }),
      );
      await vi.waitFor(() => expect(fetchOrigins).toHaveBeenCalled());

      await page.continueToApp(flow);
      fetchOrigins.mockImplementation(() =>
        Promise.resolve(Response.json({ alternativeOrigins: [APP_ORIGIN] })),
      );
      allowOrigin();

      await expectOneResultEach(page.responses, [orderCase]);
      expect(page.errors).toEqual([]);
    },
  );

  it.each(["notificationConsent", "consentAttributes"] as const)(
    "opens a sign-in on the hinted account where the origin of a %s request is checked first",
    async (name) => {
      const allowOrigins: (() => void)[] = [];
      vi.stubGlobal(
        "fetch",
        vi.fn(
          () =>
            new Promise((resolve) => {
              allowOrigins.push(() =>
                resolve(Response.json({ alternativeOrigins: [APP_ORIGIN] })),
              );
            }),
        ),
      );
      const page = await openPage();
      await page.openWithHint(HINT, DERIVATION_ORIGIN);
      page.connect();

      const orderCases = [
        { name, icrc95DerivationOrigin: QUESTION_ORIGIN },
        { name: "delegation", icrc95DerivationOrigin: DERIVATION_ORIGIN },
      ] as const;
      for (const [index, { name: caseName, icrc95DerivationOrigin }] of [
        ...orderCases.entries(),
      ]) {
        const { params, ...orderCase } = ORDER_CASES[caseName];
        page.send(
          requestOf({
            name: caseName,
            ...orderCase,
            params: { ...params, icrc95DerivationOrigin },
          }),
        );
        await vi.waitFor(() => expect(allowOrigins).toHaveLength(index + 1));
      }
      for (const allowOrigin of allowOrigins) {
        allowOrigin();
        await new Promise((resolve) => setTimeout(resolve, 20));
      }

      await vi.waitFor(() =>
        expect(page.appAccount()).toEqual({
          identityNumber: IDENTITY_NUMBER,
          accountNumber: undefined,
        }),
      );
    },
  );

  it("asks for details asked for alone after a canceled 1-click sign-in", async () => {
    const page = await openPage();
    page.askOneClick();
    const questions = page.answerQuestions();
    page.connect();
    const orderCase = {
      name: "consentAttributes",
      ...ORDER_CASES.consentAttributes,
    };
    page.send(requestOf(orderCase));
    await vi.waitFor(() => expect(page.requestOrigin()).toBe(APP_ORIGIN));
    await page.continueToApp(REGULAR);

    await expectOneResultEach(page.responses, [orderCase]);
    expect(questions).toEqual(["attributes"]);
  });

  it("asks for details asked for alone where no account of the app is known", async () => {
    const page = await openPage();
    const questions = page.answerQuestions();
    page.connect();
    const orderCase = {
      name: "consentAttributes",
      ...ORDER_CASES.consentAttributes,
    };
    page.send(requestOf(orderCase));
    await vi.waitFor(() => expect(page.requestOrigin()).toBe(APP_ORIGIN));
    await page.continueToApp(REGULAR);

    await expectOneResultEach(page.responses, [orderCase]);
    expect(questions).toEqual(["attributes"]);
  });

  it("answers every request where a request handler is loaded before the channel", async () => {
    const page = await openPage(
      () => import("$lib/stores/channelHandlers/attributes"),
    );
    page.answerQuestions();
    page.connect();
    const cases = casesAt(REGULAR);
    cases.map(requestOf).forEach(page.send);

    await page.continueToApp(REGULAR);

    await expectOneResultEach(page.responses, cases);
    expect(page.errors).toEqual([]);
  });

  it("sends the sign-in where a legacy request for details fails", async () => {
    const page = await openPage();
    page.connect();
    page.send(requestOf({ name: "delegation", ...ORDER_CASES.delegation }));
    page.send(
      requestOf({ name: "legacyAttributes", ...ORDER_CASES.legacyAttributes }),
    );

    await page.continueToApp(ONE_CLICK_OPENID, "prepare_attributes");

    await vi.waitFor(() => expect(page.responses).toHaveLength(1));
    expect(page.responses).toEqual([
      expect.objectContaining({ id: "delegation", result: expect.anything() }),
    ]);
    expect(page.errors).toEqual(["attributes-failed"]);
  });

  it.each([
    {
      failure: "the details can't be read",
      failingMethod: "list_available_attributes",
      error: "attributes-failed",
    },
    {
      failure: "the sign-in can't be signed",
      failingMethod: "prepare_account_delegation",
      error: "delegation-failed",
    },
  ] as const)(
    "sends neither the sign-in nor the details where $failure",
    async ({ failingMethod, error }) => {
      const page = await openPage();
      page.answerQuestions();
      page.connect();
      NAMED_CASES.filter(({ name }) =>
        ["delegation", "consentAttributes"].includes(name),
      )
        .map(requestOf)
        .forEach(page.send);

      await page.continueToApp(REGULAR, failingMethod);
      await vi.waitFor(() => expect(page.errors).toContain(error));
      await new Promise((resolve) => setTimeout(resolve, 50));

      expect(page.errors).toEqual([error]);
      expect(page.responses).toEqual([]);
    },
  );
});

describe("a silent 1-click window of an app with a kept session", () => {
  const SESSION = requestOf({
    name: "sessionDelegation",
    ...ORDER_CASES.sessionDelegation,
  });
  const NAMED_DETAILS = [
    {
      flow: ONE_CLICK_OPENID,
      details: requestOf({
        name: "details",
        ...ORDER_CASES.oneClickOpenIdAttributes,
      }),
    },
    {
      flow: ONE_CLICK_SSO,
      details: requestOf({
        name: "details",
        ...ORDER_CASES.oneClickSsoAttributes,
      }),
    },
  ];
  const DETAILS = [
    ...NAMED_DETAILS.map((namedDetails) => ({
      ...namedDetails,
      keys: "the email address",
    })),
    ...NAMED_DETAILS.map(({ flow, details }) => ({
      flow,
      details: { ...details, params: { keys: [], nonce: NONCE } },
      keys: "an empty list of keys",
    })),
  ];
  const refusedResponse = expect.objectContaining({
    error: expect.objectContaining({ code: INTERACTION_REQUIRED_ERROR_CODE }),
  });
  const answeredResponse = expect.objectContaining({
    result: expect.anything(),
  });

  beforeEach(() => {
    vi.unstubAllGlobals();
    document.body.replaceChildren();
    sessionStorage.clear();
  });
  afterEach(() => {
    vi.unstubAllGlobals();
  });

  describe.each(DETAILS)("$keys, $flow.type sign-in", ({ flow, details }) => {
    it.each([
      { first: "the session", requests: [SESSION, details] },
      { first: "the details", requests: [details, SESSION] },
    ])(
      "gets only $first where those are answered first and the other is of another identity",
      async ({ requests: [firstRequest, secondRequest] }) => {
        const page = await openPage();
        await page.keepSession(OTHER_IDENTITY_NUMBER);
        page.askSilentOneClick();
        page.connect();
        await page.continueToApp(flow);

        page.send(firstRequest);
        await vi.waitFor(() =>
          expect(page.responses).toEqual([answeredResponse]),
        );
        page.send(secondRequest);

        await vi.waitFor(() =>
          expect(page.responses).toEqual([answeredResponse, refusedResponse]),
        );
        expect(page.errors).toEqual([]);
      },
    );

    it("gets one of the two where both are asked for at once and are of two identities", async () => {
      const page = await openPage();
      await page.keepSession(OTHER_IDENTITY_NUMBER);
      page.askSilentOneClick();
      page.connect();
      [details, SESSION].forEach(page.send);
      await page.continueToApp(flow);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, refusedResponse]),
      );
      expect(page.errors).toEqual([]);
    });

    it("gets both where they are of one identity", async () => {
      const page = await openPage();
      await page.keepSession(IDENTITY_NUMBER);
      page.askSilentOneClick();
      page.connect();
      [details, SESSION].forEach(page.send);
      await page.continueToApp(flow);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, answeredResponse]),
      );
      expect(page.errors).toEqual([]);
    });

    it.each([
      {
        outcome: "no details of another identity than",
        identityNumber: OTHER_IDENTITY_NUMBER,
        detailsAnswer: refusedResponse,
      },
      {
        outcome: "the details of the identity of",
        identityNumber: IDENTITY_NUMBER,
        detailsAnswer: answeredResponse,
      },
    ])(
      "gets $outcome the session answered before the redirect to the provider",
      async ({ identityNumber, detailsAnswer }) => {
        const firstPage = await openPage();
        await firstPage.keepSession(identityNumber);
        firstPage.askSilentOneClick();
        firstPage.visit([SESSION, details]);
        await vi.waitFor(() =>
          expect(sessionStorage.getItem("ii-icrc167-url-flow")).toContain(
            "signerDelegation",
          ),
        );

        const page = await openPage();
        page.askSilentOneClick();
        const readAnswers = page.visit();
        await page.continueToApp(flow);

        await vi.waitFor(() =>
          expect(readAnswers()).toEqual([answeredResponse, detailsAnswer]),
        );
        expect(page.errors).toEqual([]);
      },
    );

    it("gets no details of another identity than the session it got at an earlier redirect", async () => {
      const firstPage = await openPage();
      await firstPage.keepSession(OTHER_IDENTITY_NUMBER);
      firstPage.askSilentOneClick();
      const readFirstAnswers = firstPage.visit([SESSION]);
      await vi.waitFor(() =>
        expect(readFirstAnswers()).toEqual([answeredResponse]),
      );

      const page = await openPage();
      page.askSilentOneClick();
      const readAnswers = page.visit([details]);
      await page.continueToApp(flow);

      await vi.waitFor(() => expect(readAnswers()).toEqual([refusedResponse]));
      expect(page.errors).toEqual([]);
    });

    it.each([
      {
        owner: "another identity",
        identityNumber: OTHER_IDENTITY_NUMBER,
        accountNumber: undefined,
        sessionAnswer: refusedResponse,
      },
      {
        owner: "another account",
        identityNumber: IDENTITY_NUMBER,
        accountNumber: SECOND_ACCOUNT_NUMBER,
        sessionAnswer: refusedResponse,
      },
      {
        owner: "the same account",
        identityNumber: IDENTITY_NUMBER,
        accountNumber: undefined,
        sessionAnswer: answeredResponse,
      },
    ])(
      "gets the details at an earlier redirect, then a session of $owner",
      async ({ identityNumber, accountNumber, sessionAnswer }) => {
        const firstPage = await openPage();
        await firstPage.keepSession(identityNumber, accountNumber);
        firstPage.askSilentOneClick();
        const readFirstAnswers = firstPage.visit([details]);
        await firstPage.continueToApp(flow);
        await vi.waitFor(() =>
          expect(readFirstAnswers()).toEqual([answeredResponse]),
        );

        const page = await openPage();
        page.askSilentOneClick();
        const readAnswers = page.visit([SESSION]);

        await vi.waitFor(() => expect(readAnswers()).toEqual([sessionAnswer]));
        expect(page.errors).toEqual([]);
      },
    );

    it("gets no session of another account than the details before it", async () => {
      const page = await openPage();
      await page.keepSession(IDENTITY_NUMBER, SECOND_ACCOUNT_NUMBER);
      await page.rememberFirstAccount(FIRST_ACCOUNT_PRINCIPAL);
      page.askSilentOneClick();
      page.connect();
      await page.continueToApp(flow);
      page.send(details);
      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse]),
      );
      page.send(SESSION);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, refusedResponse]),
      );
      expect(page.detailsAccountNumbers).toEqual([[]]);
      expect(page.errors).toEqual([]);
    });

    it("gets both where the session is from before the account got its name", async () => {
      const page = await openPage();
      await page.keepSession(IDENTITY_NUMBER);
      await page.nameFirstAccount(SECOND_ACCOUNT_NUMBER);
      page.askSilentOneClick(HINT);
      page.connect();
      page.send(details);
      await page.continueToApp(flow);
      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse]),
      );
      page.send(SESSION);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, answeredResponse]),
      );
      expect(page.detailsAccountNumbers).toEqual([[SECOND_ACCOUNT_NUMBER]]);
    });

    it("gets the session after the details where the account got its name before both", async () => {
      const page = await openPage();
      await page.keepSession(IDENTITY_NUMBER, SECOND_ACCOUNT_NUMBER);
      await page.rememberFirstAccount(HINT);
      page.askSilentOneClick();
      page.connect();
      page.send(details);
      await page.continueToApp(flow);
      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse]),
      );
      page.send(SESSION);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, answeredResponse]),
      );
      expect(page.detailsAccountNumbers).toEqual([[SECOND_ACCOUNT_NUMBER]]);
      expect(page.errors).toEqual([]);
    });

    it("gets the details of the account of the session before them", async () => {
      const page = await openPage();
      await page.keepSession(IDENTITY_NUMBER, SECOND_ACCOUNT_NUMBER);
      page.askSilentOneClick();
      page.connect();
      page.send(SESSION);
      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse]),
      );
      page.send(details);
      await page.continueToApp(flow);

      await vi.waitFor(() =>
        expect(page.responses).toEqual([answeredResponse, answeredResponse]),
      );
      expect(page.detailsAccountNumbers).toEqual([[SECOND_ACCOUNT_NUMBER]]);
      expect(page.errors).toEqual([]);
    });

    it.each([
      {
        owner: "another",
        identityNumber: OTHER_IDENTITY_NUMBER,
        sessionAnswer: refusedResponse,
      },
      {
        owner: "the same",
        identityNumber: IDENTITY_NUMBER,
        sessionAnswer: answeredResponse,
      },
    ])(
      "gets the details in a pop-up after a redirect that answered with a session of $owner identity",
      async ({ identityNumber, sessionAnswer }) => {
        const firstPage = await openPage();
        await firstPage.keepSession(identityNumber);
        firstPage.askSilentOneClick();
        const readFirstAnswers = firstPage.visit([SESSION]);
        await vi.waitFor(() =>
          expect(readFirstAnswers()).toEqual([answeredResponse]),
        );
        vi.unstubAllGlobals();

        const page = await openPage();
        page.askSilentOneClick();
        page.connect();
        page.send(details);
        await page.continueToApp(flow);
        await vi.waitFor(() =>
          expect(page.responses).toEqual([answeredResponse]),
        );
        page.send(SESSION);

        await vi.waitFor(() =>
          expect(page.responses).toEqual([answeredResponse, sessionAnswer]),
        );
        expect(page.errors).toEqual([]);
      },
    );

    it.each([
      {
        window: "a window that isn't silent",
        open: (page: Awaited<ReturnType<typeof openPage>>) =>
          page.askOneClick(),
      },
      {
        window: "a window with another hint",
        open: (page: Awaited<ReturnType<typeof openPage>>) =>
          page.askSilentOneClick(HINT),
      },
    ])(
      "gets details of another identity than the session before in $window",
      async ({ open }) => {
        const firstPage = await openPage();
        await firstPage.keepSession(OTHER_IDENTITY_NUMBER);
        firstPage.askSilentOneClick();
        const readFirstAnswers = firstPage.visit([SESSION]);
        await vi.waitFor(() =>
          expect(readFirstAnswers()).toEqual([answeredResponse]),
        );

        const page = await openPage();
        open(page);
        const readAnswers = page.visit([details]);
        await page.continueToApp(flow);

        await vi.waitFor(() =>
          expect(readAnswers()).toEqual([answeredResponse]),
        );
        expect(page.errors).toEqual([]);
      },
    );
  });
});

it("shows an error and sends no sign-in where an app has more than 100 waiting", async () => {
  const page = await openPage();
  page.connect();
  const requestSignIn = (id: number) =>
    page.send({
      jsonrpc: "2.0",
      id,
      method: "icrc34_delegation",
      params: { publicKey: APP_PUBLIC_KEY },
    });

  for (let id = 1; id <= 100; id++) {
    requestSignIn(id);
  }
  await vi.waitFor(() => expect(page.isConnected()).toBe(true));
  expect(page.errors).toEqual([]);

  requestSignIn(101);
  expect(page.errors).toEqual(["invalid-request"]);

  await page.continueToApp(REGULAR);
  await new Promise((resolve) => setTimeout(resolve, 50));
  expect(page.responses).toEqual([]);
});
