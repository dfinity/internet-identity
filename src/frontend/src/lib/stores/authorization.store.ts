import type { Identity } from "@icp-sdk/core/agent";
import { derived, get, type Readable, writable } from "svelte/store";
import { authenticationStore } from "$lib/stores/authentication.store";
import type { AccessLevel } from "$lib/utils/accessLevel";

export type AuthorizationFlow =
  | { type: "1-click-openid"; issuer: string }
  | { type: "1-click-sso"; domain: string }
  | { type: "regular" };

export type AuthorizationContext = {
  effectiveOrigin?: string;
  /** The origin a silent 1-click sign-in is for, before `effectiveOrigin` is set. Unlike
   *  that one it opens no sign-in screens where the sign-in fails. */
  silentOneClickOrigin?: string;
  flow?: AuthorizationFlow;
  /** The session duration the app requested (`maxTimeToLive`, nanoseconds), or
   *  `undefined` when the app didn't specify one. Surfaced to the UI so the
   *  sign-in screen can offer durations up to this value — the app's request is
   *  the ceiling the user picks under. */
  maxTimeToLive?: bigint;
};

export type Authorized = {
  /** The `identity` that was signed in when the user authorized, which every sign-in has
   *  its own of. A switch replaces the signed-in identity first and the authorization
   *  later, so in between this is not the one in `authenticationStore`, also where the
   *  user switched back to the same identity number. */
  identity: Identity | undefined;
  /** Rejects where the account could not be read, which ends every request that needs
   *  one. */
  accountNumberPromise: Promise<bigint | undefined>;
  /** The access level the user granted: "read-only" means the session
   *  delegation will carry `permissions = "queries"`, which makes the
   *  Internet Computer reject update calls authenticated through it.
   *  Enforcement is protocol-level, not up to the app or canister. */
  accessLevel: AccessLevel;
  /** The session duration the user chose (nanoseconds), at most the app's
   *  requested `maxTimeToLive`. `undefined` when the flow has no duration
   *  picker (e.g. 1-click OpenID/SSO), in which case the app's requested value
   *  is used as-is. */
  maxTimeToLive?: bigint;
  /** Whether attribute requests at this sign-in may be answered with what the
   *  account shared at the app before, without the consent screen. */
  shouldShareAsBefore: boolean;
};

const contextInternal = writable<AuthorizationContext | undefined>();
const authorizedInternal = writable<Authorized | undefined>();

export type AuthorizationPromptContext = {
  prompt?: "none" | "login";
  hint?: string;
  resumable?: boolean;
  /** The window signs in with the OpenID provider or SSO domain its URL names. */
  isOneClick?: boolean;
};

/** Kept out of `AuthorizationContext`, whose presence is what makes the sign-in UI
 *  render: URL state must not paint anything before there is a request to answer. */
export const authorizationPromptStore = writable<AuthorizationPromptContext>(
  {},
);

/** Continues on the regular flow where `identity` replaces another authorized one: a
 *  1-click flow is about the identity that signed in with its provider only. */
const leaveOneClickFlowOnSwitch = (identity: Identity | undefined): void => {
  const authorized = get(authorizedInternal);
  if (authorized !== undefined && authorized.identity !== identity) {
    authorizationStore.setFlow({ type: "regular" });
  }
};

export const authorizationStore = {
  /** Called by the channel handler once the delegation request is parsed.
   *  Sets the effective origin and the app's requested session duration in a
   *  single update: the effective origin is what makes the authorization UI
   *  render, so setting the requested duration in the *same* update guarantees
   *  the sign-in screen never renders with the origin known but the requested
   *  duration (the picker's ceiling) still missing. `maxTimeToLive` is
   *  `undefined` when the app didn't specify one. */
  setRequestContext: (
    effectiveOrigin: string,
    maxTimeToLive: bigint | undefined,
  ): void => {
    contextInternal.update((context) => ({
      ...context,
      effectiveOrigin,
      maxTimeToLive,
    }));
  },
  /** The origin alone, for a request that asks nothing about session duration.
   *  Leaves `maxTimeToLive` as it stands rather than clearing what an earlier
   *  request set. */
  setRequestOrigin: (effectiveOrigin: string): void => {
    contextInternal.update((context) => ({ ...context, effectiveOrigin }));
  },
  setSilentOneClickOrigin: (silentOneClickOrigin: string): void => {
    contextInternal.update((context) => ({ ...context, silentOneClickOrigin }));
  },
  /** Called by the UI as soon as it knows how the user signs in: at once on the regular
   *  screens, and for a 1-click sign-in once that has succeeded, or as regular once it
   *  has failed. A switch of identity continues on the regular flow by itself. Requests
   *  that depend on the flow wait for it. */
  setFlow: (flow: AuthorizationFlow): void => {
    contextInternal.update((context) => ({ ...context, flow }));
  },
  /** Called by the UI when the user authorizes with a specific account.
   *  Accepts a promise so the animation can start immediately while the
   *  account number resolves asynchronously. `accessLevel` is the access
   *  the user granted (see {@link Authorized.accessLevel}); always passed
   *  explicitly so call sites are self-describing. `maxTimeToLive` is the
   *  duration the user chose (see {@link Authorized.maxTimeToLive}); omitted
   *  by flows without a duration picker. `shouldShareAsBefore` is the user's
   *  choice for {@link Authorized.shouldShareAsBefore}; omitted by flows that
   *  don't offer it. */
  authorize: (
    accountNumberPromise: Promise<bigint | undefined>,
    accessLevel: AccessLevel,
    maxTimeToLive?: bigint,
    shouldShareAsBefore = true,
  ): void => {
    const identity = get(authenticationStore)?.identity;
    leaveOneClickFlowOnSwitch(identity);
    authorizedInternal.set({
      identity,
      accountNumberPromise,
      accessLevel,
      maxTimeToLive,
      shouldShareAsBefore,
    });
  },
  /** Called by the UI when the account of the identity the user switched to could not be
   *  read. Replaces the earlier identity's authorization with one whose account rejects
   *  with `error`, so a request that waits for the new identity ends rather than waits
   *  on. Does nothing before the user has authorized: no request waits for an account
   *  then, and the sign-in screens let the user continue. */
  failAuthorization: (error: unknown): void => {
    const accountNumberPromise = Promise.reject(error);
    // Every request that needs the account handles this itself, and there may be none.
    accountNumberPromise.catch(() => {});
    const identity = get(authenticationStore)?.identity;
    leaveOneClickFlowOnSwitch(identity);
    authorizedInternal.update((authorized) =>
      authorized === undefined
        ? undefined
        : {
            ...authorized,
            identity,
            accountNumberPromise,
          },
    );
  },
  subscribe: contextInternal.subscribe,
};

/** Derived store that guarantees effectiveOrigin is available. */
export const authorizationContextStore: Readable<
  AuthorizationContext & { effectiveOrigin: string }
> = derived(contextInternal, (context) => {
  if (context?.effectiveOrigin === undefined) {
    throw new Error("Authorization context is not available yet");
  }
  return { ...context, effectiveOrigin: context.effectiveOrigin };
});

/** Non-throwing view of the app's requested session duration (`maxTimeToLive`,
 *  nanoseconds), or `undefined` until it's known. Unlike
 *  {@link authorizationContextStore}, this never throws when the effective
 *  origin hasn't been set yet, so the sign-in screen can read it safely even
 *  during a transient render before the authorization context is established
 *  (reading the throwing store there crashes the page render). */
export const requestedMaxTimeToLiveStore: Readable<bigint | undefined> =
  derived(contextInternal, (context) => context?.maxTimeToLive);

/** Whether the app picked the sign-in method (1-click OpenID or SSO), so the user signs in
 *  without the Continue screen and the options on it. */
export const isOneClickStore: Readable<boolean> = derived(
  contextInternal,
  (context) =>
    context?.flow?.type === "1-click-openid" ||
    context?.flow?.type === "1-click-sso",
);

/** Store that holds the authorization outcome once the user has authorized. */
export const authorizedStore: Readable<Authorized | undefined> = {
  subscribe: authorizedInternal.subscribe,
};
