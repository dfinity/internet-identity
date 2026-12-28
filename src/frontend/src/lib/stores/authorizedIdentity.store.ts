import { derived, get, type Readable } from "svelte/store";
import {
  type Authenticated,
  authenticationStore,
} from "$lib/stores/authentication.store";
import {
  type Authorized,
  authorizedStore,
} from "$lib/stores/authorization.store";

/** The signed-in identity, and the authorization the user gave as that identity. */
export interface AuthorizedIdentity {
  authenticated: Authenticated;
  authorized: Authorized;
}

/**
 * Who the user has authorized as, `undefined` until they have. A switch replaces the
 * signed-in identity first and the authorization once the new one's account is read, so
 * it is `undefined` in between too: the two are then about different identities.
 */
export const authorizedIdentityStore: Readable<AuthorizedIdentity | undefined> =
  derived(
    [authenticationStore, authorizedStore],
    ([authenticated, authorized]) =>
      authenticated !== undefined &&
      authorized !== undefined &&
      authorized.identity === authenticated.identity
        ? { authenticated, authorized }
        : undefined,
  );

/** Whether the user has signed in or authorized again since, also as the same identity:
 *  each sign-in has an `identity` of its own. */
export const isSuperseded = ({ authorized }: AuthorizedIdentity): boolean =>
  get(authorizedIdentityStore)?.authorized !== authorized;
