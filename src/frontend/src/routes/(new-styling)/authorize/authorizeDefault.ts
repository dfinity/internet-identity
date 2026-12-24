import { get } from "svelte/store";
import { handleError } from "$lib/components/utils/error";
import { refreshAppAccount } from "$lib/stores/appAccount.store";
import { authenticationStore } from "$lib/stores/authentication.store";
import {
  authorizationContextStore,
  authorizationStore,
  authorizedStore,
} from "$lib/stores/authorization.store";
import { throwCanisterError } from "$lib/utils/utils";

/** Authorizes the identity the user switched to with the account the app is using, or else
 *  with its default one. */
export const authorizeDefault = async (): Promise<void> => {
  const authenticated = get(authenticationStore)!;
  const { identityNumber, identity, actor } = authenticated;
  // The user can switch again while the account is read, also away and back, and what
  // was read is then for a sign-in that has been replaced. Each sign-in has an
  // `identity` of its own.
  const isStale = () => get(authenticationStore)?.identity !== identity;
  try {
    const origin = get(authorizationContextStore).effectiveOrigin;
    const appAccount = await refreshAppAccount(authenticated, origin);
    const accountNumber =
      appAccount !== undefined
        ? appAccount.accountNumber
        : await actor
            .get_default_account(identityNumber, origin)
            .then(throwCanisterError)
            .then((account) => account.account_number[0]);
    if (isStale()) {
      return;
    }
    // What the user chose for this sign-in still holds after a switch.
    const previousAuthorized = get(authorizedStore);
    authorizationStore.authorize(
      Promise.resolve(accountNumber),
      previousAuthorized?.accessLevel ?? "full-access",
      previousAuthorized?.maxTimeToLive,
      previousAuthorized?.shouldShareAsBefore,
    );
  } catch (error) {
    if (isStale()) {
      return;
    }
    handleError(error);
    authorizationStore.failAuthorization(error);
  }
};
