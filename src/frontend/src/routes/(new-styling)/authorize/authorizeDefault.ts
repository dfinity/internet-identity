import { get } from "svelte/store";
import { handleError } from "$lib/components/utils/error";
import { authenticationStore } from "$lib/stores/authentication.store";
import {
  authorizationContextStore,
  authorizationStore,
  authorizedStore,
} from "$lib/stores/authorization.store";
import { throwCanisterError } from "$lib/utils/utils";

/** Authorizes the identity the user switched to with its default account. */
export const authorizeDefault = async (): Promise<void> => {
  const { identityNumber, identity, actor } = get(authenticationStore)!;
  // The user can switch again while the account is read, also away and back, and what
  // was read is then for a sign-in that has been replaced. Each sign-in has an
  // `identity` of its own.
  const isStale = () => get(authenticationStore)?.identity !== identity;
  try {
    const origin = get(authorizationContextStore).effectiveOrigin;
    const accountNumber = await actor
      .get_default_account(identityNumber, origin)
      .then(throwCanisterError)
      .then((account) => account.account_number[0]);
    if (isStale()) {
      return;
    }
    authorizationStore.authorize(
      Promise.resolve(accountNumber),
      "full-access",
      undefined,
      // Who asked to be asked at this sign-in is still asked after a switch.
      get(authorizedStore)?.shouldShareAsBefore,
    );
  } catch (error) {
    if (isStale()) {
      return;
    }
    handleError(error);
    authorizationStore.failAuthorization(error);
  }
};
