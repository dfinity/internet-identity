import {
  type AuthorizedIdentity,
  authorizedIdentityStore,
  isSuperseded,
} from "$lib/stores/authorizedIdentity.store";
import type { RepairOutcome } from "$lib/stores/channelHandlers/notificationRepair";
import type { AppAccount } from "$lib/stores/appAccount.store";
import type { SignIn } from "$lib/stores/signInQuestions.store";
import { waitForStore } from "$lib/utils/utils";

/**
 * Resolves with the credentials to send for `signIn`, and the account they are for, minted
 * for the identity the user ends on, once every question it is held for is answered as
 * that identity.
 *
 * Attributes are asked first, so nothing is minted for an identity left on that screen.
 * Then `mint` mints the credentials, `checkNotifications` runs II's own notification check
 * for the app at `origin`, and the app's notifications question is asked. Last, the
 * answers are made, so nothing goes out where one of them fails. A switch at any
 * point drops what was minted and starts over. `isStale` tells whether the credentials
 * have to be minted again, `isAsked` being whether a screen without a time limit was shown
 * since. The answers are released once the caller has sent the credentials.
 */
export const completeSignIn = async <Credentials>({
  signIn,
  origin,
  mint,
  checkNotifications,
  isStale,
}: {
  signIn: SignIn;
  origin: string;
  mint: (authorizedIdentity: AuthorizedIdentity) => Promise<Credentials>;
  checkNotifications: (
    authorizedIdentity: AuthorizedIdentity,
    credentials: Credentials,
  ) => Promise<RepairOutcome>;
  isStale: (credentials: Credentials, isAsked: boolean) => Promise<boolean>;
}): Promise<{ credentials: Credentials; account: AppAccount }> => {
  for (;;) {
    const authorizedIdentity = await waitForStore(authorizedIdentityStore);
    const { authorized } = authorizedIdentity;
    const isSwitched = () => isSuperseded(authorizedIdentity);
    try {
      await signIn.waitForAnswers(authorized, "attributes");
      if (isSwitched()) {
        continue;
      }

      const mintedCredentials = await mint(authorizedIdentity);
      if (isSwitched()) {
        continue;
      }

      const checkOutcome = await checkNotifications(
        authorizedIdentity,
        mintedCredentials,
      );
      if (checkOutcome === "identity-changed" || isSwitched()) {
        continue;
      }

      const isAskedByCheck = checkOutcome !== "done";
      signIn.letNotificationsAsk(
        authorized,
        isAskedByCheck
          ? { origin, isDeclined: checkOutcome === "declined" }
          : undefined,
      );
      const isAsked = isAskedByCheck || signIn.hasUnansweredQuestions();
      await signIn.waitForAnswers(authorized);
      if (isSwitched()) {
        continue;
      }

      await signIn.waitForSettledAnswers(authorized);
      if (isSwitched()) {
        continue;
      }

      const credentials = (await isStale(mintedCredentials, isAsked))
        ? await mint(authorizedIdentity)
        : mintedCredentials;
      const accountNumber = await authorized.accountNumberPromise;
      if (isSwitched()) {
        continue;
      }

      return {
        credentials,
        account: {
          identityNumber: authorizedIdentity.authenticated.identityNumber,
          accountNumber,
        },
      };
    } catch (error) {
      // A failure for an identity the user has left is not this sign-in's.
      if (!isSwitched()) {
        throw error;
      }
    }
  }
};
