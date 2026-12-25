import { get } from "svelte/store";
import { authenticatedStore } from "$lib/stores/authentication.store";
import { secureRandomId, throwCanisterError, waitFor } from "$lib/utils/utils";
import { SvelteURL } from "svelte/reactivity";
import { POLL_INTERVAL_MS } from "$lib/constants/polling.constants";
import { authnMethodEqual } from "$lib/utils/webAuthn";

export class ConfirmAccessMethodFlow {
  #view = $state<
    "continueOnNewDevice" | "enterConfirmationCode" | "finishOnNewDevice"
  >("continueOnNewDevice");
  #newDeviceLink = $state<URL>();
  #sessionExpiration = $state<bigint>();
  #abortController = new AbortController();
  /** The identity a device is paired with, which stays the same when the user switches
   *  identity or signs out while a call is under way. */
  readonly #authenticatedIdentity = get(authenticatedStore);

  get view() {
    return this.#view;
  }

  get newDeviceLink() {
    return this.#newDeviceLink;
  }

  enterRegistrationMode = async (existingRegistrationId?: string) => {
    const { actor, identityNumber } = this.#authenticatedIdentity;
    const registrationId = existingRegistrationId ?? secureRandomId(5);

    if (existingRegistrationId === undefined) {
      this.#newDeviceLink = new SvelteURL(
        `/pair#${registrationId}`,
        window.location.origin,
      );
    }
    this.#view = "continueOnNewDevice";

    try {
      // Always exit any ongoing registration mode first
      await this.exitRegistrationMode();
      if (this.#abortController.signal.aborted) {
        return;
      }
      const { expiration } = await actor
        .authn_method_registration_mode_enter(identityNumber, [registrationId])
        .then(throwCanisterError);
      if (this.#abortController.signal.aborted) {
        // The exit of `cancelRegistration` can reach the canister before this entry.
        await this.exitRegistrationMode();
        return;
      }
      await this.#waitForPendingSession(expiration);
    } catch (error) {
      if (this.#abortController.signal.aborted) {
        return;
      }
      throw error;
    }
  };

  /** Shows the confirmation code view once a new device has joined the registration,
   *  which is open until `expiration`. */
  #waitForPendingSession = async (expiration: bigint): Promise<void> => {
    const { actor, identityNumber } = this.#authenticatedIdentity;

    try {
      while (BigInt(Date.now()) * BigInt(1_000_000) < expiration) {
        const info = await actor
          .identity_info(identityNumber)
          .then(throwCanisterError);
        if (this.#abortController.signal.aborted) {
          return;
        }
        if (info.authn_method_registration[0] === undefined) {
          throw new Error("Registration ended before a new device joined");
        }
        // Show confirmation code view if we got a pending session
        if (info.authn_method_registration[0]?.session[0] !== undefined) {
          this.#sessionExpiration =
            info.authn_method_registration[0].expiration;
          this.#view = "enterConfirmationCode";
          return;
        }
        // Wait before retrying
        await waitFor(POLL_INTERVAL_MS);
        if (this.#abortController.signal.aborted) {
          return;
        }
      }
    } catch (error) {
      if (this.#abortController.signal.aborted) {
        return;
      }
      // Close registration window if error was thrown
      await this.exitRegistrationMode();
      throw error;
    }
  };

  /** Resolves to `"cancelled"` when `cancelRegistration` stopped it before the registration closed. */
  confirmDevice = async (
    confirmationCode: string,
  ): Promise<"confirmed" | "cancelled"> => {
    const { actor, identityNumber } = this.#authenticatedIdentity;
    try {
      const { authn_methods: existingAuthnMethods } = await actor
        .identity_info(identityNumber)
        .then(throwCanisterError);
      if (this.#abortController.signal.aborted) {
        return "cancelled";
      }
      await actor
        .authn_method_confirm(identityNumber, confirmationCode)
        .then(throwCanisterError);
      if (this.#abortController.signal.aborted) {
        return "cancelled";
      }
      this.#view = "finishOnNewDevice";

      if (this.#sessionExpiration === undefined) {
        throw new Error("Session expiration is missing");
      }
      while (BigInt(Date.now()) * BigInt(1_000_000) < this.#sessionExpiration) {
        const info = await actor
          .identity_info(identityNumber)
          .then(throwCanisterError);
        if (this.#abortController.signal.aborted) {
          return "cancelled";
        }
        // The registration window closes when the new device adds its passkey,
        // and also when it is ended without one, as removing or replacing an
        // access method does.
        if (info.authn_method_registration[0] === undefined) {
          const isAuthnMethodAdded = info.authn_methods.some(
            (authnMethod) =>
              !existingAuthnMethods.some((existingAuthnMethod) =>
                authnMethodEqual(existingAuthnMethod, authnMethod),
              ),
          );
          const isEveryExistingAuthnMethodKept = existingAuthnMethods.every(
            (existingAuthnMethod) =>
              info.authn_methods.some((authnMethod) =>
                authnMethodEqual(existingAuthnMethod, authnMethod),
              ),
          );
          if (!isAuthnMethodAdded || !isEveryExistingAuthnMethodKept) {
            throw new Error("Registration ended without adding a passkey");
          }
          return "confirmed";
        }
        // Wait before retrying
        await waitFor(POLL_INTERVAL_MS);
        if (this.#abortController.signal.aborted) {
          return "cancelled";
        }
      }
      throw new Error("Registration not completed within time window");
    } catch (error) {
      if (this.#abortController.signal.aborted) {
        return "cancelled";
      }
      throw error;
    }
  };

  /** Stops polling without reporting the closed registration, then exits registration mode. */
  cancelRegistration = async (): Promise<void> => {
    this.#abortController.abort();
    await this.exitRegistrationMode();
  };

  exitRegistrationMode = async (): Promise<void> => {
    const { actor, identityNumber } = this.#authenticatedIdentity;
    await actor.authn_method_registration_mode_exit(identityNumber, []);
  };
}
