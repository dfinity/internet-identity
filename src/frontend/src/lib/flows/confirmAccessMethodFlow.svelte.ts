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

  get view() {
    return this.#view;
  }

  get newDeviceLink() {
    return this.#newDeviceLink;
  }

  enterRegistrationMode = async (existingRegistrationId?: string) => {
    const { actor, identityNumber } = get(authenticatedStore);
    const registrationId = existingRegistrationId ?? secureRandomId(5);

    if (existingRegistrationId === undefined) {
      this.#newDeviceLink = new SvelteURL(
        `/pair#${registrationId}`,
        window.location.origin,
      );
    }
    this.#view = "continueOnNewDevice";

    // Always exit any ongoing registration mode first
    await this.exitRegistrationMode();
    const { expiration } = await actor
      .authn_method_registration_mode_enter(identityNumber, [registrationId])
      .then(throwCanisterError);

    try {
      while (BigInt(Date.now()) * BigInt(1_000_000) < expiration) {
        const info = await actor
          .identity_info(identityNumber)
          .then(throwCanisterError);
        // Exit if registration window was closed
        if (info.authn_method_registration[0] === undefined) {
          break;
        }
        // Show confirmation code view if we got a pending session
        if (info.authn_method_registration[0]?.session[0] !== undefined) {
          this.#sessionExpiration =
            info.authn_method_registration[0].expiration;
          this.#view = "enterConfirmationCode";
          break;
        }
        // Wait before retrying
        await waitFor(POLL_INTERVAL_MS);
      }
    } catch (error) {
      // Close registration window if error was thrown
      await this.exitRegistrationMode();
      throw error;
    }
  };

  confirmDevice = async (confirmationCode: string): Promise<void> => {
    const { actor, identityNumber } = get(authenticatedStore);
    const { authn_methods: existingAuthnMethods } = await actor
      .identity_info(identityNumber)
      .then(throwCanisterError);
    await actor
      .authn_method_confirm(identityNumber, confirmationCode)
      .then(throwCanisterError);
    this.#view = "finishOnNewDevice";

    if (this.#sessionExpiration === undefined) {
      throw new Error("Session expiration is missing");
    }
    while (BigInt(Date.now()) * BigInt(1_000_000) < this.#sessionExpiration) {
      const info = await actor
        .identity_info(identityNumber)
        .then(throwCanisterError);
      // The registration window closes when the new device adds its passkey,
      // and also when it is ended without one.
      if (info.authn_method_registration[0] === undefined) {
        const isAuthnMethodAdded = info.authn_methods.some(
          (authnMethod) =>
            !existingAuthnMethods.some((existingAuthnMethod) =>
              authnMethodEqual(existingAuthnMethod, authnMethod),
            ),
        );
        if (!isAuthnMethodAdded) {
          throw new Error("Registration ended without adding a passkey");
        }
        return;
      }
      // Wait before retrying
      await waitFor(POLL_INTERVAL_MS);
    }
    throw new Error("Registration not completed within time window");
  };

  exitRegistrationMode = async (): Promise<void> => {
    const { actor, identityNumber } = get(authenticatedStore);
    await actor.authn_method_registration_mode_exit(identityNumber, []);
  };
}
