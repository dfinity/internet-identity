import { get } from "svelte/store";
import { Actor, type ActorSubclass, HttpAgent } from "@icp-sdk/core/agent";
import { idlFactory as internetIdentityIDL } from "$lib/generated/internet_identity_idl";
import type { _SERVICE } from "$lib/generated/internet_identity_types";
import { agentOptions, canisterId } from "$lib/globals";
import {
  authenticatedStore,
  authenticationStore,
} from "$lib/stores/authentication.store";
import { secureRandomId, throwCanisterError, waitFor } from "$lib/utils/utils";
import { SvelteURL } from "svelte/reactivity";
import { POLL_INTERVAL_MS } from "$lib/constants/polling.constants";
import { authnMethodEqual } from "$lib/utils/webAuthn";
import { promiseQueue } from "$lib/utils/promiseQueue";

/** The queue per identity number that runs the calls that open and close its registration
 *  one at a time. An identity has one registration and closing it names no registration
 *  id, so a late close would otherwise end a registration that was opened after it. */
const registrationChangeQueues: Partial<
  Record<string, ReturnType<typeof promiseQueue>>
> = {};

export class ConfirmAccessMethodFlow {
  #view = $state<
    "continueOnNewDevice" | "enterConfirmationCode" | "finishOnNewDevice"
  >("continueOnNewDevice");
  #newDeviceLink = $state<URL>();
  #sessionExpiration = $state<bigint>();
  #abortController = new AbortController();
  readonly #identityNumber: bigint;
  readonly #serializeRegistrationChange: ReturnType<typeof promiseQueue>;
  /** Signs as the identity the flow was created for, also after the user has switched
   *  identity: the actor in `authenticatedStore` then signs as the other one. */
  readonly #agent: HttpAgent;
  readonly #actor: ActorSubclass<_SERVICE>;

  constructor() {
    const { identity, identityNumber } = get(authenticatedStore);
    this.#identityNumber = identityNumber;
    this.#serializeRegistrationChange = registrationChangeQueues[
      identityNumber.toString()
    ] ??= promiseQueue();
    this.#agent = HttpAgent.createSync({ ...agentOptions, identity });
    this.#actor = Actor.createActor<_SERVICE>(internetIdentityIDL, {
      agent: this.#agent,
      canisterId,
    });
  }

  /** Returns the actor for the next call, after giving it the current sign-in of the flow's
   *  identity: the user can sign in again while the flow waits, when a sign-in expires. */
  #refreshActor = (): ActorSubclass<_SERVICE> => {
    const authenticated = get(authenticationStore);
    if (authenticated?.identityNumber === this.#identityNumber) {
      this.#agent.replaceIdentity(authenticated.identity);
    }
    return this.#actor;
  };

  get view() {
    return this.#view;
  }

  get newDeviceLink() {
    return this.#newDeviceLink;
  }

  enterRegistrationMode = async (existingRegistrationId?: string) => {
    const registrationId = existingRegistrationId ?? secureRandomId(5);

    if (existingRegistrationId === undefined) {
      this.#newDeviceLink = new SvelteURL(
        `/pair#${registrationId}`,
        window.location.origin,
      );
    }
    this.#view = "continueOnNewDevice";

    try {
      const expiration = await this.#serializeRegistrationChange(() =>
        this.#replaceRegistration(registrationId),
      );
      if (expiration === undefined || this.#abortController.signal.aborted) {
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

  /** Ends any registration of the identity, then opens one with `registrationId` and returns
   *  its expiration. Opens none, and returns `undefined`, when cancelled before that. */
  #replaceRegistration = async (
    registrationId: string,
  ): Promise<bigint | undefined> => {
    if (this.#abortController.signal.aborted) {
      return;
    }
    await this.#exitRegistrationMode();
    if (this.#abortController.signal.aborted) {
      return;
    }
    const { expiration } = await this.#refreshActor()
      .authn_method_registration_mode_enter(this.#identityNumber, [
        registrationId,
      ])
      .then(throwCanisterError);
    return expiration;
  };

  /** Shows the confirmation code view once a new device has joined the registration,
   *  which is open until `expiration`. */
  #waitForPendingSession = async (expiration: bigint): Promise<void> => {
    try {
      while (BigInt(Date.now()) * BigInt(1_000_000) < expiration) {
        const info = await this.#refreshActor()
          .identity_info(this.#identityNumber)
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
      throw new Error("Registration expired before a new device joined");
    } catch (error) {
      if (this.#abortController.signal.aborted) {
        return;
      }
      // Close registration window if error was thrown
      await this.#serializeRegistrationChange(this.#exitRegistrationMode);
      throw error;
    }
  };

  /** Resolves to `"cancelled"` when `cancelRegistration` stopped it before the registration closed. */
  confirmDevice = async (
    confirmationCode: string,
  ): Promise<"confirmed" | "cancelled"> => {
    try {
      const { authn_methods: existingAuthnMethods } = await this.#refreshActor()
        .identity_info(this.#identityNumber)
        .then(throwCanisterError);
      if (this.#abortController.signal.aborted) {
        return "cancelled";
      }
      await this.#refreshActor()
        .authn_method_confirm(this.#identityNumber, confirmationCode)
        .then(throwCanisterError);
      if (this.#abortController.signal.aborted) {
        return "cancelled";
      }
      this.#view = "finishOnNewDevice";

      if (this.#sessionExpiration === undefined) {
        throw new Error("Session expiration is missing");
      }
      while (BigInt(Date.now()) * BigInt(1_000_000) < this.#sessionExpiration) {
        const info = await this.#refreshActor()
          .identity_info(this.#identityNumber)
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

  /** Stops the flow at once without reporting an error, then ends its registration, after
   *  a call that is still opening it. Does nothing when already cancelled. */
  cancelRegistration = async (): Promise<void> => {
    if (this.#abortController.signal.aborted) {
      return;
    }
    this.#abortController.abort();
    await this.#serializeRegistrationChange(this.#exitRegistrationMode);
  };

  #exitRegistrationMode = async (): Promise<void> => {
    await this.#refreshActor().authn_method_registration_mode_exit(
      this.#identityNumber,
      [],
    );
  };
}
