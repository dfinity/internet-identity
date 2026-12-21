import type { PreviousAttributeChoice } from "$lib/generated/internet_identity_types";
import { derived, type Readable, writable } from "svelte/store";

/** A single available attribute option resolved from the canister. */
export interface AvailableAttribute {
  key: string;
  displayValue: string;
  rawValue: Uint8Array;
  omitScope: boolean;
  /** What the user chose before for the key the app asked for (the attribute name where
   *  `omitScope`, else `key`). `undefined` where they made no choice for it, or shared
   *  another value. */
  previousChoice: PreviousAttributeChoice | undefined;
}

/** Groups available attributes by their unscoped name for UI rendering.
 *  1 option = checkbox only, >1 options = checkbox + picker. */
export interface AttributeGroup {
  name: string;
  options: AvailableAttribute[];
}

export interface AttributeConsentContext {
  groups: AttributeGroup[];
  /** The published name for each `sso:<domain>` the groups carry, by domain. Resolved
   *  with the context so the first paint has them, rather than by the screen. */
  ssoNames: Record<string, string>;
  effectiveOrigin: string;
  requestedKeys: string[];
  recoveryAddresses: string[];
  verifiedAddresses: string[];
  openidAddresses: string[];
}

export interface AttributeConsent {
  attributes: AvailableAttribute[];
  /** Every attribute the consent screen showed when the user answered, shared or
   *  not. The user declined a requested key that has attributes here and none in
   *  `attributes`. */
  offeredAttributes: AvailableAttribute[];
  /** Whether the user answered "Skip for now" to the prompt to verify an email address,
   *  which the screen shows when the app asks for an unscoped `email` or `verified_email`
   *  and the account has no address to offer for it. */
  isEmailPromptSkipped: boolean;
}

interface AttributeConsentState {
  context: Promise<AttributeConsentContext> | undefined;
  isResolved: boolean;
  consent: AttributeConsent | undefined;
}

const NO_REQUEST: AttributeConsentState = {
  context: undefined,
  isResolved: false,
  consent: undefined,
};

/** One value rather than one store each, so nothing ever reads a new context together
 *  with the previous one's answer, or an answered context as an open question. */
const stateInternal = writable<AttributeConsentState>(NO_REQUEST);

export const attributeConsentStore = {
  /** Set a promise that resolves with the consent context once attributes
   *  are resolved. Clears any previous consent so stale state from a
   *  prior request can't be reused by the next one. */
  setContext: (context: Promise<AttributeConsentContext>): void => {
    stateInternal.set({ context, isResolved: false, consent: undefined });
    // Settled either way: the flow holds the screen the user is on until this
    // context can be rendered, and a context that failed is no reason to hold it
    // any longer. Guarded against a later request having replaced this one.
    const settled = () => {
      stateInternal.update((state) =>
        state.context === context ? { ...state, isResolved: true } : state,
      );
    };
    void context.then(settled, settled);
  },
  setConsent: (consent: AttributeConsent): void => {
    stateInternal.update((state) => ({ ...state, consent }));
  },
  /** Reset the request, its answer included — called by the channel handler once
   *  it's done with a request so the next request starts from a clean slate. */
  clear: (): void => {
    stateInternal.set(NO_REQUEST);
  },
  subscribe: derived(stateInternal, ({ context }) => context).subscribe,
};

export const attributeConsentResultStore: Readable<
  AttributeConsent | undefined
> = derived(stateInternal, ({ consent }) => consent);

/** Whether the current context has settled, so the screen can be rendered with
 *  what it asks about rather than as a skeleton. */
export const attributeConsentResolvedStore: Readable<boolean> = derived(
  stateInternal,
  ({ isResolved }) => isResolved,
);
