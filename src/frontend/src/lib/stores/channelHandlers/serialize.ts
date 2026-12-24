import { promiseQueue } from "$lib/utils/promiseQueue";

/**
 * Runs the requests that sign the user in to the app one at a time.
 *
 * They drive the same authorization state (the effective origin, the authorized account),
 * so a dapp sending several in parallel could otherwise race them against each other and
 * have the user approve a screen naming one origin while another is answered.
 */
export const serializeSignInRequest = promiseQueue();
