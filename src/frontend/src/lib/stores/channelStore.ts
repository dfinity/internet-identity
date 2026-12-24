/**
 * Channel store — owns the full lifecycle of the post-message channel between
 * Internet Identity and the relying party (dapp).
 *
 * Responsibilities:
 *  - Establishing the channel via PostMessage or Legacy transport.
 *  - Responding to ICRC-25 standard requests (supported standards, permissions).
 *  - Handling ICRC-34 delegation requests: waits for the user to authenticate
 *    and authorize, validates the derivation origin, creates the delegation
 *    chain, and sends the response.
 *  - Exposing error and idle state for the UI to react to.
 */
import { derived, get, type Readable, writable } from "svelte/store";
import type {
  Channel,
  ChannelOptions,
  JsonRequest,
  Transport,
} from "$lib/utils/transport/utils";
import { PostMessageTransport } from "$lib/utils/transport/postMessage";
import { PostMessageUnsupportedError } from "$lib/utils/transport/postMessage";
import { LegacyTransport } from "$lib/utils/transport/legacy";
import { UrlTransport } from "$lib/utils/transport/url";
import { frontendCanisterConfig, getPrimaryOrigin } from "$lib/globals";
import {
  handleSupportedStandards,
  handlePermissions,
} from "$lib/stores/channelHandlers/icrc25";
import {
  holdSignIns,
  isRequestLimitExceeded,
} from "$lib/stores/signInQuestions.store";
import { handleDelegationRequest } from "$lib/stores/channelHandlers/delegation";
import { handleSessionDelegationRequest } from "$lib/stores/channelHandlers/sessionDelegation";
import { handleNotificationConsentRequest } from "$lib/stores/channelHandlers/notificationConsent";
import {
  handleLegacyAttributes,
  handleIcrc3OneClickOpenIdAttributes,
  handleIcrc3OneClickSsoAttributes,
  handleIcrc3ConsentAttributes,
} from "$lib/stores/channelHandlers/attributes";

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

export type ChannelError =
  | "unable-to-connect"
  | "connection-closed"
  | "invalid-request"
  | "unverified-origin"
  | "unsupported-browser"
  | "delegation-failed"
  | "attributes-failed"
  | "notification-consent-failed";

type ChannelStore = Readable<Channel | undefined> & {
  establish: (options?: ChannelOptions) => void;
};

// ---------------------------------------------------------------------------
// Transports
// ---------------------------------------------------------------------------

const getTransports = (): Transport[] => {
  const primaryOrigin = getPrimaryOrigin();
  // A document loaded from a related origin is already redirecting to the
  // primary origin. An ICRC-29 client pins the signer origin as soon as it
  // answers the handshake, so establishing one here would leave it talking to a
  // document that is about to be replaced, until its disconnect timeout closes
  // the window. The legacy transport is exempt: it takes its own request to the
  // primary origin rather than handshaking here.
  const offPrimaryOrigin =
    primaryOrigin !== undefined && window.location.origin !== primaryOrigin;
  return [
    ...(offPrimaryOrigin
      ? []
      : [new PostMessageTransport(), new UrlTransport()]),
    new LegacyTransport(
      // Redirect requests and responses between related origins and primary origin
      primaryOrigin !== undefined
        ? {
            redirectToOrigin: primaryOrigin,
            trustedOrigins: frontendCanisterConfig.related_origins[0] ?? [],
          }
        : undefined,
    ),
  ];
};

// ---------------------------------------------------------------------------
// Request handlers
// ---------------------------------------------------------------------------

/** Makes the listener that takes the requests of one kind from `channel` and ignores
 *  all others. `onError` puts the page in its error state. */
type RequestHandler = (
  channel: Channel,
  onError: (error: ChannelError) => void,
) => (request: JsonRequest) => void | Promise<void>;

/** Makes `handleQuestion` keep every sign-in back once it fails. An invalid request is
 *  answered with an error, and so keeps none back. */
const holdingSignIns =
  (handleQuestion: RequestHandler): RequestHandler =>
  (channel, onError) =>
    handleQuestion(channel, (error) => {
      if (error !== "invalid-request") {
        holdSignIns();
      }
      onError(error);
    });

/** Returns every request handler, in the order they listen in. Requests that arrived
 *  before them reach the first handler, then the next, so handlers and not the app decide
 *  the order those are taken in. A function, because the handler modules import this one
 *  in turn, through the analytics, and may not have been evaluated when this one is. */
export const getChannelRequestHandlers = () =>
  ({
    supportedStandards: handleSupportedStandards,
    permissions: handlePermissions,
    delegation: handleDelegationRequest,
    sessionDelegation: handleSessionDelegationRequest,
    notificationConsent: holdingSignIns(handleNotificationConsentRequest),
    legacyAttributes: handleLegacyAttributes,
    oneClickOpenIdAttributes: holdingSignIns(
      handleIcrc3OneClickOpenIdAttributes,
    ),
    oneClickSsoAttributes: holdingSignIns(handleIcrc3OneClickSsoAttributes),
    consentAttributes: holdingSignIns(handleIcrc3ConsentAttributes),
  }) satisfies Record<string, RequestHandler>;

// ---------------------------------------------------------------------------
// Stores
// ---------------------------------------------------------------------------

/** Set when the channel encounters an unrecoverable error. */
export const channelErrorStore = writable<ChannelError | undefined>();

const channelInternalStore = writable<Channel | undefined>();

export const channelStore: ChannelStore = {
  subscribe: channelInternalStore.subscribe,
  establish: (options) => {
    (async () => {
      const existingChannel = get(channelInternalStore);
      if (existingChannel?.closed === false) {
        return;
      }

      const channel = await Promise.any(
        getTransports().map((transport) => transport.establishChannel(options)),
      );
      channelInternalStore.set(channel);

      const onError = (error: ChannelError) => channelErrorStore.set(error);

      for (const makeListener of Object.values(getChannelRequestHandlers())) {
        const handleRequest = makeListener(channel, onError);
        channel.addEventListener("request", (request) => {
          if (!isRequestLimitExceeded()) {
            void handleRequest(request);
          }
          if (isRequestLimitExceeded()) {
            holdSignIns();
            onError("invalid-request");
          }
        });
      }
      channel.addEventListener("close", () =>
        channelErrorStore.set("connection-closed"),
      );
    })().catch((error) => {
      console.error(error);
      // Promise.any wraps errors in AggregateError
      const errors = error instanceof AggregateError ? error.errors : [error];
      if (
        errors.some((e: unknown) => e instanceof PostMessageUnsupportedError)
      ) {
        channelErrorStore.set("unsupported-browser");
        return;
      }
      channelErrorStore.set("unable-to-connect");
    });
  },
};

/** Convenience derived store that throws when the channel is not yet established. */
export const establishedChannelStore: Readable<Channel> = derived(
  channelStore,
  (channel) => {
    if (channel === undefined) {
      throw new Error("Channel has not been established yet");
    }
    return channel;
  },
);
