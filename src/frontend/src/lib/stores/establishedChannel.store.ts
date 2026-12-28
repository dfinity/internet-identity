/**
 * The channel to the app that opened this window, once there is one.
 *
 * Apart from `channelStore`, which establishes the channel and imports every request
 * handler: the analytics report the app's origin from here, and the handlers import the
 * analytics.
 */
import { derived, type Readable, writable } from "svelte/store";
import type { Channel } from "$lib/utils/transport/utils";

/** The channel `channelStore` established, or `undefined` until then. Only `channelStore`
 *  sets it. */
export const channelInternalStore = writable<Channel | undefined>();

/** Convenience derived store that throws when the channel is not yet established. */
export const establishedChannelStore: Readable<Channel> = derived(
  channelInternalStore,
  (channel) => {
    if (channel === undefined) {
      throw new Error("Channel has not been established yet");
    }
    return channel;
  },
);
