import { get } from "svelte/store";
import { afterEach, describe, expect, it, vi } from "vitest";
import type { Channel, JsonRequest } from "$lib/utils/transport/utils";

/** What each connection attempt answers with, in order; none left is a failed attempt. */
const channels = vi.hoisted((): Channel[] => []);
/** Rejects the check of the request's origin, which fails the sign-in under way. */
const signIn = vi.hoisted(() => ({ fail: () => {} }));

vi.mock("$lib/globals", async () => {
  const { Principal } = await import("@icp-sdk/core/principal");
  return {
    agentOptions: {},
    canisterId: Principal.fromText("rwlgt-iiaaa-aaaaa-aaaaa-cai"),
    backendCanisterConfig: { openid_configs: [] },
    frontendCanisterConfig: { related_origins: [], dev_csp: [] },
    getPrimaryOrigin: () => undefined,
  };
});
vi.mock("$lib/utils/validateDerivationOrigin", () => ({
  validateDerivationOrigin: () =>
    new Promise((_resolve, reject) => {
      signIn.fail = () => reject(new Error("Post message channel is closed"));
    }),
}));
vi.mock("$lib/utils/transport/postMessage", () => ({
  PostMessageUnsupportedError: class extends Error {},
  PostMessageTransport: class {
    establishChannel() {
      const channel = channels.shift();
      return channel === undefined
        ? Promise.reject(new Error("no answer"))
        : Promise.resolve(channel);
    }
  },
}));
vi.mock("$lib/utils/transport/url", () => ({
  UrlTransport: class {
    establishChannel() {
      return Promise.reject(new Error("no request in the URL"));
    }
  },
}));
vi.mock("$lib/utils/transport/legacy", () => ({
  LegacyTransport: class {
    establishChannel() {
      return Promise.reject(new Error("no legacy request"));
    }
  },
}));

import { channelErrorStore, channelStore } from "./channelStore";

/** Starts a sign-in, which stays under way until `signIn.fail` is called. */
const SIGN_IN_REQUEST: JsonRequest = {
  jsonrpc: "2.0",
  id: 1,
  method: "icrc34_delegation",
  params: { publicKey: "AA==" },
};

/** A connection to an app that has asked for `requests`. */
const createChannel = (requests: JsonRequest[]): Channel => {
  const closeListeners: (() => void)[] = [];
  const channel: Channel = {
    origin: "https://app.example.com",
    closed: false,
    resumeToken: "token",
    addEventListener: (
      ...[event, listener]:
        | [event: "close", listener: () => void]
        | [event: "request", listener: (request: JsonRequest) => void]
    ) => {
      if (event === "close") {
        closeListeners.push(listener);
      } else {
        requests.forEach((request) => listener(request));
      }
      return () => {};
    },
    send: () => Promise.resolve(),
    close: () => {
      channel.closed = true;
      closeListeners.forEach((listener) => listener());
      return Promise.resolve();
    },
  };
  return channel;
};

/** Connects to the app over `channel`, and resolves once it is the established one. */
const connectChannel = async (channel: Channel) => {
  channels.push(channel);
  channelStore.establish();
  await vi.waitFor(() => expect(get(channelStore)).toBe(channel));
};

describe("channelErrorStore", () => {
  afterEach(async () => {
    await get(channelStore)?.close();
    channels.length = 0;
    channelErrorStore.set(undefined);
    vi.restoreAllMocks();
  });

  it("keeps saying the connection closed when the sign-in under way fails after it", async () => {
    const channel = createChannel([SIGN_IN_REQUEST]);
    const consoleErrorSpy = vi
      .spyOn(console, "error")
      .mockImplementation(() => {});
    await connectChannel(channel);
    expect(get(channelErrorStore)).toBeUndefined();

    await channel.close();
    expect(get(channelErrorStore)).toBe("connection-closed");
    signIn.fail();
    await vi.waitFor(() => expect(consoleErrorSpy).toHaveBeenCalled());

    expect(get(channelErrorStore)).toBe("connection-closed");
  });

  it("keeps saying the sign-in failed when the connection closes after it", async () => {
    const channel = createChannel([SIGN_IN_REQUEST]);
    vi.spyOn(console, "error").mockImplementation(() => {});
    const { fail: failBeforeSignIn } = signIn;
    await connectChannel(channel);
    await vi.waitFor(() => expect(signIn.fail).not.toBe(failBeforeSignIn));

    signIn.fail();
    await vi.waitFor(() =>
      expect(get(channelErrorStore)).toBe("delegation-failed"),
    );
    await channel.close();

    expect(get(channelErrorStore)).toBe("delegation-failed");
  });

  it("reports the error of a new connection attempt instead of the earlier one", async () => {
    const channel = createChannel([]);
    await connectChannel(channel);
    await channel.close();
    expect(get(channelErrorStore)).toBe("connection-closed");
    vi.spyOn(console, "error").mockImplementation(() => {});

    channelStore.establish();
    await vi.waitFor(() =>
      expect(get(channelErrorStore)).toBe("unable-to-connect"),
    );
  });

  it("ignores a sign-in of an earlier connection that fails once there is a new one", async () => {
    const earlierChannel = createChannel([SIGN_IN_REQUEST]);
    const consoleErrorSpy = vi
      .spyOn(console, "error")
      .mockImplementation(() => {});
    const { fail: failBeforeSignIn } = signIn;
    await connectChannel(earlierChannel);
    await vi.waitFor(() => expect(signIn.fail).not.toBe(failBeforeSignIn));
    const failEarlierSignIn = signIn.fail;
    await earlierChannel.close();
    await connectChannel(createChannel([SIGN_IN_REQUEST]));

    failEarlierSignIn();
    await vi.waitFor(() => expect(signIn.fail).not.toBe(failEarlierSignIn));
    expect(consoleErrorSpy).toHaveBeenCalledOnce();
    expect(get(channelErrorStore)).toBe("connection-closed");

    signIn.fail();
    await vi.waitFor(() =>
      expect(get(channelErrorStore)).toBe("delegation-failed"),
    );
  });
});
