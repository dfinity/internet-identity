import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { PostMessageTransport } from "./postMessage";
import type { ChannelOptions, JsonRequest } from "./utils";

const APP_ORIGIN = "https://app.example.com";
const OTHER_ORIGIN = "https://other.example.com";

/** A window of an app, with what Internet Identity posted to it. */
const openAppWindow = () => {
  const appWindow = document.body.appendChild(
    document.createElement("iframe"),
  ).contentWindow;
  if (appWindow === null) {
    throw new Error("The window of the app has no content");
  }
  const messages: unknown[] = [];
  vi.spyOn(appWindow, "postMessage").mockImplementation(
    (message: unknown, origin: unknown) => {
      messages.push({ message, origin });
    },
  );
  return {
    messages,
    send: (request: Omit<JsonRequest, "jsonrpc">, origin = APP_ORIGIN) =>
      window.dispatchEvent(
        new MessageEvent("message", {
          data: { jsonrpc: "2.0", ...request },
          origin,
          source: appWindow,
        }),
      ),
  };
};

type AppWindow = ReturnType<typeof openAppWindow>;

const sendHeartbeat = (app: AppWindow, origin?: string) =>
  app.send({ id: "heartbeat", method: "icrc29_status" }, origin);

const connect = (app: AppWindow, options: ChannelOptions = {}) => {
  const channelPromise = new PostMessageTransport().establishChannel(options);
  sendHeartbeat(app);
  return channelPromise;
};

const SIGN_IN = { id: "sign-in", method: "icrc34_delegation" };
const DETAILS = { id: "details", method: "ii-icrc3-attributes" };

describe("PostMessageTransport", () => {
  beforeEach(() => {
    vi.useFakeTimers();
    // jsdom has no `opener`, where a browser has `null` without one.
    vi.stubGlobal("opener", null);
  });

  afterEach(() => {
    // Past the time without a heartbeat after which every channel stops listening.
    vi.advanceTimersByTime(20_000);
    vi.useRealTimers();
    vi.unstubAllGlobals();
    document.body.replaceChildren();
  });

  it("hands a request that came before the listener to it once", async () => {
    const app = openAppWindow();
    const channel = await connect(app);
    const listener = vi.fn();

    app.send(SIGN_IN);
    channel.addEventListener("request", listener);
    app.send(DETAILS);

    expect(listener.mock.calls).toEqual([
      [{ jsonrpc: "2.0", ...SIGN_IN }],
      [{ jsonrpc: "2.0", ...DETAILS }],
    ]);
  });

  it("hands a later listener only the requests that have no answer yet", async () => {
    const app = openAppWindow();
    const channel = await connect(app);
    const listener = vi.fn();

    app.send(SIGN_IN);
    app.send(DETAILS);
    await channel.send({ jsonrpc: "2.0", id: "sign-in", result: {} });
    channel.addEventListener("request", listener);

    expect(listener.mock.calls).toEqual([[{ jsonrpc: "2.0", ...DETAILS }]]);
    expect(app.messages.at(-1)).toEqual({
      message: { jsonrpc: "2.0", id: "sign-in", result: {} },
      origin: APP_ORIGIN,
    });
  });

  it("ignores requests from another window or origin", async () => {
    const app = openAppWindow();
    const otherApp = openAppWindow();
    const channel = await connect(app);
    const listener = vi.fn();
    channel.addEventListener("request", listener);

    otherApp.send(SIGN_IN);
    app.send(SIGN_IN, OTHER_ORIGIN);
    expect(listener).not.toHaveBeenCalled();

    app.send(SIGN_IN);
    expect(listener).toHaveBeenCalledOnce();
  });

  it("connects only to the allowed origin", async () => {
    const app = openAppWindow();
    const otherApp = openAppWindow();
    const channelPromise = new PostMessageTransport().establishChannel({
      allowedOrigin: APP_ORIGIN,
    });

    sendHeartbeat(otherApp, OTHER_ORIGIN);
    sendHeartbeat(app);

    expect((await channelPromise).origin).toBe(APP_ORIGIN);
    expect(otherApp.messages).toEqual([]);
  });

  it.each([
    { pending: false, status: "ready" },
    { pending: true, status: "pending" },
  ])(
    "answers heartbeats with $status when pending is $pending",
    async ({ pending, status }) => {
      const app = openAppWindow();
      await connect(app, { pending });
      sendHeartbeat(app);

      const heartbeatResponse = {
        message: { jsonrpc: "2.0", id: "heartbeat", result: status },
        origin: APP_ORIGIN,
      };
      expect(app.messages).toEqual([heartbeatResponse, heartbeatResponse]);
    },
  );

  it("fails to connect after 10 seconds without a heartbeat", async () => {
    const channelPromise = new PostMessageTransport().establishChannel({});
    const onFailure = vi.fn();
    channelPromise.catch(onFailure);

    await vi.advanceTimersByTimeAsync(9_999);
    expect(onFailure).not.toHaveBeenCalled();

    await vi.advanceTimersByTimeAsync(1);
    expect(onFailure).toHaveBeenCalledOnce();
  });

  it("closes after 10 seconds without a heartbeat, and a late heartbeat keeps it open", async () => {
    const app = openAppWindow();
    const channel = await connect(app);
    const onClose = vi.fn();
    channel.addEventListener("close", onClose);

    vi.advanceTimersByTime(9_999);
    sendHeartbeat(app);
    vi.advanceTimersByTime(9_999);
    expect(channel.closed).toBe(false);

    vi.advanceTimersByTime(1);
    expect(channel.closed).toBe(true);
    expect(onClose).toHaveBeenCalledOnce();
  });

  it("takes no request and sends no response once it is closed", async () => {
    const app = openAppWindow();
    const channel = await connect(app);
    const listener = vi.fn();
    channel.addEventListener("request", listener);
    await channel.close();

    app.send(SIGN_IN);

    expect(listener).not.toHaveBeenCalled();
    expect(() =>
      channel.send({ jsonrpc: "2.0", id: "sign-in", result: {} }),
    ).toThrow("Post message channel is closed");
  });
});
