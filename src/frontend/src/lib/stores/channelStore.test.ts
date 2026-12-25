import { expect, it, vi } from "vitest";
import "fake-indexeddb/auto";
import { ECDSAKeyIdentity } from "@icp-sdk/core/identity";
import { get } from "svelte/store";
import type { JsonRequest } from "$lib/utils/transport/utils";
import { channelErrorStore, channelStore } from "$lib/stores/channelStore";

vi.mock("$lib/globals", async () => {
  const { Principal } = await import("@icp-sdk/core/principal");
  return {
    agentOptions: {},
    canisterId: Principal.fromText("rwlgt-iiaaa-aaaaa-aaaaa-cai"),
    backendCanisterConfig: { openid_configs: [] },
    frontendCanisterConfig: { related_origins: [], dev_csp: [] },
    getPrimaryOrigin: () => undefined,
    getConfiguredFeatureFlag: () => undefined,
    notificationsEnabled: () => true,
  };
});

it("shows an error where an app has more than 100 sign-ins waiting", async () => {
  const appWindow = document.body.appendChild(
    document.createElement("iframe"),
  ).contentWindow;
  if (appWindow === null) {
    throw new Error("The window of the app has no content");
  }
  vi.spyOn(appWindow, "postMessage").mockImplementation(() => {});
  const sendRequest = (request: JsonRequest) =>
    window.dispatchEvent(
      new MessageEvent("message", {
        data: request,
        origin: "https://app.example.com",
        source: appWindow,
      }),
    );
  channelStore.establish();
  sendRequest({ jsonrpc: "2.0", id: "heartbeat", method: "icrc29_status" });
  await vi.waitFor(() => expect(get(channelStore)).toBeDefined());
  const appIdentity = await ECDSAKeyIdentity.generate();
  const publicKey = btoa(
    String.fromCharCode(...new Uint8Array(appIdentity.getPublicKey().toDer())),
  );
  const requestSignIn = (id: number) =>
    sendRequest({
      jsonrpc: "2.0",
      id,
      method: "icrc34_delegation",
      params: { publicKey },
    });

  for (let id = 1; id <= 100; id++) {
    requestSignIn(id);
  }
  expect(get(channelErrorStore)).toBeUndefined();

  requestSignIn(101);
  expect(get(channelErrorStore)).toBe("invalid-request");
});
