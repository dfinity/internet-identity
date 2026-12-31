import { storeLocalStorageKey } from "$lib/constants/store.constants";
import { writableStored } from "$lib/stores/writable.store";
import { get } from "svelte/store";
import type { LastUsedIdentity } from "$lib/stores/last-used-identities.store";
import { jsonReplacer } from "./writable.store";
import { z } from "zod";

vi.mock("$app/environment", () => ({
  browser: true, // Or false, depending on the test case
}));

// Mock data based on LastUsedIdentity type
const mockIdentity1: LastUsedIdentity = {
  name: "Test Identity 1",
  lastUsedTimestampMillis: 1678886400000, // Example timestamp
  identityNumber: BigInt("10001"),
  authMethod: { passkey: { credentialId: new Uint8Array() } },
};

const mockIdentity2: LastUsedIdentity = {
  name: "Test Identity 2",
  lastUsedTimestampMillis: 1678887400000, // Slightly later timestamp
  identityNumber: BigInt("10002"),
  authMethod: { passkey: { credentialId: new Uint8Array() } },
};

/* eslint-disable-next-line @typescript-eslint/no-explicit-any */
const stringifyJson = (data: any) => JSON.stringify(data, jsonReplacer);

describe("writableStored", () => {
  beforeEach(() => {
    localStorage.clear();
  });

  it("writes to local storage when state changes", () => {
    const store = writableStored<LastUsedIdentity>({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue: mockIdentity1,
    });

    const newState = mockIdentity2;
    store.set(newState);

    expect(
      window.localStorage.getItem(storeLocalStorageKey.LastUsedIdentities),
    ).toEqual(stringifyJson(newState));
  });

  it.each([
    { stored: { a: 1 }, expected: { a: 1 } },
    { stored: null, expected: {} },
    { stored: { a: "1" }, expected: {} },
  ])("reads $stored as $expected where a schema wants numbers", (testCase) => {
    localStorage.setItem(
      storeLocalStorageKey.NotificationDeclines,
      JSON.stringify({ data: testCase.stored, version: 1 }),
    );

    const store = writableStored<Record<string, number>>({
      key: storeLocalStorageKey.NotificationDeclines,
      defaultValue: {},
      version: 1,
      schema: z.record(z.string(), z.number()),
    });

    expect(get(store)).toEqual(testCase.expected);
  });

  it("loads initial value from local storage if present", () => {
    const storedState = mockIdentity2;
    window.localStorage.setItem(
      storeLocalStorageKey.LastUsedIdentities,
      stringifyJson(storedState),
    );
    const store = writableStored<LastUsedIdentity>({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue: mockIdentity1,
    });

    expect(get(store)).toEqual(storedState);
  });

  it("loads default value if no value in local storage", () => {
    const defaultValue = mockIdentity1;
    const store = writableStored<LastUsedIdentity>({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue,
    });

    expect(get(store)).toEqual(defaultValue);
  });

  it("should serialize bigint values", () => {
    const defaultValue =
      BigInt(1000000000000000000000000000000000000000000000000000000);
    const store = writableStored({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue,
    });
    expect(get(store)).toEqual(defaultValue);

    const store2 = writableStored({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue: 1,
    });
    expect(get(store2)).toEqual(defaultValue);
  });

  describe("version upgrade", () => {
    it("should replace value from local storage when it has not the same version", () => {
      const storedState = "old-data-string"; // Representing arbitrary old data
      const defaultValue = mockIdentity1;
      window.localStorage.setItem(
        storeLocalStorageKey.LastUsedIdentities,
        stringifyJson({ data: storedState, version: 0 }),
      );
      const store = writableStored<LastUsedIdentity>({
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
        version: 1,
      });

      expect(get(store)).toEqual(defaultValue);
    });

    it("should replace value from local storage even when it has newer version", () => {
      const storedState = mockIdentity2;
      const defaultValue = mockIdentity1;
      window.localStorage.setItem(
        storeLocalStorageKey.LastUsedIdentities,
        stringifyJson({ data: storedState, version: 2 }),
      );
      const store = writableStored<LastUsedIdentity>({
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
        version: 1,
      });

      expect(get(store)).toEqual(defaultValue);
      expect(
        localStorage.getItem(storeLocalStorageKey.LastUsedIdentities),
      ).toEqual(
        stringifyJson({
          data: defaultValue,
          version: 1,
        }),
      );
    });

    it("should replace value from local storage even when the default has no version", () => {
      const storedState = mockIdentity2;
      const defaultValue = mockIdentity1;
      window.localStorage.setItem(
        storeLocalStorageKey.LastUsedIdentities,
        stringifyJson({ data: storedState, version: 2 }), // Stored data has a version
      );
      const store = writableStored<LastUsedIdentity>({
        // New store definition has no version
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
      });

      expect(get(store)).toEqual(defaultValue);
      expect(
        localStorage.getItem(storeLocalStorageKey.LastUsedIdentities),
      ).toEqual(stringifyJson(defaultValue)); // Expect default value because stored had version, new didn't
    });

    it("should not replace value in local storage when no versions provided", () => {
      const storedState = mockIdentity2;
      const defaultValue = mockIdentity1;
      window.localStorage.setItem(
        storeLocalStorageKey.LastUsedIdentities,
        stringifyJson(storedState), // No version in stored data
      );
      const store = writableStored<LastUsedIdentity>({
        // No version in store definition
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
      });

      expect(get(store)).toEqual(storedState); // Expect stored state because no versions involved
    });

    it("should not replace default value in local storage when same version", () => {
      const storedState = mockIdentity2;
      const defaultValue = mockIdentity1;
      window.localStorage.setItem(
        storeLocalStorageKey.LastUsedIdentities,
        stringifyJson({ data: storedState, version: 5 }),
      );
      const store = writableStored<LastUsedIdentity>({
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
        version: 5,
      });

      expect(get(store)).toEqual(storedState);
    });
  });

  describe("unsubscribeStorage", () => {
    it("unsubscribes storing in local storage", () => {
      const defaultValue = mockIdentity1;
      const store = writableStored<LastUsedIdentity>({
        key: storeLocalStorageKey.LastUsedIdentities,
        defaultValue,
      });
      const newState = mockIdentity2;
      store.set(newState);
      expect(
        window.localStorage.getItem(storeLocalStorageKey.LastUsedIdentities),
      ).toEqual(stringifyJson(newState));

      store.unsubscribeStorage();
      store.set(defaultValue);
      expect(
        window.localStorage.getItem(storeLocalStorageKey.LastUsedIdentities),
      ).toEqual(stringifyJson(newState));
    });
  });

  describe("syncTabs", () => {
    const KEY = storeLocalStorageKey.CliAccess;

    /** Stores `value` the way another tab does: this tab only gets the event. */
    const storeInOtherTab = (key: string, value: unknown) => {
      const newValue = JSON.stringify(value);
      localStorage.setItem(key, newValue);
      window.dispatchEvent(new StorageEvent("storage", { key, newValue }));
    };

    const createStore = (syncTabs?: boolean) =>
      writableStored<Record<string, boolean>>({
        key: KEY,
        defaultValue: {},
        version: 1,
        syncTabs,
      });

    it("takes over what another tab stores", () => {
      const store = createStore(true);

      storeInOtherTab(KEY, { data: { "10001": true }, version: 1 });

      expect(get(store)).toEqual({ "10001": true });
      store.unsubscribeStorage();
    });

    it("keeps its own state when not enabled", () => {
      const store = createStore();

      storeInOtherTab(KEY, { data: { "10001": true }, version: 1 });

      expect(get(store)).toEqual({});
      store.unsubscribeStorage();
    });

    it("ignores what another tab stores under another key", () => {
      const store = createStore(true);
      const onChange = vi.fn();
      store.subscribe(onChange);
      onChange.mockClear();

      storeInOtherTab(storeLocalStorageKey.AccessLevel, {
        data: { "10002": true },
        version: 1,
      });

      expect(onChange).not.toHaveBeenCalled();
      store.unsubscribeStorage();
    });

    it("returns to the default value when another tab clears the storage", () => {
      const store = createStore(true);
      store.set({ "10001": true });

      localStorage.clear();
      window.dispatchEvent(new StorageEvent("storage", { key: null }));

      expect(get(store)).toEqual({});
      expect(localStorage.getItem(KEY)).toBeNull();
      store.unsubscribeStorage();
    });

    it("still stores its own changes after taking over another tab's", () => {
      const store = createStore(true);
      storeInOtherTab(KEY, { data: { "10001": true }, version: 1 });

      store.update((state) => ({ ...state, "10002": true }));

      expect(localStorage.getItem(KEY)).toEqual(
        JSON.stringify({ data: { "10001": true, "10002": true }, version: 1 }),
      );
      store.unsubscribeStorage();
    });

    it("leaves data another tab stores with another version alone", () => {
      const store = createStore(true);
      store.set({ "10001": true });
      const otherVersion = { data: ["10002"], version: 2 };

      storeInOtherTab(KEY, otherVersion);

      expect(get(store)).toEqual({ "10001": true });
      expect(localStorage.getItem(KEY)).toEqual(JSON.stringify(otherVersion));
      store.unsubscribeStorage();
    });

    it("takes over a stored null instead of the default value", () => {
      const store = writableStored<string | null>({
        key: KEY,
        defaultValue: "default",
        version: 1,
        syncTabs: true,
      });

      storeInOtherTab(KEY, { data: null, version: 1 });

      expect(get(store)).toBeNull();
      store.unsubscribeStorage();
    });

    it("takes over one state when the storage changes again meanwhile", () => {
      const store = createStore(true);
      const getItem = vi
        .spyOn(Storage.prototype, "getItem")
        .mockReturnValue(JSON.stringify({ data: ["10002"], version: 2 }))
        .mockReturnValueOnce(
          JSON.stringify({ data: { "10001": true }, version: 1 }),
        );

      window.dispatchEvent(new StorageEvent("storage", { key: KEY }));
      getItem.mockRestore();

      expect(get(store)).toEqual({ "10001": true });
      store.unsubscribeStorage();
    });

    it("stops following other tabs after unsubscribeStorage", () => {
      const store = createStore(true);
      store.unsubscribeStorage();

      storeInOtherTab(KEY, { data: { "10001": true }, version: 1 });

      expect(get(store)).toEqual({});
    });
  });

  it("should resetForTesting", () => {
    const defaultState = mockIdentity1;

    const store = writableStored<LastUsedIdentity>({
      key: storeLocalStorageKey.LastUsedIdentities,
      defaultValue: defaultState,
    });

    expect(get(store)).toEqual(defaultState);

    const newState = mockIdentity2;

    store.set(newState);
    expect(get(store)).toEqual(newState);

    store.resetForTesting();
    expect(get(store)).toEqual(defaultState);
  });
});
