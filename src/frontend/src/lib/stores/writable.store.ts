import { browser } from "$app/environment";
import { writable, type Unsubscriber, type Writable } from "svelte/store";
import { type StoreLocalStorageKey } from "$lib/constants/store.constants";
import { Principal } from "@icp-sdk/core/principal";
import type { z } from "zod";

type WritableStored<T> = Writable<T> & {
  unsubscribeStorage: Unsubscriber;
  resetForTesting: () => void;
};

type VersionedData<T> = { data: T | undefined; version: number | undefined };

const JSON_KEY_BIGINT = "__bigint__";
const JSON_KEY_PRINCIPAL = "__principal__";
const JSON_KEY_UINT8ARRAY = "__uint8array__";

/**
 * A custom replacer for `JSON.stringify` that converts specific types not natively supported
 * by the API into JSON-compatible formats.
 *
 * Supported conversions:
 * - `BigInt` → `{ "__bigint__": string }`
 * - `Principal` → `{ "__principal__": string }`
 * - `Uint8Array` → `{ "__uint8array__": number[] }`
 *
 * @param {string} _key - Ignored. Only provided for API compatibility.
 * @param {unknown} value - The value to transform before stringification.
 * @returns {unknown} The transformed value if it matches a known type, otherwise the original value.
 */
export const jsonReplacer = (_key: string, value: unknown): unknown => {
  if (typeof value === "bigint") {
    return { [JSON_KEY_BIGINT]: `${value}` };
  }

  if (value !== undefined && value !== null && Principal.isPrincipal(value)) {
    // isPrincipal asserts if a value is a Principal, but does not assert if the object
    // contains functions such as toText(). That's why we construct a new object.
    return { [JSON_KEY_PRINCIPAL]: Principal.from(value).toText() };
  }

  if (value !== undefined && value !== null && value instanceof Uint8Array) {
    return { [JSON_KEY_UINT8ARRAY]: Array.from(value) };
  }

  return value;
};

/**
 * A custom reviver for `JSON.parse` that reconstructs specific types from their JSON-encoded representations.
 *
 * This reverses the transformations applied by `jsonReplacer`, restoring the original types.
 *
 * Supported conversions:
 * - `{ "__bigint__": string }` → `BigInt`
 * - `{ "__principal__": string }` → `Principal`
 * - `{ "__uint8array__": number[] }` → `Uint8Array`
 *
 * @param {string} _key - Ignored but provided for API compatibility.
 * @param {unknown} value - The parsed value to transform.
 * @returns {unknown} The reconstructed value if it matches a known type, otherwise the original value.
 */
export const jsonReviver = (_key: string, value: unknown): unknown => {
  const mapValue = <T>(key: string): T => (value as Record<string, T>)[key];

  if (
    value !== undefined &&
    value !== null &&
    typeof value === "object" &&
    JSON_KEY_BIGINT in value
  ) {
    return BigInt(mapValue(JSON_KEY_BIGINT));
  }

  if (
    value !== undefined &&
    value !== null &&
    typeof value === "object" &&
    JSON_KEY_PRINCIPAL in value
  ) {
    return Principal.fromText(mapValue(JSON_KEY_PRINCIPAL));
  }

  if (
    value !== undefined &&
    value !== null &&
    typeof value === "object" &&
    JSON_KEY_UINT8ARRAY in value
  ) {
    return Uint8Array.from(mapValue(JSON_KEY_UINT8ARRAY));
  }

  return value;
};

/** Returns true when the value has numeric version and data fields. */
const isVersionedData = <T>(
  data: T | VersionedData<T>,
): data is VersionedData<T> =>
  data !== undefined &&
  data !== null &&
  typeof data === "object" &&
  getVersion(data) !== undefined &&
  "data" in data;

/** Writes the state (w/ or w/o the version) to local storage. */
const writeData = <T>({
  key,
  data,
  version,
}: {
  key: StoreLocalStorageKey;
  data: T;
  version?: number;
}) => {
  // Do not break UI if local storage fails
  try {
    // Data structure  `{ data, version }` vs `data` depends on version absence.
    const storeData: T | VersionedData<T> =
      version !== undefined ? { data, version } : data;
    localStorage.setItem(key, JSON.stringify(storeData, jsonReplacer));
  } catch (error: unknown) {
    console.error(error);
  }
};

/** Returns the version field of the value if it has one, otherwise undefined. */
const getVersion = <T>(data: T | VersionedData<T>): number | undefined => {
  if (typeof data === "object" && data !== null && "version" in data) {
    const version = Number(
      (data as unknown as { version: number | string }).version,
    );
    if (!isNaN(version)) {
      return version;
    }
  }
  // default
  return undefined;
};

/** Reads the state (w/ or w/o the version) from local storage and returns the versioned state. */
const readData = <T>(key: StoreLocalStorageKey): VersionedData<T> => {
  // Do not break UI if local storage fails
  try {
    const storedValue = localStorage.getItem(key);
    // `theme` stored "undefined" string which is not a valid JSON string.
    if (
      storedValue !== null &&
      storedValue !== undefined &&
      storedValue !== "undefined"
    ) {
      const parsedValue = JSON.parse(storedValue, jsonReviver);

      if (isVersionedData(parsedValue)) {
        return parsedValue;
      }

      return { data: parsedValue, version: undefined };
    }
  } catch (error: unknown) {
    console.error(error);
  }

  return { data: undefined, version: undefined };
};

export const writableStored = <T>({
  key,
  defaultValue,
  version: defaultVersion,
  schema,
  syncTabs = false,
}: {
  key: StoreLocalStorageKey;
  defaultValue: T;
  version?: number;
  /** What the stored data must look like; data that does not is replaced by
   *  `defaultValue`. */
  schema?: z.ZodType<T>;
  /** Whether a change another tab stores under `key` also updates this tab's
   *  store. Without it, a tab keeps the state it read when it loaded. */
  syncTabs?: boolean;
}): WritableStored<T> => {
  const validateStoredValue = (
    storedValue: VersionedData<T>,
  ): VersionedData<T> & { data: T } => {
    // Use always the default value when the versions do not match.
    if (
      storedValue.data === undefined ||
      defaultVersion !== storedValue.version ||
      schema?.safeParse(storedValue.data).success === false
    ) {
      return { data: defaultValue, version: defaultVersion };
    }

    return { data: storedValue.data, version: storedValue.version };
  };

  const getInitialValue = (): VersionedData<T> => {
    if (!browser) {
      return { data: defaultValue, version: defaultVersion };
    }

    return validateStoredValue(readData<T>(key));
  };

  const initialValue = getInitialValue();
  const store = writable<T>(initialValue.data);

  let isApplyingOtherTab = false;
  const unsubscribeWrites = store.subscribe((store: T) => {
    // What another tab stored is only taken over, never written back: that
    // would bring back a key the other tab removed.
    if (!browser || isApplyingOtherTab) {
      return;
    }

    writeData({ key, data: store, version: initialValue.version });
  });

  // Browsers only fire `storage` in the tabs that did not make the change.
  const handleStorage = (event: StorageEvent) => {
    // The key is null when the other tab cleared the whole storage.
    if (event.key !== key && event.key !== null) {
      return;
    }
    // A tab running another release can store data of another version, which
    // this tab can't read: keep the current state.
    const storedValue = readData<T>(key);
    if (
      storedValue.data !== undefined &&
      storedValue.version !== defaultVersion
    ) {
      return;
    }

    isApplyingOtherTab = true;
    store.set(validateStoredValue(storedValue).data);
    isApplyingOtherTab = false;
  };

  const isListening = browser && syncTabs;
  if (isListening) {
    window.addEventListener("storage", handleStorage);
  }

  return {
    ...store,
    unsubscribeStorage: () => {
      unsubscribeWrites();
      if (isListening) {
        window.removeEventListener("storage", handleStorage);
      }
    },
    resetForTesting: () => {
      store.set(defaultValue);
    },
  };
};
