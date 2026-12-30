import { Buffer } from "buffer";

// `bip39` expects Node's `Buffer` as a global.
globalThis.Buffer ??= Buffer;
