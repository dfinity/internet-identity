import {
  type DerEncodedPublicKey,
  type PublicKey,
  type Signature,
  SignIdentity,
} from "@icp-sdk/core/agent";
import { DER_COSE_OID, unwrapDER, wrapDER } from "@icp-sdk/core/identity";
import borc from "borc";
import { extractAAGUID } from "$lib/utils/webAuthn";
import { bufFromBufLike, toHex } from "$lib/utils/utils";
import { getPrimaryOrigin } from "$lib/globals";
import { WebAuthnCredentialMissingError } from "$lib/utils/webAuthnErrorUtils";

/**
 * From the documentation;
 * The authData is a byte array described in the spec. Parsing it will involve slicing bytes from
 * the array and converting them into usable objects.
 *
 * See https://webauthn.guide/#registration (subsection "Example: Parsing the authenticator data").
 * @param authData The authData field of the attestation response.
 * @returns The COSE key of the authData.
 */
// COSE key parameters defined in RFC 8152 that IC accepts
const COSE_KEY_PARAMS = new Set([1, 3, -1, -2, -3]);

export function authDataToCose(authData: Uint8Array): Uint8Array {
  const view = new DataView(bufFromBufLike(authData));
  const coseKey = authData.slice(55 + view.getUint16(53, false));
  const decoded = borc.decodeFirst(coseKey);
  const cleaned = new Map();
  for (const [key, value] of decoded.entries()) {
    if (COSE_KEY_PARAMS.has(key)) {
      cleaned.set(key, value);
    }
  }
  return borc.encode(cleaned);
}

export function authDataToCoseDebug(authData: Uint8Array): {
  cleanedCose: Uint8Array;
  rawCoseHex: string;
  cleanedCoseHex: string;
  allEntries: Array<{ key: number | string; valueCborHex: string }>;
  filteredEntries: Array<{ key: number | string; valueCborHex: string }>;
} {
  const view = new DataView(bufFromBufLike(authData));
  const coseKey = authData.slice(55 + view.getUint16(53, false));
  const decoded = borc.decodeFirst(coseKey);

  const allEntries: Array<{ key: number | string; valueCborHex: string }> = [];
  const filteredEntries: Array<{ key: number | string; valueCborHex: string }> =
    [];
  const cleaned = new Map();

  for (const [key, value] of decoded.entries()) {
    const entry = {
      key,
      valueCborHex: toHex(new Uint8Array(borc.encode(value))),
    };
    allEntries.push(entry);
    if (COSE_KEY_PARAMS.has(key)) {
      filteredEntries.push(entry);
      cleaned.set(key, value);
    }
  }

  const cleanedCose = new Uint8Array(borc.encode(cleaned));
  return {
    cleanedCose,
    rawCoseHex: toHex(new Uint8Array(coseKey)),
    cleanedCoseHex: toHex(cleanedCose),
    allEntries,
    filteredEntries,
  };
}

function coseToDerEncodedBlob(cose: Uint8Array): DerEncodedPublicKey {
  return wrapDER(cose, DER_COSE_OID) as DerEncodedPublicKey;
}

function coseFromDerEncodedBlob(derEncoded: DerEncodedPublicKey): Uint8Array {
  return unwrapDER(derEncoded, DER_COSE_OID);
}

export class CosePublicKey implements PublicKey {
  protected _encodedKey: DerEncodedPublicKey;

  public constructor(protected _cose: Uint8Array) {
    this._encodedKey = coseToDerEncodedBlob(_cose);
  }

  public toDer(): DerEncodedPublicKey {
    return this._encodedKey;
  }

  public getCose(): Uint8Array {
    return this._cose;
  }

  static fromDer(derEncodedBlob: Uint8Array): CosePublicKey {
    return new CosePublicKey(
      coseFromDerEncodedBlob(derEncodedBlob as DerEncodedPublicKey),
    );
  }

  static fromCose(cose: Uint8Array): CosePublicKey {
    return new CosePublicKey(cose);
  }
}

/**
 * Parse credentials to authenticate with a server. This is necessary in order in
 * WebAuthn to get credentials IDs (which give us the public key and allow us to
 * sign), but in the case of the Internet Computer, we don't actually need to register
 * it, so we don't.
 * @param credential The credential created previously
 */
function parseCredential(
  credential: Credential,
): PublicKeyCredentialWithAttachment {
  const creds = credential as PublicKeyCredentialWithAttachment;

  // eslint-disable-next-line @typescript-eslint/ban-ts-comment
  // @ts-ignore This type error is probably also in agent-js
  return {
    // do _not_ use ...creds here, as creds is not enumerable in all cases
    id: creds.id,
    response: creds.response,
    type: creds.type,
    authenticatorAttachment: creds.authenticatorAttachment,
    getClientExtensionResults: creds.getClientExtensionResults,
    // Some password managers will return a Uint8Array, so we ensure we return an ArrayBuffer.
    rawId: bufFromBufLike(creds.rawId),
  };
}

type PublicKeyCredentialWithAttachment = PublicKeyCredential & {
  // Extends `PublicKeyCredential` with an optional field introduced in the WebAuthn level 3 spec:
  // https://w3c.github.io/webauthn/#dom-publickeycredential-authenticatorattachment
  // Already supported by Chrome, Safari and Edge
  // Note: `null` is included here as a possible value because Edge set this value to null in the
  // past.
  authenticatorAttachment: AuthenticatorAttachment | undefined | null;
  response: AuthenticatorAssertionResponse & {
    attestationObject?: ArrayBuffer;
  };
};

type CredentialCreationOptionsWithoutChallenge = Omit<
  CredentialCreationOptions,
  "publicKey"
> & {
  publicKey: Omit<PublicKeyCredentialCreationOptions, "challenge">;
};

type CredentialRequestOptionsWithoutChallenge = Omit<
  CredentialRequestOptions,
  "publicKey"
> & {
  publicKey: Omit<PublicKeyCredentialRequestOptions, "challenge">;
};

const publicKeyFromResult = (
  result: PublicKeyCredentialWithAttachment,
): Promise<CosePublicKey> => {
  if (result.response.attestationObject === undefined) {
    throw new Error("Was expecting an attestation response.");
  }

  // Parse the attestationObject as CBOR.
  const attObject = borc.decodeFirst(
    new Uint8Array(result.response.attestationObject),
  );
  return Promise.resolve(
    new CosePublicKey(authDataToCose(new Uint8Array(attObject.authData))),
  );
};

// See https://www.iana.org/assignments/cose/cose.xhtml#algorithms for a complete
// list of these algorithms. We only list the ones we support here.
enum PubKeyCoseAlgo {
  ECDSA_WITH_SHA256 = -7,
  ED25519 = -8,
  RSA_WITH_SHA256 = -257,
}

// How long the browser may keep a ceremony pending before giving up. Without a
// timeout the platform default applies, which is several minutes: long enough
// for an abandoned ceremony to keep blocking the ones after it.
const CREATION_TIMEOUT_MS = 120_000;
const REQUEST_TIMEOUT_MS = 60_000;

// A ceremony that is started but never settled keeps occupying the browser's
// slot for pending credential requests, and Chrome rejects every later ceremony
// in the same tab with `OperationError: A request is already pending.` II is a
// single page app, so no navigation comes along to clear that state — hold on
// to the controller instead, and abort the ceremony still in flight before
// starting the next one.
let ceremonyController: AbortController | undefined;

// A fresh signal per ceremony: an identity can be signed with more than once,
// and an already aborted signal would reject the next ceremony immediately.
const newCeremonySignal = (): AbortSignal => {
  ceremonyController?.abort(
    new DOMException("Cancelling existing WebAuthn ceremony", "AbortError"),
  );
  ceremonyController = new AbortController();
  return ceremonyController.signal;
};

export class DiscoverablePasskeyIdentity extends SignIdentity {
  #credentialCreationOptions?: CredentialCreationOptionsWithoutChallenge;
  #credentialRequestOptions?: CredentialRequestOptionsWithoutChallenge;
  #authenticatorAttachment?: AuthenticatorAttachment;
  #credentialId?: Uint8Array;
  #aaguid?: Uint8Array;
  #publicKey?: CosePublicKey;

  #getPublicKey: (
    result: PublicKeyCredentialWithAttachment,
  ) => Promise<CosePublicKey>;

  constructor({
    getPublicKey = publicKeyFromResult,
    credentialCreationOptions,
    credentialRequestOptions,
  }: {
    getPublicKey?: (
      result: PublicKeyCredentialWithAttachment,
    ) => Promise<CosePublicKey>;
    credentialCreationOptions?: CredentialCreationOptionsWithoutChallenge;
    credentialRequestOptions?: CredentialRequestOptionsWithoutChallenge;
  } = {}) {
    super();
    this.#getPublicKey = getPublicKey;
    this.#credentialCreationOptions = credentialCreationOptions;
    this.#credentialRequestOptions = credentialRequestOptions;
  }

  static async createNew(name: string): Promise<DiscoverablePasskeyIdentity> {
    const rpId = getRpId();
    const identity = new DiscoverablePasskeyIdentity({
      credentialCreationOptions: creationOptions(name, rpId),
    });
    await identity.sign(Uint8Array.from("<ic0.app>", (c) => c.charCodeAt(0)));
    return identity;
  }

  static useExisting({
    credentialIds,
    getPublicKey,
  }: {
    credentialIds?: Uint8Array[];
    getPublicKey: (
      result: PublicKeyCredentialWithAttachment,
    ) => Promise<CosePublicKey>;
  }): DiscoverablePasskeyIdentity {
    const rpId = getRpId();
    return new DiscoverablePasskeyIdentity({
      getPublicKey,
      credentialRequestOptions: requestOptions(credentialIds, rpId),
    });
  }

  getPublicKey(): PublicKey {
    if (!this.#publicKey) {
      throw Error("Sign first to retrieve public key");
    }
    return this.#publicKey;
  }

  getCredentialId(): Uint8Array | undefined {
    return this.#credentialId;
  }

  getAaguid(): Uint8Array | undefined {
    return this.#aaguid;
  }

  getName(): string | undefined {
    return this.#credentialCreationOptions?.publicKey.user.displayName;
  }

  getAuthenticatorAttachment(): AuthenticatorAttachment | undefined {
    return this.#authenticatorAttachment;
  }

  async sign(blob: Uint8Array): Promise<Signature> {
    const signal = newCeremonySignal();
    const credential = await (this.#credentialCreationOptions !== undefined
      ? navigator.credentials.create({
          ...this.#credentialCreationOptions,
          signal,
          publicKey: {
            ...this.#credentialCreationOptions.publicKey,
            challenge: new Uint8Array(blob),
          },
        })
      : this.#credentialRequestOptions !== undefined
        ? navigator.credentials.get({
            ...this.#credentialRequestOptions,
            signal,
            publicKey: {
              ...this.#credentialRequestOptions.publicKey,
              challenge: new Uint8Array(blob),
            },
          })
        : Promise.reject(new Error("Missing credential options")));

    if (credential === null) {
      // A `null` result (rather than a rejection) is a rare browser/embedding
      // edge case, so capture the ceremony and the origins it ran against —
      // none of it user data — to diagnose it from logs. `handleError` surfaces
      // a non-technical message and logs this context.
      throw new WebAuthnCredentialMissingError({
        ceremony:
          this.#credentialCreationOptions !== undefined ? "create" : "get",
        origin: globalThis.location.origin,
        rpId:
          this.#credentialCreationOptions?.publicKey.rp.id ??
          this.#credentialRequestOptions?.publicKey.rpId,
        primaryOrigin: getPrimaryOrigin(),
        userAgent: globalThis.navigator.userAgent,
      });
    }

    const result = parseCredential(credential);

    if (result.authenticatorAttachment !== null) {
      this.#authenticatorAttachment = result.authenticatorAttachment;
    }
    this.#credentialId = new Uint8Array(result.rawId);
    if (!this.#publicKey) {
      this.#publicKey = await this.#getPublicKey(result);
    }
    const cbor = borc.encode(
      new borc.Tagged(55799, {
        authenticator_data: new Uint8Array(result.response.authenticatorData),
        client_data_json: new TextDecoder().decode(
          result.response.clientDataJSON,
        ),
        signature: new Uint8Array(result.response.signature),
      }),
    );
    if (cbor === undefined || cbor === null) {
      throw new Error("Failed to encode cbor");
    }
    if (result.response.attestationObject !== undefined) {
      // Parse the attestationObject as CBOR.
      const attObject = borc.decodeFirst(
        new Uint8Array(result.response.attestationObject),
      );
      this.#aaguid = extractAAGUID(attObject.authData);
    }
    return cbor as Signature;
  }
}

// Discoverable passkeys should always be created for primary origin,
// mostly this is through an iframe, but it's unsupported in Safari.
//
// Therefore, we fall back to using related origin requests in Safari.
export const getRpId = () => {
  const primaryOrigin = getPrimaryOrigin();
  return primaryOrigin !== undefined && primaryOrigin !== window.location.origin
    ? new URL(primaryOrigin).hostname
    : undefined;
};

export const creationOptions = (
  name: string,
  rpId?: string,
): CredentialCreationOptionsWithoutChallenge => ({
  publicKey: {
    timeout: CREATION_TIMEOUT_MS,
    // Identify the AAGUID of the passkey provider
    attestation: "direct",
    authenticatorSelection: {
      // For maximum compatibility with various passkey provider,
      // should not be set to either platform or cross-platform.
      authenticatorAttachment: undefined,
      // Require passkeys to verify the user e.g. TouchID
      userVerification: "required",
      // Require passkeys to be discoverable
      residentKey: "required",
      requireResidentKey: true,
    },
    // extensions: {
    //   credProps: true,
    // },
    // Algorithms supported by the Internet Computer
    pubKeyCredParams: [
      { type: "public-key", alg: PubKeyCoseAlgo.ECDSA_WITH_SHA256 },
      { type: "public-key", alg: PubKeyCoseAlgo.ED25519 },
      { type: "public-key", alg: PubKeyCoseAlgo.RSA_WITH_SHA256 },
    ],
    // How II will identify itself
    rp: {
      name: "Internet Identity Service",
      id: rpId,
    },
    // User id is set to a random value since it's not used by II,
    // the passkey is created before the actual user is created.
    user: {
      id: window.crypto.getRandomValues(new Uint8Array(16)),
      displayName: name,
      name,
    },
  },
});

export const requestOptions = (
  credentialIds?: Uint8Array[],
  rpId?: string,
): CredentialRequestOptionsWithoutChallenge => ({
  publicKey: {
    rpId,
    timeout: REQUEST_TIMEOUT_MS,
    // Either use the specified credential ids or let the user pick a passkey
    allowCredentials:
      credentialIds !== undefined && credentialIds.length > 0
        ? credentialIds.map((id) => ({
            id: new Uint8Array(id),
            type: "public-key" as const,
          }))
        : undefined,
    // Require passkeys to verify the user e.g. TouchID
    userVerification: "required",
  },
});
