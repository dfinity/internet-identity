import { beforeEach, describe, it, expect, vi } from "vitest";

const { mockGetPrimaryOrigin } = vi.hoisted(() => ({
  mockGetPrimaryOrigin: vi.fn<() => string | undefined>(),
}));

vi.mock("$lib/globals", () => ({
  getPrimaryOrigin: mockGetPrimaryOrigin,
}));

import {
  type AccessMethod,
  compareAccessMethods,
  toAccessMethods,
  toKey,
  isCurrentAccessMethod,
  isLegacyPasskey,
} from "./utils";
import type {
  AuthnMethodData,
  IdentityInfo,
  OpenIdCredential,
} from "$lib/generated/internet_identity_types";
import { toHex } from "$lib/utils/utils";
import { Principal } from "@icp-sdk/core/principal";

const makePasskey = (id: number, lastAuth?: bigint): AuthnMethodData => ({
  authn_method: {
    WebAuthn: {
      credential_id: new Uint8Array([id]),
      pubkey: new Uint8Array(),
      aaguid: [],
    },
  },
  last_authentication: lastAuth !== undefined ? [lastAuth] : [],
  created_at: [],
  security_settings: {
    protection: {
      Unprotected: null,
    },
    purpose: {
      Authentication: null,
    },
  },
  metadata: [],
});

const makeOpenId = (
  iss: string,
  sub: string,
  lastUse?: bigint,
): OpenIdCredential => ({
  iss,
  sub,
  last_usage_timestamp: lastUse !== undefined ? [lastUse] : [],
  created_at: [],
  aud: "",
  metadata: [],
  sso_domain: [],
  sso_name: [],
});

describe("compareAccessMethods", () => {
  it("sorts OpenID before passkey when timestamps are equal or both undefined", () => {
    const openid: AccessMethod = { openid: makeOpenId("iss", "sub") };
    const passkey: AccessMethod = { passkey: makePasskey(1) };
    expect(compareAccessMethods(openid, passkey)).toBe(-1);
    expect(compareAccessMethods(passkey, openid)).toBe(1);
  });

  it("puts undefined timestamps first", () => {
    const oldOpenId: AccessMethod = {
      openid: makeOpenId("iss", "sub", BigInt(100)),
    };
    const newOpenId: AccessMethod = { openid: makeOpenId("iss", "sub2") };
    expect(compareAccessMethods(newOpenId, oldOpenId)).toBe(-1);
  });

  it("sorts by descending timestamp", () => {
    const newer = { openid: makeOpenId("iss", "sub", BigInt(200)) };
    const older = { openid: makeOpenId("iss", "sub", BigInt(100)) };
    expect(compareAccessMethods(newer, older)).toBe(-1);
    expect(compareAccessMethods(older, newer)).toBe(1);
  });
});

describe("toAccessMethods", () => {
  it("merges and sorts openid and passkey methods", () => {
    const identityInfo: Pick<
      IdentityInfo,
      "authn_methods" | "openid_credentials"
    > = {
      openid_credentials: [[makeOpenId("iss1", "sub1", BigInt(100))]],
      authn_methods: [makePasskey(1, BigInt(200)), makePasskey(2, BigInt(50))],
    };

    const result = toAccessMethods(identityInfo);

    // Expect total 3 entries
    expect(result).toHaveLength(3);

    // The first should be the newest (timestamp 200)
    const first = result[0];
    expect("passkey" in first && first.passkey.last_authentication[0]).toBe(
      BigInt(200),
    );
  });

  it("filters out non-passkeys", () => {
    const recoveryMethod: AuthnMethodData = {
      authn_method: { PubKey: { pubkey: new Uint8Array() } },
      last_authentication: [BigInt(100)],
      created_at: [],
      security_settings: {
        protection: {
          Unprotected: null,
        },
        purpose: {
          Recovery: null,
        },
      },
      metadata: [],
    };
    const identityInfo: Pick<
      IdentityInfo,
      "authn_methods" | "openid_credentials"
    > = {
      openid_credentials: [[]],
      authn_methods: [recoveryMethod],
    };
    const result = toAccessMethods(identityInfo);
    expect(result).toHaveLength(0);
  });
});

describe("toKey", () => {
  it("creates key for passkey using credential_id", () => {
    const accessMethod: AccessMethod = {
      passkey: makePasskey(42),
    };
    const expected = toHex(new Uint8Array([42]));
    expect(toKey(accessMethod)).toBe(expected);
  });

  it("creates key for openid as JSON-encoded (iss, sub, aud) triple", () => {
    const accessMethod: AccessMethod = {
      openid: makeOpenId("issuer", "subject"),
    };
    expect(toKey(accessMethod)).toBe(JSON.stringify(["issuer", "subject", ""]));
  });

  it("throws on unknown type", () => {
    // @ts-expect-error intentionally invalid
    expect(() => toKey({ foo: {} })).toThrow();
  });
});

describe("isCurrentAccessMethod", () => {
  it("returns true for matching passkey credential IDs", () => {
    const credentialId = 9;
    const authenticated = {
      authMethod: { passkey: { credentialId: new Uint8Array([credentialId]) } },
    };
    const accessMethod: AccessMethod = { passkey: makePasskey(credentialId) };
    expect(isCurrentAccessMethod(authenticated, accessMethod)).toBe(true);
  });

  it("returns false for non-matching passkeys", () => {
    const authenticated = {
      authMethod: { passkey: { credentialId: new Uint8Array([1]) } },
    };
    const accessMethod: AccessMethod = { passkey: makePasskey(2) };
    expect(isCurrentAccessMethod(authenticated, accessMethod)).toBe(false);
  });

  it("returns true for matching OpenID", () => {
    const authenticated = {
      authMethod: { openid: { iss: "i", sub: "s", metadata: [] } },
    };
    const accessMethod: AccessMethod = { openid: makeOpenId("i", "s") };
    expect(isCurrentAccessMethod(authenticated, accessMethod)).toBe(true);
  });

  it("returns false for mismatched OpenID", () => {
    const authenticated = {
      authMethod: { openid: { iss: "i", sub: "s", metadata: [] } },
    };
    const accessMethod: AccessMethod = { openid: makeOpenId("i", "x") };
    expect(isCurrentAccessMethod(authenticated, accessMethod)).toBe(false);
  });

  it("returns false for different method types", () => {
    const authenticated = {
      authMethod: { openid: { iss: "i", sub: "s", metadata: [] } },
    };
    const accessMethod: AccessMethod = { passkey: makePasskey(1) };
    expect(isCurrentAccessMethod(authenticated, accessMethod)).toBe(false);
  });

  it("returns false when signed in with recovery phrase", () => {
    const authenticated = {
      authMethod: { recoveryPhrase: { principal: Principal.anonymous() } },
    };
    expect(
      isCurrentAccessMethod(authenticated, { passkey: makePasskey(1) }),
    ).toBe(false);
    expect(
      isCurrentAccessMethod(authenticated, { openid: makeOpenId("i", "s") }),
    ).toBe(false);
  });

  it("returns false when signed in with email recovery", () => {
    const authenticated = {
      authMethod: { emailRecovery: { principal: Principal.anonymous() } },
    };
    expect(
      isCurrentAccessMethod(authenticated, { passkey: makePasskey(1) }),
    ).toBe(false);
    expect(
      isCurrentAccessMethod(authenticated, { openid: makeOpenId("i", "s") }),
    ).toBe(false);
  });
});

describe("isLegacyPasskey", () => {
  const withOrigin = (origin?: string): AuthnMethodData => ({
    ...makePasskey(1),
    metadata: origin !== undefined ? [["origin", { String: origin }]] : [],
  });

  beforeEach(() => {
    mockGetPrimaryOrigin.mockReset();
    mockGetPrimaryOrigin.mockReturnValue("https://id.ai");
  });

  it("is legacy when registered on another origin", () => {
    expect(isLegacyPasskey(withOrigin("https://identity.ic0.app"))).toBe(true);
  });

  it("is not legacy when registered on the primary origin", () => {
    expect(isLegacyPasskey(withOrigin("https://id.ai"))).toBe(false);
  });

  it("is legacy when no origin was recorded", () => {
    expect(isLegacyPasskey(withOrigin())).toBe(true);
  });

  it("is never legacy when no primary origin is configured", () => {
    mockGetPrimaryOrigin.mockReturnValue(undefined);
    expect(isLegacyPasskey(withOrigin("https://identity.ic0.app"))).toBe(false);
  });
});
