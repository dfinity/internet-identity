import { AnonymousIdentity } from "@icp-sdk/core/agent";
import {
  discoverSsoNames,
  handleIcrc3ConsentAttributes,
  isKnownAttributeKey,
  resolveAttributeGroups,
  ssoDomainsOf,
} from "./attributes";
import { discoverSsoConfig } from "$lib/utils/ssoDiscovery";
import type {
  AttributeMetadata,
  ListAvailableAttributesResponse,
} from "$lib/generated/internet_identity_types";
import { authenticationStore } from "$lib/stores/authentication.store";
import { authorizationStore } from "$lib/stores/authorization.store";
import type { Channel, JsonResponse } from "$lib/utils/transport/utils";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import type { Writable } from "svelte/store";

vi.mock("$lib/utils/ssoDiscovery", () => ({ discoverSsoConfig: vi.fn() }));
vi.mock("$lib/stores/authentication.store", async () => {
  const { writable } = await import("svelte/store");
  return { authenticationStore: writable<unknown>(undefined) };
});
vi.mock("$lib/utils/validateDerivationOrigin", () => ({
  validateDerivationOrigin: vi.fn(() => Promise.resolve({ result: "valid" })),
}));

const GOOGLE_ISSUER = "https://accounts.google.com";
const APPLE_ISSUER = "https://appleid.apple.com";
const MICROSOFT_ISSUER = "https://login.microsoftonline.com/{tid}/v2.0";
const SSO_DOMAIN = "dfinity.org";

const encoder = new TextEncoder();
const bytes = (s: string): Uint8Array => encoder.encode(s);

type Available = ListAvailableAttributesResponse;

// vitest 4's `toEqual` on `Uint8Array` instances backed by different
// `ArrayBuffer`s reports "no visual difference" yet fails (the assertion
// compares buffer identity). Compare element-wise via plain arrays so the
// content equality is what we're actually asserting on.
const arrayOf = (u: Uint8Array): number[] => Array.from(u);

// Mirrors what `list_available_attributes` would return on a fully-linked
// anchor: every supported issuer/domain populated with `name`, `email`, and
// (where the canister certifies it) `verified_email`. SSO intentionally has
// no `verified_email` — see PR #3805 / `isOneClickSsoKey` in attributes.ts.
const fullyAvailable: Available = [
  [`openid:${GOOGLE_ISSUER}:name`, bytes("Google Name"), []],
  [`openid:${GOOGLE_ISSUER}:email`, bytes("user@google.com"), []],
  [`openid:${GOOGLE_ISSUER}:verified_email`, bytes("user@google.com"), []],
  [`openid:${APPLE_ISSUER}:name`, bytes("Apple Name"), []],
  [`openid:${APPLE_ISSUER}:email`, bytes("user@apple.com"), []],
  [`openid:${APPLE_ISSUER}:verified_email`, bytes("user@apple.com"), []],
  [`openid:${MICROSOFT_ISSUER}:name`, bytes("Microsoft Name"), []],
  [`openid:${MICROSOFT_ISSUER}:email`, bytes("user@microsoft.com"), []],
  [
    `openid:${MICROSOFT_ISSUER}:verified_email`,
    bytes("user@microsoft.com"),
    [],
  ],
  [`sso:${SSO_DOMAIN}:name`, bytes("SSO Name"), []],
  [`sso:${SSO_DOMAIN}:email`, bytes("user@dfinity.org"), []],
];

describe("resolveAttributeGroups", () => {
  describe("input edges", () => {
    it("returns no groups when no keys are requested", () => {
      expect(resolveAttributeGroups([], fullyAvailable)).toEqual([]);
    });

    it("returns no groups when nothing is available", () => {
      expect(
        resolveAttributeGroups(
          ["name", "email", `openid:${GOOGLE_ISSUER}:name`],
          [],
        ),
      ).toEqual([]);
    });

    it("omits requested keys that don't match any available attribute", () => {
      expect(
        resolveAttributeGroups(
          ["favorite_color", `openid:${GOOGLE_ISSUER}:favorite_color`],
          fullyAvailable,
        ),
      ).toEqual([]);
    });

    it("does not conflate `email` with `verified_email` via suffix matching", () => {
      // `email` only suffix-matches keys ending in `:email`, so the Google
      // `verified_email` entry must not bleed into the `email` group.
      const groups = resolveAttributeGroups(
        ["email"],
        [
          [`openid:${GOOGLE_ISSUER}:verified_email`, bytes("v@g.com"), []],
          [`openid:${GOOGLE_ISSUER}:email`, bytes("e@g.com"), []],
        ],
      );
      expect(groups).toHaveLength(1);
      expect(groups[0].name).toBe("email");
      expect(groups[0].options).toHaveLength(1);
      expect(groups[0].options[0].key).toBe(`openid:${GOOGLE_ISSUER}:email`);
    });
  });

  describe("unscoped requests", () => {
    it("returns one option per available scope and marks `omitScope` true", () => {
      const groups = resolveAttributeGroups(["name"], fullyAvailable);
      expect(groups).toHaveLength(1);
      expect(groups[0].name).toBe("name");
      expect(
        groups[0].options.map((o) => ({
          key: o.key,
          displayValue: o.displayValue,
          rawValue: arrayOf(o.rawValue),
          omitScope: o.omitScope,
        })),
      ).toEqual([
        {
          key: `openid:${GOOGLE_ISSUER}:name`,
          displayValue: "Google Name",
          rawValue: arrayOf(bytes("Google Name")),
          omitScope: true,
        },
        {
          key: `openid:${APPLE_ISSUER}:name`,
          displayValue: "Apple Name",
          rawValue: arrayOf(bytes("Apple Name")),
          omitScope: true,
        },
        {
          key: `openid:${MICROSOFT_ISSUER}:name`,
          displayValue: "Microsoft Name",
          rawValue: arrayOf(bytes("Microsoft Name")),
          omitScope: true,
        },
        {
          key: `sso:${SSO_DOMAIN}:name`,
          displayValue: "SSO Name",
          rawValue: arrayOf(bytes("SSO Name")),
          omitScope: true,
        },
      ]);
    });

    it("collects `email` from every issuer/domain that has it", () => {
      const groups = resolveAttributeGroups(["email"], fullyAvailable);
      expect(groups).toHaveLength(1);
      expect(groups[0].name).toBe("email");
      expect(groups[0].options.map((o) => o.key)).toEqual([
        `openid:${GOOGLE_ISSUER}:email`,
        `openid:${APPLE_ISSUER}:email`,
        `openid:${MICROSOFT_ISSUER}:email`,
        `sso:${SSO_DOMAIN}:email`,
      ]);
    });

    it("collects `verified_email` only from openid scopes", () => {
      const groups = resolveAttributeGroups(["verified_email"], fullyAvailable);
      expect(groups).toHaveLength(1);
      expect(groups[0].name).toBe("verified_email");
      expect(groups[0].options.map((o) => o.key)).toEqual([
        `openid:${GOOGLE_ISSUER}:verified_email`,
        `openid:${APPLE_ISSUER}:verified_email`,
        `openid:${MICROSOFT_ISSUER}:verified_email`,
      ]);
    });

    it("yields a single-option group when only one scope is available", () => {
      const groups = resolveAttributeGroups(
        ["name"],
        [[`openid:${GOOGLE_ISSUER}:name`, bytes("Google Name"), []]],
      );
      expect(groups).toHaveLength(1);
      expect(groups[0].options).toHaveLength(1);
      expect(groups[0].options[0].omitScope).toBe(true);
    });
  });

  describe("scoped requests", () => {
    it.each([
      [`openid:${GOOGLE_ISSUER}:name`, "Google Name"],
      [`openid:${GOOGLE_ISSUER}:email`, "user@google.com"],
      [`openid:${GOOGLE_ISSUER}:verified_email`, "user@google.com"],
      [`openid:${APPLE_ISSUER}:name`, "Apple Name"],
      [`openid:${APPLE_ISSUER}:email`, "user@apple.com"],
      [`openid:${APPLE_ISSUER}:verified_email`, "user@apple.com"],
      [`openid:${MICROSOFT_ISSUER}:name`, "Microsoft Name"],
      [`openid:${MICROSOFT_ISSUER}:email`, "user@microsoft.com"],
      [`openid:${MICROSOFT_ISSUER}:verified_email`, "user@microsoft.com"],
      [`sso:${SSO_DOMAIN}:name`, "SSO Name"],
      [`sso:${SSO_DOMAIN}:email`, "user@dfinity.org"],
    ])(
      "exact-matches %s and marks `omitScope` false",
      (requestedKey, displayValue) => {
        const groups = resolveAttributeGroups([requestedKey], fullyAvailable);
        expect(groups).toHaveLength(1);
        expect(groups[0].name).toBe(
          requestedKey.slice(requestedKey.lastIndexOf(":") + 1),
        );
        expect(groups[0].options).toHaveLength(1);
        const [option] = groups[0].options;
        expect(option.key).toBe(requestedKey);
        expect(option.displayValue).toBe(displayValue);
        expect(arrayOf(option.rawValue)).toEqual(arrayOf(bytes(displayValue)));
        expect(option.omitScope).toBe(false);
      },
    );

    it("omits the group when the requested scope isn't in the anchor", () => {
      // Anchor only has Google-scoped keys, request a different issuer.
      const available: Available = [
        [`openid:${GOOGLE_ISSUER}:email`, bytes("user@google.com"), []],
      ];
      expect(
        resolveAttributeGroups([`openid:${APPLE_ISSUER}:email`], available),
      ).toEqual([]);
    });
  });

  describe("combinations", () => {
    it("returns one group per matched key, in request order", () => {
      const groups = resolveAttributeGroups(
        [
          "name",
          "email",
          `openid:${GOOGLE_ISSUER}:verified_email`,
          `sso:${SSO_DOMAIN}:name`,
        ],
        fullyAvailable,
      );
      expect(groups.map((g) => g.name)).toEqual([
        "name",
        "email",
        "verified_email",
        "name",
      ]);
      expect(
        groups.map((g) => ({
          options: g.options.length,
          omitScope: g.options.every((o) => o.omitScope),
        })),
      ).toEqual([
        { options: 4, omitScope: true },
        { options: 4, omitScope: true },
        { options: 1, omitScope: false },
        { options: 1, omitScope: false },
      ]);
    });

    it("requesting an unscoped key alongside its scoped form yields two distinct groups", () => {
      // No deduplication — the consent UI is responsible for handling
      // multiple groups with the same name.
      const groups = resolveAttributeGroups(
        [`openid:${GOOGLE_ISSUER}:name`, "name"],
        fullyAvailable,
      );
      expect(groups).toHaveLength(2);
      expect(groups[0]).toMatchObject({
        name: "name",
        options: [{ key: `openid:${GOOGLE_ISSUER}:name`, omitScope: false }],
      });
      expect(groups[1].name).toBe("name");
      expect(groups[1].options.every((o) => o.omitScope)).toBe(true);
      expect(groups[1].options).toHaveLength(4);
    });

    it("handles every documented attribute in one request", () => {
      const requestedKeys = [
        "name",
        "email",
        "verified_email",
        `openid:${GOOGLE_ISSUER}:name`,
        `openid:${GOOGLE_ISSUER}:email`,
        `openid:${GOOGLE_ISSUER}:verified_email`,
        `openid:${APPLE_ISSUER}:name`,
        `openid:${APPLE_ISSUER}:email`,
        `openid:${APPLE_ISSUER}:verified_email`,
        `openid:${MICROSOFT_ISSUER}:name`,
        `openid:${MICROSOFT_ISSUER}:email`,
        `openid:${MICROSOFT_ISSUER}:verified_email`,
        `sso:${SSO_DOMAIN}:name`,
        `sso:${SSO_DOMAIN}:email`,
      ];
      const groups = resolveAttributeGroups(requestedKeys, fullyAvailable);
      // Every requested key resolves: 3 unscoped + 11 scoped = 14 groups.
      expect(groups).toHaveLength(requestedKeys.length);
      // Unscoped requests fan out across all scopes; scoped requests stay
      // single-option.
      expect(groups.slice(0, 3).map((g) => g.options.length)).toEqual([
        4, 4, 3,
      ]);
      expect(groups.slice(3).every((g) => g.options.length === 1)).toBe(true);
      expect(
        groups.slice(0, 3).every((g) => g.options.every((o) => o.omitScope)),
      ).toBe(true);
      expect(
        groups.slice(3).every((g) => g.options.every((o) => !o.omitScope)),
      ).toBe(true);
    });

    it("reads the scoped earlier choice for a scoped request and the unscoped one for a bare request", () => {
      const available: Available = [
        [
          `openid:${GOOGLE_ISSUER}:email`,
          bytes("user@google.com"),
          [
            {
              previous_choice: [{ Declined: null }],
              previous_choice_unscoped: [{ Shared: null }],
            },
          ],
        ],
      ];

      const scopedGroups = resolveAttributeGroups(
        [`openid:${GOOGLE_ISSUER}:email`],
        available,
      );
      const bareGroups = resolveAttributeGroups(["email"], available);

      expect(scopedGroups[0].options).toEqual([
        expect.objectContaining({
          key: `openid:${GOOGLE_ISSUER}:email`,
          omitScope: false,
          previousChoice: { Declined: null },
        }),
      ]);
      expect(bareGroups[0].options).toEqual([
        expect.objectContaining({
          key: `openid:${GOOGLE_ISSUER}:email`,
          omitScope: true,
          previousChoice: { Shared: null },
        }),
      ]);
    });

    it("only emits available scopes when the anchor has a partial set", () => {
      // Anchor linked to Google + SSO only; ask for something every provider
      // could satisfy.
      const partial: Available = [
        [`openid:${GOOGLE_ISSUER}:name`, bytes("Google Name"), []],
        [`sso:${SSO_DOMAIN}:name`, bytes("SSO Name"), []],
      ];
      const groups = resolveAttributeGroups(["name"], partial);
      expect(groups).toHaveLength(1);
      expect(groups[0].options.map((o) => o.key)).toEqual([
        `openid:${GOOGLE_ISSUER}:name`,
        `sso:${SSO_DOMAIN}:name`,
      ]);
    });
  });

  describe("regression scenarios", () => {
    it("keeps unscoped fan-out and exact match distinguishable when both resolve to a single Google option", () => {
      // Consent UI showed two identical-looking rows (same value, no
      // scope label) when the anchor was linked to only one provider:
      // unscoped `name` fanned out to a single Google option AND the
      // scoped `openid:google:name` request also produced one option.
      // The function must keep them distinguishable via `omitScope` so
      // the UI can render the exact request as scoped.
      const googleOnly: Available = [
        [`openid:${GOOGLE_ISSUER}:name`, bytes("Arshavir Ter-Gabrielyan"), []],
        [`openid:${GOOGLE_ISSUER}:email`, bytes("a@dfinity.org"), []],
      ];
      const groups = resolveAttributeGroups(
        [
          "name",
          "email",
          `openid:${GOOGLE_ISSUER}:name`,
          `openid:${GOOGLE_ISSUER}:email`,
        ],
        googleOnly,
      );
      expect(groups).toHaveLength(4);
      expect(
        groups.map((g) => ({
          name: g.name,
          omitScope: g.options[0].omitScope,
          key: g.options[0].key,
        })),
      ).toEqual([
        { name: "name", omitScope: true, key: `openid:${GOOGLE_ISSUER}:name` },
        {
          name: "email",
          omitScope: true,
          key: `openid:${GOOGLE_ISSUER}:email`,
        },
        { name: "name", omitScope: false, key: `openid:${GOOGLE_ISSUER}:name` },
        {
          name: "email",
          omitScope: false,
          key: `openid:${GOOGLE_ISSUER}:email`,
        },
      ]);
    });

    it("expected-2-scoped-1-unscoped: an unscoped request alongside two scoped requests yields three groups, not three fan-outs", () => {
      // Consent UI showed all rows looking unscoped when the user
      // requested `name` plus two specific scoped names. The two scoped
      // requests must surface as their own single-option groups with
      // `omitScope: false`; the unscoped one fans out across all scopes
      // with `omitScope: true`.
      const groups = resolveAttributeGroups(
        ["name", `openid:${GOOGLE_ISSUER}:name`, `openid:${APPLE_ISSUER}:name`],
        fullyAvailable,
      );
      expect(groups).toHaveLength(3);
      // Unscoped fan-out — multiple options, all omitScope: true.
      expect(groups[0].options.length).toBeGreaterThan(1);
      expect(groups[0].options.every((o) => o.omitScope)).toBe(true);
      // Two scoped exact matches — one option each, omitScope: false.
      expect(groups[1].options).toEqual([
        expect.objectContaining({
          key: `openid:${GOOGLE_ISSUER}:name`,
          omitScope: false,
        }),
      ]);
      expect(groups[2].options).toEqual([
        expect.objectContaining({
          key: `openid:${APPLE_ISSUER}:name`,
          omitScope: false,
        }),
      ]);
    });

    it("every option carries the full scoped key so the UI can derive a scope label", () => {
      // Consent UI dropped scope labels on some rows. Independent of
      // `omitScope`, every option's `key` must be the full
      // `<scope>:<name>` form so `extractScope` returns a non-empty
      // value for label rendering.
      const requestedKeys = [
        "name",
        "email",
        "verified_email",
        `openid:${GOOGLE_ISSUER}:name`,
        `openid:${APPLE_ISSUER}:email`,
        `openid:${MICROSOFT_ISSUER}:verified_email`,
        `sso:${SSO_DOMAIN}:name`,
        `sso:${SSO_DOMAIN}:email`,
      ];
      const groups = resolveAttributeGroups(requestedKeys, fullyAvailable);
      const allOptions = groups.flatMap((g) => g.options);
      expect(allOptions.length).toBeGreaterThan(0);
      for (const option of allOptions) {
        expect(option.key).toMatch(/^(openid|sso):/);
        // At least two colons (scope-prefix + name separator) so the
        // last-colon split actually carves out a scope.
        expect(option.key.split(":").length).toBeGreaterThanOrEqual(3);
      }
    });
  });

  describe("value decoding", () => {
    it("decodes UTF-8 bytes into `displayValue` and preserves the raw bytes", () => {
      const utf8 = bytes("Zürich naïve résumé");
      const groups = resolveAttributeGroups(
        [`openid:${GOOGLE_ISSUER}:name`],
        [[`openid:${GOOGLE_ISSUER}:name`, utf8, []]],
      );
      expect(groups[0].options[0].displayValue).toBe("Zürich naïve résumé");
      expect(arrayOf(groups[0].options[0].rawValue)).toEqual(arrayOf(utf8));
    });

    it("accepts `number[]` raw values (the Candid wire shape) as well as Uint8Array", () => {
      const utf8 = bytes("plain");
      const groups = resolveAttributeGroups(
        [`openid:${GOOGLE_ISSUER}:name`],
        [[`openid:${GOOGLE_ISSUER}:name`, Array.from(utf8), []]],
      );
      expect(groups[0].options[0].displayValue).toBe("plain");
      expect(arrayOf(groups[0].options[0].rawValue)).toEqual(arrayOf(utf8));
    });
  });
});

describe("isKnownAttributeKey", () => {
  it.each([
    "email",
    "name",
    "verified_email",
    `openid:${GOOGLE_ISSUER}:email`,
    `sso:${SSO_DOMAIN}:name`,
    "openid:http://localhost:11105:email",
    "sso:localhost:11107:email",
    `openid:https://${"a".repeat(1016)}:email`,
    `sso:${"a".repeat(253)}:email`,
  ])("knows %s", (key) => {
    expect(isKnownAttributeKey(key)).toBe(true);
  });

  it.each([
    "phone",
    `openid:${GOOGLE_ISSUER}:phone`,
    "custom:email",
    "openid:email",
    ":email",
    "openid::email",
    "openid:accounts.google.com:email",
    "openid:http://accounts.google.com:email",
    `openid:${GOOGLE_ISSUER}?tenant=a:email`,
    `openid:${GOOGLE_ISSUER}#a:email`,
    `openid:https://${"a".repeat(1017)}:email`,
    "sso::email",
    "sso:dfinity org:email",
    `sso:${"a".repeat(254)}:email`,
    `sso:${"é".repeat(127)}:email`,
  ])("does not know %s", (key) => {
    expect(isKnownAttributeKey(key)).toBe(false);
  });
});

describe("the derivation origin of a consent request", () => {
  const actor = {
    prepare_icrc3_attributes: vi.fn(() =>
      Promise.resolve({ Err: { ConsentRequired: null } }),
    ),
    list_available_attributes: vi.fn(() => Promise.resolve({ Ok: [] })),
    identity_info: vi.fn(() => Promise.reject(new Error("unavailable"))),
  };

  /** Handles a request for an email from an app that derives from another origin, and
   *  returns the errors it reported. */
  const requestEmail = async (): Promise<string[]> => {
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber: BigInt(10_000),
      actor,
    });
    authorizationStore.setFlow({ type: "regular" });
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    const channel = { origin: "https://app.example", send: vi.fn() };
    const errors: string[] = [];

    await handleIcrc3ConsentAttributes(channel as unknown as Channel, (error) =>
      errors.push(error),
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii-icrc3-attributes",
      params: {
        keys: ["email"],
        nonce: btoa("n".repeat(32)),
        icrc95DerivationOrigin: "https://main.example",
      },
    });
    return errors;
  };

  beforeEach(() => vi.clearAllMocks());

  it("is validated once when the earlier choices can't answer the request", async () => {
    await requestEmail();

    expect(actor.prepare_icrc3_attributes).toHaveBeenCalledOnce();
    expect(actor.list_available_attributes).toHaveBeenCalledOnce();
    expect(validateDerivationOrigin).toHaveBeenCalledExactlyOnceWith({
      requestOrigin: "https://app.example",
      derivationOrigin: "https://main.example",
    });
  });

  it("reaches no canister call when it is invalid", async () => {
    vi.mocked(validateDerivationOrigin).mockResolvedValueOnce({
      result: "invalid",
      message: "not listed",
    });

    const errors = await requestEmail();

    expect(errors).toEqual(["unverified-origin"]);
    expect(actor.prepare_icrc3_attributes).not.toHaveBeenCalled();
    expect(actor.list_available_attributes).not.toHaveBeenCalled();
    expect(actor.identity_info).not.toHaveBeenCalled();
  });
});

describe("ssoDomainsOf", () => {
  const group = (...keys: string[]) => ({
    name: "email",
    options: keys.map((key) => ({
      key,
      displayValue: key,
      rawValue: new Uint8Array(),
      omitScope: false,
      previousChoice: undefined,
    })),
  });

  it("finds nothing in groups with no sso scope", () => {
    expect(
      ssoDomainsOf([
        group("email", "openid:https://accounts.google.com:email"),
      ]),
    ).toEqual([]);
  });

  it("names each sso domain once", () => {
    expect(
      ssoDomainsOf([
        group("sso:acme.example:email", "sso:acme.example:name"),
        group("sso:other.example:email"),
      ]),
    ).toEqual(["acme.example", "other.example"]);
  });

  /** The domain is everything after the `sso:` prefix, so a scope naming a host with
   *  its own colon still resolves to one domain rather than being cut at it. */
  it("keeps a domain that carries a port", () => {
    expect(ssoDomainsOf([group("sso:acme.example:8443:email")])).toEqual([
      "acme.example:8443",
    ]);
  });
});

describe("discoverSsoNames", () => {
  const group = (...keys: string[]) => ({
    name: "email",
    options: keys.map((key) => ({
      key,
      displayValue: key,
      rawValue: new Uint8Array(),
      omitScope: false,
      previousChoice: undefined,
    })),
  });

  beforeEach(() => vi.clearAllMocks());

  it("discovers nothing where no group carries an sso scope", async () => {
    await expect(discoverSsoNames([group("email")])).resolves.toEqual({});
    expect(discoverSsoConfig).not.toHaveBeenCalled();
  });

  it("names each domain by what it published", async () => {
    vi.mocked(discoverSsoConfig).mockImplementation((domain: string) =>
      Promise.resolve({ name: `The ${domain} company` } as never),
    );
    await expect(
      discoverSsoNames([group("sso:acme.example:email")]),
    ).resolves.toEqual({ "acme.example": "The acme.example company" });
  });

  /** The row falls back to the bare domain, so a domain that cannot be discovered is
   *  left out rather than failing the context the screen is chosen from. */
  it("leaves out a domain it could not discover", async () => {
    vi.mocked(discoverSsoConfig).mockRejectedValue(new Error("no such domain"));
    await expect(
      discoverSsoNames([group("sso:acme.example:email")]),
    ).resolves.toEqual({});
  });

  it("leaves out a domain that published no name", async () => {
    vi.mocked(discoverSsoConfig).mockResolvedValue({ name: "" } as never);
    await expect(
      discoverSsoNames([group("sso:acme.example:email")]),
    ).resolves.toEqual({});
  });
});

describe("handleIcrc3ConsentAttributes", () => {
  it("reads the identity info while the account is still being looked up", async () => {
    const actor = {
      identity_info: vi.fn(() => new Promise(() => {})),
      list_available_attributes: vi.fn(() => new Promise(() => {})),
    };
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber: BigInt(10_000),
      actor,
    });
    let failAccountLookup: (error: Error) => void = () => {};
    const accountNumberPromise = new Promise<bigint | undefined>(
      (_, reject) => (failAccountLookup = reject),
    );
    authorizationStore.setFlow({ type: "regular" });
    const shouldShareAsBefore = false;
    authorizationStore.authorize(
      accountNumberPromise,
      "full-access",
      undefined,
      shouldShareAsBefore,
    );
    const channel = { origin: "https://app.example", send: vi.fn() };
    const onError = vi.fn();

    const handled = handleIcrc3ConsentAttributes(
      channel as unknown as Channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii-icrc3-attributes",
      params: { keys: ["email"], nonce: btoa("n".repeat(32)) },
    });

    await vi.waitFor(() =>
      expect(actor.identity_info).toHaveBeenCalledWith(BigInt(10_000)),
    );
    expect(actor.list_available_attributes).not.toHaveBeenCalled();

    failAccountLookup(new Error("no account"));
    await handled;
    expect(onError).toHaveBeenCalledExactlyOnceWith("attributes-failed");
  });

  it("fails rather than asks when the signature of the earlier choices can't be read", async () => {
    vi.useFakeTimers();
    onTestFinished(() => {
      vi.useRealTimers();
    });
    const actor = {
      prepare_icrc3_attributes: vi.fn(() =>
        Promise.resolve({ Ok: { message: bytes("message") } }),
      ),
      get_icrc3_attributes: vi.fn(() =>
        Promise.resolve({ Err: { ValidationError: { problems: [] } } }),
      ),
      list_available_attributes: vi.fn(() => Promise.resolve({ Ok: [] })),
      identity_info: vi.fn(() => new Promise(() => {})),
    };
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber: BigInt(10_000),
      actor,
    });
    authorizationStore.setFlow({ type: "regular" });
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    const channel = { origin: "https://app.example", send: vi.fn() };
    const onError = vi.fn();

    void handleIcrc3ConsentAttributes(
      channel as unknown as Channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii-icrc3-attributes",
      params: { keys: ["email"], nonce: btoa("n".repeat(32)) },
    });
    await vi.runAllTimersAsync();

    expect(actor.get_icrc3_attributes).toHaveBeenCalled();
    expect(onError).toHaveBeenCalledExactlyOnceWith("attributes-failed");
    expect(actor.list_available_attributes).not.toHaveBeenCalled();
    expect(channel.send).not.toHaveBeenCalled();
  });
});

describe("silent ii-icrc3-attributes requests", () => {
  /** The email address a 1-click sign-in with Google shares by itself. */
  const GOOGLE_EMAIL_KEY = `openid:${GOOGLE_ISSUER}:email`;
  /** What the app gets when the user would have to be asked. */
  const INTERACTION_REQUIRED_RESPONSE = {
    jsonrpc: "2.0",
    id: "details",
    error: { code: 3002, message: "Interaction required" },
  };

  /** Hands a request with `params` to the consent handler on a page opened with
   *  `prompt=none`, with stores of its own. `consentContexts` and `screenClaims` list
   *  every value their stores held, starting with the one before the request. */
  const requestSilently = async ({
    params,
    isOneClickSignIn,
  }: {
    params: Record<string, unknown>;
    isOneClickSignIn: boolean;
  }) => {
    vi.resetModules();
    const { authenticationStore } =
      await import("$lib/stores/authentication.store");
    const { authorizationPromptStore, authorizationStore } =
      await import("$lib/stores/authorization.store");
    const { attributeConsentStore } =
      await import("$lib/stores/attributeConsent.store");
    const { pendingScreenStore } =
      await import("$lib/stores/pendingScreen.store");
    const { handleIcrc3ConsentAttributes } = await import("./attributes");
    authorizationPromptStore.set({ prompt: "none", isOneClickSignIn });
    const consentContexts: unknown[] = [];
    attributeConsentStore.subscribe((context) => consentContexts.push(context));
    const screenClaims: boolean[] = [];
    pendingScreenStore.subscribe((isClaimed) => screenClaims.push(isClaimed));
    const responses: JsonResponse[] = [];
    const errors: string[] = [];
    const channel: Channel = {
      origin: "https://app.example.com",
      closed: false,
      resumeToken: "resume-token",
      addEventListener: () => () => {},
      send: (response) => {
        responses.push(response);
        return Promise.resolve();
      },
      close: () => Promise.resolve(),
    };
    const handling = handleIcrc3ConsentAttributes(channel, (error) =>
      errors.push(error),
    )({
      jsonrpc: "2.0",
      id: "details",
      method: "ii-icrc3-attributes",
      params: { nonce: btoa("nonce"), ...params },
    });
    return {
      authorizationStore,
      handling,
      responses,
      errors,
      consentContexts,
      screenClaims,
      /** Signs in with 1-click as an identity whose canister calls go to `actor`. */
      signInWithOneClick: (actor: Record<string, unknown>) => {
        const authenticated = {
          identityNumber: BigInt(10_000),
          identity: new AnonymousIdentity(),
          authMethod: { passkey: { credentialId: new Uint8Array() } },
          actor,
        };
        void authenticationStore.set(authenticated);
        authorizationStore.setFlow({
          type: "1-click-openid",
          issuer: GOOGLE_ISSUER,
        });
        authorizationStore.authorize(Promise.resolve(undefined), "full-access");
      },
    };
  };

  it("are refused at once, without a screen", async () => {
    const { handling, responses, errors, consentContexts, screenClaims } =
      await requestSilently({
        params: { keys: [GOOGLE_EMAIL_KEY] },
        isOneClickSignIn: false,
      });

    await handling;

    expect(responses).toEqual([INTERACTION_REQUIRED_RESPONSE]);
    expect(errors).toEqual([]);
    expect(consentContexts).toEqual([undefined]);
    expect(screenClaims).toEqual([false]);
  });

  it("are told apart from malformed ones, which show no error either", async () => {
    const { handling, responses, errors } = await requestSilently({
      params: { keys: "email" },
      isOneClickSignIn: false,
    });

    await handling;

    expect(responses).toMatchObject([
      { id: "details", error: { code: -32602 } },
    ]);
    expect(errors).toEqual([]);
  });

  it("are refused when a 1-click sign-in falls back to the regular sign-in screens", async () => {
    const {
      authorizationStore,
      handling,
      responses,
      errors,
      consentContexts,
      screenClaims,
    } = await requestSilently({
      params: { keys: ["name"] },
      isOneClickSignIn: true,
    });

    authorizationStore.setFlow({ type: "regular" });
    await handling;

    expect(responses).toEqual([INTERACTION_REQUIRED_RESPONSE]);
    expect(errors).toEqual([]);
    expect(consentContexts).toEqual([undefined]);
    expect(screenClaims).toEqual([false]);
  });

  it("are left to the 1-click handler for the details it shares by itself", async () => {
    const { authorizationStore, handling, responses } = await requestSilently({
      params: { keys: [GOOGLE_EMAIL_KEY] },
      isOneClickSignIn: true,
    });

    authorizationStore.setFlow({
      type: "1-click-openid",
      issuer: GOOGLE_ISSUER,
    });
    await handling;

    expect(responses).toEqual([]);
  });

  /** The canister calls of an identity that holds `availableAttributes`:
   *  `prepareResult` is what `prepare_icrc3_attributes` returns. */
  const createActor = (
    availableAttributes: ListAvailableAttributesResponse,
    prepareResult: Record<string, unknown>,
  ) => ({
    list_available_attributes: vi.fn(() =>
      Promise.resolve({ Ok: availableAttributes }),
    ),
    prepare_icrc3_attributes: vi.fn(() => Promise.resolve(prepareResult)),
    get_icrc3_attributes: () =>
      Promise.resolve({ Ok: { signature: bytes("signature") } }),
  });
  /** What `prepare_icrc3_attributes` returns when it certifies the details. */
  const CERTIFIED_RESULT = { Ok: { message: bytes("message") } };
  /** What `prepare_icrc3_attributes` returns when the user has to choose again. */
  const CONSENT_REQUIRED_RESULT = { Err: { ConsentRequired: null } };
  /** What the app gets for a message and signature from `createActor`. */
  const ANSWERED_RESPONSE = {
    jsonrpc: "2.0",
    id: "details",
    result: { data: btoa("message"), signature: btoa("signature") },
  };
  /** The key the identity's name from Google is listed under. */
  const NAME_KEY = `openid:${GOOGLE_ISSUER}:name`;
  /** An email address from another provider than the 1-click sign-in uses. */
  const OTHER_EMAIL_KEY = "openid:https://other.example.com:email";

  it.each([
    {
      name: "shared before",
      keys: ["name"],
      availableAttributes: [
        [
          NAME_KEY,
          bytes("Alice"),
          [
            {
              previous_choice: [],
              previous_choice_unscoped: [{ Shared: null }],
            },
          ],
        ],
      ] satisfies ListAvailableAttributesResponse,
    },
    {
      name: "shared before as an email address from any source",
      keys: ["email"],
      availableAttributes: [
        [
          OTHER_EMAIL_KEY,
          bytes("alice@example.com"),
          [
            {
              previous_choice: [],
              previous_choice_unscoped: [{ Shared: null }],
            },
          ],
        ],
      ] satisfies ListAvailableAttributesResponse,
    },
  ])(
    "are answered after a 1-click sign-in for details $name",
    async ({ keys, availableAttributes }) => {
      const {
        signInWithOneClick,
        handling,
        responses,
        errors,
        consentContexts,
        screenClaims,
      } = await requestSilently({ params: { keys }, isOneClickSignIn: true });

      signInWithOneClick(createActor(availableAttributes, CERTIFIED_RESULT));
      await handling;

      expect(responses).toEqual([ANSWERED_RESPONSE]);
      expect(errors).toEqual([]);
      expect(consentContexts).toEqual([undefined]);
      expect(screenClaims).toEqual([false]);
    },
  );

  /** The user declined a detail an app asked for by its source. */
  const DECLINED_SCOPED_CHOICE = {
    previous_choice: [{ Declined: null }],
    previous_choice_unscoped: [],
  } satisfies AttributeMetadata;
  /** The user declined a detail an app asked for from any source. */
  const DECLINED_UNSCOPED_CHOICE = {
    previous_choice: [],
    previous_choice_unscoped: [{ Declined: null }],
  } satisfies AttributeMetadata;

  it.each([
    {
      name: "a detail the identity has",
      keys: [OTHER_EMAIL_KEY],
      actor: createActor(
        [[OTHER_EMAIL_KEY, bytes("alice@example.com"), []]],
        CONSENT_REQUIRED_RESULT,
      ),
    },
    {
      // Also what the canister reports when the user chose about a value that is gone since.
      name: "a detail the identity does not have",
      keys: [OTHER_EMAIL_KEY],
      actor: createActor([], CERTIFIED_RESULT),
    },
    {
      name: "a name the identity has",
      keys: ["name"],
      actor: createActor(
        [[NAME_KEY, bytes("Alice"), []]],
        CONSENT_REQUIRED_RESULT,
      ),
    },
    {
      name: "a name the identity does not have",
      keys: ["name"],
      actor: createActor([], CERTIFIED_RESULT),
    },
    {
      name: "an email address from any source, when the identity has none",
      keys: ["email"],
      actor: createActor([], CONSENT_REQUIRED_RESULT),
    },
    {
      name: "a detail declined before that the identity has",
      keys: [OTHER_EMAIL_KEY],
      actor: createActor(
        [
          [
            OTHER_EMAIL_KEY,
            bytes("alice@example.com"),
            [DECLINED_SCOPED_CHOICE],
          ],
        ],
        CERTIFIED_RESULT,
      ),
    },
    {
      name: "a name declined before that the identity has",
      keys: ["name"],
      actor: createActor(
        [[NAME_KEY, bytes("Alice"), [DECLINED_UNSCOPED_CHOICE]]],
        CERTIFIED_RESULT,
      ),
    },
    {
      name: "an email address from any source declined before, with an email address",
      keys: ["email"],
      actor: createActor(
        [
          [
            OTHER_EMAIL_KEY,
            bytes("alice@example.com"),
            [DECLINED_UNSCOPED_CHOICE],
          ],
        ],
        CERTIFIED_RESULT,
      ),
    },
    {
      name: "a detail declined before beside one shared before",
      keys: ["name", OTHER_EMAIL_KEY],
      actor: createActor(
        [
          [
            NAME_KEY,
            bytes("Alice"),
            [
              {
                previous_choice: [],
                previous_choice_unscoped: [{ Shared: null }],
              },
            ],
          ],
          [
            OTHER_EMAIL_KEY,
            bytes("alice@example.com"),
            [DECLINED_SCOPED_CHOICE],
          ],
        ],
        CERTIFIED_RESULT,
      ),
    },
    {
      name: "a detail that does not exist",
      keys: ["favorite_color"],
      actor: createActor([], CERTIFIED_RESULT),
    },
    {
      name: "a detail that does not exist beside one shared before",
      keys: ["name", "favorite_color"],
      actor: createActor(
        [
          [
            NAME_KEY,
            bytes("Alice"),
            [
              {
                previous_choice: [],
                previous_choice_unscoped: [{ Shared: null }],
              },
            ],
          ],
        ],
        CERTIFIED_RESULT,
      ),
    },
  ])(
    "are refused after a 1-click sign-in for a detail that was not shared before: $name",
    async ({ keys, actor }) => {
      const {
        signInWithOneClick,
        handling,
        responses,
        errors,
        consentContexts,
        screenClaims,
      } = await requestSilently({ params: { keys }, isOneClickSignIn: true });

      signInWithOneClick(actor);
      await handling;

      expect(responses).toEqual([INTERACTION_REQUIRED_RESPONSE]);
      expect(errors).toEqual([]);
      expect(consentContexts).toEqual([undefined]);
      expect(screenClaims).toEqual([false]);
      expect(actor.prepare_icrc3_attributes).not.toHaveBeenCalled();
    },
  );

  it("are refused after a 1-click sign-in when the canister asks for a new choice about a detail shared before", async () => {
    const { signInWithOneClick, handling, responses, errors } =
      await requestSilently({
        params: { keys: [OTHER_EMAIL_KEY] },
        isOneClickSignIn: true,
      });

    const actor = createActor(
      [
        [
          OTHER_EMAIL_KEY,
          bytes("alice@example.com"),
          [
            {
              previous_choice: [{ Shared: null }],
              previous_choice_unscoped: [],
            },
          ],
        ],
      ],
      CONSENT_REQUIRED_RESULT,
    );

    signInWithOneClick(actor);
    await handling;

    expect(actor.prepare_icrc3_attributes).toHaveBeenCalledOnce();
    expect(responses).toEqual([INTERACTION_REQUIRED_RESPONSE]);
    expect(errors).toEqual([]);
  });

  /** What an identity holds whose user shared its name with the app before. */
  const ATTRIBUTES_WITH_SHARED_NAME = [
    [
      NAME_KEY,
      bytes("Alice"),
      [
        {
          previous_choice: [],
          previous_choice_unscoped: [{ Shared: null }],
        },
      ],
    ],
  ] satisfies ListAvailableAttributesResponse;

  it.each([
    {
      name: "the earlier choices",
      failingCall: {
        list_available_attributes: vi.fn(() =>
          Promise.reject(new Error("network failure")),
        ),
      },
    },
    {
      name: "the answer",
      failingCall: {
        prepare_icrc3_attributes: vi.fn(() =>
          Promise.reject(new Error("network failure")),
        ),
      },
    },
    {
      name: "the signature of the answer",
      failingCall: {
        get_icrc3_attributes: vi.fn(() =>
          Promise.resolve({ Err: { ValidationError: { problems: [] } } }),
        ),
      },
    },
  ])(
    "are refused after a 1-click sign-in, without an error screen, when $name can't be read",
    async ({ failingCall }) => {
      const {
        signInWithOneClick,
        handling,
        responses,
        errors,
        consentContexts,
        screenClaims,
      } = await requestSilently({
        params: { keys: ["name"] },
        isOneClickSignIn: true,
      });
      vi.useFakeTimers();
      onTestFinished(() => {
        vi.useRealTimers();
      });

      signInWithOneClick({
        ...createActor(ATTRIBUTES_WITH_SHARED_NAME, CERTIFIED_RESULT),
        ...failingCall,
      });
      await vi.runAllTimersAsync();
      await handling;

      for (const call of Object.values(failingCall)) {
        expect(call).toHaveBeenCalled();
      }
      expect(responses).toEqual([INTERACTION_REQUIRED_RESPONSE]);
      expect(errors).toEqual([]);
      expect(consentContexts).toEqual([undefined]);
      expect(screenClaims).toEqual([false]);
    },
  );
});
