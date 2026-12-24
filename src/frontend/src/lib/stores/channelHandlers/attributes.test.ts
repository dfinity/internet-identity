import {
  discoverSsoNames,
  handleIcrc3ConsentAttributes,
  handleIcrc3OneClickOpenIdAttributes,
  handleIcrc3OneClickSsoAttributes,
  isKnownAttributeKey,
  resolveAttributeGroups,
  ssoDomainsOf,
} from "./attributes";
import { discoverSsoConfig } from "$lib/utils/ssoDiscovery";
import type {
  ListAvailableAttributesResponse,
  PrepareIcrc3AttributeRequest,
} from "$lib/generated/internet_identity_types";
import {
  attributeConsentResolvedStore,
  attributeConsentStore,
} from "$lib/stores/attributeConsent.store";
import { authenticationStore } from "$lib/stores/authentication.store";
import {
  type AuthorizationFlow,
  authorizationStore,
} from "$lib/stores/authorization.store";
import { authorizedIdentityStore } from "$lib/stores/authorizedIdentity.store";
import { receiveSignIn } from "$lib/stores/signInQuestions.store";
import { waitForStore } from "$lib/utils/utils";
import { AnonymousIdentity } from "@icp-sdk/core/agent";
import { Principal } from "@icp-sdk/core/principal";
import type { Channel } from "$lib/utils/transport/utils";
import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { get, type Writable } from "svelte/store";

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
    authorizationStore.setRequestOrigin("https://main.example");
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

  it.each([
    { openFor: "2 minutes", openForMillis: 2 * 60_000, numCertified: 1 },
    { openFor: "longer", openForMillis: 2 * 60_000 + 1, numCertified: 2 },
  ])(
    "certifies the earlier choices $numCertified times where another question is open for $openFor",
    async ({ openForMillis, numCertified }) => {
      vi.useFakeTimers({ toFake: ["Date"] });
      onTestFinished(() => {
        vi.useRealTimers();
      });
      const actor = {
        prepare_icrc3_attributes: vi.fn(() =>
          Promise.resolve({
            Ok: {
              message: bytes(
                `message ${actor.prepare_icrc3_attributes.mock.calls.length}`,
              ),
            },
          }),
        ),
        get_icrc3_attributes: vi.fn(() =>
          Promise.resolve({ Ok: { signature: bytes("signature") } }),
        ),
      };
      const identity = new AnonymousIdentity();
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber: BigInt(10_000),
        identity,
        actor,
      });
      authorizationStore.setFlow({ type: "regular" });
      const signIn = receiveSignIn();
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
      authorizationStore.authorize(Promise.resolve(undefined), "full-access");
      const { authorized } = await waitForStore(authorizedIdentityStore);
      await signIn.waitForAnswers(authorized);

      vi.setSystemTime(Date.now() + openForMillis);
      await signIn.waitForSettledAnswers(authorized);
      signIn.markSent();
      await handled;

      expect(onError).not.toHaveBeenCalled();
      expect(actor.prepare_icrc3_attributes).toHaveBeenCalledTimes(
        numCertified,
      );
      expect(channel.send).toHaveBeenCalledExactlyOnceWith({
        jsonrpc: "2.0",
        id: 1,
        result: {
          data: btoa(`message ${numCertified}`),
          signature: btoa("signature"),
        },
      });
    },
  );

  it("leaves out what the user declines on an earlier question that is answered but not signed yet", async () => {
    let isEmailDeclined = false;
    const actor = {
      prepare_icrc3_attributes: ({
        attributes,
        declined_attributes: [declinedKeys = []],
      }: PrepareIcrc3AttributeRequest) => {
        if (attributes.some(({ key }) => key === "name")) {
          return Promise.resolve({ Err: { ConsentRequired: null } });
        }
        isEmailDeclined ||= declinedKeys.includes("email");
        return Promise.resolve({
          Ok: {
            message: bytes(isEmailDeclined ? "without email" : "with email"),
          },
        });
      },
      get_icrc3_attributes: () =>
        Promise.resolve({ Ok: { signature: bytes("signature") } }),
      list_available_attributes: () => Promise.resolve({ Ok: fullyAvailable }),
      identity_info: () =>
        Promise.resolve({
          Ok: {
            email_recovery: [],
            verified_emails: [],
            openid_credentials: [],
          },
        }),
    };
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber: BigInt(10_000),
      identity: new AnonymousIdentity(),
      actor,
    });
    authorizationStore.setFlow({ type: "regular" });
    const signIn = receiveSignIn();
    const channel = { origin: "https://app.example", send: vi.fn() };
    const onError = vi.fn();
    const handled = [["name", "email"], ["email"]].map((keys, index) =>
      handleIcrc3ConsentAttributes(
        channel as unknown as Channel,
        onError,
      )({
        jsonrpc: "2.0",
        id: index + 1,
        method: "ii-icrc3-attributes",
        params: { keys, nonce: btoa("n".repeat(32)) },
      }),
    );
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    const { authorized } = await waitForStore(authorizedIdentityStore);
    await vi.waitFor(() =>
      expect(get(attributeConsentResolvedStore)).toBe(true),
    );
    attributeConsentStore.setConsent({ attributes: [], offeredAttributes: [] });
    await signIn.waitForAnswers(authorized);
    await signIn.waitForSettledAnswers(authorized);
    signIn.markSent();
    await Promise.all(handled);

    expect(onError).not.toHaveBeenCalled();
    expect(channel.send).toHaveBeenCalledTimes(2);
    expect(channel.send).toHaveBeenCalledWith({
      jsonrpc: "2.0",
      id: 2,
      result: { data: btoa("without email"), signature: btoa("signature") },
    });
  });

  const oneClickSignIn = {
    name: "a 1-click sign-in",
    handleRequest: handleIcrc3OneClickOpenIdAttributes,
    flow: { type: "1-click-openid", issuer: GOOGLE_ISSUER },
  } as const;
  const consentScreen = {
    name: "the consent screen",
    handleRequest: handleIcrc3ConsentAttributes,
    flow: { type: "regular" },
  } as const;
  const signedCase = {
    outcome: "is signed",
    response: { Ok: { message: bytes("earlier") } },
  };
  const failedCase = {
    outcome: "fails to be signed",
    response: { Err: { AuthorizationError: Principal.anonymous() } },
  };
  it.each([
    { ...oneClickSignIn, ...signedCase },
    { ...oneClickSignIn, ...failedCase },
    { ...consentScreen, ...signedCase },
    { ...consentScreen, ...failedCase },
  ])(
    "asks the identity switched to at once where what $name shares $outcome after the switch",
    async ({ handleRequest, flow, response }) => {
      const signInAs = async (
        identityNumber: bigint,
        accountNumber: bigint,
        prepare: () => Promise<unknown>,
        shouldShareAsBefore: boolean,
      ) => {
        const actor = {
          prepare_icrc3_attributes: vi.fn(prepare),
          get_icrc3_attributes: () =>
            Promise.resolve({ Ok: { signature: bytes("signature") } }),
          list_available_attributes: () =>
            Promise.resolve({ Ok: fullyAvailable }),
          identity_info: () =>
            Promise.resolve({
              Ok: {
                email_recovery: [],
                verified_emails: [],
                openid_credentials: [],
              },
            }),
        };
        (authenticationStore as unknown as Writable<unknown>).set({
          identityNumber,
          identity: new AnonymousIdentity(),
          actor,
        });
        authorizationStore.authorize(
          Promise.resolve(accountNumber),
          "full-access",
          undefined,
          shouldShareAsBefore,
        );
        const { authorized } = await waitForStore(authorizedIdentityStore);
        return { actor, authorized };
      };
      let finishSigning: () => void = () => {};
      const signingResult = new Promise<unknown>((resolve) => {
        finishSigning = () => resolve(response);
      });
      const earlierSignIn = await signInAs(
        BigInt(10_000),
        BigInt(7),
        () => signingResult,
        false,
      );
      authorizationStore.setFlow(flow);
      const signIn = receiveSignIn();
      const channel = { origin: "https://app.example", send: vi.fn() };
      const onError = vi.fn();
      const handled = handleRequest(
        channel as unknown as Channel,
        onError,
      )({
        jsonrpc: "2.0",
        id: 1,
        method: "ii-icrc3-attributes",
        params: {
          keys: [`openid:${GOOGLE_ISSUER}:email`],
          nonce: btoa("n".repeat(32)),
        },
      });

      void signIn.waitForSettledAnswers(earlierSignIn.authorized);
      await vi.waitFor(() => {
        attributeConsentStore.setConsent({
          attributes: [],
          offeredAttributes: [],
        });
        expect(earlierSignIn.actor.prepare_icrc3_attributes).toHaveBeenCalled();
      });
      const latestSignIn = await signInAs(
        BigInt(10_001),
        BigInt(8),
        () => Promise.resolve({ Ok: { message: bytes("latest") } }),
        true,
      );
      await signIn.waitForSettledAnswers(latestSignIn.authorized);
      expect(channel.send).not.toHaveBeenCalled();
      finishSigning();
      signIn.markSent();
      await handled;

      expect(onError).not.toHaveBeenCalled();
      expect(channel.send).toHaveBeenCalledExactlyOnceWith({
        jsonrpc: "2.0",
        id: 1,
        result: { data: btoa("latest"), signature: btoa("signature") },
      });
      expect(
        [earlierSignIn, latestSignIn].map(
          ({ actor }) => actor.prepare_icrc3_attributes.mock.calls,
        ),
      ).toEqual(
        [BigInt(7), BigInt(8)].map((accountNumber) => [
          [expect.objectContaining({ account_number: [accountNumber] })],
        ]),
      );
    },
  );

  describe("at a 1-click sign-in, for details that sign-in shares by itself next to others", () => {
    const GOOGLE_EMAIL_KEY = `openid:${GOOGLE_ISSUER}:email`;
    const APPLE_EMAIL_KEY = `openid:${APPLE_ISSUER}:email`;
    const SSO_EMAIL_KEY = `sso:${SSO_DOMAIN}:email`;
    const oneClickOpenId = {
      type: "1-click-openid",
      issuer: GOOGLE_ISSUER,
    } as const;
    const oneClickSso = { type: "1-click-sso", domain: SSO_DOMAIN } as const;

    /** Signs in with `flow` as an identity that holds every detail, and hands `requests`
     *  to every handler of details, one list of keys each. The canister needs a choice for
     *  every key without a value, unless `isSharedBefore`. */
    const request = ({
      flow,
      requests,
      isSharedBefore = false,
    }: {
      flow: AuthorizationFlow;
      requests: string[][];
      isSharedBefore?: boolean;
    }) => {
      const prepared: PrepareIcrc3AttributeRequest[] = [];
      const actor = {
        prepare_icrc3_attributes: (request: PrepareIcrc3AttributeRequest) => {
          if (
            !isSharedBefore &&
            request.attributes.some(({ value }) => value.length === 0)
          ) {
            return Promise.resolve({ Err: { ConsentRequired: null } });
          }
          prepared.push(request);
          return Promise.resolve({ Ok: { message: bytes("message") } });
        },
        get_icrc3_attributes: () =>
          Promise.resolve({ Ok: { signature: bytes("signature") } }),
        list_available_attributes: () =>
          Promise.resolve({ Ok: fullyAvailable }),
        identity_info: () =>
          Promise.resolve({
            Ok: {
              email_recovery: [],
              verified_emails: [],
              openid_credentials: [],
            },
          }),
      };
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber: BigInt(10_000),
        identity: new AnonymousIdentity(),
        actor,
      });
      // Signing in after an earlier test is a switch, which ends its 1-click flow.
      authorizationStore.authorize(Promise.resolve(undefined), "full-access");
      authorizationStore.setFlow(flow);
      const channel = { origin: "https://app.example", send: vi.fn() };
      const onError = vi.fn();
      const handled = requests.flatMap((keys, index) =>
        [
          handleIcrc3OneClickOpenIdAttributes,
          handleIcrc3OneClickSsoAttributes,
          handleIcrc3ConsentAttributes,
        ].map((handleRequest) =>
          handleRequest(
            channel as unknown as Channel,
            onError,
          )({
            jsonrpc: "2.0",
            id: index + 1,
            method: "ii-icrc3-attributes",
            params: { keys, nonce: btoa("n".repeat(32)) },
          }),
        ),
      );
      return { channel, onError, prepared, handled: Promise.all(handled) };
    };

    /** The keys the open question offers, answered by sharing those in `sharedKeys`. */
    const answerQuestion = async (sharedKeys: string[]) => {
      await vi.waitFor(() =>
        expect(get(attributeConsentResolvedStore)).toBe(true),
      );
      const context = await get(attributeConsentStore);
      const offeredAttributes =
        context?.groups.flatMap(({ options }) => options) ?? [];
      attributeConsentStore.setConsent({
        attributes: offeredAttributes.filter(({ key }) =>
          sharedKeys.includes(key),
        ),
        offeredAttributes,
      });
      return {
        offeredKeys: offeredAttributes.map(({ key }) => key),
        requestedKeys: context?.requestedKeys,
      };
    };

    const sharedKeysOf = ({ attributes }: PrepareIcrc3AttributeRequest) =>
      attributes.map(({ key }) => key);

    it.each([
      { flow: oneClickOpenId, ownKey: GOOGLE_EMAIL_KEY },
      { flow: oneClickSso, ownKey: SSO_EMAIL_KEY },
    ])(
      "asks only for the others at a $flow.type sign-in, and answers with both",
      async ({ flow, ownKey }) => {
        const { channel, onError, prepared, handled } = request({
          flow,
          requests: [[ownKey, APPLE_EMAIL_KEY]],
        });

        expect(await answerQuestion([APPLE_EMAIL_KEY])).toEqual({
          offeredKeys: [APPLE_EMAIL_KEY],
          requestedKeys: [APPLE_EMAIL_KEY],
        });
        await handled;

        expect(onError).not.toHaveBeenCalled();
        expect(channel.send).toHaveBeenCalledOnce();
        expect(prepared.map(sharedKeysOf)).toEqual([[ownKey, APPLE_EMAIL_KEY]]);
      },
    );

    it("shares them where the user declines the others, and again where they are asked for alone", async () => {
      const { channel, onError, prepared, handled } = request({
        flow: oneClickOpenId,
        requests: [[GOOGLE_EMAIL_KEY, APPLE_EMAIL_KEY], [GOOGLE_EMAIL_KEY]],
      });

      await answerQuestion([]);
      await handled;

      expect(onError).not.toHaveBeenCalled();
      expect(channel.send).toHaveBeenCalledTimes(2);
      expect(prepared.map(sharedKeysOf)).toEqual([
        [GOOGLE_EMAIL_KEY],
        [GOOGLE_EMAIL_KEY],
      ]);
      expect(
        prepared.flatMap(({ declined_attributes }) => declined_attributes),
      ).toEqual([[APPLE_EMAIL_KEY]]);
    });

    it("asks nothing where the others were shared before, whatever the user chose about the first", async () => {
      const { channel, prepared, handled } = request({
        flow: oneClickOpenId,
        requests: [[GOOGLE_EMAIL_KEY, APPLE_EMAIL_KEY]],
        isSharedBefore: true,
      });

      await handled;

      expect(channel.send).toHaveBeenCalledOnce();
      expect(
        prepared.map(({ attributes }) =>
          attributes.map(({ key, value }) => ({
            key,
            isValueSet: value.length > 0,
          })),
        ),
      ).toEqual([
        [
          { key: GOOGLE_EMAIL_KEY, isValueSet: true },
          { key: APPLE_EMAIL_KEY, isValueSet: false },
        ],
      ]);
    });

    it("asks nothing where the others are no details Internet Identity knows", async () => {
      const { channel, prepared, handled } = request({
        flow: oneClickOpenId,
        requests: [[GOOGLE_EMAIL_KEY, "favorite_food"]],
      });

      await handled;

      expect(channel.send).toHaveBeenCalledOnce();
      expect(prepared.map(sharedKeysOf)).toEqual([[GOOGLE_EMAIL_KEY]]);
    });

    it("asks for all of them at a regular sign-in", async () => {
      const { prepared, handled } = request({
        flow: { type: "regular" },
        requests: [[GOOGLE_EMAIL_KEY, APPLE_EMAIL_KEY]],
      });

      expect((await answerQuestion([])).offeredKeys).toEqual([
        GOOGLE_EMAIL_KEY,
        APPLE_EMAIL_KEY,
      ]);
      await handled;

      expect(prepared.map(sharedKeysOf)).toEqual([[]]);
    });
  });

  describe("where the user switches identity", () => {
    /** Signs in as `identityNumber`, whose earlier choices answer with its number. */
    const signInAs = (identityNumber: bigint) => {
      (authenticationStore as unknown as Writable<unknown>).set({
        identityNumber,
        identity: new AnonymousIdentity(),
        actor: {
          prepare_icrc3_attributes: () =>
            Promise.resolve({ Ok: { message: bytes(`${identityNumber}`) } }),
          get_icrc3_attributes: () =>
            Promise.resolve({ Ok: { signature: bytes("signature") } }),
          list_available_attributes: () =>
            Promise.resolve({ Ok: fullyAvailable }),
          identity_info: () =>
            Promise.resolve({
              Ok: {
                email_recovery: [],
                verified_emails: [],
                openid_credentials: [],
              },
            }),
        },
      });
    };
    const authorizeIdentity = (shouldShareAsBefore: boolean) =>
      authorizationStore.authorize(
        Promise.resolve(undefined),
        "full-access",
        undefined,
        shouldShareAsBefore,
      );
    const requestEmail = (
      channel: { origin: string; send: () => Promise<void> },
      onError: () => void,
      id: number,
    ) =>
      handleIcrc3ConsentAttributes(
        channel as unknown as Channel,
        onError,
      )({
        jsonrpc: "2.0",
        id,
        method: "ii-icrc3-attributes",
        params: { keys: ["email"], nonce: btoa("n".repeat(32)) },
      });
    const resultOf = (identityNumber: number) => ({
      data: btoa(`${identityNumber}`),
      signature: btoa("signature"),
    });

    it.each([oneClickSignIn, consentScreen])(
      "drops an origin check that fails for the earlier identity in $name",
      async ({ handleRequest, flow }) => {
        let failOriginCheck = () => {};
        vi.mocked(validateDerivationOrigin)
          .mockClear()
          .mockReturnValueOnce(
            new Promise((resolve) => {
              failOriginCheck = () =>
                resolve({ result: "invalid", message: "unreachable" });
            }),
          );
        signInAs(BigInt(10_000));
        authorizeIdentity(true);
        authorizationStore.setFlow(flow);
        const channel = { origin: "https://app.example", send: vi.fn() };
        const onError = vi.fn();
        const handledRequest = handleRequest(
          channel as unknown as Channel,
          onError,
        )({
          jsonrpc: "2.0",
          id: 1,
          method: "ii-icrc3-attributes",
          params: {
            keys: [`openid:${GOOGLE_ISSUER}:email`],
            nonce: btoa("n".repeat(32)),
          },
        });
        await vi.waitFor(() =>
          expect(validateDerivationOrigin).toHaveBeenCalled(),
        );

        signInAs(BigInt(10_001));
        authorizeIdentity(true);
        failOriginCheck();
        await handledRequest;

        expect(onError).not.toHaveBeenCalled();
        expect(channel.send).toHaveBeenCalledExactlyOnceWith({
          jsonrpc: "2.0",
          id: 1,
          result: resultOf(10_001),
        });
      },
    );

    it("shows a second question as loading until the new identity is authorized", async () => {
      authorizationStore.setFlow({ type: "regular" });
      signInAs(BigInt(10_000));
      authorizeIdentity(false);
      const signIn = receiveSignIn();
      const channel = { origin: "https://app.example", send: vi.fn() };
      const onError = vi.fn();
      const handledRequests = [1, 2].map((id) =>
        requestEmail(channel, onError, id),
      );
      const waitForQuestion = () =>
        vi.waitFor(() => expect(get(attributeConsentResolvedStore)).toBe(true));
      await waitForQuestion();
      const firstContext = get(attributeConsentStore);
      attributeConsentStore.setConsent({
        attributes: [],
        offeredAttributes: [],
      });
      await vi.waitFor(() =>
        expect(get(attributeConsentStore)).not.toBe(firstContext),
      );
      await waitForQuestion();

      signInAs(BigInt(10_001));
      await new Promise((resolve) => setTimeout(resolve));
      const isResolvedBeforeAuthorizing = get(attributeConsentResolvedStore);
      const contextBeforeAuthorizing = get(attributeConsentStore);

      authorizeIdentity(true);
      const { authorized } = await waitForStore(authorizedIdentityStore);
      await signIn.waitForSettledAnswers(authorized);
      signIn.markSent();
      await Promise.all(handledRequests);

      expect(isResolvedBeforeAuthorizing).toBe(false);
      expect(contextBeforeAuthorizing).toBeDefined();
      expect(onError).not.toHaveBeenCalled();
      expect(channel.send.mock.calls.map(([response]) => response)).toEqual([
        { jsonrpc: "2.0", id: 1, result: resultOf(10_001) },
        { jsonrpc: "2.0", id: 2, result: resultOf(10_001) },
      ]);
    });
  });

  it("reports an answer that can't be sent", async () => {
    (authenticationStore as unknown as Writable<unknown>).set({
      identityNumber: BigInt(10_000),
      identity: new AnonymousIdentity(),
      actor: {
        prepare_icrc3_attributes: () =>
          Promise.resolve({ Ok: { message: bytes("message") } }),
        get_icrc3_attributes: () =>
          Promise.resolve({ Ok: { signature: bytes("signature") } }),
      },
    });
    authorizationStore.setFlow({ type: "regular" });
    authorizationStore.authorize(Promise.resolve(undefined), "full-access");
    const channel = {
      origin: "https://app.example",
      send: vi.fn(() => Promise.reject(new Error("closed"))),
    };
    const onError = vi.fn();

    await handleIcrc3ConsentAttributes(
      channel as unknown as Channel,
      onError,
    )({
      jsonrpc: "2.0",
      id: 1,
      method: "ii-icrc3-attributes",
      params: { keys: ["email"], nonce: btoa("n".repeat(32)) },
    });

    expect(onError).toHaveBeenCalledExactlyOnceWith("attributes-failed");
  });
});
