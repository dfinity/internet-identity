import { validateDerivationOrigin } from "$lib/utils/validateDerivationOrigin";
import { MAX_ALTERNATIVE_ORIGINS } from "$lib/utils/urlUtils";
import { Principal } from "@icp-sdk/core/principal";
import { expect } from "vitest";

const FETCH_OPTS = {
  redirect: "error",
  headers: {
    Accept: "application/json",
  },
  credentials: "omit",
};
const TEST_CANISTER_ID = Principal.fromText("bkyz2-fmaaa-aaaaa-qaaaq-cai");

test("should validate no derivation origin", async () => {
  const result = await validateDerivationOrigin({
    requestOrigin: "https://example.com",
    resolveCanisterId: () => Promise.reject("unused in this test"),
  });
  expect(result).toEqual({ result: "valid" });
});

test("should validate same derivation origin", async () => {
  const result = await validateDerivationOrigin({
    requestOrigin: "https://example.com",
    derivationOrigin: "https://example.com",
    resolveCanisterId: () => Promise.reject("unused in this test"),
  });
  expect(result).toEqual({ result: "valid" });
});

test("should validate when request and derivation origin are different gateway variants of the same canister", async () => {
  // Same canister served from different IC gateway domains: no alternative
  // origins file lookup is required because the two URLs normalize to the
  // same canonical (ic0.app) origin.
  const variants = [
    [
      `https://${TEST_CANISTER_ID}.icp0.io`,
      `https://${TEST_CANISTER_ID}.ic0.app`,
    ],
    [
      `https://${TEST_CANISTER_ID}.ic0.app`,
      `https://${TEST_CANISTER_ID}.icp.net`,
    ],
    [
      `https://${TEST_CANISTER_ID}.icp.net`,
      `https://${TEST_CANISTER_ID}.icp0.io`,
    ],
    [
      `https://${TEST_CANISTER_ID}.raw.icp0.io`,
      `https://${TEST_CANISTER_ID}.raw.icp.net`,
    ],
  ];

  for (const [requestOrigin, derivationOrigin] of variants) {
    const result = await validateDerivationOrigin({
      requestOrigin,
      derivationOrigin,
      resolveCanisterId: () =>
        Promise.reject("should not be reached for same-canister variants"),
    });
    expect(result).toEqual({ result: "valid" });
  }
});

test("should fetch alternative origins file from expected URL", async () => {
  const testCases = [
    {
      iiUrl: "https://identity.ic0.app",
      fetchUrl: `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
    },
    {
      iiUrl: "https://id.ai",
      fetchUrl: `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
    },
    {
      iiUrl: "https://identity.raw.ic0.app",
      fetchUrl: `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
    },
    {
      iiUrl: "https://identity.icp0.io",
      fetchUrl: `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
    },
    {
      iiUrl: "https://identity.internetcomputer.org",
      fetchUrl: `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
    },
    {
      iiUrl: "http://222ew-7aaaa-aaaar-akaia-cai.localhost",
      fetchUrl: `http://localhost/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "http://222ew-7aaaa-aaaar-akaia-cai.localhost:4943",
      fetchUrl: `http://localhost:4943/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "https://222ew-7aaaa-aaaar-akaia-cai.localhost",
      fetchUrl: `https://localhost/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "http://localhost/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `http://localhost/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "https://localhost/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `https://localhost/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "http://0.0.0.0/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `http://0.0.0.0/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "https://0.0.0.0/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `https://0.0.0.0/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "https://0.0.0.0:1234/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `https://0.0.0.0:1234/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "http://127.0.0.1/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `http://127.0.0.1/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
    {
      iiUrl: "https://127.0.0.1/?canisterId=222ew-7aaaa-aaaar-akaia-cai",
      fetchUrl: `https://127.0.0.1/.well-known/ii-alternative-origins?canisterId=${TEST_CANISTER_ID}`,
    },
  ];

  for (const { iiUrl, fetchUrl } of testCases) {
    const fetchMock = setupMocks({
      iiUrl,
      response: Response.json({
        alternativeOrigins: ["https://example.com"],
      }),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: "https://example.com",
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result).toEqual({ result: "valid" });
    expect(fetchMock).toHaveBeenLastCalledWith(fetchUrl, FETCH_OPTS);
  }
});

test("should not validate if canister id resolution fails", async () => {
  const result = await validateDerivationOrigin({
    requestOrigin: "https://example.com",
    derivationOrigin: "https://derivation.com",
    resolveCanisterId: () => Promise.resolve("not_found"),
  });
  expect(result.result).toBe("invalid");
});

// Spelled out rather than imported from the implementation so that lowering
// the limit there makes these boundary tests fail instead of following along.

// A list of the given length whose last entry is the request origin used by
// the boundary tests below, so that only the number of entries decides the
// outcome.
const alternativeOriginsOfLength = (length: number): string[] => [
  ...Array.from({ length: length - 1 }, (_, index) => `https://a${index}.com`),
  "https://example.com",
];

test("should validate if alternative origins file has the maximum number of entries", async () => {
  setupMocks({
    iiUrl: "https://id.ai",
    response: Response.json({
      alternativeOrigins: alternativeOriginsOfLength(MAX_ALTERNATIVE_ORIGINS),
    }),
  });

  const result = await validateDerivationOrigin({
    requestOrigin: "https://example.com",
    derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
    resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
  });

  expect(result).toEqual({ result: "valid" });
});

test("should not validate if alternative origins file has too many entries", async () => {
  setupMocks({
    iiUrl: "https://id.ai",
    response: Response.json({
      alternativeOrigins: alternativeOriginsOfLength(
        MAX_ALTERNATIVE_ORIGINS + 1,
      ),
    }),
  });

  const result = await validateDerivationOrigin({
    requestOrigin: "https://example.com",
    derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
    resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
  });

  expect(result).toEqual({
    result: "invalid",
    message: expect.stringContaining("has too many entries"),
  });
});

const validIIUrls = [
  "https://identity.ic0.app",
  "https://identity.internetcomputer.org",
  "https://id.ai",
];

for (const iiUrl of validIIUrls) {
  test("should fetch alternative origins file using non-raw URL", async () => {
    const fetchMock = setupMocks({
      iiUrl,
      response: Response.json({
        alternativeOrigins: [`https://${TEST_CANISTER_ID}.raw.ic0.app`],
      }),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: `https://${TEST_CANISTER_ID}.raw.ic0.app`,
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result).toEqual({ result: "valid" });
    expect(fetchMock).toHaveBeenLastCalledWith(
      `https://${TEST_CANISTER_ID}.icp0.io/.well-known/ii-alternative-origins`,
      FETCH_OPTS,
    );
  });

  test("should not validate if origin not allowed", async () => {
    setupMocks({
      iiUrl,
      response: Response.json({
        alternativeOrigins: ["https://not-example.com"],
      }),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: "https://example.com",
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result.result).toBe("invalid");
  });

  test("should not validate if alternative origins file malformed", async () => {
    setupMocks({
      iiUrl,
      response: Response.json({
        notAlternativeOrigins: ["https://example.com"],
      }),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: "https://example.com",
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result.result).toBe("invalid");
  });

  test("should not validate on alternative origins redirect", async () => {
    setupMocks({
      iiUrl,
      response: Response.redirect("https://some-evil-url.com"),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: "https://example.com",
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result.result).toBe("invalid");
  });

  test("should not validate on alternative origins error", async () => {
    setupMocks({
      iiUrl,
      response: new Response(undefined, { status: 404 }),
    });

    const result = await validateDerivationOrigin({
      requestOrigin: "https://example.com",
      derivationOrigin: "https://some-url.com", // different from requestOrigin so that we need to fetch the alternative origins
      resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
    });

    expect(result.result).toBe("invalid");
  });

  test("should validate request origin against alternative origins regardless of gateway variant", async () => {
    // Listing the canister origin under any of its three official gateway
    // domains should accept requests coming from any of the others, without
    // needing every variant to be enumerated explicitly.
    const variants = [
      `https://${TEST_CANISTER_ID}.ic0.app`,
      `https://${TEST_CANISTER_ID}.icp0.io`,
      `https://${TEST_CANISTER_ID}.icp.net`,
    ];

    for (const listedVariant of variants) {
      for (const requestVariant of variants) {
        setupMocks({
          iiUrl,
          response: Response.json({
            alternativeOrigins: [listedVariant],
          }),
        });

        const result = await validateDerivationOrigin({
          requestOrigin: requestVariant,
          derivationOrigin: "https://some-url.com",
          resolveCanisterId: () => Promise.resolve({ ok: TEST_CANISTER_ID }),
        });

        expect(
          result,
          `listed=${listedVariant} request=${requestVariant}`,
        ).toEqual({ result: "valid" });
      }
    }
  });
}

describe("request origin on a custom domain of a listed canister", () => {
  const DERIVATION_ORIGIN = `https://${TEST_CANISTER_ID}.icp0.io`;
  const APP_CANISTER_ID = Principal.fromText("rrkah-fqaaa-aaaaa-aaaaq-cai");
  const APP_CUSTOM_DOMAIN_ORIGIN = "https://app.example.com";
  const IC_DOMAINS_URL = `https://${APP_CANISTER_ID}.icp0.io/.well-known/ic-domains`;

  /** Resolves the derivation origin to `TEST_CANISTER_ID` and every other origin
   *  through `resolveRequestOrigin`. */
  const resolverFor = (
    resolveRequestOrigin: (
      origin: string,
    ) => Promise<{ ok: Principal } | "not_found">,
  ) =>
    vi.fn(({ origin }: { origin: string }) =>
      origin === DERIVATION_ORIGIN
        ? Promise.resolve({ ok: TEST_CANISTER_ID })
        : resolveRequestOrigin(origin),
    );

  const setupFetch = ([firstResponse, ...laterResponses]: Response[]) => {
    const fetchMock = setupMocks({
      iiUrl: "https://id.ai",
      response: firstResponse,
    });
    for (const response of laterResponses) {
      fetchMock.mockReturnValueOnce(Promise.resolve(response));
    }
    return fetchMock;
  };

  test("should accept a listed request origin without resolving its canister", async () => {
    const fetchMock = setupFetch([
      Response.json({ alternativeOrigins: [APP_CUSTOM_DOMAIN_ORIGIN] }),
    ]);
    const resolveCanisterId = resolverFor(() =>
      Promise.reject("should not be reached for a listed origin"),
    );

    const result = await validateDerivationOrigin({
      requestOrigin: APP_CUSTOM_DOMAIN_ORIGIN,
      derivationOrigin: DERIVATION_ORIGIN,
      resolveCanisterId,
    });

    expect(result).toEqual({ result: "valid" });
    expect(resolveCanisterId).toHaveBeenCalledTimes(1);
    expect(fetchMock).toHaveBeenCalledTimes(1);
  });

  test("should accept a custom domain whose canister is listed and claims the domain", async () => {
    const fetchMock = setupFetch([
      Response.json({
        alternativeOrigins: [`https://${APP_CANISTER_ID}.icp0.io`],
      }),
      new Response("other.example.com\napp.example.com\n"),
    ]);

    const result = await validateDerivationOrigin({
      requestOrigin: APP_CUSTOM_DOMAIN_ORIGIN,
      derivationOrigin: DERIVATION_ORIGIN,
      resolveCanisterId: resolverFor(() =>
        Promise.resolve({ ok: APP_CANISTER_ID }),
      ),
    });

    expect(result).toEqual({ result: "valid" });
    expect(fetchMock).toHaveBeenLastCalledWith(
      IC_DOMAINS_URL,
      expect.objectContaining({ redirect: "error", credentials: "omit" }),
    );
  });

  test("should not accept a custom domain whose canister is not listed", async () => {
    const fetchMock = setupFetch([
      Response.json({ alternativeOrigins: ["https://other.example.com"] }),
    ]);

    const result = await validateDerivationOrigin({
      requestOrigin: APP_CUSTOM_DOMAIN_ORIGIN,
      derivationOrigin: DERIVATION_ORIGIN,
      resolveCanisterId: resolverFor(() =>
        Promise.resolve({ ok: APP_CANISTER_ID }),
      ),
    });

    expect(result).toEqual({
      result: "invalid",
      message: expect.stringContaining(
        `"${APP_CUSTOM_DOMAIN_ORIGIN}" is not listed`,
      ),
    });
    expect(fetchMock).toHaveBeenCalledTimes(1);
  });

  test("should not accept a custom domain whose canister cannot be resolved", async () => {
    setupFetch([
      Response.json({
        alternativeOrigins: [`https://${APP_CANISTER_ID}.icp0.io`],
      }),
    ]);

    const result = await validateDerivationOrigin({
      requestOrigin: APP_CUSTOM_DOMAIN_ORIGIN,
      derivationOrigin: DERIVATION_ORIGIN,
      resolveCanisterId: resolverFor(() => Promise.resolve("not_found")),
    });

    expect(result).toEqual({
      result: "invalid",
      message: expect.stringContaining(
        `"${APP_CUSTOM_DOMAIN_ORIGIN}" is not listed`,
      ),
    });
  });

  test("should not accept a domain that names a listed canister the canister does not claim", async () => {
    // Any server can answer that it is served by a listed canister; only the
    // canister's own certified ic-domains can confirm it.
    const spoofingOrigins = [
      "https://evil.example.com",
      "https://app.example.com.evil.com",
      "https://evil-app.example.com",
    ];

    for (const requestOrigin of spoofingOrigins) {
      setupFetch([
        Response.json({
          alternativeOrigins: [`https://${APP_CANISTER_ID}.icp0.io`],
        }),
        new Response("app.example.com\n"),
      ]);

      const result = await validateDerivationOrigin({
        requestOrigin,
        derivationOrigin: DERIVATION_ORIGIN,
        resolveCanisterId: resolverFor(() =>
          Promise.resolve({ ok: APP_CANISTER_ID }),
        ),
      });

      expect(result.result, requestOrigin).toBe("invalid");
    }
  });

  test("should not accept a custom domain whose canister has no ic-domains", async () => {
    setupFetch([
      Response.json({
        alternativeOrigins: [`https://${APP_CANISTER_ID}.icp0.io`],
      }),
      new Response(undefined, { status: 404 }),
    ]);

    const result = await validateDerivationOrigin({
      requestOrigin: APP_CUSTOM_DOMAIN_ORIGIN,
      derivationOrigin: DERIVATION_ORIGIN,
      resolveCanisterId: resolverFor(() =>
        Promise.resolve({ ok: APP_CANISTER_ID }),
      ),
    });

    expect(result.result).toBe("invalid");
  });

  test("should not accept the raw domain of a listed canister", async () => {
    setupFetch([
      Response.json({
        alternativeOrigins: [`https://${APP_CANISTER_ID}.icp0.io`],
      }),
      new Response("app.example.com\n"),
    ]);

    const result = await validateDerivationOrigin({
      requestOrigin: `https://${APP_CANISTER_ID}.raw.icp0.io`,
      derivationOrigin: DERIVATION_ORIGIN,
    });

    expect(result.result).toBe("invalid");
  });
});

const setupMocks = ({
  iiUrl,
  response,
}: {
  iiUrl: string;
  response: Response;
}) => {
  // eslint-disable-next-line
  // @ts-ignore
  vi.spyOn(window, "location", "get").mockReturnValue(new URL(iiUrl));
  const fetchMock = vi.fn();
  global.fetch = fetchMock;
  fetchMock.mockReturnValueOnce(Promise.resolve(response));
  return fetchMock;
};
