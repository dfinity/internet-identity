import {
  parseDerivationOriginFile,
  resolveDerivationOrigin,
} from "$lib/utils/resolveDerivationOrigin";

describe("resolveDerivationOrigin", () => {
  beforeEach(() => {
    vi.stubGlobal("fetch", () =>
      Promise.reject(new TypeError("Failed to fetch")),
    );
  });

  afterEach(() => {
    vi.unstubAllGlobals();
  });

  it("derives from the canonical form of the request origin and keeps it as the app named it", async () => {
    const resolution = await resolveDerivationOrigin({
      requestOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
      derivationOrigin: undefined,
    });

    expect(resolution).toEqual({
      result: "resolved",
      origin: "https://fgte5-ciaaa-aaaad-aaatq-cai.ic0.app",
      unmappedOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
    });
  });

  it("derives from the canonical form of the derivation origin and keeps it as the app named it", async () => {
    const resolution = await resolveDerivationOrigin({
      requestOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
      derivationOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp.net",
    });

    expect(resolution).toEqual({
      result: "resolved",
      origin: "https://fgte5-ciaaa-aaaad-aaatq-cai.ic0.app",
      unmappedOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp.net",
    });
  });
  it("derives from the origin the app declares when it sends none", async () => {
    vi.stubGlobal("fetch", () =>
      Promise.resolve(
        new Response("https://fgte5-ciaaa-aaaad-aaatq-cai.icp.net\n", {
          status: 200,
        }),
      ),
    );

    const resolution = await resolveDerivationOrigin({
      requestOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
      derivationOrigin: undefined,
    });

    expect(resolution).toEqual({
      result: "resolved",
      origin: "https://fgte5-ciaaa-aaaad-aaatq-cai.ic0.app",
      unmappedOrigin: "https://fgte5-ciaaa-aaaad-aaatq-cai.icp.net",
    });
  });
});

describe("parseDerivationOriginFile", () => {
  it.each([
    ["https://example.com", "https://example.com"],
    ["https://example.com/", "https://example.com"],
    ["  https://example.com\n", "https://example.com"],
    ["\nhttps://example.com\n\n", "https://example.com"],
    ["https://example.com:8443", "https://example.com:8443"],
    [
      "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
      "https://fgte5-ciaaa-aaaad-aaatq-cai.icp0.io",
    ],
  ])("declares the origin in %j", (text, expectedOrigin) => {
    expect(parseDerivationOriginFile(text)).toBe(expectedOrigin);
  });

  it.each([
    [""],
    ["\n  \n"],
    ["example.com"],
    ["https://example.com/path"],
    ["https://example.com?"],
    ["https://example.com?query=1"],
    ["https://example.com#"],
    ["https://example.com#fragment"],
    ["https://user:password@example.com"],
    ["https://@example.com"],
    ["https://example.com/a/.."],
    ["https://example.com//"],
    ["https://example.com\nhttps://other.example.com"],
    ["<!doctype html><html></html>"],
    ['{ "derivationOrigin": "https://example.com" }'],
  ])("declares nothing in %j", (text) => {
    expect(parseDerivationOriginFile(text)).toBeUndefined();
  });
});
