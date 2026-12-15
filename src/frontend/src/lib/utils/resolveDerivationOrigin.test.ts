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
        new Response("https://rdmx6-jaaaa-aaaaa-aaadq-cai.icp.net\n", {
          status: 200,
        }),
      ),
    );

    const resolution = await resolveDerivationOrigin({
      requestOrigin: "https://rdmx6-jaaaa-aaaaa-aaadq-cai.icp0.io",
      derivationOrigin: undefined,
    });

    expect(resolution).toEqual({
      result: "resolved",
      origin: "https://rdmx6-jaaaa-aaaaa-aaadq-cai.ic0.app",
      unmappedOrigin: "https://rdmx6-jaaaa-aaaaa-aaadq-cai.icp.net",
    });
  });

  it("reads the file once per app origin", async () => {
    const fetchFile = vi.fn(() =>
      Promise.resolve(
        new Response("https://ryjl3-tyaaa-aaaaa-aaaba-cai.icp.net\n", {
          status: 200,
        }),
      ),
    );
    vi.stubGlobal("fetch", fetchFile);
    const request = {
      requestOrigin: "https://ryjl3-tyaaa-aaaaa-aaaba-cai.icp0.io",
      derivationOrigin: undefined,
    };

    const firstResolution = await resolveDerivationOrigin(request);
    const secondResolution = await resolveDerivationOrigin(request);

    expect(fetchFile).toHaveBeenCalledTimes(1);
    expect(secondResolution).toEqual(firstResolution);
    expect(secondResolution).toEqual({
      result: "resolved",
      origin: "https://ryjl3-tyaaa-aaaaa-aaaba-cai.ic0.app",
      unmappedOrigin: "https://ryjl3-tyaaa-aaaaa-aaaba-cai.icp.net",
    });
  });

  it("reads the file uncached and gives up on it after 3 seconds", async () => {
    vi.useFakeTimers();
    let request: RequestInit | undefined;
    vi.stubGlobal("fetch", (_url: string, init: RequestInit) => {
      request = init;
      return new Promise((_resolve, reject) => {
        init.signal?.addEventListener("abort", () =>
          reject(new DOMException("Aborted", "AbortError")),
        );
      });
    });

    try {
      const resolution = resolveDerivationOrigin({
        requestOrigin: "https://qoctq-giaaa-aaaaa-aaaea-cai.icp0.io",
        derivationOrigin: undefined,
      });
      await vi.advanceTimersByTimeAsync(2_999);
      expect(request?.cache).toBe("no-store");
      expect(request?.signal?.aborted).toBe(false);
      await vi.advanceTimersByTimeAsync(1);
      expect(request?.signal?.aborted).toBe(true);

      await expect(resolution).resolves.toEqual({
        result: "resolved",
        origin: "https://qoctq-giaaa-aaaaa-aaaea-cai.ic0.app",
        unmappedOrigin: "https://qoctq-giaaa-aaaaa-aaaea-cai.icp0.io",
      });
    } finally {
      vi.useRealTimers();
    }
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
