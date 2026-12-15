import { resolveDerivationOrigin } from "$lib/utils/resolveDerivationOrigin";

describe("resolveDerivationOrigin", () => {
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
});
