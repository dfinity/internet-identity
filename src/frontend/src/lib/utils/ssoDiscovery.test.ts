import { describe, it, expect, vi, beforeEach, afterEach } from "vitest";
import {
  validateDomain,
  discoverSsoConfig,
  DomainNotConfiguredError,
} from "./ssoDiscovery";
import { anonymousActor, anonymousAgent, canisterId } from "$lib/globals";
import type {
  SsoDiscovery,
  SsoDiscoveryStatus,
} from "$lib/generated/internet_identity_types";

vi.mock("$lib/globals", () => ({
  anonymousActor: {
    discover_sso: vi.fn(),
    get_sso_discovery_status: vi.fn(),
  },
  anonymousAgent: {
    getTimeDiffMsecs: vi.fn(),
    hasSyncedTime: vi.fn(),
    syncTime: vi.fn(),
  },
  canisterId: "rdmx6-jaaaa-aaaaa-aaadq-cai",
}));

const DISCOVERY: SsoDiscovery = {
  discovery_domain: "dfinity.org",
  client_id: "dfinity-sso-client-id",
  issuer: "https://dfinity.okta.com",
  authorization_endpoint: "https://dfinity.okta.com/oauth2/v1/authorize",
  scopes: ["openid", "profile", "email"],
  name: ["DFINITY"],
  resolved_client_id: ["dfinity-sso-client-id"],
  session_max_age_ns: BigInt(28_800_000_000_000),
};

describe("ssoDiscovery", () => {
  beforeEach(() => {
    vi.clearAllMocks();
    vi.useRealTimers();
    vi.mocked(anonymousActor.discover_sso).mockResolvedValue(undefined);
    vi.mocked(anonymousAgent.getTimeDiffMsecs).mockReturnValue(0);
    vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(true);
    vi.mocked(anonymousAgent.syncTime).mockResolvedValue(undefined);
  });

  afterEach(() => {
    vi.useRealTimers();
  });

  describe("validateDomain", () => {
    it("accepts valid domains", () => {
      expect(validateDomain("dfinity.org")).toBe("dfinity.org");
      expect(validateDomain("example.com")).toBe("example.com");
      expect(validateDomain("sub.domain.co.uk")).toBe("sub.domain.co.uk");
    });

    it("trims whitespace and lowercases", () => {
      expect(validateDomain("  DFINITY.ORG  ")).toBe("dfinity.org");
    });

    it("accepts loopback hosts with a port", () => {
      expect(validateDomain("localhost:11107")).toBe("localhost:11107");
      expect(validateDomain("127.0.0.1:11107")).toBe("127.0.0.1:11107");
      expect(validateDomain("localhost")).toBe("localhost");
    });

    it("rejects a loopback host carrying a path", () => {
      // `localhost/evil` is not a bare host, so it falls through to the
      // DNS-format check (which rejects the slash) instead of being treated
      // as loopback.
      expect(() => validateDomain("localhost/evil")).toThrow(
        "Invalid domain format",
      );
    });

    it("rejects empty strings", () => {
      expect(() => validateDomain("")).toThrow("Domain cannot be empty");
      expect(() => validateDomain("   ")).toThrow("Domain cannot be empty");
    });

    it("rejects domains without two labels", () => {
      expect(() => validateDomain("nodots")).toThrow(
        "Domain must have at least two labels",
      );
    });

    it("rejects domains with invalid characters", () => {
      expect(() => validateDomain("exam ple.com")).toThrow(
        "Invalid domain format",
      );
      expect(() => validateDomain("example.com/path")).toThrow(
        "Invalid domain format",
      );
    });

    it("rejects domains exceeding max length", () => {
      const longDomain = `${"a".repeat(254)}.com`;
      expect(() => validateDomain(longDomain)).toThrow("Domain too long");
    });

    it("rejects labels exceeding max length", () => {
      const longLabel = `${"a".repeat(64)}.com`;
      expect(() => validateDomain(longLabel)).toThrow("Domain label too long");
    });
  });

  describe("discoverSsoConfig", () => {
    const failedUntil = (retryAfterMillis: number): SsoDiscoveryStatus => ({
      Failed: {
        retry_after: [BigInt(retryAfterMillis) * BigInt(1_000_000)],
        reason: [],
      },
    });

    it("rejects an invalid domain before calling the canister", async () => {
      await expect(discoverSsoConfig("not a domain")).rejects.toThrow(
        "Invalid domain format",
      );
      expect(anonymousActor.get_sso_discovery_status).not.toHaveBeenCalled();
      expect(anonymousActor.discover_sso).not.toHaveBeenCalled();
    });

    it("calls discover_sso once, then returns the cached configuration from one query", async () => {
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Resolved: DISCOVERY,
      });

      const result = await discoverSsoConfig("dfinity.org");

      expect(result).toEqual({
        domain: "dfinity.org",
        clientId: "dfinity-sso-client-id",
        resolvedClientId: "dfinity-sso-client-id",
        name: "DFINITY",
        sessionMaxAgeNs: BigInt(28_800_000_000_000),
        discovery: {
          issuer: "https://dfinity.okta.com",
          authorization_endpoint:
            "https://dfinity.okta.com/oauth2/v1/authorize",
          scopes_supported: ["openid", "profile", "email"],
        },
      });
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledWith({
        org_domain: "dfinity.org",
        target_app_origin: [],
      });
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      expect(anonymousActor.discover_sso).toHaveBeenCalledWith("dfinity.org");
      expect(
        vi.mocked(anonymousActor.discover_sso).mock.invocationCallOrder[0],
      ).toBeLessThan(
        vi.mocked(anonymousActor.get_sso_discovery_status).mock
          .invocationCallOrder[0],
      );
    });

    it("passes the target origin and returns the per-app resolvedClientId", async () => {
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Resolved: {
          ...DISCOVERY,
          resolved_client_id: ["per-app-client-id"],
        },
      });

      const result = await discoverSsoConfig(
        "dfinity.org",
        undefined,
        "https://payroll.example",
      );

      expect(result.resolvedClientId).toBe("per-app-client-id");
      expect(result.clientId).toBe("dfinity-sso-client-id");
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledWith({
        org_domain: "dfinity.org",
        target_app_origin: ["https://payroll.example"],
      });
    });

    it("throws DomainNotConfiguredError(origin-denied) when the origin is gated off", async () => {
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Resolved: {
          ...DISCOVERY,
          resolved_client_id: [],
        },
      });

      const error = await discoverSsoConfig(
        "dfinity.org",
        undefined,
        "https://denied.example",
      ).catch((e: unknown) => e);

      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("origin-denied");
      }
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("calls discover_sso again after 1 second while the status reads Pending, then returns the configuration it resolves to", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : { Pending: null },
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1);

      const result = await promise;
      expect(result.domain).toBe("dfinity.org");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
    });

    it("calls discover_sso 7 times, 1 to 6 seconds apart, while the status reads Pending, then times out after 30 seconds", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      const discoverSsoCallOffsetsMillis: number[] = [];
      vi.mocked(anonymousActor.discover_sso).mockImplementation(() => {
        discoverSsoCallOffsetsMillis.push(Date.now() - startedAtMillis);
        return Promise.resolve(undefined);
      });
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Pending: null,
      });

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
        return e;
      });
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("timeout");
      }
      expect(discoverSsoCallOffsetsMillis).toEqual([
        0, 1_000, 3_000, 6_000, 10_000, 15_000, 21_000,
      ]);
      expect(settledAtOffsetMillis).toBe(30_000);
    });

    it("keeps going when a discover_sso call fails", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousActor.discover_sso)
        .mockRejectedValueOnce(new Error("update failed"))
        .mockResolvedValue(undefined);
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : { Pending: null },
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(1_000);

      const result = await promise;
      expect(result.domain).toBe("dfinity.org");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
    });

    it("waits until a Failed status's retry_after, then calls discover_sso again", async () => {
      vi.useFakeTimers();
      const retryAfterMillis = Date.now() + 5_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : failedUntil(retryAfterMillis),
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(4_999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1);

      const result = await promise;
      expect(result.domain).toBe("dfinity.org");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
    });

    /** Leaves the agent unsynced until `syncTime`, which then reports `timeDiffMillis`. */
    const syncTimeTo = (timeDiffMillis: number): void => {
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.getTimeDiffMsecs).mockReturnValue(0);
      vi.mocked(anonymousAgent.syncTime).mockImplementation(() => {
        vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(true);
        vi.mocked(anonymousAgent.getTimeDiffMsecs).mockReturnValue(
          timeDiffMillis,
        );
        return Promise.resolve();
      });
    };

    it.each([
      ["behind", 40_000],
      ["ahead", -40_000],
    ])(
      "syncs with the IC and waits 5 seconds for a retry_after 5 seconds ahead on the IC's clock when the browser clock runs 40 seconds %s",
      async (_direction, timeDiffMillis) => {
        vi.useFakeTimers();
        syncTimeTo(timeDiffMillis);
        const retryAfterMillis = Date.now() + timeDiffMillis + 5_000;
        vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
          () =>
            Promise.resolve(
              vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
                ? { Resolved: DISCOVERY }
                : failedUntil(retryAfterMillis),
            ),
        );

        const promise = discoverSsoConfig("dfinity.org");
        await vi.advanceTimersByTimeAsync(4_999);
        expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
        await vi.advanceTimersByTimeAsync(1);

        const result = await promise;
        expect(result.domain).toBe("dfinity.org");
        expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
        expect(anonymousAgent.syncTime).toHaveBeenCalledTimes(1);
        expect(anonymousAgent.syncTime).toHaveBeenCalledWith({ canisterId });
      },
    );

    it("uses the time difference of an agent that already synced, without syncing again", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousAgent.getTimeDiffMsecs).mockReturnValue(40_000);
      const retryAfterMillis = Date.now() + 45_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : failedUntil(retryAfterMillis),
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(4_999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1);

      await promise;
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
      expect(anonymousAgent.syncTime).not.toHaveBeenCalled();
    });

    it("reads retry_after on the browser clock when the time sync fails", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.syncTime).mockRejectedValue(
        new Error("sync failed"),
      );
      const retryAfterMillis = Date.now() + 5_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : failedUntil(retryAfterMillis),
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(4_999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1);

      const result = await promise;
      expect(result.domain).toBe("dfinity.org");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
    });

    it("fails with the retry time on the browser clock when retry_after lies past the 30-second budget on the IC's clock", async () => {
      vi.useFakeTimers();
      syncTimeTo(-40_000);
      const startedAtMillis = Date.now();
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue(
        failedUntil(startedAtMillis - 40_000 + 30_001),
      );

      const error = await discoverSsoConfig("dfinity.org").catch(
        (e: unknown) => e,
      );

      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toEqual(new Date(startedAtMillis + 30_001));
      }
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("returns a configuration that is ready while the time sync stalls", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.syncTime).mockReturnValue(
        new Promise<void>(() => {}),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            Date.now() < startedAtMillis + 3_000
              ? failedUntil(startedAtMillis + 10_000)
              : { Resolved: DISCOVERY },
          ),
      );

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").finally(() => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
      });
      await vi.advanceTimersByTimeAsync(30_000);

      await expect(settled).resolves.toMatchObject({ domain: "dfinity.org" });
      expect(settledAtOffsetMillis).toBe(5_500);
    });

    it("waits for a stalled time sync once and still retries at a retry_after 29 seconds into the lookup", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.syncTime).mockReturnValue(
        new Promise<void>(() => {}),
      );
      const retryAfterMillis = Date.now() + 29_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : failedUntil(retryAfterMillis),
          ),
      );

      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => e);
      await vi.advanceTimersByTimeAsync(28_999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1_001);

      await expect(settled).resolves.toMatchObject({ domain: "dfinity.org" });
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
      expect(anonymousAgent.syncTime).toHaveBeenCalledTimes(1);
    });

    it("moves the retry forward when a time sync that took 8 seconds shows the browser clock runs 20 seconds behind", async () => {
      vi.useFakeTimers();
      const retryAfterMillis = Date.now() + 20_000 + 5_000;
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.syncTime).mockImplementation(
        () =>
          new Promise<void>((resolve) => {
            setTimeout(() => {
              vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(true);
              vi.mocked(anonymousAgent.getTimeDiffMsecs).mockReturnValue(
                20_000,
              );
              resolve();
            }, 8_000);
          }),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 2
              ? { Resolved: DISCOVERY }
              : failedUntil(retryAfterMillis),
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(7_999);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      await vi.advanceTimersByTimeAsync(1_001);

      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
      await expect(promise).resolves.toMatchObject({ domain: "dfinity.org" });
    });

    it("fails with the retry time, not a timeout, when the time sync stalls past the 30-second budget", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousAgent.hasSyncedTime).mockReturnValue(false);
      vi.mocked(anonymousAgent.syncTime).mockReturnValue(
        new Promise<void>(() => {}),
      );
      const retryAfterMillis = Date.now() + 10_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue(
        failedUntil(retryAfterMillis),
      );

      const errorPromise = discoverSsoConfig("dfinity.org").catch(
        (e: unknown) => e,
      );
      await vi.advanceTimersByTimeAsync(30_000);
      const error = await errorPromise;

      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toEqual(new Date(retryAfterMillis));
      }
    });

    it("fails at once with the retry time when a Failed status's retry_after lies past the 30-second budget", async () => {
      vi.useFakeTimers();
      const retryAfterMillis = Date.now() + 30_001;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue(
        failedUntil(retryAfterMillis),
      );

      const error = await discoverSsoConfig("dfinity.org").catch(
        (e: unknown) => e,
      );

      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toEqual(new Date(retryAfterMillis));
      }
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("fails with the retry time when the status reads Failed after all 7 discover_sso calls", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      const retryAfterMillis = startedAtMillis + 25_000;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            vi.mocked(anonymousActor.discover_sso).mock.calls.length >= 7
              ? failedUntil(retryAfterMillis)
              : { Pending: null },
          ),
      );

      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => e);
      await vi.advanceTimersByTimeAsync(21_500);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toEqual(new Date(retryAfterMillis));
      }
      expect(Date.now() - startedAtMillis).toBe(21_500);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(7);
    });

    it("fails at once with the canister's reason when a Failed status has no retry_after", async () => {
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Failed: { retry_after: [], reason: ['domain "a/b" has a path'] },
      });

      const error = await discoverSsoConfig("dfinity.org").catch(
        (e: unknown) => e,
      );

      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toBeUndefined();
        expect(error.detail).toBe('domain "a/b" has a path');
      }
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("keeps calling discover_sso when a Failed status reads Pending after its retry_after", async () => {
      vi.useFakeTimers();
      const retryAfterMillis = Date.now() + 2_000;
      const statusByDiscoverSsoCallCount: Record<number, SsoDiscoveryStatus> = {
        1: failedUntil(retryAfterMillis),
        2: { Pending: null },
        3: { Resolved: DISCOVERY },
      };
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          Promise.resolve(
            statusByDiscoverSsoCallCount[
              vi.mocked(anonymousActor.discover_sso).mock.calls.length
            ],
          ),
      );

      const promise = discoverSsoConfig("dfinity.org");
      await vi.advanceTimersByTimeAsync(2_000);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(2);
      await vi.advanceTimersByTimeAsync(2_000);

      const result = await promise;
      expect(result.domain).toBe("dfinity.org");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(3);
    });

    it("returns a configuration that is ready after 24 seconds within one poll of it", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      vi.mocked(anonymousActor.discover_sso).mockImplementation(
        () =>
          new Promise((resolve) => setTimeout(() => resolve(undefined), 1_250)),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockImplementation(
        () =>
          new Promise((resolve) => {
            const status: SsoDiscoveryStatus =
              Date.now() - startedAtMillis >= 24_000
                ? { Resolved: DISCOVERY }
                : { Pending: null };
            setTimeout(() => resolve(status), 100);
          }),
      );

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org")
        .catch((e: unknown) => e)
        .finally(() => {
          settledAtOffsetMillis = Date.now() - startedAtMillis;
        });
      await vi.advanceTimersByTimeAsync(60_000);

      expect(await settled).toMatchObject({ domain: "dfinity.org" });
      expect(settledAtOffsetMillis).toBeLessThanOrEqual(24_700);
    });

    it("returns a cached configuration while the discover_sso call that refreshes it stalls", async () => {
      vi.mocked(anonymousActor.discover_sso).mockReturnValue(
        new Promise<undefined>(() => undefined),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Resolved: DISCOVERY,
      });

      const result = await discoverSsoConfig("dfinity.org");

      expect(result.domain).toBe("dfinity.org");
    });

    it("times out after 30 seconds when a discover_sso response never arrives", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      vi.mocked(anonymousActor.discover_sso).mockReturnValue(
        new Promise<undefined>(() => undefined),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Pending: null,
      });

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
        return e;
      });
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("timeout");
      }
      expect(settledAtOffsetMillis).toBe(30_000);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("sends no discover_sso call once the 30-second budget has passed", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      vi.mocked(anonymousActor.discover_sso).mockImplementation(
        () =>
          new Promise((resolve) =>
            setTimeout(() => resolve(undefined), 30_000),
          ),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Pending: null,
      });

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
        return e;
      });
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("timeout");
      }
      expect(settledAtOffsetMillis).toBe(30_000);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("fails with the retry time, not a timeout, when the status still reads Failed as the 30-second budget passes", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      const retryAfterMillis = startedAtMillis + 29_800;
      vi.mocked(anonymousActor.discover_sso).mockImplementation(
        () =>
          new Promise((resolve) =>
            setTimeout(() => resolve(undefined), 29_500),
          ),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue(
        failedUntil(retryAfterMillis),
      );

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
        return e;
      });
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
        expect(error.retryAfter).toEqual(new Date(retryAfterMillis));
      }
      expect(settledAtOffsetMillis).toBe(30_000);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
    });

    it("spaces discover_sso calls like Pending when a Failed status's retry_after already looks past", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      const discoverSsoCallOffsetsMillis: number[] = [];
      vi.mocked(anonymousActor.discover_sso).mockImplementation(() => {
        discoverSsoCallOffsetsMillis.push(Date.now() - startedAtMillis);
        return Promise.resolve(undefined);
      });
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue(
        failedUntil(startedAtMillis - 60_000),
      );

      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => e);
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("failed");
      }
      expect(discoverSsoCallOffsetsMillis).toEqual([
        0, 1_000, 3_000, 6_000, 10_000, 15_000, 21_000,
      ]);
    });

    it("times out after 30 seconds when a status response never arrives", async () => {
      vi.useFakeTimers();
      const startedAtMillis = Date.now();
      vi.mocked(anonymousActor.get_sso_discovery_status).mockReturnValue(
        new Promise<SsoDiscoveryStatus>(() => undefined),
      );

      let settledAtOffsetMillis: number | undefined;
      const settled = discoverSsoConfig("dfinity.org").catch((e: unknown) => {
        settledAtOffsetMillis = Date.now() - startedAtMillis;
        return e;
      });
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(DomainNotConfiguredError);
      if (error instanceof DomainNotConfiguredError) {
        expect(error.reason).toBe("timeout");
      }
      expect(settledAtOffsetMillis).toBe(30_000);
    });

    it("starts nothing for a lookup that was already aborted", async () => {
      const controller = new AbortController();
      controller.abort();

      await expect(
        discoverSsoConfig("dfinity.org", controller.signal),
      ).rejects.toThrow("SSO discovery aborted");

      expect(anonymousActor.discover_sso).not.toHaveBeenCalled();
      expect(anonymousActor.get_sso_discovery_status).not.toHaveBeenCalled();
    });

    it("makes no further call once aborted during a wait", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Pending: null,
      });

      const controller = new AbortController();
      const settled = discoverSsoConfig("dfinity.org", controller.signal).catch(
        (e: unknown) => e,
      );
      // One `discover_sso`, Pending, then parked in the wait before the next read.
      await vi.advanceTimersByTimeAsync(499);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);

      controller.abort();
      await vi.advanceTimersByTimeAsync(60_000);

      const error = await settled;
      expect(error).toBeInstanceOf(Error);
      expect(error).toHaveProperty("message", "SSO discovery aborted");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);
    });

    it("ends with the abort error once aborted while a discover_sso response is outstanding", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousActor.discover_sso).mockReturnValue(
        new Promise<undefined>(() => undefined),
      );
      vi.mocked(anonymousActor.get_sso_discovery_status).mockResolvedValue({
        Pending: null,
      });

      const controller = new AbortController();
      const settled = discoverSsoConfig("dfinity.org", controller.signal).catch(
        (e: unknown) => e,
      );
      await vi.advanceTimersByTimeAsync(0);
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);

      controller.abort();
      await vi.advanceTimersByTimeAsync(0);

      const error = await settled;
      expect(error).toBeInstanceOf(Error);
      expect(error).toHaveProperty("message", "SSO discovery aborted");
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);
    });

    it("ends with the abort error once aborted while a status response is outstanding", async () => {
      vi.useFakeTimers();
      vi.mocked(anonymousActor.get_sso_discovery_status).mockReturnValue(
        new Promise<SsoDiscoveryStatus>(() => undefined),
      );

      const controller = new AbortController();
      const settled = discoverSsoConfig("dfinity.org", controller.signal).catch(
        (e: unknown) => e,
      );
      await vi.advanceTimersByTimeAsync(0);
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);

      controller.abort();
      await vi.advanceTimersByTimeAsync(0);

      const error = await settled;
      expect(error).toBeInstanceOf(Error);
      expect(error).toHaveProperty("message", "SSO discovery aborted");
    });

    it("ends with the abort error once aborted during a status read, even when that read resolves", async () => {
      let resolveStatus: (status: SsoDiscoveryStatus) => void = () => undefined;
      vi.mocked(anonymousActor.get_sso_discovery_status).mockReturnValue(
        new Promise((resolve) => {
          resolveStatus = resolve;
        }),
      );

      const controller = new AbortController();
      const settled = discoverSsoConfig("dfinity.org", controller.signal).catch(
        (e: unknown) => e,
      );
      await vi.waitFor(() =>
        expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(
          1,
        ),
      );
      controller.abort();
      resolveStatus({ Resolved: DISCOVERY });

      const error = await settled;
      expect(error).toBeInstanceOf(Error);
      expect(error).toHaveProperty("message", "SSO discovery aborted");
      expect(anonymousActor.discover_sso).toHaveBeenCalledTimes(1);
      expect(anonymousActor.get_sso_discovery_status).toHaveBeenCalledTimes(1);
    });
  });
});
