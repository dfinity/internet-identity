import { Principal } from "@icp-sdk/core/principal";

/**
 * Helper function to compare two URL origins to check if they're the same.
 * This normalizes the URLs and compares their protocol, hostname, and port.
 *
 * @param urlA - The first URL to compare
 * @param urlB - The second URL to compare
 * @returns True if both origins are the same, false otherwise
 */
export const isSameOrigin = (urlA: string, urlB: string): boolean => {
  try {
    // Parse URLs to get access to their components
    const a = new URL(urlA);
    const b = new URL(urlB);

    // Compare protocol, hostname and port
    return a.origin === b.origin;
  } catch (error) {
    // If URL parsing fails, do a direct string comparison
    console.warn(`Failed to parse URLs for comparison: ${error}`);
    return urlA === urlB;
  }
};

/**
 * The label shown to the user for an origin that acts as a trust anchor — the
 * hostname badge next to app-provided (permissionless) metadata.
 *
 * Ordinary https origins on the default port collapse to their hostname
 * (`https://example.com` becomes `example.com`), which is the form users
 * recognise. Any component that would otherwise be hidden is kept: a
 * non-https scheme, or a non-default port. Those distinguish origins that
 * derive different principals, so `https://example.com` and
 * `https://example.com:8443` must never present the same anchor.
 *
 * @param origin Origin to label, e.g. a postMessage channel origin.
 */
export const originLabel = (origin: string): string => {
  try {
    const url = new URL(origin);
    return url.protocol === "https:" && url.port === ""
      ? url.hostname
      : url.origin;
  } catch {
    // Not parseable as a URL: show it verbatim rather than hiding it.
    return origin;
  }
};

/**
 * The canister gateway domains a canister is reachable on. `ic0.app` comes
 * first because it is the one principals are derived against: `remapToLegacyDomain`
 * collapses the other two onto it so a canister derives one principal
 * regardless of which domain the user arrived through.
 */
const GATEWAY_DOMAINS = ["ic0.app", "icp0.io", "icp.net"] as const;

/** The legacy gateway domain principals are derived against. */
export const LEGACY_GATEWAY_DOMAIN = GATEWAY_DOMAINS[0];

/**
 * Matches an origin on a canister gateway domain, capturing the subdomain (with an
 * optional `.raw` label) and the gateway domain it was reached through. The
 * subdomain is a canister id or a name such as `nns`.
 *
 * `remapToLegacyDomain` normalizes both onto {@link LEGACY_GATEWAY_DOMAIN};
 * {@link isCanisterId} tells them apart.
 */
export const GATEWAY_ORIGIN_REGEX =
  /^https:\/\/(?<subdomain>[\w-]+(?:\.raw)?)\.(?<domain>ic0\.app|icp0\.io|icp\.net)$/;

/** The `.raw` label of a gateway origin's subdomain, which names the endpoint that
 *  serves the canister's responses without certification. */
const RAW_LABEL_REGEX = /\.raw$/;

/**
 * Whether `label`, the subdomain of a gateway origin without `.raw`, is a canister id
 * rather than a name.
 *
 * Each gateway domain may point a name at a different canister (`nns.ic0.app` and
 * `nns.icp.net`), while a canister id is the same canister on all of them. So only
 * a canister id may be read or opened on another gateway domain.
 */
const isCanisterId = (label: string): boolean => {
  try {
    Principal.fromText(label);
    return true;
  } catch {
    return false;
  }
};

/** Where an app is shown, opened and read from, never its uncertified raw endpoint: a
 *  canister id on any gateway domain is at `https://<canister id>.icp.net`, which serves
 *  every canister, a name on a gateway domain is at `https://<name>.<gateway domain>`,
 *  and any other origin is as it stands. The app's metadata document (name and logo) is
 *  not looked up here but at the origin as given, `.raw` included. */
export const appUrl = (origin: string): string => {
  const groups = origin.match(GATEWAY_ORIGIN_REGEX)?.groups;
  if (groups === undefined) {
    return origin;
  }
  const label = groups.subdomain.replace(RAW_LABEL_REGEX, "");
  const domain = isCanisterId(label) ? "icp.net" : groups.domain;
  return `https://${label}.${domain}`;
};

/**
 * The same canister's origins on the gateway domains other than the one
 * `origin` uses, in {@link GATEWAY_DOMAINS} order. Empty for anything that is
 * not a canister's own gateway origin (a custom domain, a name on a gateway
 * domain, localhost).
 *
 * These all resolve to the same canister, so they are interchangeable for
 * resources that carry no principal-derivation semantics, and only for those.
 */
export const gatewayOriginTwins = (origin: string): string[] => {
  const groups = origin.match(GATEWAY_ORIGIN_REGEX)?.groups;
  if (groups === undefined) {
    return [];
  }
  const { subdomain, domain } = groups;
  if (!isCanisterId(subdomain.replace(RAW_LABEL_REGEX, ""))) {
    return [];
  }
  return GATEWAY_DOMAINS.filter((candidate) => candidate !== domain).map(
    (candidate) => `https://${subdomain}.${candidate}`,
  );
};

// In order to give dapps a stable principal regardless whether they use the legacy (ic0.app) or
// any of the newer canister gateway domains (icp0.io, icp.net) we map back the derivation origin
// to the ic0.app domain.
/** As many entries as Internet Identity accepts in an app's
 *  `/.well-known/ii-alternative-origins`, wherever that document is read. Here
 *  rather than beside either reader, because a service worker reads it too and
 *  cannot import the page-only modules the other reader sits in. */
export const MAX_ALTERNATIVE_ORIGINS = 100;

export const remapToLegacyDomain = (origin: string): string => {
  const groups = origin.match(GATEWAY_ORIGIN_REGEX)?.groups;
  if (groups === undefined || groups.domain === LEGACY_GATEWAY_DOMAIN) {
    return origin;
  }
  return `https://${groups.subdomain}.${LEGACY_GATEWAY_DOMAIN}`;
};
