//! SSO (discoverable) OpenID providers — the second JWK source of truth.
//!
//! Unlike configured providers (timers + stable storage), SSO discovery and
//! JWKS are fetched on demand and cached in memory, never persisted. A sign-in
//! supplies the discovery domain; the canister resolves it through two
//! single-flight caches and verification reads the result. No background
//! timers, no per-domain fan-out — the two caches *are* the lookup path:
//!
//! ```text
//! domain   ─[discovery cache]─▶ { issuer, client_id, jwks_uri, auth_endpoint, scopes, name }
//! jwks_uri ─[JWKS cache]──────▶ keys
//! ```
//!
//! A caller-supplied discovery domain is validated as a bare authority (see
//! `validate_discovery_domain`); there is no domain allowlist.

use super::domain::Domain;
use super::verify::{Descriptor, SsoProvider};
use super::OpenIDJWTVerificationError;
use crate::openid::AudClaim;
use crate::origin::ApplicationOrigin;
use crate::single_flight_cache::{
    self, CacheConfig, Cached, FillOutcome, RetryBackoff, SingleFlightCache,
};
use crate::HOUR_NS;
use identity_jose::jwk::Jwk;
use sha2::{Digest, Sha256};
use std::cell::RefCell;

/// Default for the well-known's optional `stable_identifier_claim`. `sub` is the
/// OIDC subject claim; when an org's `sub` is the same across its OIDC clients,
/// II keys identity on it directly (no bridge). An org with a pairwise `sub`
/// (a different value per client, e.g. Entra) overrides this with a claim that
/// is stable across clients (e.g. `oid`).
pub(super) const DEFAULT_STABLE_IDENTIFIER_CLAIM: &str = "sub";

/// The non-default stable-identifier claim, or `None` for a `sub` org (which
/// keys identity on the token `sub` directly and needs no bridge).
pub(super) fn non_default_stable_claim(claim: &str) -> Option<String> {
    (claim != DEFAULT_STABLE_IDENTIFIER_CLAIM).then(|| claim.to_string())
}

/// Default session length for an org that doesn't set `session_max_age_seconds`
/// in its well-known: how long II's assertions about a user stay valid before
/// they authenticate against the org's IdP again.
pub(super) const DEFAULT_SESSION_MAX_AGE_NS: u64 = 8 * HOUR_NS;

/// Max `app_clients` entries accepted from an org's well-known. The parsed map
/// is retained in the in-memory SSO discovery cache (one per cached domain), so
/// this bounds its heap footprint there — a generous per-org ceiling. An
/// over-cap map is rejected, never truncated (see `validate_app_clients`).
pub(super) const MAX_APP_CLIENTS: usize = 100;

/// Maximum length of an app_clients client_id.
const MAX_APP_CLIENT_ID_LENGTH: usize = 255;

/// Maximum length of an app_clients key (a cleartext origin or `hash:salt`).
const MAX_APP_CLIENT_KEY_LENGTH: usize = 255;

/// Total bytes of `app_clients` keys and client ids accepted from one
/// well-known: room for `MAX_APP_CLIENTS` entries averaging 160 bytes, or for a
/// few entries at the per-field maximums.
const MAX_APP_CLIENTS_BYTES: usize = 16 * 1024;

#[cfg(not(test))]
use crate::state;

// Cache sizing. II runs on a system subnet (HTTP outcalls cost no cycles) and
// ingress flooding is handled by the boundary nodes, so these caches don't need
// to rate-limit outcalls or account for cycles. Their one DDoS-relevant job is
// to keep canister state *bounded and fairly evicted* — the discovery domain
// and `jwks_uri` are caller-controlled and unbounded.
//
// Discovery and JWKS are a single coupled flow (`domain → discovery cache →
// jwks_uri → JWKS cache`): a verification needs *both* the domain's discovery
// entry and its JWKS entry warm. So the two caches share one entry cap rather
// than sizing independently — different caps would just leave one cache
// holding entries the other can't back.
//
// Every retained field is bounded, so an entry's size is bounded regardless of
// the response it was parsed from: a discovery entry holds at most ~2 KiB of
// fixed fields plus its `app_clients` (`MAX_APP_CLIENTS_BYTES` and the vector
// holding them), ~22 KiB in all; a JWKS entry holds at most
// `jwks::JWKS_MAX_KEYS` keys reduced to what verification reads, ~24 KiB.

/// Freshness for both caches: discovery metadata and JWKS change
/// infrequently, so an hour balances freshness against outcall volume.
const FRESH_FOR_SECONDS: u64 = 60 * 60;
/// How long a discovery result is kept past freshness. A sign-in through a
/// domain seen in this window starts from the cached result while it refreshes,
/// instead of waiting on the two-hop fetch.
const DISCOVERY_STALE_FOR_SECONDS: u64 = 7 * 24 * 60 * 60;
/// How long a key set is kept past freshness. Short, so a provider's key
/// rotation is picked up within this window.
const JWKS_STALE_FOR_SECONDS: u64 = 60 * 60;
/// How long past freshness either cache keeps serving its last-good value once
/// a refresh has failed, before failing the caller.
const STALE_IF_ERROR_FOR_SECONDS: u64 = 60 * 60;
/// Shared LRU cap for both SSO caches — they back one coupled flow, so one
/// budget keeps them coherent (this many domains cached end-to-end,
/// discovery → keys). Worst case 5k × (~22 KiB + ~24 KiB) ≈ 230 MB — about
/// 7-8 % of the ~3 GB Wasm heap, leaving the bulk for core II operations while
/// keeping wide headroom so a flood of distinct domains can't evict the
/// providers real users rely on.
const SSO_CACHE_MAX_ENTRIES: usize = 5_000;
const RETRY_BASE_SECONDS: u64 = 60;
const RETRY_MULTIPLIER: u64 = 2;
const ABANDON_FILL_AFTER_SECONDS: u64 = 120;

/// Response-size cap for the two discovery hops (`ii-openid-configuration` and
/// the OIDC discovery document). Sized to fit `MAX_APP_CLIENTS_BYTES` of
/// `app_clients` plus the JSON around them, with headroom.
#[cfg(not(test))]
const DISCOVERY_MAX_RESPONSE_BYTES: u64 = 64 * 1024;
/// The scopes II requests. A provider's `scopes_supported` is kept only as far
/// as it lists these, and all of them are assumed when it advertises none.
const REQUESTED_SCOPES: [&str; 3] = ["openid", "profile", "email"];

/// Maximum length of the client_id from the well-known.
#[cfg(not(test))]
const MAX_CLIENT_ID_LENGTH: usize = 255;
/// Maximum length of the issuer from the OIDC configuration.
#[cfg(not(test))]
const MAX_ISSUER_LENGTH: usize = 255;
/// Maximum length of the jwks_uri from the OIDC configuration.
#[cfg(not(test))]
const MAX_JWKS_URI_LENGTH: usize = 255;
/// Maximum length of the authorization_endpoint from the OIDC configuration.
#[cfg(not(test))]
const MAX_AUTHORIZATION_ENDPOINT_LENGTH: usize = 255;
/// Maximum length of the stable_identifier_claim from the well-known.
#[cfg(not(test))]
const MAX_STABLE_IDENTIFIER_CLAIM_LENGTH: usize = 255;
/// Maximum length of the display name from the well-known.
#[cfg(not(test))]
const MAX_SSO_NAME_LENGTH: usize = 255;

/// The result of resolving a discovery domain (hop 1 + hop 2). Carries
/// everything the redemption path needs (`issuer`, `jwks_uri`) and everything
/// the sign-in initiation path needs (`authorization_endpoint`, `scopes`,
/// `client_id`, `name`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct DiscoveredConfig {
    pub issuer: String,
    /// The org's primary OIDC client; identity is keyed on it.
    pub client_id: String,
    pub jwks_uri: String,
    pub authorization_endpoint: String,
    pub scopes: Vec<String>,
    pub name: Option<String>,
    pub app_clients: Vec<AppClient>,
    /// When true, an origin not in `app_clients` is denied.
    pub gate_all_apps: bool,
    /// Claim holding the cross-client-stable identifier (default `sub`).
    pub stable_identifier_claim: String,
    /// How long a sign-in through this domain stays valid, in nanoseconds.
    /// Seconds exist only in the well-known and its parser; everything from
    /// here on is nanoseconds.
    pub session_max_age_ns: u64,
}

/// One `origin -> client_id` entry from `app_clients`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct AppClient {
    pub key: AppClientKey,
    pub client_id: String,
}

/// An `app_clients` key: a cleartext origin or a salted hash
/// (`sha256(origin || salt)` hex + hex `salt`). Both designate an
/// [`ApplicationOrigin`]: a cleartext key is held in that form, and a hashed
/// key is the hash of any spelling that folds onto it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum AppClientKey {
    Cleartext(ApplicationOrigin),
    Hashed { hash: String, salt: String },
}

impl AppClientKey {
    /// Parse a raw `app_clients` key: hashed iff it has the exact `<hex>:<hex>`
    /// shape, else a cleartext origin, which must be a bare origin.
    fn parse(raw: &str) -> Result<Self, String> {
        if let Some((hash, salt)) = raw.split_once(':') {
            let is_hex = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_hexdigit());
            if is_hex(hash) && is_hex(salt) {
                return Ok(AppClientKey::Hashed {
                    hash: hash.to_ascii_lowercase(),
                    salt: salt.to_string(),
                });
            }
        }
        let origin = ApplicationOrigin::try_from(raw)
            .map_err(|reason| format!("app_clients key is not an origin: {reason}"))?;
        Ok(AppClientKey::Cleartext(origin))
    }

    /// Does this key designate `origin`?
    fn matches(&self, origin: &ApplicationOrigin) -> bool {
        match self {
            AppClientKey::Cleartext(key_origin) => key_origin == origin,
            AppClientKey::Hashed { hash, salt } => origin.spellings().iter().any(|spelling| {
                let mut hasher = Sha256::new();
                hasher.update(spelling.as_bytes());
                hasher.update(salt.as_bytes());
                let computed = hex::encode(hasher.finalize());
                computed.eq_ignore_ascii_case(hash)
            }),
        }
    }

    /// Do this key and `other_key` designate the same origin, as far as their
    /// forms let it be known? Two hashed keys with different salts can't be
    /// compared, and count as distinct.
    fn designates_same_origin_as(&self, other_key: &AppClientKey) -> bool {
        use AppClientKey::*;
        match (self, other_key) {
            (Cleartext(origin), Cleartext(other_origin)) => origin == other_origin,
            (Cleartext(origin), hashed_key @ Hashed { .. }) => hashed_key.matches(origin),
            (hashed_key @ Hashed { .. }, Cleartext(origin)) => hashed_key.matches(origin),
            (
                Hashed { hash, salt },
                Hashed {
                    hash: other_hash,
                    salt: other_salt,
                },
            ) => hash == other_hash && salt == other_salt,
        }
    }
}

/// Why an origin is denied a client.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum Forbidden {
    /// The origin is not listed in `app_clients` and `gate_all_apps` is set.
    Unlisted,
    /// Keys in `app_clients` that match the origin name different client ids.
    ConflictingClients,
}

/// Parse the raw `app_clients` map, rejecting (never truncating) a map over
/// `MAX_APP_CLIENTS` entries or `MAX_APP_CLIENTS_BYTES` — truncation could
/// silently drop a gated origin into the open fallback. For the same reason two
/// keys designating one origin with different client ids reject the whole map.
/// A key that is neither a hashed key nor a bare origin designates no origin:
/// its entry is skipped and the other entries still apply.
pub(super) fn validate_app_clients(
    entries: &std::collections::HashMap<String, String>,
) -> Result<Vec<AppClient>, String> {
    if entries.len() > MAX_APP_CLIENTS {
        return Err(format!(
            "app_clients exceeds the {MAX_APP_CLIENTS}-entry cap ({} entries)",
            entries.len()
        ));
    }
    let bytes: usize = entries
        .iter()
        .map(|(key, client_id)| key.len() + client_id.len())
        .sum();
    if bytes > MAX_APP_CLIENTS_BYTES {
        return Err(format!(
            "app_clients exceeds the {MAX_APP_CLIENTS_BYTES}-byte cap ({bytes} bytes)"
        ));
    }
    let mut app_clients = Vec::with_capacity(entries.len());
    for (key, client_id) in entries {
        if key.len() > MAX_APP_CLIENT_KEY_LENGTH {
            return Err(format!(
                "app_clients key exceeds the {MAX_APP_CLIENT_KEY_LENGTH}-byte cap"
            ));
        }
        if client_id.len() > MAX_APP_CLIENT_ID_LENGTH {
            return Err(format!(
                "app_clients client_id exceeds the {MAX_APP_CLIENT_ID_LENGTH}-byte cap"
            ));
        }
        let Ok(key) = AppClientKey::parse(key) else {
            continue;
        };
        app_clients.push(AppClient {
            key,
            client_id: client_id.clone(),
        });
    }
    check_one_client_per_origin(&app_clients)?;
    Ok(app_clients)
}

/// Refuse `app_clients` in which two keys designate the same origin with
/// different client ids, so the client an origin resolves to never depends on
/// the order the entries are read in. Pairwise over at most `MAX_APP_CLIENTS`
/// entries.
fn check_one_client_per_origin(app_clients: &[AppClient]) -> Result<(), String> {
    let mut remaining_app_clients = app_clients;
    while let Some((app_client, other_app_clients)) = remaining_app_clients.split_first() {
        for other_app_client in other_app_clients {
            if app_client.client_id != other_app_client.client_id
                && app_client
                    .key
                    .designates_same_origin_as(&other_app_client.key)
            {
                return Err(
                    "app_clients lists one origin under two different client ids".to_string(),
                );
            }
        }
        remaining_app_clients = other_app_clients;
    }
    Ok(())
}

/// The [`REQUESTED_SCOPES`] a provider advertises in `scopes_supported`, each
/// once and in its order; all of them when it advertises none.
pub(super) fn requested_scopes(scopes_supported: Option<Vec<String>>) -> Vec<String> {
    let Some(scopes) = scopes_supported.filter(|scopes| !scopes.is_empty()) else {
        return REQUESTED_SCOPES.iter().map(|s| (*s).to_string()).collect();
    };
    let mut requested: Vec<String> = Vec::new();
    for scope in &scopes {
        if REQUESTED_SCOPES.contains(&scope.as_str()) && !requested.contains(scope) {
            requested.push(scope.clone());
        }
    }
    requested
}

impl DiscoveredConfig {
    /// The client id `origin` signs in against: its per-app client if listed in
    /// `app_clients`, else the org's primary client — unless `gate_all_apps`
    /// denies an unlisted origin (`Forbidden::Unlisted`). An origin that keys
    /// matching it list under different client ids is denied whatever
    /// `gate_all_apps` says (`Forbidden::ConflictingClients`): hashed keys
    /// with different salts, or hashed from different gateway spellings, can't be
    /// compared when the map is validated, only when an origin matches them.
    pub(super) fn resolve_client_for_origin(
        &self,
        origin: &ApplicationOrigin,
    ) -> Result<String, Forbidden> {
        let mut listed_client_id: Option<&String> = None;
        for app in &self.app_clients {
            if !app.key.matches(origin) {
                continue;
            }
            match listed_client_id {
                Some(client_id) if *client_id != app.client_id => {
                    return Err(Forbidden::ConflictingClients)
                }
                _ => listed_client_id = Some(&app.client_id),
            }
        }
        if let Some(client_id) = listed_client_id {
            return Ok(client_id.clone());
        }
        if self.gate_all_apps {
            Err(Forbidden::Unlisted)
        } else {
            Ok(self.client_id.clone())
        }
    }
}

type DiscoveryCache = SingleFlightCache<String, DiscoveredConfig, String>;
type JwksCache = SingleFlightCache<String, Vec<Jwk>, String>;

thread_local! {
    static DISCOVERY_CACHE: RefCell<DiscoveryCache> = RefCell::new(new_discovery_cache());
    static JWKS_CACHE: RefCell<JwksCache> = RefCell::new(new_jwks_cache());
}

fn cache_config(stale_for: u64) -> CacheConfig {
    CacheConfig {
        fresh_for: FRESH_FOR_SECONDS,
        stale_for,
        stale_if_error_for: STALE_IF_ERROR_FOR_SECONDS,
        max_entries: SSO_CACHE_MAX_ENTRIES,
        backoff: RetryBackoff::new(RETRY_BASE_SECONDS, RETRY_MULTIPLIER),
        abandon_fill_after: ABANDON_FILL_AFTER_SECONDS,
    }
}

fn new_discovery_cache() -> DiscoveryCache {
    SingleFlightCache::new(discovery_fill, cache_config(DISCOVERY_STALE_FOR_SECONDS))
}

fn new_jwks_cache() -> JwksCache {
    SingleFlightCache::new(jwks_fill, cache_config(JWKS_STALE_FOR_SECONDS))
}

// ---------------------------------------------------------------------------
// Lookup paths.
// ---------------------------------------------------------------------------

/// Drive the on-demand fetches for `domain` forward: ensure the discovery fill
/// is running, and once discovery has resolved, ensure the JWKS fill for its
/// `jwks_uri` is running too. Only an update may call this — it can spawn the
/// outcalls the fills make. Reads ([`peek_discovery`], [`read_jwks`]) stay
/// peek-only, so a query never needs this and never spawns.
pub(super) fn prefetch(domain: &Domain) {
    if let Cached::Ready(discovery_config) =
        single_flight_cache::get(&DISCOVERY_CACHE, domain.as_str().to_string())
    {
        single_flight_cache::get(&JWKS_CACHE, discovery_config.jwks_uri);
    }
}

/// Read the cached discovery result for `domain`, peek-only (never spawns) so
/// it's safe from a query. `Pending` means no cached value yet.
pub(super) fn peek_discovery(domain: &Domain) -> Cached<DiscoveredConfig> {
    single_flight_cache::peek(&DISCOVERY_CACHE, &domain.as_str().to_string())
}

/// When the discovery fetch for `domain` is retried, in absolute nanoseconds,
/// while it is parked after a failed fetch and has no value to serve. Peek-only.
pub(super) fn discovery_retry_at_ns(domain: &Domain) -> Option<u64> {
    single_flight_cache::retry_at(&DISCOVERY_CACHE, &domain.as_str().to_string())
        .map(|retry_at_secs| retry_at_secs.saturating_mul(1_000_000_000))
}

/// Resolve an SSO domain into a verify descriptor + `jwks_uri` from the cached
/// discovery result, cross-checking the JWT's issuer against the discovered
/// issuer. Peek-only.
pub(super) fn resolve(
    domain: &Domain,
    jwt_iss: &str,
    jwt_aud: &AudClaim,
) -> Result<Cached<(Descriptor, String)>, OpenIDJWTVerificationError> {
    let discovery_config = match peek_discovery(domain) {
        Cached::Pending => return Ok(Cached::Pending),
        Cached::Ready(discovery_config) => discovery_config,
    };
    if !jwt_aud.matches(&discovery_config.client_id) {
        return Err(OpenIDJWTVerificationError::GenericError(format!(
            "JWT audience '{jwt_aud}' does not match discovered client_id '{}' for domain '{domain}'",
            discovery_config.client_id
        )));
    }

    if discovery_config.issuer != jwt_iss {
        return Err(OpenIDJWTVerificationError::GenericError(format!(
            "JWT issuer '{jwt_iss}' does not match discovered issuer '{}' for domain '{domain}'",
            discovery_config.issuer
        )));
    }
    let descriptor = Descriptor {
        issuer: discovery_config.issuer,
        client_id: discovery_config.client_id,
        sso: Some(SsoProvider {
            domain: domain.clone(),
            name: discovery_config.name,
            stable_identifier_claim: non_default_stable_claim(
                &discovery_config.stable_identifier_claim,
            ),
        }),
    };
    Ok(Cached::Ready((descriptor, discovery_config.jwks_uri)))
}

/// Read the cached SSO JWKs for `jwks_uri`. Peek-only.
pub(super) fn read_jwks(jwks_uri: &str) -> Cached<Vec<Jwk>> {
    single_flight_cache::peek(&JWKS_CACHE, &jwks_uri.to_string())
}

// ---------------------------------------------------------------------------
// Discovery-domain validation + scheme selection.
// ---------------------------------------------------------------------------

/// Deploy flag: when set, discovery outcalls to loopback hosts may use plain
/// `http` (so e2e can point at local mock IdPs). See
/// `InternetIdentityInit::sso_allow_insecure_discovery`. Non-loopback hosts
/// always require `https` regardless.
fn sso_allow_insecure_discovery() -> bool {
    #[cfg(not(test))]
    {
        state::persistent_state(|ps| ps.sso_allow_insecure_discovery).unwrap_or(false)
    }
    #[cfg(test)]
    {
        tests::TEST_ALLOW_INSECURE.with_borrow(|b| *b)
    }
}

/// `http` discovery is permitted only for a loopback host, and only when the
/// `sso_allow_insecure_discovery` deploy flag is set (e2e mock IdPs). Every
/// other host — and everything in production, where the flag is off — requires
/// `https`, so an un-flagged caller can never trigger an `http` outcall.
fn allow_insecure_scheme(host: &str) -> bool {
    sso_allow_insecure_discovery() && crate::utils::is_loopback_host(host)
}

// ---------------------------------------------------------------------------
// Two-hop discovery fill.
// ---------------------------------------------------------------------------

/// II-specific SSO indirection document served at
/// `{domain}/.well-known/ii-openid-configuration`.
#[cfg(not(test))]
#[derive(serde::Deserialize)]
struct IIOpenIdConfiguration {
    client_id: String,
    openid_configuration: String,
    #[serde(default)]
    name: Option<String>,
    /// Per-app clients: `origin -> client_id`.
    #[serde(default)]
    app_clients: std::collections::HashMap<String, String>,
    /// Default-deny an origin not in `app_clients`.
    #[serde(default)]
    gate_all_apps: bool,
    /// Cross-client-stable identifier claim (default `sub`).
    #[serde(default)]
    stable_identifier_claim: Option<String>,
    /// How long a sign-in stays valid, in seconds. The only place seconds
    /// appear: `validate_session_max_age` converts once, to nanoseconds.
    #[serde(default)]
    session_max_age_seconds: Option<u64>,
}

/// OIDC discovery document — only the fields the canister needs.
#[cfg(not(test))]
#[derive(serde::Deserialize)]
struct DiscoveryDocument {
    issuer: String,
    jwks_uri: String,
    authorization_endpoint: String,
    #[serde(default)]
    scopes_supported: Option<Vec<String>>,
}

/// The hop-1 document once every field has been checked, bounded, defaulted and
/// converted. Produced only by [`validate_ii_config`], which consumes the raw
/// [`IIOpenIdConfiguration`], so nothing downstream can reach an unvalidated
/// field by accident.
#[cfg(not(test))]
struct ValidatedIIOpenIdConfiguration {
    client_id: String,
    /// The hop-2 URL, checked before it is fetched.
    openid_configuration: String,
    name: Option<String>,
    app_clients: Vec<AppClient>,
    gate_all_apps: bool,
    stable_identifier_claim: String,
    session_max_age_ns: u64,
}

/// Validate the untrusted well-known configuration: bound its lengths, parse its
/// `app_clients` keys, default its stable-identifier claim, and convert its
/// session length to nanoseconds.
#[cfg(not(test))]
fn validate_ii_config(
    config: IIOpenIdConfiguration,
) -> Result<ValidatedIIOpenIdConfiguration, String> {
    if config.client_id.len() > MAX_CLIENT_ID_LENGTH {
        return Err(format!(
            "SSO client_id exceeds {MAX_CLIENT_ID_LENGTH} bytes"
        ));
    }
    if config
        .name
        .as_ref()
        .is_some_and(|name| name.len() > MAX_SSO_NAME_LENGTH)
    {
        return Err(format!("SSO name exceeds {MAX_SSO_NAME_LENGTH} bytes"));
    }
    let openid_configuration = validate_discovery_url(config.openid_configuration)?;
    let app_clients = validate_app_clients(&config.app_clients)?;
    let session_max_age_ns = validate_session_max_age(config.session_max_age_seconds)?;
    if config
        .stable_identifier_claim
        .as_ref()
        .is_some_and(|claim| claim.len() > MAX_STABLE_IDENTIFIER_CLAIM_LENGTH)
    {
        return Err(format!(
            "SSO stable_identifier_claim exceeds {MAX_STABLE_IDENTIFIER_CLAIM_LENGTH} bytes"
        ));
    }
    let stable_identifier_claim = config
        .stable_identifier_claim
        .filter(|claim| !claim.is_empty())
        .unwrap_or_else(|| DEFAULT_STABLE_IDENTIFIER_CLAIM.to_string());

    Ok(ValidatedIIOpenIdConfiguration {
        client_id: config.client_id,
        openid_configuration,
        name: config.name,
        app_clients,
        gate_all_apps: config.gate_all_apps,
        stable_identifier_claim,
        session_max_age_ns,
    })
}

/// Convert `session_max_age_seconds` from the well-known into nanoseconds,
/// rejecting a value that is zero or over the delegation ceiling. This is the
/// only seconds-to-nanoseconds conversion in the SSO path: an invalid value is
/// rejected here, so it never reaches the cache as a nanosecond number.
fn validate_session_max_age(seconds: Option<u64>) -> Result<u64, String> {
    const NS_PER_SECOND: u64 = 1_000_000_000;
    let Some(seconds) = seconds else {
        return Ok(DEFAULT_SESSION_MAX_AGE_NS);
    };
    if seconds == 0 {
        return Err("SSO session_max_age_seconds must be greater than zero".to_string());
    }
    // `checked_mul` rather than saturating: a garbage value must be rejected,
    // not silently clamped to the ceiling.
    let max_age_ns = seconds
        .checked_mul(NS_PER_SECOND)
        .ok_or_else(|| format!("SSO session_max_age_seconds is out of range: {seconds}"))?;
    if max_age_ns > crate::delegation::MAX_EXPIRATION_PERIOD_NS {
        return Err(format!(
            "SSO session_max_age_seconds exceeds the {} second maximum",
            crate::delegation::MAX_EXPIRATION_PERIOD_NS / NS_PER_SECOND
        ));
    }
    Ok(max_age_ns)
}

/// The hop-2 document once its URLs have been checked against each other and
/// against the hop-1 URL, its lengths bounded and its scopes reduced to the
/// ones II requests. Produced only by [`validate_discovery_document`], which
/// consumes the raw [`DiscoveryDocument`].
#[cfg(not(test))]
struct ValidatedDiscoveryDocument {
    issuer: String,
    jwks_uri: String,
    authorization_endpoint: String,
    scopes: Vec<String>,
}

/// Validate the untrusted OIDC discovery document against the hop-1 document it
/// was fetched from: bound its lengths, enforce the host relationships, and
/// keep the scopes II requests. Takes the validated hop-1 document, so the URL
/// the self-assertion checks compare against is itself already checked.
#[cfg(not(test))]
fn validate_discovery_document(
    doc: DiscoveryDocument,
    ii_config: &ValidatedIIOpenIdConfiguration,
) -> Result<ValidatedDiscoveryDocument, String> {
    let openid_configuration = &ii_config.openid_configuration;
    if doc.issuer.len() > MAX_ISSUER_LENGTH {
        return Err(format!("SSO issuer exceeds {MAX_ISSUER_LENGTH} bytes"));
    }
    if doc.jwks_uri.len() > MAX_JWKS_URI_LENGTH {
        return Err(format!("SSO jwks_uri exceeds {MAX_JWKS_URI_LENGTH} bytes"));
    }
    if doc.authorization_endpoint.len() > MAX_AUTHORIZATION_ENDPOINT_LENGTH {
        return Err(format!(
            "SSO authorization_endpoint exceeds {MAX_AUTHORIZATION_ENDPOINT_LENGTH} bytes"
        ));
    }
    // The discovered issuer's host must match the openid_configuration host
    // (standard OIDC self-assertion; defends against a compromised hop-1 that
    // points jwks_uri at an unrelated issuer). The discovery domain itself is
    // allowed to differ — it hosts a custom SSO indirection.
    validate_issuer_host(openid_configuration, &doc.issuer)?;
    let jwks_uri = validate_discovery_url(doc.jwks_uri)?;
    // The authorization_endpoint must live on the same host as the issuer, so a
    // tampered discovery doc can't bounce the user's auth off-host after we've
    // committed to a provider.
    validate_same_host(&doc.issuer, &doc.authorization_endpoint)?;
    let authorization_endpoint = validate_discovery_url(doc.authorization_endpoint)?;

    Ok(ValidatedDiscoveryDocument {
        issuer: doc.issuer,
        jwks_uri,
        authorization_endpoint,
        scopes: requested_scopes(doc.scopes_supported),
    })
}

/// The discovery cache fill: hop 1 (`ii-openid-configuration`) then hop 2 (the
/// standard OIDC discovery document), with host self-assertion checks between
/// them. Errors are surfaced as `Err` (the cache backs off and serves
/// stale-if-error).
#[cfg(not(test))]
async fn discovery_fill(domain: String) -> FillOutcome<DiscoveredConfig, String> {
    // One outcall slot for the whole two-hop fetch. No slot → abandon: the cache
    // records nothing (no backoff) and the next poll retries once capacity frees.
    let Some(_permit) = crate::concurrency::acquire(&DISCOVERY_OUTCALL_LIMIT) else {
        return FillOutcome::Abandoned;
    };
    match discovery_fetch(domain).await {
        Ok(config) => FillOutcome::Ready(config),
        Err(err) => FillOutcome::Failed(err),
    }
}

#[cfg(not(test))]
async fn discovery_fetch(domain: String) -> Result<DiscoveredConfig, String> {
    // Hop 1: fetch /.well-known/ii-openid-configuration. `https` by default; a
    // loopback host may use `http` under the `sso_allow_insecure_discovery` flag
    // (the e2e mock provider, which can't serve TLS).
    let hop1_scheme = scheme_for_host(&domain);
    let hop1_url = format!("{hop1_scheme}://{domain}/.well-known/ii-openid-configuration");
    let ii_config = validate_ii_config(fetch_ii_openid_configuration(hop1_url).await?)?;

    // Hop 2: fetch the standard OIDC discovery document.
    let doc = validate_discovery_document(
        fetch_discovery(ii_config.openid_configuration.clone()).await?,
        &ii_config,
    )?;

    let ValidatedDiscoveryDocument {
        issuer,
        jwks_uri,
        authorization_endpoint,
        scopes,
    } = doc;
    let ValidatedIIOpenIdConfiguration {
        client_id,
        name,
        app_clients,
        gate_all_apps,
        stable_identifier_claim,
        session_max_age_ns,
        ..
    } = ii_config;

    Ok(DiscoveredConfig {
        issuer,
        client_id,
        jwks_uri,
        authorization_endpoint,
        scopes,
        name,
        app_clients,
        gate_all_apps,
        stable_identifier_claim,
        session_max_age_ns,
    })
}

/// The JWKS cache fill: fetch and parse the keys at `jwks_uri`.
#[cfg(not(test))]
async fn jwks_fill(jwks_uri: String) -> FillOutcome<Vec<Jwk>, String> {
    // One outcall slot per refresh. No slot → abandon (no backoff), retry later.
    let Some(_permit) = crate::concurrency::acquire(&JWKS_OUTCALL_LIMIT) else {
        return FillOutcome::Abandoned;
    };
    match super::jwks::fetch_jwks(jwks_uri).await {
        Ok(keys) => FillOutcome::Ready(keys),
        Err(err) => FillOutcome::Failed(err),
    }
}

// In test builds the fills read from injected state instead of doing outcalls.
#[cfg(test)]
async fn discovery_fill(domain: String) -> FillOutcome<DiscoveredConfig, String> {
    match tests::TEST_DISCOVERY.with_borrow(|m| m.get(&domain).cloned()) {
        Some(config) => FillOutcome::Ready(config),
        None => FillOutcome::Failed(format!("no test discovery for {domain}")),
    }
}

#[cfg(test)]
async fn jwks_fill(jwks_uri: String) -> FillOutcome<Vec<Jwk>, String> {
    match tests::TEST_JWKS.with_borrow(|m| m.get(&jwks_uri).cloned()) {
        Some(keys) => FillOutcome::Ready(keys),
        None => FillOutcome::Failed(format!("no test jwks for {jwks_uri}")),
    }
}

// ---------------------------------------------------------------------------
// HTTP fetches + URL validation (non-test).
// ---------------------------------------------------------------------------

#[cfg(not(test))]
const DISCOVERY_CALL_CYCLES: u128 = 30_000_000_000;

#[cfg(not(test))]
thread_local! {
    /// Caps how many discovery fetches (the two-hop configuration fetch) run at
    /// once, so a wave of first-time sign-ins doesn't fan out all at the same
    /// moment. The 90s reclaim age is kept above the ~60s outcall timeout so a
    /// still-live call is never reclaimed early. See [`crate::concurrency`].
    static DISCOVERY_OUTCALL_LIMIT: RefCell<crate::concurrency::ConcurrencyLimiter> =
        RefCell::new(crate::concurrency::ConcurrencyLimiter::new(
            crate::concurrency::LimiterConfig { max_concurrent: 80, max_age_secs: 90 },
        ));

    /// Caps how many key-set refreshes run at once (roughly one per provider).
    /// The 90s reclaim age is kept above the ~60s outcall timeout so a still-live
    /// call is never reclaimed early. See [`crate::concurrency`].
    static JWKS_OUTCALL_LIMIT: RefCell<crate::concurrency::ConcurrencyLimiter> =
        RefCell::new(crate::concurrency::ConcurrencyLimiter::new(
            crate::concurrency::LimiterConfig { max_concurrent: 80, max_age_secs: 90 },
        ));
}

#[cfg(not(test))]
async fn fetch_ii_openid_configuration(url: String) -> Result<IIOpenIdConfiguration, String> {
    let body = http_get_json(url).await?;
    serde_json::from_slice::<IIOpenIdConfiguration>(&body)
        .map_err(|_| "Invalid ii-openid-configuration JSON".into())
}

#[cfg(not(test))]
async fn fetch_discovery(discovery_url: String) -> Result<DiscoveryDocument, String> {
    let body = http_get_json(discovery_url).await?;
    serde_json::from_slice::<DiscoveryDocument>(&body).map_err(|_| "Invalid discovery JSON".into())
}

#[cfg(not(test))]
async fn http_get_json(url: String) -> Result<Vec<u8>, String> {
    use ic_cdk::api::management_canister::http_request::{
        http_request_with_closure, CanisterHttpRequestArgument, HttpHeader, HttpMethod,
    };

    let request = CanisterHttpRequestArgument {
        url,
        method: HttpMethod::GET,
        body: None,
        max_response_bytes: Some(DISCOVERY_MAX_RESPONSE_BYTES),
        transform: None,
        headers: vec![
            HttpHeader {
                name: "Accept".into(),
                value: "application/json".into(),
            },
            HttpHeader {
                name: "User-Agent".into(),
                value: "internet_identity_canister".into(),
            },
        ],
    };

    let (response,) =
        http_request_with_closure(request, DISCOVERY_CALL_CYCLES, transform_discovery)
            .await
            .map_err(|(_, err)| err)?;
    Ok(response.body)
}

/// Transform for JSON discovery responses (both hops). Re-serializes
/// deterministically so subnet nodes reach consensus.
#[cfg(not(test))]
#[allow(clippy::needless_pass_by_value)]
fn transform_discovery(
    response: ic_cdk::api::management_canister::http_request::HttpResponse,
) -> ic_cdk::api::management_canister::http_request::HttpResponse {
    use candid::Nat;
    use ic_cdk::api::management_canister::http_request::HttpResponse;

    const HTTP_STATUS_OK: u8 = 200;
    if response.status != HTTP_STATUS_OK {
        return HttpResponse {
            status: response.status,
            headers: vec![],
            body: b"Invalid discovery response status".to_vec(),
        };
    }
    let Ok(doc) = serde_json::from_slice::<serde_json::Value>(response.body.as_slice()) else {
        return HttpResponse {
            status: Nat::from(HTTP_STATUS_OK),
            headers: vec![],
            body: b"Invalid discovery JSON".to_vec(),
        };
    };
    let Ok(body) = serde_json::to_vec(&doc) else {
        return HttpResponse {
            status: Nat::from(HTTP_STATUS_OK),
            headers: vec![],
            body: b"Failed to re-serialize discovery JSON".to_vec(),
        };
    };
    HttpResponse {
        status: Nat::from(HTTP_STATUS_OK),
        headers: vec![],
        body,
    }
}

/// Check that a URL is syntactically valid and uses an acceptable scheme, and
/// hand it back so the caller uses the checked value rather than the input.
/// `https` is always accepted; `http` only when the host is on the SSO allowlist.
#[cfg(not(test))]
fn validate_discovery_url(url: String) -> Result<String, String> {
    let parsed = url::Url::parse(&url).map_err(|e| format!("parse error: {e}"))?;
    match parsed.scheme() {
        "https" => Ok(url),
        "http" => {
            let host = host_with_port(&parsed).ok_or_else(|| format!("URL has no host: {url}"))?;
            if allow_insecure_scheme(&host) {
                Ok(url)
            } else {
                Err(format!(
                    "http scheme not allowed for non-allowlisted host '{host}'"
                ))
            }
        }
        other => Err(format!("expected http(s) scheme, got '{other}'")),
    }
}

/// "host" or "host:port" portion of a URL, lowercased.
#[cfg(not(test))]
fn host_with_port(url: &url::Url) -> Option<String> {
    let host = url.host_str()?.to_lowercase();
    Some(match url.port() {
        Some(p) => format!("{host}:{p}"),
        None => host,
    })
}

/// Scheme for the hop-1 URL: `http` only for a loopback host under the
/// `sso_allow_insecure_discovery` flag (the e2e mock provider, which can't serve
/// TLS); every other host — and everything in production — gets `https`.
fn scheme_for_host(host: &str) -> &'static str {
    if allow_insecure_scheme(host) {
        "http"
    } else {
        "https"
    }
}

/// Validate that `issuer` and the OpenID configuration URL share a host.
#[cfg(not(test))]
fn validate_issuer_host(openid_config_url: &str, issuer: &str) -> Result<(), String> {
    validate_same_host(openid_config_url, issuer)
}

/// Validate that two URLs resolve to the same host (case-insensitive).
#[cfg(not(test))]
fn validate_same_host(reference_url: &str, other_url: &str) -> Result<(), String> {
    let reference_host = url::Url::parse(reference_url)
        .map_err(|e| format!("Invalid URL: {e}"))?
        .host_str()
        .ok_or_else(|| format!("No host in URL: {reference_url}"))?
        .to_lowercase();
    let other_host = url::Url::parse(other_url)
        .map_err(|e| format!("Invalid URL: {e}"))?
        .host_str()
        .ok_or_else(|| format!("No host in URL: {other_url}"))?
        .to_lowercase();
    if reference_host != other_host {
        return Err(format!(
            "Host '{other_host}' does not match expected host '{reference_host}'"
        ));
    }
    Ok(())
}

/// Test-only: reset the SSO caches and warm `domain`'s discovery + JWKS from an
/// injected `DiscoveredConfig`.
#[cfg(test)]
pub(super) fn test_setup_discovery(
    domain: &str,
    discovery_config: DiscoveredConfig,
    jwks: Vec<Jwk>,
) {
    use crate::single_flight_cache::{run_detached, set_test_now};
    set_test_now(1_700_000_000);
    DISCOVERY_CACHE.with(|c| *c.borrow_mut() = new_discovery_cache());
    JWKS_CACHE.with(|c| *c.borrow_mut() = new_jwks_cache());
    tests::TEST_DISCOVERY.with_borrow_mut(|m| {
        m.clear();
        m.insert(domain.to_string(), discovery_config.clone());
    });
    tests::TEST_JWKS.with_borrow_mut(|m| {
        m.clear();
        m.insert(discovery_config.jwks_uri.clone(), jwks);
    });
    // First pass warms discovery; the second warms JWKS now that discovery is Ready.
    let domain = Domain::try_from(domain).expect("a test domain");
    prefetch(&domain);
    run_detached();
    prefetch(&domain);
    run_detached();
}

// ---------------------------------------------------------------------------
// Tests.
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::single_flight_cache::{run_detached, set_test_now};
    use std::collections::HashMap;

    thread_local! {
        pub(super) static TEST_ALLOW_INSECURE: RefCell<bool> = const { RefCell::new(false) };
        pub(super) static TEST_DISCOVERY: RefCell<HashMap<String, DiscoveredConfig>> = RefCell::new(HashMap::new());
        pub(super) static TEST_JWKS: RefCell<HashMap<String, Vec<Jwk>>> = RefCell::new(HashMap::new());
    }

    fn application_origin(origin: &str) -> ApplicationOrigin {
        ApplicationOrigin::try_from(origin).expect("a bare origin")
    }

    fn reset() {
        set_test_now(1_700_000_000);
        TEST_ALLOW_INSECURE.with_borrow_mut(|b| *b = false);
        TEST_DISCOVERY.with_borrow_mut(|m| m.clear());
        TEST_JWKS.with_borrow_mut(|m| m.clear());
        DISCOVERY_CACHE.with(|c| *c.borrow_mut() = new_discovery_cache());
        JWKS_CACHE.with(|c| *c.borrow_mut() = new_jwks_cache());
    }

    #[test]
    fn session_max_age_defaults_when_absent() {
        assert_eq!(
            validate_session_max_age(None),
            Ok(DEFAULT_SESSION_MAX_AGE_NS)
        );
    }

    #[test]
    fn session_max_age_converts_seconds_once() {
        assert_eq!(validate_session_max_age(Some(28_800)), Ok(8 * HOUR_NS));
        assert_eq!(validate_session_max_age(Some(1)), Ok(1_000_000_000));
    }

    #[test]
    fn session_max_age_rejects_zero() {
        assert!(validate_session_max_age(Some(0)).is_err());
    }

    #[test]
    fn session_max_age_rejects_above_the_delegation_ceiling() {
        let max_seconds = crate::delegation::MAX_EXPIRATION_PERIOD_NS / 1_000_000_000;
        assert!(validate_session_max_age(Some(max_seconds)).is_ok());
        assert!(validate_session_max_age(Some(max_seconds + 1)).is_err());
    }

    #[test]
    fn session_max_age_rejects_a_value_that_overflows_nanoseconds() {
        // Rejected outright rather than saturated to the ceiling.
        assert!(validate_session_max_age(Some(u64::MAX)).is_err());
    }

    fn sample_config() -> DiscoveredConfig {
        DiscoveredConfig {
            issuer: "https://idp.example.org".to_string(),
            client_id: "client-123".to_string(),
            jwks_uri: "https://idp.example.org/jwks".to_string(),
            authorization_endpoint: "https://idp.example.org/authorize".to_string(),
            scopes: vec!["openid".to_string()],
            name: Some("Example".to_string()),
            app_clients: vec![],
            gate_all_apps: false,
            stable_identifier_claim: DEFAULT_STABLE_IDENTIFIER_CLAIM.to_string(),
            session_max_age_ns: DEFAULT_SESSION_MAX_AGE_NS,
        }
    }

    fn test_aud_claim() -> AudClaim {
        AudClaim::Single(sample_config().client_id)
    }

    fn domain(value: &str) -> Domain {
        Domain::try_from(value).expect("a test domain")
    }

    fn seed(domain: &str) -> DiscoveredConfig {
        let config = sample_config();
        TEST_DISCOVERY.with_borrow_mut(|m| m.insert(domain.to_string(), config.clone()));
        TEST_JWKS.with_borrow_mut(|m| m.insert(config.jwks_uri.clone(), vec![]));
        config
    }

    mod status {
        use super::*;
        use crate::openid::{app_sso_domain_status, get_sso_discovery_status};
        use internet_identity_interface::internet_identity::types::{
            AppSsoDomainStatus, SsoDiscoveryStatus,
        };

        const NOW_SECS: u64 = 1_700_000_000;

        #[test]
        fn unfetched_domain_is_pending() {
            reset();
            assert_eq!(
                get_sso_discovery_status(&domain("example.org"), None),
                SsoDiscoveryStatus::Pending
            );
            assert_eq!(
                app_sso_domain_status(&domain("example.org")),
                AppSsoDomainStatus::Pending
            );
        }

        #[test]
        fn resolved_domain_is_available_with_its_name() {
            reset();
            seed("example.org");
            prefetch(&domain("example.org"));
            run_detached();
            assert!(matches!(
                get_sso_discovery_status(&domain("example.org"), None),
                SsoDiscoveryStatus::Resolved(_)
            ));
            assert_eq!(
                app_sso_domain_status(&domain("example.org")),
                AppSsoDomainStatus::Available {
                    name: Some("Example".to_string())
                }
            );
        }

        #[test]
        fn failed_fetch_fails_until_its_retry() {
            reset();
            prefetch(&domain("example.org")); // nothing seeded: the fill fails
            run_detached();
            let retry_after = Some((NOW_SECS + RETRY_BASE_SECONDS) * 1_000_000_000);
            assert_eq!(
                get_sso_discovery_status(&domain("example.org"), None),
                SsoDiscoveryStatus::Failed {
                    retry_after,
                    reason: None
                }
            );
            assert_eq!(
                app_sso_domain_status(&domain("example.org")),
                AppSsoDomainStatus::Unavailable {
                    retry_after,
                    reason: None
                }
            );

            // Once the backoff ends a retry is due, which reads as pending.
            set_test_now(NOW_SECS + RETRY_BASE_SECONDS);
            assert_eq!(
                get_sso_discovery_status(&domain("example.org"), None),
                SsoDiscoveryStatus::Pending
            );
        }

        #[test]
        fn failed_refresh_keeps_a_cached_result_resolved() {
            reset();
            seed("example.org");
            prefetch(&domain("example.org"));
            run_detached();
            TEST_DISCOVERY.with_borrow_mut(|m| m.clear());

            set_test_now(NOW_SECS + FRESH_FOR_SECONDS);
            prefetch(&domain("example.org"));
            run_detached();

            assert!(matches!(
                get_sso_discovery_status(&domain("example.org"), None),
                SsoDiscoveryStatus::Resolved(_)
            ));
        }
    }

    #[test]
    fn discover_sso_fetches_an_expired_jwks_for_a_cached_discovery() {
        reset();
        let config = seed("example.org");
        prefetch(&domain("example.org"));
        run_detached();
        set_test_now(1_700_000_000 + FRESH_FOR_SECONDS + JWKS_STALE_FOR_SECONDS);
        assert!(matches!(read_jwks(&config.jwks_uri), Cached::Pending));

        prefetch(&domain("example.org"));
        run_detached();

        assert!(matches!(read_jwks(&config.jwks_uri), Cached::Ready(_)));
    }

    #[test]
    fn discovery_outlives_the_jwks() {
        reset();
        let config = seed("example.org");
        prefetch(&domain("example.org"));
        run_detached();

        set_test_now(1_700_000_000 + FRESH_FOR_SECONDS + DISCOVERY_STALE_FOR_SECONDS - 1);

        assert!(matches!(
            peek_discovery(&domain("example.org")),
            Cached::Ready(_)
        ));
        assert!(matches!(read_jwks(&config.jwks_uri), Cached::Pending));
    }

    #[test]
    fn failed_discovery_refresh_stops_serving_an_old_result() {
        reset();
        seed("example.org");
        prefetch(&domain("example.org"));
        run_detached();
        TEST_DISCOVERY.with_borrow_mut(|m| m.clear());

        set_test_now(1_700_000_000 + FRESH_FOR_SECONDS + 24 * 60 * 60);
        prefetch(&domain("example.org"));
        run_detached();

        assert!(matches!(
            peek_discovery(&domain("example.org")),
            Cached::Pending
        ));
    }

    #[test]
    fn http_scheme_requires_insecure_flag_and_loopback() {
        reset();
        // Default (flag off): https for every host, loopback included.
        assert_eq!(scheme_for_host("localhost:11107"), "https");
        assert_eq!(scheme_for_host("127.0.0.1:8080"), "https");
        assert_eq!(scheme_for_host("example.com"), "https");

        // Flag on: loopback hosts may use plain http (the e2e mock provider,
        // which can't serve TLS)...
        TEST_ALLOW_INSECURE.with_borrow_mut(|b| *b = true);
        assert_eq!(scheme_for_host("localhost:11107"), "http");
        assert_eq!(scheme_for_host("127.0.0.1:8080"), "http");
        // ...but non-loopback hosts always require https.
        assert_eq!(scheme_for_host("evil.example.com"), "https");
    }

    #[test]
    fn prefetch_then_peek_resolves() {
        reset();
        TEST_DISCOVERY.with_borrow_mut(|m| {
            m.insert("example.org".to_string(), sample_config());
        });
        // Reading without prefetching stays Pending — no fill was spawned.
        assert_eq!(peek_discovery(&domain("example.org")), Cached::Pending);
        // Prefetch spawns the discovery fill; the read is still Pending until
        // the detached fill runs.
        prefetch(&domain("example.org"));
        assert_eq!(peek_discovery(&domain("example.org")), Cached::Pending);
        run_detached();
        match peek_discovery(&domain("example.org")) {
            Cached::Ready(discovery_config) => {
                assert_eq!(discovery_config.issuer, "https://idp.example.org")
            }
            other => panic!("expected Ready, got {other:?}"),
        }
    }

    #[test]
    fn reads_never_spawn() {
        reset();
        TEST_DISCOVERY.with_borrow_mut(|m| {
            m.insert("example.org".to_string(), sample_config());
        });
        // peek_discovery/resolve are peek-only: without a prefetch they stay
        // Pending even after draining detached tasks, because none was spawned.
        assert_eq!(peek_discovery(&domain("example.org")), Cached::Pending);
        assert!(matches!(
            resolve(
                &domain("example.org"),
                "https://idp.example.org",
                &test_aud_claim()
            ),
            Ok(Cached::Pending),
        ));
        run_detached();
        assert_eq!(peek_discovery(&domain("example.org")), Cached::Pending);
    }

    #[test]
    fn app_client_cleartext_resolution() {
        let discovery_config = DiscoveredConfig {
            app_clients: vec![
                AppClient {
                    key: AppClientKey::Cleartext(application_origin("https://payroll.com")),
                    client_id: "0oaPAYROLL".to_string(),
                },
                AppClient {
                    key: AppClientKey::Cleartext(application_origin("https://admin.internal.app")),
                    client_id: "0oaADMIN".to_string(),
                },
            ],
            ..sample_config()
        };
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://payroll.com")),
            Ok("0oaPAYROLL".to_string())
        );
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://public.app")),
            Ok("client-123".to_string())
        );
    }

    #[test]
    fn app_client_hashed_key_resolution() {
        let origin = "https://oc.app";
        let salt = "9f3a7c2e";
        let mut hasher = Sha256::new();
        hasher.update(origin.as_bytes());
        hasher.update(salt.as_bytes());
        let hash = hex::encode(hasher.finalize());
        let discovery_config = DiscoveredConfig {
            app_clients: vec![AppClient {
                key: AppClientKey::Hashed {
                    hash: hash.clone(),
                    salt: salt.to_string(),
                },
                client_id: "0oaCHAT".to_string(),
            }],
            ..sample_config()
        };
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin(origin)),
            Ok("0oaCHAT".to_string())
        );
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://unlisted.app")),
            Ok("client-123".to_string())
        );
    }

    #[test]
    fn gate_all_apps_default_deny() {
        let discovery_config = DiscoveredConfig {
            app_clients: vec![AppClient {
                key: AppClientKey::Cleartext(application_origin("https://payroll.com")),
                client_id: "0oaPAYROLL".to_string(),
            }],
            gate_all_apps: true,
            ..sample_config()
        };
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://payroll.com")),
            Ok("0oaPAYROLL".to_string())
        );
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://public.app")),
            Err(Forbidden::Unlisted)
        );
    }

    #[test]
    fn app_clients_over_cap_rejected() {
        let mut entries = std::collections::HashMap::new();
        for i in 0..=MAX_APP_CLIENTS {
            entries.insert(format!("https://app{i}.com"), format!("client{i}"));
        }
        assert!(entries.len() > MAX_APP_CLIENTS);
        assert!(validate_app_clients(&entries).is_err());

        entries.clear();
        for i in 0..MAX_APP_CLIENTS {
            entries.insert(format!("https://app{i}.com"), format!("client{i}"));
        }
        assert_eq!(entries.len(), MAX_APP_CLIENTS);
        assert!(validate_app_clients(&entries).is_ok());
    }

    #[test]
    fn app_clients_over_long_client_id_rejected() {
        let mut entries = std::collections::HashMap::new();
        entries.insert(
            "https://app.com".to_string(),
            "a".repeat(MAX_APP_CLIENT_ID_LENGTH + 1),
        );
        assert!(validate_app_clients(&entries).is_err());

        entries.clear();
        entries.insert(
            "https://app.com".to_string(),
            "a".repeat(MAX_APP_CLIENT_ID_LENGTH),
        );
        assert!(validate_app_clients(&entries).is_ok());
    }

    #[test]
    fn app_clients_over_long_key_rejected() {
        let mut entries = std::collections::HashMap::new();
        let hashed_key_of_length =
            |length: usize| format!("{}:{}", "a".repeat(64), "b".repeat(length - 65));
        entries.insert(
            hashed_key_of_length(MAX_APP_CLIENT_KEY_LENGTH + 1),
            "client".to_string(),
        );
        assert!(validate_app_clients(&entries).is_err());

        entries.clear();
        entries.insert(
            hashed_key_of_length(MAX_APP_CLIENT_KEY_LENGTH),
            "client".to_string(),
        );
        assert!(validate_app_clients(&entries).is_ok());
    }

    #[test]
    fn app_clients_over_byte_budget_rejected() {
        // Entries at both per-field maximums: 510 bytes each.
        let entry = |i: usize| {
            let key = format!(
                "{i:03}{}:{}",
                "a".repeat(61),
                "b".repeat(MAX_APP_CLIENT_KEY_LENGTH - 65)
            );
            (key, "c".repeat(MAX_APP_CLIENT_ID_LENGTH))
        };
        let fitting =
            MAX_APP_CLIENTS_BYTES / (MAX_APP_CLIENT_KEY_LENGTH + MAX_APP_CLIENT_ID_LENGTH);

        let mut entries: std::collections::HashMap<_, _> = (0..fitting).map(entry).collect();
        assert!(validate_app_clients(&entries).is_ok());

        entries.extend([entry(fitting)]);
        assert!(validate_app_clients(&entries).is_err());
    }

    #[test]
    fn app_clients_allocation_matches_entry_count() {
        let entries: std::collections::HashMap<_, _> = (0..MAX_APP_CLIENTS)
            .map(|i| (format!("https://app{i}.com"), format!("client{i}")))
            .collect();
        let app_clients = validate_app_clients(&entries).unwrap();
        assert_eq!(app_clients.capacity(), MAX_APP_CLIENTS);
    }

    #[test]
    fn requested_scopes_keeps_only_scopes_ii_requests() {
        let advertised = ["address", "email", "openid", "offline_access", "profile"]
            .map(String::from)
            .to_vec();
        assert_eq!(
            requested_scopes(Some(advertised)),
            vec!["email", "openid", "profile"]
        );
        assert_eq!(
            requested_scopes(Some(vec!["phone".to_string()])),
            Vec::<String>::new()
        );
    }

    #[test]
    fn requested_scopes_keeps_each_scope_once() {
        let mut advertised = vec!["openid".to_string(); 10_000];
        advertised.push("email".to_string());
        advertised.push("openid".to_string());

        let scopes = requested_scopes(Some(advertised));

        assert_eq!(scopes, vec!["openid", "email"]);
        assert!(scopes.capacity() <= REQUESTED_SCOPES.len() + 1);
    }

    #[test]
    fn requested_scopes_defaults_when_none_advertised() {
        assert_eq!(requested_scopes(None), REQUESTED_SCOPES.to_vec());
        assert_eq!(requested_scopes(Some(vec![])), REQUESTED_SCOPES.to_vec());
    }

    #[test]
    fn requested_scopes_drops_an_oversized_advertised_list() {
        let advertised = vec![String::new(); 20_000];
        let scopes = requested_scopes(Some(advertised));
        assert!(scopes.is_empty());
        assert_eq!(scopes.capacity(), 0);
    }

    #[test]
    fn app_client_key_parse_distinguishes_cleartext_from_hashed() {
        assert_eq!(
            AppClientKey::parse("https://payroll.com"),
            Ok(AppClientKey::Cleartext(application_origin(
                "https://payroll.com"
            )))
        );
        assert_eq!(
            AppClientKey::parse("b5d4045c:9f3a7c2e"),
            Ok(AppClientKey::Hashed {
                hash: "b5d4045c".to_string(),
                salt: "9f3a7c2e".to_string()
            })
        );
    }

    #[test]
    fn app_client_key_parse_folds_a_gateway_origin() {
        assert_eq!(
            AppClientKey::parse("https://payroll.icp0.io"),
            Ok(AppClientKey::Cleartext(application_origin(
                "https://payroll.ic0.app"
            )))
        );
    }

    #[test]
    fn app_client_key_parse_refuses_a_key_that_is_not_a_bare_origin() {
        for key in [
            "payroll.com",
            "https://payroll.com/",
            "https://PAYROLL.com",
            "https://payroll.com:443",
        ] {
            assert!(AppClientKey::parse(key).is_err(), "{key} should be refused");
        }
    }

    #[test]
    fn app_clients_skip_a_key_that_is_not_a_bare_origin() {
        for malformed_key in [
            "payroll.com",
            "https://payroll.com/",
            "https://PAYROLL.com",
            "https://payroll.com:443",
        ] {
            let entries = HashMap::from([
                (malformed_key.to_string(), "0oaMALFORMED".to_string()),
                ("https://admin.ic0.app".to_string(), "0oaADMIN".to_string()),
            ]);
            let discovery_config = DiscoveredConfig {
                app_clients: validate_app_clients(&entries).expect("valid app_clients"),
                gate_all_apps: true,
                ..sample_config()
            };
            assert_eq!(
                discovery_config.app_clients,
                vec![AppClient {
                    key: AppClientKey::Cleartext(application_origin("https://admin.ic0.app")),
                    client_id: "0oaADMIN".to_string(),
                }],
                "{malformed_key}"
            );
            assert_eq!(
                discovery_config
                    .resolve_client_for_origin(&application_origin("https://admin.icp0.io")),
                Ok("0oaADMIN".to_string()),
                "{malformed_key}"
            );
            assert_eq!(
                discovery_config
                    .resolve_client_for_origin(&application_origin("https://payroll.com")),
                Err(Forbidden::Unlisted),
                "{malformed_key}"
            );
        }
    }

    fn hashed_key(origin: &str, salt: &str) -> String {
        let mut hasher = Sha256::new();
        hasher.update(origin.as_bytes());
        hasher.update(salt.as_bytes());
        format!("{}:{salt}", hex::encode(hasher.finalize()))
    }

    #[test]
    fn app_clients_naming_one_origin_twice_with_different_clients_are_refused() {
        for second_key in [
            "https://payroll.icp0.io".to_string(),
            "https://payroll.icp.net".to_string(),
            hashed_key("https://payroll.ic0.app", "9f3a7c2e"),
            hashed_key("https://payroll.icp0.io", "9f3a7c2e"),
            hashed_key("https://payroll.icp.net", "9f3a7c2e"),
        ] {
            let entries = HashMap::from([
                ("https://payroll.ic0.app".to_string(), "0oaONE".to_string()),
                (second_key.clone(), "0oaTWO".to_string()),
            ]);
            assert!(
                validate_app_clients(&entries).is_err(),
                "{second_key} should conflict"
            );
        }
        let hashed_entries = HashMap::from([
            (
                hashed_key("https://payroll.com", "ab"),
                "0oaONE".to_string(),
            ),
            (
                hashed_key("https://payroll.com", "ab").replacen('a', "A", 1),
                "0oaTWO".to_string(),
            ),
        ]);
        assert!(validate_app_clients(&hashed_entries).is_err());
    }

    #[test]
    fn app_clients_naming_one_origin_twice_with_one_client_are_accepted() {
        let entries = HashMap::from([
            ("https://payroll.ic0.app".to_string(), "0oaONE".to_string()),
            ("https://payroll.icp0.io".to_string(), "0oaONE".to_string()),
            (
                hashed_key("https://payroll.ic0.app", "9f3a7c2e"),
                "0oaONE".to_string(),
            ),
            ("https://other.ic0.app".to_string(), "0oaTWO".to_string()),
        ]);
        assert_eq!(
            validate_app_clients(&entries).map(|clients| clients.len()),
            Ok(4)
        );
    }

    #[test]
    fn an_origin_matched_by_hashed_keys_with_different_clients_is_denied() {
        let conflicting_key_pairs = [
            (
                hashed_key("https://payroll.ic0.app", "9f3a7c2e"),
                hashed_key("https://payroll.ic0.app", "1b2c3d4e"),
            ),
            (
                hashed_key("https://payroll.ic0.app", "9f3a7c2e"),
                hashed_key("https://payroll.icp0.io", "9f3a7c2e"),
            ),
        ];
        let app_client = |key: &str, client_id: &str| AppClient {
            key: AppClientKey::parse(key).expect("a hashed key"),
            client_id: client_id.to_string(),
        };
        for (first_key, second_key) in conflicting_key_pairs {
            let entries = HashMap::from([
                (first_key.clone(), "0oaONE".to_string()),
                (second_key.clone(), "0oaTWO".to_string()),
            ]);
            assert!(
                validate_app_clients(&entries).is_ok(),
                "{first_key} and {second_key} can't be compared until an origin matches them"
            );
            let first_app_client = app_client(&first_key, "0oaONE");
            let second_app_client = app_client(&second_key, "0oaTWO");
            for app_clients in [
                vec![first_app_client.clone(), second_app_client.clone()],
                vec![second_app_client, first_app_client],
            ] {
                let discovery_config = DiscoveredConfig {
                    app_clients,
                    ..sample_config()
                };
                for origin in ["https://payroll.ic0.app", "https://payroll.icp0.io"] {
                    assert_eq!(
                        discovery_config.resolve_client_for_origin(&application_origin(origin)),
                        Err(Forbidden::ConflictingClients),
                        "{first_key} and {second_key} at {origin}"
                    );
                }
                assert_eq!(
                    discovery_config
                        .resolve_client_for_origin(&application_origin("https://public.app")),
                    Ok("client-123".to_string())
                );
            }
        }
    }

    #[test]
    fn an_origin_matched_by_hashed_keys_with_one_client_resolves_to_it() {
        let entries = HashMap::from([
            (
                hashed_key("https://payroll.ic0.app", "9f3a7c2e"),
                "0oaONE".to_string(),
            ),
            (
                hashed_key("https://payroll.icp0.io", "1b2c3d4e"),
                "0oaONE".to_string(),
            ),
        ]);
        let discovery_config = DiscoveredConfig {
            app_clients: validate_app_clients(&entries).expect("valid app_clients"),
            ..sample_config()
        };
        assert_eq!(
            discovery_config
                .resolve_client_for_origin(&application_origin("https://payroll.icp0.io")),
            Ok("0oaONE".to_string())
        );
    }

    const GATEWAY_SPELLINGS: [&str; 3] = [
        "https://payroll.ic0.app",
        "https://payroll.icp0.io",
        "https://payroll.icp.net",
    ];

    #[test]
    fn app_client_hashed_key_matches_under_every_gateway_spelling() {
        for hashed_spelling in GATEWAY_SPELLINGS {
            let entries = HashMap::from([(
                hashed_key(hashed_spelling, "9f3a7c2e"),
                "0oaPAYROLL".to_string(),
            )]);
            let discovery_config = DiscoveredConfig {
                app_clients: validate_app_clients(&entries).expect("valid app_clients"),
                gate_all_apps: true,
                ..sample_config()
            };
            for origin in GATEWAY_SPELLINGS {
                assert_eq!(
                    discovery_config.resolve_client_for_origin(&application_origin(origin)),
                    Ok("0oaPAYROLL".to_string()),
                    "key hashed from {hashed_spelling}, request at {origin}"
                );
            }
            assert_eq!(
                discovery_config
                    .resolve_client_for_origin(&application_origin("https://other.ic0.app")),
                Err(Forbidden::Unlisted),
                "key hashed from {hashed_spelling}"
            );
        }
    }

    #[test]
    fn app_client_hashed_key_of_a_custom_domain_matches_that_domain_alone() {
        let entries = HashMap::from([(
            hashed_key("https://payroll.com", "9f3a7c2e"),
            "0oaPAYROLL".to_string(),
        )]);
        let discovery_config = DiscoveredConfig {
            app_clients: validate_app_clients(&entries).expect("valid app_clients"),
            gate_all_apps: true,
            ..sample_config()
        };
        assert_eq!(
            discovery_config.resolve_client_for_origin(&application_origin("https://payroll.com")),
            Ok("0oaPAYROLL".to_string())
        );
        assert_eq!(
            discovery_config
                .resolve_client_for_origin(&application_origin("https://payroll.ic0.app")),
            Err(Forbidden::Unlisted)
        );
    }

    #[test]
    fn resolve_cross_checks_issuer() {
        reset();
        TEST_DISCOVERY.with_borrow_mut(|m| {
            m.insert("example.org".to_string(), sample_config());
        });
        prefetch(&domain("example.org"));
        run_detached();
        // Wrong issuer is rejected (the audience matches, so it's the issuer
        // cross-check that fails).
        assert!(resolve(
            &domain("example.org"),
            "https://evil.example.org",
            &test_aud_claim()
        )
        .is_err());
        // Matching issuer resolves to a descriptor + jwks_uri.
        match resolve(
            &domain("example.org"),
            "https://idp.example.org",
            &test_aud_claim(),
        ) {
            Ok(Cached::Ready((descriptor, jwks_uri))) => {
                assert_eq!(jwks_uri, "https://idp.example.org/jwks");
                assert!(descriptor.sso.is_some());
            }
            _ => panic!("expected Ready"),
        }
    }
}
