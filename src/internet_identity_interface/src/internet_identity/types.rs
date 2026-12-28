use candid::{CandidType, Deserialize, Principal};
use serde::Serialize;
use serde_bytes::ByteBuf;
use std::collections::HashMap;

pub type AnchorNumber = u64;
pub type CredentialId = ByteBuf;
pub type Aaguid = [u8; 16];
pub type PublicKey = ByteBuf;
pub type DeviceKey = PublicKey;
pub type UserKey = PublicKey;
pub type SessionKey = PublicKey;
pub type CanisterSigPublicKeyDer = PublicKey;
pub type FrontendHostname = String;
pub type ApplicationNumber = u64;
pub type Timestamp = u64; // in nanos since epoch
/// Per-anchor label for one browser, so a browser's sessions can be revoked together.
pub type BrowserId = u32;
/// Names one session for as long as the canister runs. Allocated from a single
/// counter, so no two sessions ever share one, and a revoked session's id is never
/// handed out again.
pub type SessionId = u64;

/// Which browser a sign-in came from, as a token rather than a name to show.
///
/// Named for the six that hold 97% of the web between them; everything else arrives as
/// `Other`, which still names it. A variant is what earns an icon, and an icon nobody
/// recognises is worse than the name written out.
///
/// `Brand` because that is what the client hints call it, and because `Browser` names the
/// registry entry these describe.
///
/// Tokens rather than display strings because products get renamed — "Chrome OS" became
/// "ChromeOS", "Mac OS X" became "macOS" — and the stored record has to be able to
/// outlive that. The name a user reads is derived in the frontend, so a rename reaches
/// every stored record at once.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum BrowserBrand {
    Chrome,
    Safari,
    Firefox,
    Edge,
    Opera,
    SamsungInternet,
    /// Whatever the client resolved for a browser this list does not name. Shown as it
    /// arrived: an unrecognised browser is worth seeing, not worth hiding behind a
    /// generic label.
    Other(String),
}

/// The operating system a sign-in came from. A token, for the same reason as
/// [`BrowserBrand`].
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum OperatingSystem {
    Macos,
    Ios,
    Ipados,
    Windows,
    Android,
    ChromeOs,
    Linux,
    Other(String),
}

/// What shape of thing a browser is running on.
///
/// Reported where the client can state it and inferred where it cannot, so `Unknown` is a
/// real answer rather than a failure: the browsers that expose no client hints are the
/// ones this is least certain about.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum FormFactor {
    Desktop,
    Mobile,
    Tablet,
    Unknown,
}

/// What a browser reported about itself when it registered.
///
/// Self-reported, so it is something the user reads to recognise their own browser rather
/// than evidence about where a session came from. Resolved by the client into the tokens
/// above; the canister stores them and never interprets them.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct BrowserDescription {
    pub brand: BrowserBrand,
    pub os: OperatingSystem,
    pub form_factor: FormFactor,
    /// The hardware, where the client can name it — Android is the only place that does.
    /// Free text because it is a product name reported verbatim, and unlike a brand a
    /// shipped model never gets renamed.
    pub model: Option<String>,
}
pub type Signature = ByteBuf;
pub type DeviceConfirmationCode = String;
pub type FailedAttemptsCounter = u8;
pub type AccountNumber = u64;

mod api_v2;
pub mod attributes;
pub mod dnssec;
pub mod doh;
pub mod email_challenge;
pub mod email_recovery;
pub mod icrc3;
pub mod openid;
pub mod smtp;
pub mod vc_mvp;
pub mod verified_email;

// re-export v2 types without the ::v2 prefix, so that this crate can be restructured once v1 is removed
// without breaking clients
pub use crate::internet_identity::types::dnssec::*;
pub use crate::internet_identity::types::doh::*;
pub use crate::internet_identity::types::email_challenge::*;
pub use crate::internet_identity::types::email_recovery::*;
pub use crate::internet_identity::types::openid::*;
pub use crate::internet_identity::types::smtp::*;
pub use crate::internet_identity::types::verified_email::*;
pub use api_v2::*;

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub struct DeviceData {
    pub pubkey: DeviceKey,
    pub alias: String,
    pub credential_id: Option<CredentialId>,
    pub aaguid: Option<Aaguid>,
    pub purpose: Purpose,
    pub key_type: KeyType,
    pub protection: DeviceProtection,
    pub origin: Option<String>,
    // Metadata map for additional device information.
    //
    // Note: some fields above will be moved to the metadata map in the future.
    // All field names of `DeviceData` (such as 'alias', 'origin, etc.) are
    // reserved and cannot be written.
    pub metadata: Option<HashMap<String, MetadataEntry>>,
}

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub struct DeviceWithUsage {
    pub pubkey: DeviceKey,
    pub alias: String,
    pub credential_id: Option<CredentialId>,
    pub aaguid: Option<[u8; 16]>,
    pub purpose: Purpose,
    pub key_type: KeyType,
    pub protection: DeviceProtection,
    pub origin: Option<String>,
    pub last_usage: Option<Timestamp>,
    pub metadata: Option<HashMap<String, MetadataEntry>>,
}

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub enum Purpose {
    #[serde(rename = "recovery")]
    Recovery,
    #[serde(rename = "authentication")]
    Authentication,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub enum RegisterResponse {
    #[serde(rename = "registered")]
    Registered { user_number: AnchorNumber },
    #[serde(rename = "canister_full")]
    CanisterFull,
    #[serde(rename = "bad_challenge")]
    BadChallenge,
    #[serde(rename = "device_already_used")]
    DeviceAlreadyUsed,
}

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub enum KeyType {
    #[serde(rename = "unknown")]
    Unknown,
    #[serde(rename = "platform")]
    Platform,
    #[serde(rename = "cross_platform")]
    CrossPlatform,
    #[serde(rename = "seed_phrase")]
    SeedPhrase,
    #[serde(rename = "browser_storage_key")]
    BrowserStorageKey,
}

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub enum DeviceProtection {
    #[serde(rename = "protected")]
    Protected,
    #[serde(rename = "unprotected")]
    Unprotected,
}

#[derive(Eq, PartialEq, Clone, Debug, CandidType, Deserialize)]
pub enum MetadataEntry {
    #[serde(rename = "string")]
    String(String),
    #[serde(rename = "bytes")]
    Bytes(ByteBuf),
    #[serde(rename = "map")]
    Map(HashMap<String, MetadataEntry>),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct Challenge {
    pub png_base64: String,
    pub challenge_key: ChallengeKey,
}

pub type ChallengeKey = String;

// The user's attempt
#[derive(Clone, Debug, CandidType, Deserialize)]
pub struct ChallengeAttempt {
    pub chars: String,
    pub key: ChallengeKey,
}

/// The delegation permissions a caller requests, mirroring the ICP protocol's
/// request-delegation `permissions` values. Passed as an optional argument to
/// `prepare_account_delegation` / `get_account_delegation` / `mcp_set_access`;
/// an omitted argument means `All` (unrestricted), preserving the pre-feature
/// behavior and matching the interface spec's default for an absent
/// `permissions` field.
#[derive(Clone, Copy, Debug, Eq, PartialEq, CandidType, Deserialize)]
pub enum Permissions {
    /// Queries-only: the issued delegation carries `permissions = "queries"`,
    /// so the IC rejects update calls authenticated through it.
    #[serde(rename = "queries")]
    Queries,
    /// Unrestricted, update-capable: the issued delegation carries no
    /// `permissions` field (the protocol's `"all"` default).
    #[serde(rename = "all")]
    All,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub struct Delegation {
    pub pubkey: PublicKey,
    pub expiration: Timestamp,
    pub targets: Option<Vec<Principal>>,
    /// Restricts the kinds of calls the delegation permits: `"queries"`
    /// restricts the sender to query calls (the IC rejects update calls
    /// authenticated through such a delegation). `None` means unrestricted.
    pub permissions: Option<String>,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub struct SignedDelegation {
    pub delegation: Delegation,
    pub signature: Signature,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub enum GetDelegationResponse {
    #[serde(rename = "signed_delegation")]
    SignedDelegation(SignedDelegation),
    #[serde(rename = "no_such_delegation")]
    NoSuchDelegation,
}

#[derive(Clone, Debug, CandidType, Deserialize, PartialEq)]
pub enum AddTentativeDeviceResponse {
    #[serde(rename = "added_tentatively")]
    AddedTentatively {
        verification_code: DeviceConfirmationCode,
        device_registration_timeout: Timestamp,
    },
    #[serde(rename = "device_registration_mode_off")]
    DeviceRegistrationModeOff,
    #[serde(rename = "another_device_tentatively_added")]
    AnotherDeviceTentativelyAdded,
    #[serde(rename = "passkey_with_this_public_key_is_already_used")]
    PasskeyWithThisPublicKeyIsAlreadyUsed,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub enum VerifyTentativeDeviceResponse {
    #[serde(rename = "verified")]
    Verified,
    #[serde(rename = "wrong_code")]
    WrongCode { retries_left: u8 },
    #[serde(rename = "device_registration_mode_off")]
    DeviceRegistrationModeOff,
    #[serde(rename = "no_device_to_verify")]
    NoDeviceToVerify,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct DeviceRegistrationInfo {
    pub expiration: Timestamp,
    pub tentative_device: Option<DeviceData>,
    pub tentative_session: Option<Principal>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct IdentityAnchorInfo {
    pub devices: Vec<DeviceWithUsage>,
    pub device_registration: Option<DeviceRegistrationInfo>,
    pub openid_credentials: Option<Vec<OpenIdCredentialData>>,
    pub name: Option<String>,
    pub created_at: Option<Timestamp>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct WebAuthnCredential {
    pub pubkey: DeviceKey,
    pub credential_id: CredentialId,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq, Default)]
pub struct AnchorCredentials {
    pub credentials: Vec<WebAuthnCredential>,
    pub recovery_credentials: Vec<WebAuthnCredential>,
    pub recovery_phrases: Vec<PublicKey>,
}

/// Init arguments of II frontend canister which can be supplied on install and upgrade.
///
/// Each field is wrapped in `Option<>` to indicate whether the field should be updated or not.
///
/// Some fields, like `analytics_config`, have an additional nested `Option<>`, this indicates
/// enable/disable status (e.g. `Some(None)` disables a feature while `None` leaves it untouched).
#[derive(Clone, Debug, CandidType, Serialize, Deserialize, Eq, PartialEq)]
pub struct InternetIdentityFrontendArgs {
    pub backend_canister_id: Principal,
    /// For example, "https://backend.id.ai" (no trailing slash)
    pub backend_origin: String,

    pub related_origins: Option<Vec<String>>,
    pub fetch_root_key: Option<bool>,
    pub analytics_config: Option<Option<AnalyticsConfig>>,
    pub dummy_auth: Option<Option<DummyAuthConfig>>,
    /// Weakens the Content Security Policy to facilitate local development over HTTP.
    /// When enabled:
    /// * allows accessing II using http instead of https
    /// * allows II to connect to localhost on both http and https
    pub dev_csp: Option<bool>,
    /// Origins of apps to feature on the dashboard home. Each origin is resolved
    /// against the bundled dapps catalogue (`dapps.json`) at runtime to obtain
    /// the name, description and logo. Unknown origins are skipped.
    pub featured_dashboard_apps: Option<Vec<String>>,
    /// Frontend feature flag overrides keyed by flag name (e.g.
    /// `("EMAIL_RECOVERY", true)`). Each entry sets the deployment-level
    /// baseline for that flag; the frontend still lets `localStorage`, a flag's
    /// own init callback, and `?feature_flag_*` URL params take precedence.
    /// Names that don't match a known frontend flag are ignored by the frontend.
    pub feature_flags: Option<Vec<(String, bool)>>,
}

/// Config fields that are synchronized between the frontend and backend.
///
/// Since the II frontend is stateless, this config is pulled from the backend
/// on page load via HTTPS. It is served as an encoded Candid value.
///
/// The fields are wrapped in `Option<>` to help evolve this API in the future,
/// since non-optional fields cannot be deprecated in Candid.
#[derive(Clone, Debug, CandidType, Deserialize, Default, Eq, PartialEq)]
pub struct InternetIdentitySynchronizedConfig {
    pub openid_configs: Option<Vec<OpenIdConfig>>,
    pub mcp_official_url: Option<String>,
    pub notifications_enabled: Option<bool>,
}

/// Init arguments of II which can be supplied on install and upgrade.
///
/// Each field is wrapped in `Option<>` to indicate whether the field should
/// keep the previous value or update to a new value (e.g. `None` keeps the previous value).
///
/// Some fields, like `analytics_config`, have an additional nested `Option<>`, this indicates
/// enable/disable status (e.g. `Some(None)` disables a feature while `None` leaves it untouched).
#[derive(Clone, Debug, CandidType, Deserialize, Default, Eq, PartialEq)]
pub struct InternetIdentityInit {
    pub assigned_user_number_range: Option<(AnchorNumber, AnchorNumber)>,
    pub archive_config: Option<ArchiveConfig>,
    pub canister_creation_cycles_cost: Option<u64>,
    pub register_rate_limit: Option<RateLimitConfig>,
    pub captcha_config: Option<CaptchaConfig>,
    pub related_origins: Option<Vec<String>>,
    pub new_flow_origins: Option<Vec<String>>,
    pub openid_configs: Option<Vec<OpenIdConfig>>,
    /// Deploy flag relaxing the `https` requirement for SSO discovery outcalls to
    /// loopback hosts (`localhost` / `127.0.0.1`) so e2e tests can point at local
    /// mock IdPs served over plain `http`. `None` / `Some(false)` (the default)
    /// require `https` for every discovery host. Never enable in production —
    /// non-loopback hosts always require `https` regardless of this flag.
    pub sso_allow_insecure_discovery: Option<bool>,
    /// Deploy flag relaxing the `https` requirement for sender-list outcalls to
    /// loopback hosts (`localhost` / `127.0.0.1`) so e2e tests and local
    /// development can serve the list over plain `http`. `None` / `Some(false)`
    /// (the default) require `https` for every notifying origin. Never enable in
    /// production — a non-loopback origin always requires `https` regardless of
    /// this flag.
    pub notifications_allow_insecure_sender_list: Option<bool>,
    pub notifications_allow_insecure_endpoint: Option<bool>,
    pub analytics_config: Option<Option<AnalyticsConfig>>,
    pub enable_dapps_explorer: Option<bool>,
    pub is_production: Option<bool>,
    pub dummy_auth: Option<Option<DummyAuthConfig>>,
    pub backend_canister_id: Option<Principal>,
    pub backend_origin: Option<String>,
    /// Deploy flag for the legacy DNSSEC email-recovery path. Defaults to
    /// off (DoH-only); `Some(true)` re-enables it. Omitting it on upgrade
    /// keeps the stored value.
    pub enable_dnssec_email_recovery: Option<bool>,
    /// DNSSEC trust anchors for any feature that verifies DNS records
    /// against the IANA-rooted DNSSEC chain (currently the email-recovery
    /// DKIM/DMARC flow, see `docs/ongoing/email-recovery.md` §7.5).
    ///
    /// Wrapped in `Option<Option<...>>` to match the same set/clear pattern
    /// as `analytics_config` and `dummy_auth`: outer `None` keeps the
    /// previously-stored value across an upgrade, `Some(None)` clears it,
    /// `Some(Some(c))` sets it to `c`.
    pub dnssec_config: Option<Option<DnssecConfig>>,
    /// DoH (DNS-over-HTTPS) configuration. While set, the canister
    /// fetches DKIM / DMARC TXT records via HTTP outcalls for any email
    /// domain without a DNSSEC chain, with a separate outcall budget for
    /// `reserved_domains` (see `docs/ongoing/email-recovery.md` §7.6).
    /// Same set/clear pattern as `dnssec_config`.
    pub doh_config: Option<Option<DohConfig>>,
    /// URL of the official MCP connector the deployment ships, if any.
    ///
    /// Same set/clear pattern as `dnssec_config`: outer `None` keeps the
    /// previously-stored value across an upgrade, `Some(None)` clears it
    /// (the deployment then has no official connector), `Some(Some(url))`
    /// points it at `url`.
    pub mcp_official_url: Option<Option<String>>,
    /// Server-side switch for the notifications feature, for every app at once.
    /// Omitted on upgrade keeps the stored value; never stored means disabled.
    pub notifications_enabled: Option<bool>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct InternetIdentityStats {
    pub assigned_user_number_range: (AnchorNumber, AnchorNumber),
    pub users_registered: u64,
    pub archive_info: ArchiveInfo,
    pub canister_creation_cycles_cost: u64,
    pub storage_layout_version: u8,
    /// Aggregations of events that have been processed by the II.
    /// The map contains a key for each aggregation type, and the value is a list of tuples
    /// from aggregated sub-key (i.e. for prepare_delegation it's the frontend origin) to weight.
    pub event_aggregations: HashMap<String, Vec<(String, u64)>>,
}

/// Information about the archive.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ArchiveInfo {
    pub archive_canister: Option<Principal>,
    pub archive_config: Option<ArchiveConfig>,
}

/// Configuration for a rate limit.
/// Currently only used on the `register` call.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RateLimitConfig {
    // time it takes for a rate limiting token to be replenished.
    pub time_per_token_ns: u64,
    // How many tokens are at most generated (to accommodate peaks).
    pub max_tokens: u64,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct CaptchaConfig {
    pub max_unsolved_captchas: u64,
    pub captcha_trigger: CaptchaTrigger,
}

#[derive(Clone, Debug, CandidType, Serialize, Deserialize, Eq, PartialEq)]
pub enum AnalyticsConfig {
    Plausible {
        // Config params from Plausible NPM package
        // https://www.npmjs.com/package/plausible-tracker
        domain: Option<String>,
        hash_mode: Option<bool>,
        track_localhost: Option<bool>,
        api_host: Option<String>,
    },
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum CaptchaTrigger {
    Dynamic {
        threshold_pct: u16,
        current_rate_sampling_interval_s: u64,
        reference_rate_sampling_interval_s: u64,
    },
    Static(StaticCaptchaTrigger),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum StaticCaptchaTrigger {
    CaptchaEnabled,
    CaptchaDisabled,
}

/// Configuration parameters of the archive to be used on the next deployment.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ArchiveConfig {
    // Wasm module hash that is allowed to be deployed to the archive canister.
    pub module_hash: [u8; 32],
    // Buffered archive entries limit. If reached, II will stop accepting new anchor operations
    // until the buffered operations are acknowledged by the archive.
    pub entries_buffer_limit: u64,
    // Polling interval at which the archive should fetch buffered archive entries from II (in nanoseconds).
    pub polling_interval_ns: u64,
    // Max number of archive entries to be fetched in a single call.
    pub entries_fetch_limit: u16,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub enum DeployArchiveResult {
    #[serde(rename = "success")]
    Success(Principal),
    #[serde(rename = "creation_in_progress")]
    CreationInProgress,
    #[serde(rename = "failed")]
    Failed(String),
}

#[derive(Clone, Copy, Debug, CandidType, Serialize, Deserialize, Eq, PartialEq)]
pub enum OpenIdEmailVerificationScheme {
    Unknown,
    Google,
    Microsoft,
    /// Trusts `email_verified` like `Google`. Apple's private relay addresses,
    /// which only senders registered with II's Apple developer team can deliver
    /// mail to, are not kept on the credential at all.
    Apple,
}

#[derive(Clone, Debug, CandidType, Serialize, Deserialize, Default, Eq, PartialEq)]
pub struct OpenIdConfig {
    pub name: String,
    pub logo: String,
    pub issuer: String,
    pub client_id: String,
    pub jwks_uri: String,
    pub auth_uri: String,
    pub auth_scope: Vec<String>,
    pub fedcm_uri: Option<String>,
    pub email_verification: Option<OpenIdEmailVerificationScheme>,
    /// Optional initial set of JWKs used to seed this provider's JWK cache on
    /// install, so JWT verification works before the first `jwks_uri` fetch
    /// completes (and across upgrades — the cache is persisted in stable memory
    /// in the backend's storage layer).
    ///
    /// The outer vector is the set of JWKs; each inner vector is one JWK,
    /// represented as the list of its JSON `(field, value)` pairs. For example a
    /// single RSA key is
    /// `vec { vec { record { "kty"; "RSA" }; record { "kid"; "..." };
    ///              record { "n"; "..." }; record { "e"; "AQAB" } } }`.
    /// Each inner list is assembled into a JSON object and parsed with the same
    /// path used for fetched certs, so all string-valued JWK fields are
    /// supported. Invalid entries are skipped.
    pub seed_jwks: Option<Vec<Vec<(String, String)>>>,
}

/// SSO provider configuration that uses two-hop discovery.
///
/// The backend fetches `https://{discovery_domain}/.well-known/ii-openid-configuration`
/// to obtain `{ client_id, openid_configuration }`, then fetches the standard OIDC
/// discovery document at `openid_configuration` to resolve `issuer` and `jwks_uri`.
#[derive(Clone, Debug, CandidType, Serialize, Deserialize, Default, Eq, PartialEq)]
pub struct DiscoverableOidcConfig {
    pub discovery_domain: String,
}

/// Fully resolved SSO discovery result returned by `discover_sso` /
/// `discover_sso_query`. Carries everything the frontend needs to build the
/// authorization request: the canister resolves it from the domain's two-hop
/// discovery documents.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SsoDiscovery {
    pub discovery_domain: String,
    /// The org's primary OIDC client.
    pub client_id: String,
    pub issuer: String,
    pub authorization_endpoint: String,
    pub scopes: Vec<String>,
    /// Human-readable SSO label, if the domain published one in its
    /// `ii-openid-configuration`.
    pub name: Option<String>,
    /// Client the frontend runs the ceremony against for the requested origin;
    /// `None` when the origin is denied.
    pub resolved_client_id: Option<String>,
    /// How long a sign-in through this domain stays valid, in nanoseconds, from
    /// the domain's optional `session_max_age_seconds` (8 hours when unset).
    pub session_max_age_ns: u64,
}

/// Status of a domain's SSO discovery, read by `get_sso_discovery_status`.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SsoDiscoveryStatus {
    /// Discovery completed; the resolved configuration.
    Resolved(SsoDiscovery),
    /// Discovery is in flight (or not yet started) — drive it with
    /// `discover_sso` and poll again.
    Pending,
    /// Discovery failed. `retry_after` is when II fetches the domain again; a
    /// retry before then fails the same way. `None` when no retry can help,
    /// such as a value that is not a domain. `reason` explains the failure,
    /// to show as is, when II has one.
    Failed {
        retry_after: Option<Timestamp>,
        reason: Option<String>,
    },
}

/// Whether an organization domain can be used for SSO sign-in, read by
/// `app_sso_domain_status`. The app-facing counterpart of
/// [`SsoDiscoveryStatus`], without the configuration an app has no use for.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppSsoDomainStatus {
    /// The domain resolves; `name` is the organization's display name, if it
    /// publishes one.
    Available { name: Option<String> },
    /// Not resolved yet: call `app_sso_domain_check` if nothing has, and poll
    /// again.
    Pending,
    /// The domain cannot be used. `retry_after` is when II fetches it again;
    /// `None` when no retry can help. `reason` explains why, to show as is,
    /// when II has one.
    Unavailable {
        retry_after: Option<Timestamp>,
        reason: Option<String>,
    },
}

/// Request for `get_sso_discovery_status`.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetSsoDiscoveryStatusRequest {
    /// The org's SSO discovery domain.
    pub org_domain: String,
    /// The gated dapp origin, when resolving which per-app client serves it.
    pub target_app_origin: Option<FrontendHostname>,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum AuthorizationKey {
    DeviceKey(DeviceKey),
    OpenIdCredentialKey((OpenIdCredentialKey, Option<ConfigIss>)),
    /// The caller authenticated via an email-recovery delegation.
    /// Carries the lowercased canonical address whose binding on the
    /// anchor produced the matching principal — `activity_bookkeeping`
    /// uses it to bump `last_used` on the credential.
    EmailRecoveryAddress(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct DeviceKeyWithAnchor {
    pub pubkey: DeviceKey,
    pub anchor_number: AnchorNumber,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AccountInfo {
    pub account_number: Option<AccountNumber>, // None is the unreserved synthetic account
    pub origin: FrontendHostname,
    pub last_used: Option<Timestamp>,
    pub name: Option<String>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AccountUpdate {
    pub name: Option<String>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum CreateAccountError {
    InternalCanisterError(String),
    AccountLimitReached,
    Unauthorized(Principal),
    NameTooLong,
}

impl From<CheckMaxAccountError> for CreateAccountError {
    fn from(err: CheckMaxAccountError) -> Self {
        match err {
            CheckMaxAccountError::AccountLimitReached => Self::AccountLimitReached,
        }
    }
}

impl From<AccountNameValidationError> for CreateAccountError {
    fn from(err: AccountNameValidationError) -> Self {
        match err {
            AccountNameValidationError::NameTooLong => Self::NameTooLong,
        }
    }
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum UpdateAccountError {
    InternalCanisterError(String),
    AccountLimitReached,
    Unauthorized(Principal),
    NameTooLong,
}

impl From<CheckMaxAccountError> for UpdateAccountError {
    fn from(err: CheckMaxAccountError) -> Self {
        match err {
            CheckMaxAccountError::AccountLimitReached => Self::AccountLimitReached,
        }
    }
}

impl From<AccountNameValidationError> for UpdateAccountError {
    fn from(err: AccountNameValidationError) -> Self {
        match err {
            AccountNameValidationError::NameTooLong => Self::NameTooLong,
        }
    }
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum GetAccountsError {
    InternalCanisterError(String),
    Unauthorized(Principal),
}

/// An app the identity decided a permission for, for the user's own list of their apps.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ApplicationInfo {
    /// The origin the app's identity is derived for: what its accounts and its
    /// notification consent are stored under.
    pub origin: FrontendHostname,
    /// The latest sign-in to any of the identity's accounts at the app, or `None` where
    /// none was used.
    pub last_used: Option<Timestamp>,
    /// Whether the app may notify the identity: it holds consent, and this deployment
    /// notifies for it.
    pub notifications_allowed: bool,
    /// When the app last had a notification queued for one of the identity's browsers,
    /// or `None` where it never has.
    pub last_notified: Option<Timestamp>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ListApplicationsRequest {
    pub anchor_number: AnchorNumber,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ForgetApplicationsRequest {
    pub anchor_number: AnchorNumber,
    pub origins: Vec<FrontendHostname>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ForgetApplicationsError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ListApplicationsError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

#[derive(CandidType, Deserialize)]
pub struct PrepareAccountDelegation {
    pub user_key: UserKey,
    pub expiration: Timestamp,
}

/// Result of `mcp_prepare_delegation`. The matching `mcp_get_delegation` must
/// use the *same* account, so we return the resolved `account_number` for the
/// server to thread back. When preparing, the MCP server may name an account
/// explicitly (one of the anchor's accounts at `target_origin`) or leave it
/// unset to use the anchor's default there; either way `account_number`
/// reports the one actually used. (Accounts are per-origin, so this is an
/// account at `target_origin` — the app being acted on; no account is chosen
/// when connecting the MCP server.) Returning it also keeps `get` from
/// independently re-resolving the *mutable* default and, if it changed in
/// between, looking under a different account's seed and returning
/// `NoSuchDelegation`.
#[derive(CandidType, Deserialize)]
pub struct McpPrepareDelegation {
    pub user_key: UserKey,
    pub expiration: Timestamp,
    pub account_number: Option<AccountNumber>,
}

#[derive(CandidType, Debug, Deserialize)]
pub enum AccountDelegationError {
    Unauthorized(Principal),
    InternalCanisterError(String),
    NoSuchDelegation,
}

#[derive(CandidType, Debug, Deserialize)]
pub enum CheckMaxAccountError {
    AccountLimitReached,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareSessionDelegation {
    pub user_key: UserKey,
    pub expiration: Timestamp,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SessionDelegationError {
    InternalCanisterError(String),
    Unauthorized(Principal),
    NoSuchDelegation,
}

/// The identity's synced trusted-MCP-server configuration: a master toggle and
/// the single MCP server URL the user trusts. Persisted on-chain (keyed by
/// anchor) so it follows the identity across all of its devices — unlike the
/// device-local CLI-access toggle. Read by the Settings UI and by the `/mcp`
/// connect flow, which verifies the connecting origin against it at connect
/// time. `url` is kept verbatim so Settings can display/re-probe a path-based
/// endpoint like `https://host/mcp`; trust matching is by origin.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq, Default)]
pub struct McpConfig {
    pub enabled: bool,
    pub url: Option<String>,
}

/// Result of the internal MCP grant-binding (`mcp::register`): the expiration
/// (nanoseconds since the epoch) of the MCP session grant just registered. The
/// connect flow's `mcp_register_v2` invokes that helper and surfaces the same
/// expiration to the server as `McpRegistrationV2`. Every server-facing
/// `mcp_*` call returns `Unauthorized` once that expiry passes; the server
/// reconnects through a new consent flow.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct McpRegistration {
    pub expiration: Timestamp,
}

/// Result of `prepare_mcp_registration_delegation`: the canister-signature
/// public key the registration delegation chain is rooted at (`P_reg`; the
/// canister-signed hop delegates to the browser-held registration key `Y`),
/// the (short) expiration of that delegation, and the identity's resolved
/// `trusted_url` — the MCP server this connect is authorized for (the anchor's
/// own server if set, otherwise the deployment's official connector).
///
/// `trusted_url` lets the frontend gate delivery on a *certified* value:
/// because `prepare` is an update call, its response is certified through
/// consensus, so the frontend can deliver the chain only when the connect
/// link's origin matches `trusted_url`'s origin — rather than trusting an
/// uncertified `mcp_get_config` query, whose response a single malicious node
/// could forge to point the connect at an attacker's origin.
///
/// The frontend fetches the signed delegation with
/// `get_mcp_registration_delegation`, extends the chain browser-side to the MCP
/// server's key, and delivers it to the server, which redeems it via
/// `mcp_register_v2`.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareMcpRegistrationDelegation {
    pub user_key: UserKey,
    pub expiration: Timestamp,
    pub trusted_url: String,
}

/// Result of `mcp_register_v2`: the expiration (ns since epoch) of the MCP
/// session grant just registered, plus the access level the user chose at
/// connect (`queries` = read-only, `all` = full). The server reads `permissions`
/// to learn the read-only state up front — with the v2 flow there is no
/// completion POST carrying it.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct McpRegistrationV2 {
    pub expiration: Timestamp,
    pub permissions: Permissions,
}

/// Argument of `mcp_filter_live_sessions`: the MCP session principals (the
/// self-authenticating principals of MCP servers' session keys) to look up.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct McpFilterLiveSessionsRequest {
    pub session_principals: Vec<Principal>,
}

/// One MCP session `mcp_filter_live_sessions` found live: its session
/// principal and the expiration (ns since epoch) of its grant.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct McpLiveSession {
    pub session_principal: Principal,
    pub expiration: Timestamp,
}

/// Result of `mcp_filter_live_sessions`: the requested session principals that
/// hold a live MCP session grant.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct McpFilterLiveSessionsResponse {
    pub live_sessions: Vec<McpLiveSession>,
}

/// Error of `mcp_filter_live_sessions`.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum McpFilterLiveSessionsError {
    /// The request named more session principals than one call may look up.
    TooManySessions { limit: u64 },
}

#[derive(CandidType, Debug, Deserialize)]
pub enum AccountNameValidationError {
    NameTooLong,
}

#[derive(Clone, Debug, CandidType, Serialize, Deserialize, Default, Eq, PartialEq)]
pub struct DummyAuthConfig {
    pub prompt_for_index: bool,
}

#[derive(CandidType, Debug, Deserialize, PartialEq, Serialize)]
pub enum GetAccountError {
    NoSuchOrigin {
        anchor_number: AnchorNumber,
    },
    NoSuchAccount {
        anchor_number: AnchorNumber,
        origin: FrontendHostname,
    },
}

#[derive(CandidType, Debug, Deserialize, PartialEq)]
pub enum GetDefaultAccountError {
    InternalCanisterError(String),
    Unauthorized(Principal),
    NoSuchAnchor,
    NoSuchOrigin { anchor_number: AnchorNumber },
}

#[derive(CandidType, Debug, Deserialize, PartialEq)]
pub enum SetDefaultAccountError {
    InternalCanisterError(String),
    Unauthorized(Principal),
    NoSuchAnchor,
    NoSuchOrigin {
        anchor_number: AnchorNumber,
    },
    NoSuchAccount {
        anchor_number: AnchorNumber,
        origin: FrontendHostname,
    },
}

/// Creates or reuses a revocable session at one account and signs its identity to the
/// II frontend's own key.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareAccountSessionRequest {
    pub identity_number: IdentityNumber,
    pub origin: FrontendHostname,
    pub account_number: Option<AccountNumber>,
    pub session_key: SessionKey,
    /// Labels the browser in the user's session list, e.g. "Chrome on MacBook".
    pub browser_description: BrowserDescription,
    /// The browser's own public key, DER-encoded, as the registry currently holds it. A
    /// key this anchor has not seen registers a browser under it.
    pub current_browser_key: PublicKey,
    /// What the browser rotates to once this sign-in succeeds.
    pub next_browser_key: PublicKey,
    /// Signature over `session_key` and `next_browser_key`, verified with
    /// `current_browser_key`. A second signature by `next_browser_key` proves the browser
    /// holds the key it is announcing.
    pub current_browser_key_signature: ByteBuf,
    pub next_browser_key_signature: ByteBuf,
    /// The consented access level, fixed for the session's life.
    pub permissions: Option<Permissions>,
    /// Clamped to the session maximum.
    pub valid_for: Option<u64>,
    /// How long the session may go unminted before it is over. Clamped to between
    /// 10 minutes and the session's own granted length; absent leaves the
    /// canister's own default.
    pub max_idle: Option<u64>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareAccountSessionResponse {
    pub user_key: UserKey,
    pub expiration: Timestamp,
    /// Names the session this ceremony created, and is what `get_account_session` is
    /// given to collect the delegation signed for it. Not a credential: it names a
    /// session, it does not authorise one, and the caller has just proved it owns this
    /// one anyway.
    pub session_id: SessionId,
    /// Which browser this sign-in was attributed to, so the settings list can mark the one
    /// the user is looking at, and so the browser knows which registration its key now
    /// belongs to. Not a credential: a caller never presents it.
    pub browser_id: BrowserId,
    /// The principal apps see for this account. The caller is the anchor that owns it
    /// and can mint a delegation for it at any time, so this reveals nothing new; it
    /// saves the II frontend from having to mint one just to learn it.
    pub account_principal: Principal,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetAccountSessionRequest {
    pub identity_number: IdentityNumber,
    pub origin: FrontendHostname,
    pub account_number: Option<AccountNumber>,
    pub session_key: SessionKey,
    pub expiration: Timestamp,
    /// The session `prepare_account_session` created, named exactly rather than
    /// searched for.
    pub session_id: SessionId,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub struct GetAccountSessionResponse {
    pub signed_delegation: SignedDelegation,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AccountSessionError {
    Unauthorized(Principal),
    NoSuchAccount,
    NoSuchSession,
    /// The session is there, but no delegation was signed for the session key and
    /// expiration asked for. Told apart from `NoSuchSession` because the remedies differ:
    /// this one is answered by asking with the parameters `prepare_account_session`
    /// signed, not by signing in again.
    NoSuchDelegation,
    /// The browser's key is unusable, or its signature does not verify against it.
    InvalidBrowserKey,
    /// The browser presented a key it has already rotated away from, which happens when
    /// it never learned that its last sign-in succeeded. It holds the successor that does
    /// resolve, so the answer is to promote that one and present it.
    StaleBrowserKey,
    InternalCanisterError(String),
}

/// Mints an app delegation from a live session. The session is proven by the caller's
/// own chain, so nothing about the account is named in the request.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppPrepareDelegationRequest {
    pub session_key: SessionKey,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppPrepareDelegationResponse {
    pub user_key: UserKey,
    pub expiration: Timestamp,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppGetDelegationRequest {
    pub session_key: SessionKey,
    pub expiration: Timestamp,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppSessionError {
    /// No usable session behind this caller: revoked, expired, pruned, or never one at
    /// all. One outcome, because which of those it is depends on whether a prune has run
    /// yet, and because an app can act on none of them differently.
    ///
    /// The same fact its counterpart on [`AccountSessionError`] names, and named the
    /// same: the only difference is that this side matches the caller rather than being
    /// handed a session id.
    NoSuchSession,
    /// The session is live, but nothing was signed for the `(session_key, expiration)`
    /// asked for — so the expiration is one `app_prepare_delegation` never returned.
    /// Told apart from `NoSuchSession` because the remedy differs: prepare again and use
    /// what comes back, rather than sign in again.
    NoSuchDelegation,
    InternalCanisterError(String),
}

/// Signs one browser out of every app it is signed into.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RevokeBrowserSessionsRequest {
    pub identity_number: IdentityNumber,
    pub browser_id: BrowserId,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SessionRevokeError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationGrantConsentError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationRevokeConsentError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

/// What an app is told about its own consent. A record rather than a bare `bool`, so a
/// second fact about the decision can be added without a breaking change.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppNotificationConsentStatusResponse {
    pub is_granted: bool,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppNotificationConsentStatusError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppRevokeNotificationConsentError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationGrantConsentRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationRevokeConsentRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationConsentGrantedRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
}

/// Everything a browser uploads when it registers for Web Push.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SetWebPushSubscriptionRequest {
    pub anchor_number: AnchorNumber,
    pub endpoint: String,
    /// The subscription's own public key, uncompressed SEC1 P-256. Public: it decrypts
    /// nothing without a private scalar and forges nothing without `auth`.
    pub p256dh: ByteBuf,
    /// The public half of the pair the browser minted to encrypt `auth` with, uncompressed
    /// SEC1 P-256. Sent because the canister needs it to run its half of the agreement.
    pub transport_key: ByteBuf,
    /// The subscription's 16-byte `auth` secret under AES-128-GCM, 32 bytes with its tag.
    ///
    /// Encrypted because an ingress call is not confidential, and `(endpoint, p256dh,
    /// auth)` is all a forged push the browser will decrypt needs. What stands in for the
    /// private channel RFC 8291 assumes is the transport key this caller's key fetch
    /// minted, which exists only inside the canister and only until this call lands.
    pub sealed_auth: ByteBuf,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RemoveWebPushSubscriptionRequest {
    pub anchor_number: AnchorNumber,
    pub browser_id: BrowserId,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SetWebPushSubscriptionError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// Nothing here can open `sealed_auth`: the transport key it was encrypted to has
    /// expired, or a later key fetch from this browser replaced it. Fetch the keys again
    /// and re-send.
    TransportKeyExpired,
    InternalCanisterError(String),
}

/// What a browser needs before it can subscribe: the key every push is signed with, and
/// the one-shot key it encrypts `auth` to.
///
/// Answered by an update call rather than a query. A query reply is signed by one replica,
/// which could hand over a VAPID key of its own choosing, and a subscription binds to that
/// key permanently.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareWebPushSubscriptionResponse {
    /// Internet Identity's own VAPID public key, uncompressed SEC1 P-256.
    pub vapid_public_key: ByteBuf,
    /// Minted for this caller and this attempt, uncompressed SEC1 P-256. Its private half
    /// never leaves the canister and is dropped as soon as a subscribe spends it.
    pub transport_public_key: ByteBuf,
}

/// What `prepare_webpush_subscription` answers.
///
/// `Pending` is a retry signal rather than an error: the canister does not hold its VAPID
/// key yet, or the transport key is derived from randomness it keeps pooled and a pool
/// nobody has subscribed through for a while has none to serve. Asking is what puts the
/// missing one in flight. The caller re-calls the method.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum PrepareWebPushSubscriptionResult {
    Ok(PrepareWebPushSubscriptionResponse),
    Pending,
    Err(PrepareWebPushSubscriptionError),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum PrepareWebPushSubscriptionError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum RemoveWebPushSubscriptionError {
    Unauthorized(Principal),
    InternalCanisterError(String),
}

/// Registers the one-shot key a browser is about to hand its install, so the app that
/// spends it is the one this browser sent.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareNotificationAppLinkRequest {
    pub anchor_number: AnchorNumber,
    /// The principal of the one-shot key this browser is putting in the install URL.
    pub link_principal: Principal,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum PrepareNotificationAppLinkError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// The anonymous principal is held by everyone, so an install offered to it is one
    /// anybody could complete.
    LinkPrincipalIsAnonymous,
    /// This browser already points at an app that is delivering for this identity, and
    /// an install takes delivery off it. Switching delivery off clears the way, as does
    /// an app that never registered for Web Push.
    AppAlreadyDelivering,
    InternalCanisterError(String),
}

/// Numbers a Home Screen app's record. Public, so every call naming one is checked
/// against the principal the record belongs to.
pub type NotificationAppId = u64;

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct LinkNotificationAppRequest {
    pub anchor_number: AnchorNumber,
    /// The principal the app signs as, self-authenticating over the key it generated in
    /// its own partition.
    pub app_principal: Principal,
    /// The record this app already has, where it is linking a second identity to the app
    /// it is running as. Absent is a first install and takes a record of its own.
    pub app_id: Option<NotificationAppId>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct LinkNotificationAppResponse {
    /// Kept by the app, so a later link names the record it already has rather than
    /// taking a second one and leaving the anchors on the first.
    pub app_id: NotificationAppId,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum LinkNotificationAppError {
    /// The principal offered is not one a key can sign as, so no app could ever present
    /// it. Refused before the pending link is read, so the install is unspent and the app
    /// may call again until that link expires.
    AppPrincipalIsAnonymous,
    /// No browser of this identity is waiting for this caller, or the install it started
    /// has expired.
    NoPendingLink,
    /// A browser of this identity already signs as that principal.
    PrincipalAlreadyInUse,
    InternalCanisterError(String),
}

/// This identity asking the app its browser points at to deliver for it, which is also
/// what asks the app to prove it is still there: a reference that is off is skipped when
/// the canister picks who to send to, so the two cannot be separated. Probing first would
/// find nothing to wake, and switching on first would announce it and then say the same
/// thing again on the probe.
///
/// Never a subscription write: the subscription is the app's and is shared.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct EnableNotificationAppRequest {
    pub anchor_number: AnchorNumber,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum EnableNotificationAppError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// This browser points at no app.
    NoNotificationApp,
    /// Nothing could be woken, so nothing was switched on: the app has registered
    /// nothing, the browser counts as gone, or there was no room for another outcall.
    NotReachable,
    InternalCanisterError(String),
}

/// This identity asking the app its browser points at to stop delivering for it. Never a
/// subscription removal: the subscription is the app's and is shared with every other
/// identity pointing at it.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct DisableNotificationAppRequest {
    pub anchor_number: AnchorNumber,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum DisableNotificationAppError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// This browser points at no app.
    NoNotificationApp,
    InternalCanisterError(String),
}

/// Switches one app off, or back on, for this identity in one ICP Alerts install. The
/// identity's other devices, and the app's permission to notify it, stay as they are.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SetNotificationAppApplicationMutedRequest {
    pub anchor_number: AnchorNumber,
    /// The app's origin.
    pub origin: FrontendHostname,
    /// Whether ICP Alerts stops notifying this identity for the app on this device.
    pub muted: bool,
}

/// Why an app could not be switched off, or back on, in an ICP Alerts install.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SetNotificationAppApplicationMutedError {
    /// The caller signs with no key this identity is signed in from, nor with that of an ICP
    /// Alerts install one of its browsers points at.
    InvalidBrowserKey,
    /// No signed-in browser of the identity has ICP Alerts delivering through that key.
    NoNotificationApp,
    /// The identity has not allowed this app to notify it. Switching it back on is never
    /// refused for that.
    NotificationsNotAllowed,
    InternalCanisterError(String),
}

/// Asks which apps may notify this identity in one ICP Alerts install.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ListNotificationAppApplicationsRequest {
    pub anchor_number: AnchorNumber,
}

/// Why the apps that may notify an identity in one ICP Alerts install were not listed.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ListNotificationAppApplicationsError {
    /// The caller signs with no key this identity is signed in from, nor with that of an ICP
    /// Alerts install one of its browsers points at.
    InvalidBrowserKey,
    /// No signed-in browser of the identity has ICP Alerts delivering through that key.
    NoNotificationApp,
    InternalCanisterError(String),
}

/// The apps an identity allows to notify it, as one ICP Alerts install delivers them.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationAppApplications {
    /// What tells this identity apart from the others the same install notifies.
    pub identity_name: Option<String>,
    pub identity_created_at: Option<Timestamp>,
    /// Every app this identity allows to notify it.
    pub applications: Vec<NotificationAppApplication>,
}

/// An app an identity allows to notify it, as one ICP Alerts install delivers it.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationAppApplication {
    pub origin: FrontendHostname,
    /// When the app last had a notification queued for one of the identity's browsers.
    pub last_notified: Option<Timestamp>,
    /// Whether the identity switched it off on this install.
    pub muted: bool,
    pub delivery: NotificationAppApplicationDelivery,
    /// The devices of the app's installed web apps that notify this identity and are not
    /// known to be on another device than this ICP Alerts install.
    pub unlinked_installed_apps: Vec<BrowserDescription>,
    /// The devices of the app's installed web apps that notify this identity again once it
    /// signs in there, and are not known to be on another device than this ICP Alerts
    /// install. Not one that stopped answering its notifications, or whose browser the
    /// identity has not used for 60 days. Always given; optional for clients that know an
    /// older interface.
    pub signed_out_installed_apps: Option<Vec<BrowserDescription>>,
}

/// What notifies an identity for an app on the device of an ICP Alerts install.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationAppApplicationDelivery {
    /// ICP Alerts, unless the app is switched off, for at least some of the identity's
    /// accounts at the app.
    NotificationApp,
    /// Only the app's own installed web app, for all of them but the ones it turned off.
    InstalledApp,
    /// Nothing: the app turned its installed web app's notifications off for all of them.
    InstalledAppDisabled,
}

/// Asks which identities a Home Screen app delivers for, named by the app's own record.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationAppAnchorsRequest {
    pub app_id: NotificationAppId,
}

/// Asks what this browser's entry says about the app it points at, with no session.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetNotificationAppStatusRequest {
    pub anchor_number: AnchorNumber,
}

/// What a browser's entry says about the app it points at.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationAppInfo {
    /// Whether the app has registered for Web Push; false means opened without permission.
    pub subscribed: bool,
    /// Whether this identity wants it to deliver.
    pub enabled: bool,
    /// When the app last called, which is the only evidence there is that it still exists.
    pub last_seen_ns: Timestamp,
}

/// What a browser has. An install reads as `AwaitingInstall` only while its key can still
/// be spent; past that the app holding it can never finish, so it reads as nothing.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationAppStatus {
    Linked(NotificationAppInfo),
    /// When the key this browser handed its install stops being spendable.
    AwaitingInstall(Timestamp),
    NoApp,
}

/// Points this browser at the Home Screen app another identity on the device has, on the
/// authority of a token that identity signed. Spending it again changes nothing.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ClaimNotificationAppRequest {
    /// The claiming identity, whose browser ends up pointing at the app. The caller must be
    /// a browser of it.
    pub anchor_number: AnchorNumber,
    /// The identity that has the app, whose browser list the signature is verified against.
    pub offering_anchor_number: AnchorNumber,
    /// When the offering browser's signature stops being accepted.
    pub expires_at_ns: Timestamp,
    /// The offering browser's signature over both anchor numbers and that expiry.
    pub signature: ByteBuf,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ClaimNotificationAppError {
    /// The key the caller signed with is no browser key of the identity it named.
    InvalidBrowserKey,
    /// No browser of the offering identity signed this, or the one that did has rotated it.
    InvalidClaimToken,
    /// The token's expiry has passed.
    ClaimTokenExpired,
    /// The offering identity's browser points at no app to hand over.
    NoNotificationApp,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetWebPushSubscriptionStatusRequest {
    pub anchor_number: AnchorNumber,
}

/// What a browser is registered with, so the frontend can tell a registration that is
/// still live from one another identity's re-subscribe left behind.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct WebPushSubscriptionStatus {
    /// The relay endpoint this browser is registered with. Compared against the one the
    /// browser holds: a registration naming any other endpoint is stale.
    pub endpoint: String,
    /// `None` where the notification of every push posted through it has been removed
    /// since.
    pub unanswered_pushes: Option<UnansweredPushes>,
    /// When the push service last accepted Internet Identity's own notification, sent
    /// through it to check it. `None` once a notification pushed through it has been removed
    /// since: that is the answer.
    pub probe_sent_at_ns: Option<Timestamp>,
}

/// Pushes posted through one subscription whose notifications nothing has removed since.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct UnansweredPushes {
    pub count: u32,
    pub first_sent_at_ns: Timestamp,
    /// At least 3 of them, the first sent at least an hour ago: worth a probe.
    pub is_past_limit: bool,
}

/// A way an identity's notifications reach the calling browser's device.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationPath {
    /// Where this browser's wake-ups go: its own subscription, or the ICP Alerts app it
    /// routes through.
    ThisBrowser,
    /// That app's installed web apps of one of its frontends that deliver for one account:
    /// on the entries linked to this browser entry as sharing its device, and on this
    /// browser entry itself where the app disabled them. One that shares this browser
    /// entry and is not disabled checks its own path, and is not on this one.
    InstalledApps(InstalledAppsPath),
}

/// An app's installed web apps of one of its frontends that deliver for one account at it.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct InstalledAppsPath {
    pub origin: FrontendHostname,
    /// The account at that app whose installed web apps these are.
    pub account_principal: Principal,
    /// The frontend of that app the installed web apps are served from, where it is not
    /// the app's own origin. `None` is the app's own origin.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Which path to the calling browser's device to read, for the identity it signs for.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetNotificationPathStatusRequest {
    pub anchor_number: AnchorNumber,
    pub path: NotificationPath,
}

/// The subscriptions on one path that can deliver now, and the installed web apps on it
/// that their app disabled.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationPathStatus {
    /// One per subscription on the path that can deliver now, and one per installed web
    /// app on it that its app disabled. Empty where there is none.
    pub subscriptions: Vec<SubscriptionDeliveryStatus>,
}

/// One subscription on a path, and the pushes posted through it whose notifications
/// nothing removed since.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SubscriptionDeliveryStatus {
    /// `None` where the notification of every push posted through it has been removed
    /// since.
    pub unanswered_pushes: Option<UnansweredPushes>,
    /// When the push service last accepted Internet Identity's own notification, sent
    /// through it to check it. `None` once a notification pushed through it has been
    /// removed since: that is the answer.
    pub probe_sent_at_ns: Option<Timestamp>,
    /// Whether that probe, unanswered, has been out 10 seconds by the canister's clock,
    /// the least time it is given to be answered before its subscription may be removed.
    /// `false` where no probe is outstanding.
    pub has_probe_had_its_answer_time: bool,
    /// Whether the app disabled this installed web app subscription on its device:
    /// nothing is sent to it, and the device is not notified another way.
    pub is_disabled: Option<bool>,
}

/// Why `get_notification_path_status` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum GetNotificationPathStatusError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    InternalCanisterError(String),
}

/// Which path to the calling browser's device to probe, for the identity it signs for.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ProbeNotificationPathRequest {
    pub anchor_number: AnchorNumber,
    pub path: NotificationPath,
}

/// Why `probe_notification_path` sent nothing.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ProbeNotificationPathError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// Nothing on the path can be woken now.
    NotReachable,
    InternalCanisterError(String),
}

/// Whose installed web apps to remove where they did not answer: the app at `origin`, for the identity `anchor_number` names.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RemoveUnansweredPwaWebPushSubscriptionsRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
    /// The account at that app whose installed web apps to remove.
    pub account_principal: Principal,
    /// The frontend of that app the installed web apps are served from, where it is not
    /// the app's own origin. `None` is the app's own origin.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Why `remove_unanswered_pwa_webpush_subscriptions` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum RemoveUnansweredPwaWebPushSubscriptionsError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    InternalCanisterError(String),
}

/// Whether the calling installed web app's browser entry shares its device with another
/// way its identity is notified.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SameDeviceLinkStatus {
    /// This entry is already linked to another entry of the identity.
    Linked,
    /// Another signed-in entry of the identity may deliver this app's notifications:
    /// through ICP Alerts it has switched on, or through its own subscription.
    OtherPathMayDeliver,
    NoOtherPath,
}

/// Why `app_get_same_device_link_status` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppGetSameDeviceLinkStatusError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

/// The one-shot key an installed web app registers for its browser entry's same-device link.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppPrepareSameDeviceLinkRequest {
    /// A one-shot P-256 public key, DER-encoded SPKI as WebCrypto exports it.
    pub link_public_key: PublicKey,
}

/// Why `app_prepare_same_device_link` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppPrepareSameDeviceLinkError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

/// A claim of the same-device link the key `link_public_key` was registered for, by a browser of the identity `anchor_number` names.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ClaimSameDeviceLinkRequest {
    pub anchor_number: AnchorNumber,
    pub link_public_key: PublicKey,
    /// By the one-shot key, over the claim message `browser_key` defines.
    pub signature: ByteBuf,
}

/// Why `claim_same_device_link` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ClaimSameDeviceLinkError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// No other entry of this identity awaits that key, or its time is up.
    NoPendingLink,
    /// Also what the text names when an entry is already linked, the caller holds an
    /// installed web app of its own, or the signature is not that key's over this claim.
    InternalCanisterError(String),
}

/// Which installed web app `app_probe_pwa_webpush_subscription` probes.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppProbePwaWebPushSubscriptionRequest {
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Why `app_probe_pwa_webpush_subscription` sent nothing.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppProbePwaWebPushSubscriptionError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    /// The session's installed web app has no subscription that can be woken now.
    NotReachable,
    InternalCanisterError(String),
}

/// Scoped to `(origin, recipient)`: the same id sent to two recipients is two
/// notifications. The canisters sending for one origin share its id space.
pub type NotificationId = u64;

/// Internet Identity's own id for one entry in one browser's inbox, assigned when the
/// entry is deposited. Unique within that inbox, which is what a wake-up names it by.
pub type InboxNotificationId = u64;

/// Orders an origin's entries against its own only, so marking everything
/// `High` gains nothing. Web Push's levels, forwarded as sent.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum Urgency {
    VeryLow,
    Low,
    Normal,
    High,
}

/// A content-free signal: the app holds the content, the recipient's device
/// fetches it. A re-send means that content changed, and replaces the entry
/// while it is still pending; once delivered the id is forgotten.
///
/// Acceptance is not a delivery guarantee — an entry may expire, be displaced
/// by a more urgent one from the same origin, or fail at the channel.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct Notification {
    pub id: NotificationId,
    pub recipient: Principal,
    /// Dropped undelivered once passed. `None` means II's default retention,
    /// which is also the ceiling.
    pub expires_at: Option<Timestamp>,
    /// `None` means `Normal`.
    pub urgency: Option<Urgency>,
}

/// Applies in order: a later entry for a `(recipient, id)` supersedes an
/// earlier one, and the reply names each pair at most once.
impl Notification {
    /// A notification with no expiry and no urgency, which II reads as its
    /// default retention and `Normal`.
    pub fn new(id: NotificationId, recipient: Principal) -> Self {
        Self {
            id,
            recipient,
            expires_at: None,
            urgency: None,
        }
    }
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SendNotificationArg {
    pub origin: FrontendHostname,
    pub notifications: Vec<Notification>,
    pub derivation_origin: Option<FrontendHostname>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotAcceptedReason {
    /// No such recipient at this origin.
    NoSuchRecipient,
    /// The recipient has no notification channel enabled.
    NoChannel,
    /// No room. Send it again from `retry_after`.
    Deferred { retry_after: Timestamp },
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotAccepted {
    pub id: NotificationId,
    pub recipient: Principal,
    pub reason: NotAcceptedReason,
}

/// Anything `not_accepted` does not name was accepted.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct SendNotificationResponse {
    pub not_accepted: Vec<NotAccepted>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum SendNotificationError {
    /// The application lists no such sender: no file, an empty or unusable one,
    /// or one that does not name the caller.
    NoSuchSender,
    /// The application at the derivation origin lists no such frontend: no file, an
    /// unusable one, or one that does not name it.
    NoSuchFrontend,
    /// More entries than II will process in one call; nothing was enqueued.
    /// `limit` is fixed, not a measure of how much the queue holds.
    TooManyNotifications { limit: u32 },
    /// Also a malformed or non-canonical origin, carrying the reason.
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareNotificationDelegationRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
    /// `None` is the unreserved default account.
    pub account_number: Option<AccountNumber>,
    pub session_key: SessionKey,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PrepareNotificationDelegationResponse {
    pub user_key: UserKey,
    pub expiration: Timestamp,
    /// Goes in the sender_info field of every call made with this delegation;
    /// tells the app which account it is being called for.
    pub sender_info: ByteBuf,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetNotificationDelegationRequest {
    pub anchor_number: AnchorNumber,
    pub origin: FrontendHostname,
    /// `None` is the unreserved default account.
    pub account_number: Option<AccountNumber>,
    pub session_key: SessionKey,
    pub expiration: Timestamp,
}

#[derive(Clone, Debug, CandidType, Deserialize)]
pub struct GetNotificationDelegationResponse {
    pub signed_delegation: SignedDelegation,
    /// Authenticates sender_info on those calls.
    pub sender_info_signature: ByteBuf,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationDelegationError {
    /// The caller is no browser of this identity, that browser is not
    /// registered for Web Push, or the identity has not allowed this app to
    /// notify it.
    NoNotificationAccess,
    NoSuchDelegation,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetNotificationRequest {
    pub anchor_number: AnchorNumber,
    /// Whose inbox holds it. An app's key signs for every browser pointing at the app,
    /// so the browser cannot be taken from the caller alone.
    pub browser_id: BrowserId,
    pub inbox_notification_id: InboxNotificationId,
}

/// What a service worker shows for one wake-up: the app and account it is for, the
/// canister holding its content, and which notification.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct NotificationToShow {
    /// `None` where Internet Identity sent this itself: it is about the identity rather
    /// than an app, so there is no origin to name.
    pub origin: Option<FrontendHostname>,
    /// `None` is the unreserved default account.
    pub account_number: Option<AccountNumber>,
    pub canister_id: Principal,
    pub id: NotificationId,
    /// Set where Internet Identity sent this itself, and what it has to say.
    pub event: Option<NotificationEvent>,
}

/// Asks the canister to wake the Home Screen app this browser points at, so the browser
/// can learn whether it is still there.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct ProbeNotificationAppRequest {
    pub anchor_number: AnchorNumber,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum ProbeNotificationAppError {
    /// The caller signs with no key this identity is signed in from.
    InvalidBrowserKey,
    /// This browser points at no app, so there is nothing to wake.
    NoNotificationApp,
    /// Nothing was sent, so there is nothing to watch for: the app has registered nothing,
    /// this identity has it switched off or is signed out, or there was no room to send.
    NotReachable,
    InternalCanisterError(String),
}

/// Something Internet Identity has to tell the user about their own identity.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotificationEvent {
    /// This device now receives this identity's notifications.
    NotificationsOn(IdentityForNotification),
}

/// Which identity a notification is about, in the terms the user knows it by.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct IdentityForNotification {
    pub anchor_number: AnchorNumber,
    /// What the user called it, where they have named it.
    pub name: Option<String>,
}

/// `None` once nothing is left to show.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct GetNotificationResponse {
    pub notification: Option<NotificationToShow>,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum GetNotificationError {
    /// The caller signs with no key of this identity, and none of an app it routes through.
    InvalidBrowserKey,
    InternalCanisterError(String),
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RemoveNotificationRequest {
    pub anchor_number: AnchorNumber,
    pub browser_id: BrowserId,
    /// As the wake-up that announced it named it.
    pub inbox_notification_id: InboxNotificationId,
    /// Why the worker could not show it. Absent where it did.
    pub not_shown: Option<NotShownReason>,
}

/// Why the service worker could not show a notification: its call to the app's canister
/// for the content failed, which only the device sees.
#[derive(Clone, Copy, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum NotShownReason {
    /// The call got no answer.
    PayloadUnreachable,
    /// The app's canister rejected the call or trapped.
    PayloadRejected,
}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct RemoveNotificationResponse {}

#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum RemoveNotificationError {
    /// The caller signs with no key of this identity, and none of an app it routes through.
    InvalidBrowserKey,
    InternalCanisterError(String),
}

/// What `app_prepare_pwa_webpush_subscription` answers. `Pending` is the retry signal of
/// [`PrepareWebPushSubscriptionResult`]: the caller re-calls the method.
/// What `app_prepare_pwa_webpush_subscription` answers: the keys, `Pending` where II
/// is still fetching its VAPID key or drawing randomness, or why it refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppPreparePwaWebPushSubscriptionResult {
    Ok(PrepareWebPushSubscriptionResponse),
    Pending,
    Err(AppPreparePwaWebPushSubscriptionError),
}

/// Which installed web app `app_prepare_pwa_webpush_subscription` prepares for.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppPreparePwaWebPushSubscriptionRequest {
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Why `app_prepare_pwa_webpush_subscription` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppPreparePwaWebPushSubscriptionError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    /// The identity has not allowed this app to notify it.
    NotificationsNotAllowed,
    /// The app lists no such frontend: no file, an unusable one, or one that does not
    /// name `frontend_origin`.
    NoSuchFrontend,
    InternalCanisterError(String),
}

/// What an installed web app's page registers, or `None` to remove the subscription its
/// session's browser entry and account hold, which leaves one the app disabled as it is.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppSetPwaWebPushSubscriptionRequest {
    pub subscription: Option<PwaWebPushSubscription>,
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// An installed web app's Web Push subscription, with the fields of
/// [`SetWebPushSubscriptionRequest`] and the same encodings.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PwaWebPushSubscription {
    pub endpoint: String,
    /// The subscription's own public key, uncompressed SEC1 P-256.
    pub p256dh: ByteBuf,
    /// The public half of the pair the app minted to encrypt `auth` with, uncompressed
    /// SEC1 P-256.
    pub transport_key: ByteBuf,
    /// The subscription's 16-byte `auth` secret under AES-128-GCM, 32 bytes with its tag,
    /// encrypted to the transport key `app_prepare_pwa_webpush_subscription` answered.
    pub sealed_auth: ByteBuf,
}

/// Why `app_set_pwa_webpush_subscription` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppSetPwaWebPushSubscriptionError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    /// The identity has not allowed this app to notify it.
    NotificationsNotAllowed,
    /// Nothing here can open `sealed_auth`: the transport key it was encrypted to has
    /// expired, a later prepare replaced it, or the app no longer lists this frontend.
    /// Prepare again and re-send.
    TransportKeyExpired,
    /// Another subscription, of an account still signed in on its browser, holds this
    /// endpoint. Subscribe again for a fresh endpoint and re-send.
    EndpointInUse,
    InternalCanisterError(String),
}

/// Which installed web app `app_get_pwa_webpush_subscription_status` reads.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppGetPwaWebPushSubscriptionStatusRequest {
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Whether the calling installed web app's browser entry is subscribed for the session's
/// account at one frontend, and at which endpoint.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum PwaWebPushSubscriptionStatus {
    /// Nothing is subscribed for the session's account, the subscription awaits its
    /// `app_set_pwa_webpush_subscription`, or it delivers for another account.
    NotSubscribed,
    /// The app disabled this subscription for the session's account with
    /// `app_disable_pwa_webpush_subscription`.
    Disabled,
    Subscribed(WebPushSubscriptionStatus),
}

/// Why `app_get_pwa_webpush_subscription_status` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppGetPwaWebPushSubscriptionStatusError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

/// Which installed web app `app_disable_pwa_webpush_subscription` disables.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppDisablePwaWebPushSubscriptionRequest {
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// What `app_disable_pwa_webpush_subscription` answers: disabled, `Pending` where II is
/// still fetching the app's alternative origins, or why it refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppDisablePwaWebPushSubscriptionResult {
    Ok,
    Pending,
    Err(AppDisablePwaWebPushSubscriptionError),
}

/// Why `app_disable_pwa_webpush_subscription` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppDisablePwaWebPushSubscriptionError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    /// The app no longer lists the frontend among its alternative origins.
    NoSuchFrontend,
    InternalCanisterError(String),
}

/// Which inbox entry an installed web app's worker asks for.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppGetPwaNotificationRequest {
    /// As the wake-up that announced it named it.
    pub inbox_notification_id: InboxNotificationId,
}

/// Both `None` where the named entry is gone, or is not this app's for this session.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppGetPwaNotificationResponse {
    pub notification: Option<PwaNotification>,
    /// Set where Internet Identity sent this itself, and what it has to say.
    pub event: Option<PwaNotificationEvent>,
}

/// Something Internet Identity tells an installed web app's user.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum PwaNotificationEvent {
    /// This installed web app receives notifications.
    NotificationsOn,
}

/// Which notification an installed web app fetches the content of, and from which canister.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct PwaNotification {
    pub canister_id: Principal,
    pub id: NotificationId,
}

/// Why `app_get_pwa_notification` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppGetPwaNotificationError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}

/// Which inbox entry an installed web app's worker is done with, and whether it showed it.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub struct AppRemovePwaNotificationRequest {
    /// As the wake-up that announced it named it.
    pub inbox_notification_id: InboxNotificationId,
    /// Why the worker could not show it. Absent where it did.
    pub not_shown: Option<NotShownReason>,
    /// The frontend of the session's app the installed web app is served from, where it
    /// is not the app's own origin: one the app lists among its alternative origins.
    pub frontend_origin: Option<FrontendHostname>,
}

/// Why `app_remove_pwa_notification` refused.
#[derive(Clone, Debug, CandidType, Deserialize, Eq, PartialEq)]
pub enum AppRemovePwaNotificationError {
    /// No live session behind this caller: expired, idle, revoked, or never one at all.
    NoSuchSession,
    InternalCanisterError(String),
}
