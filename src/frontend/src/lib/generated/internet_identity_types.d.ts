import type { Principal } from '@icp-sdk/core/principal';
import type { ActorMethod } from '@icp-sdk/core/agent';
import type { IDL } from '@icp-sdk/core/candid';

export type Aaguid = Uint8Array | number[];
export type AccountDelegationError = { 'NoSuchDelegation' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export interface AccountInfo {
  /**
   * Configurable properties
   */
  'name' : [] | [string],
  'origin' : string,
  /**
   * Null is unreserved default account
   */
  'account_number' : [] | [AccountNumber],
  'last_used' : [] | [Timestamp],
}
export type AccountNumber = bigint;
export type AccountSessionError = {
    /**
     * The browser's key is unusable, or its signature does not verify against it.
     */
    'InvalidBrowserKey' : null
  } |
  {
    /**
     * The session is there, but no delegation was signed for the session_key and
     * expiration asked for. Ask again with the ones prepare_account_session returned;
     * signing in afresh is not the remedy.
     */
    'NoSuchDelegation' : null
  } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal } |
  {
    /**
     * The browser presented a key it has already rotated away from, which happens when it
     * never learned that its last sign-in succeeded. It holds the successor that does
     * resolve, so the answer is to promote that one and present it.
     */
    'StaleBrowserKey' : null
  } |
  { 'NoSuchSession' : null } |
  { 'NoSuchAccount' : null };
export interface AccountUpdate { 'name' : [] | [string] }
export type AddTentativeDeviceResponse = {
    /**
     * Device registration mode is off, either due to timeout or because it was never enabled.
     */
    'device_registration_mode_off' : null
  } |
  {
    /**
     * There is another device already added tentatively
     */
    'another_device_tentatively_added' : null
  } |
  {
    /**
     * Passkey with this public key is already used
     */
    'passkey_with_this_public_key_is_already_used' : null
  } |
  {
    /**
     * The device was tentatively added.
     */
    'added_tentatively' : {
      'verification_code' : string,
      /**
       * Expiration date, in nanos since the epoch
       */
      'device_registration_timeout' : Timestamp,
    }
  };
export type AnalyticsConfig = {
    'Plausible' : {
      'domain' : [] | [string],
      'track_localhost' : [] | [boolean],
      'hash_mode' : [] | [boolean],
      'api_host' : [] | [string],
    }
  };
export interface AnchorCredentials {
  'recovery_phrases' : Array<PublicKey>,
  'credentials' : Array<WebAuthnCredential>,
  'recovery_credentials' : Array<WebAuthnCredential>,
}
export type AppDisablePwaWebPushSubscriptionError = {
    /**
     * The app no longer lists frontend_origin in its /.well-known/ii-alternative-origins.
     */
    'NoSuchFrontend' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export interface AppDisablePwaWebPushSubscriptionRequest {
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
}
export interface AppGetDelegationRequest {
  'session_key' : SessionKey,
  /**
   * Must match the prepared value.
   */
  'expiration' : Timestamp,
}
export type AppGetPwaNotificationError = { 'InternalCanisterError' : string } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export interface AppGetPwaNotificationRequest {
  /**
   * As the wake-up that announced it named it.
   */
  'inbox_notification_id' : InboxNotificationId,
}
/**
 * Both null where the named entry is gone, or is not this app's for this session.
 */
export interface AppGetPwaNotificationResponse {
  'notification' : [] | [PwaNotification],
  /**
   * Set where Internet Identity sent this itself, and what it has to say.
   */
  'event' : [] | [PwaNotificationEvent],
}
export type AppGetPwaWebPushSubscriptionStatusError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export interface AppGetPwaWebPushSubscriptionStatusRequest {
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
}
export type AppGetSameDeviceLinkStatusError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export type AppNotificationConsentStatusError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
/**
 * What an app is told about its own consent. A record rather than a bare bool, so a
 * second fact about the decision can be added without a breaking change.
 */
export interface AppNotificationConsentStatusResponse { 'is_granted' : boolean }
export interface AppPrepareDelegationRequest {
  /**
   * The key the app delegation delegates to. Nothing about the account is named:
   * the caller's own session chain is what identifies it.
   */
  'session_key' : SessionKey,
}
export interface AppPrepareDelegationResponse {
  'user_key' : PublicKey,
  'expiration' : Timestamp,
}
export type AppPreparePwaWebPushSubscriptionError = {
    /**
     * The app lists no such frontend: no file, an unusable one, or one that does not
     * name frontend_origin.
     */
    'NoSuchFrontend' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  } |
  {
    /**
     * The identity has not allowed this app to notify it.
     */
    'NotificationsNotAllowed' : null
  };
export interface AppPreparePwaWebPushSubscriptionRequest {
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
}
export type AppPrepareSameDeviceLinkError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export interface AppPrepareSameDeviceLinkRequest {
  /**
   * A one-shot P-256 public key, DER-encoded SPKI as WebCrypto exports it. Accepted by
   * claim_same_device_link for 30 minutes.
   */
  'link_public_key' : Uint8Array | number[],
}
export type AppProbePwaWebPushSubscriptionError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  } |
  {
    /**
     * The session's installed web app has no subscription that can be woken now.
     */
    'NotReachable' : null
  };
export interface AppProbePwaWebPushSubscriptionRequest {
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
}
export type AppRemovePwaNotificationError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export interface AppRemovePwaNotificationRequest {
  /**
   * As the wake-up that announced it named it.
   */
  'inbox_notification_id' : InboxNotificationId,
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
  /**
   * Why the worker could not show it. Absent where it did.
   */
  'not_shown' : [] | [NotShownReason],
}
export type AppRevokeNotificationConsentError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  };
export type AppSessionError = {
    /**
     * The session is live, but nothing was signed for the session_key and expiration
     * asked for — so the expiration is one app_prepare_delegation never returned. Prepare
     * again and use what comes back; signing in afresh is not the remedy.
     */
    'NoSuchDelegation' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * No usable session behind this caller: revoked, expired, pruned, or never one at
     * all. One outcome, because which of those it is depends on whether a prune has run
     * yet, and because an app can act on none of them differently.
     */
    'NoSuchSession' : null
  };
export type AppSetPwaWebPushSubscriptionError = {
    /**
     * Another subscription, of an account still signed in on its browser, holds this
     * endpoint. Subscribe again for a fresh endpoint and re-send.
     */
    'EndpointInUse' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * Nothing here can open sealed_auth: the transport key it was encrypted to has
     * expired, a later prepare replaced it, or the app no longer lists this frontend.
     * Prepare again and re-send.
     */
    'TransportKeyExpired' : null
  } |
  {
    /**
     * No live session behind this caller: expired, idle, revoked, or never one at all.
     */
    'NoSuchSession' : null
  } |
  {
    /**
     * The identity has not allowed this app to notify it.
     */
    'NotificationsNotAllowed' : null
  };
/**
 * What an installed web app's page registers. Null removes the subscription held for the
 * calling session's browser, account and frontend.
 */
export interface AppSetPwaWebPushSubscriptionRequest {
  'subscription' : [] | [PwaWebPushSubscription],
  /**
   * The frontend of the session's app the installed web app is served from, where it is
   * not the app's own origin: one the app lists in its /.well-known/ii-alternative-origins.
   * Null is the app's own origin. Each frontend holds its own subscription per browser.
   */
  'frontend_origin' : [] | [FrontendHostname],
}
/**
 * Whether an organization domain can be used for SSO sign-in, read by
 * `app_sso_domain_status`. `name` is the organization's display name;
 * `retry_after` and `reason` are as for `SsoDiscoveryStatus.Failed`.
 */
export type AppSsoDomainStatus = { 'Available' : { 'name' : [] | [string] } } |
  {
    'Unavailable' : {
      'retry_after' : [] | [Timestamp],
      'reason' : [] | [string],
    }
  } |
  { 'Pending' : null };
/**
 * An app the identity decided a permission for, allowed or denied, for the user's own
 * list of their apps.
 */
export interface ApplicationInfo {
  /**
   * The origin the app's identity is derived for: what its accounts and its
   * notification consent are stored under.
   */
  'origin' : FrontendHostname,
  /**
   * Whether the app may notify the identity: it holds consent, and this deployment
   * notifies for it, as notification_consent_granted answers.
   */
  'notifications_allowed' : boolean,
  /**
   * When the app last had a notification queued for one of the identity's browsers,
   * or null where it never has.
   */
  'last_notified' : [] | [Timestamp],
  /**
   * The latest sign-in to any of the identity's accounts at the app, or null where
   * none was used.
   */
  'last_used' : [] | [Timestamp],
}
/**
 * Configuration parameters related to the archive.
 */
export interface ArchiveConfig {
  /**
   * Polling interval to fetch new entries from II (in nanoseconds).
   * Changes to this parameter will only take effect after an archive deployment.
   */
  'polling_interval_ns' : bigint,
  /**
   * Buffered archive entries limit. If reached, II will stop accepting new anchor operations
   * until the buffered operations are acknowledged by the archive.
   */
  'entries_buffer_limit' : bigint,
  /**
   * The allowed module hash of the archive canister.
   * Changing this parameter does _not_ deploy the archive, but enable archive deployments with the
   * corresponding wasm module.
   */
  'module_hash' : Uint8Array | number[],
  /**
   * The maximum number of entries to be transferred to the archive per call.
   */
  'entries_fetch_limit' : number,
}
/**
 * Information about the archive.
 */
export interface ArchiveInfo {
  /**
   * Configuration parameters related to the II archive.
   */
  'archive_config' : [] | [ArchiveConfig],
  /**
   * Canister id of the archive or empty if no archive has been deployed yet.
   */
  'archive_canister' : [] | [Principal],
}
/**
 * What II knows about this attribute for the account given in the request. Absent
 * where both fields would be.
 */
export interface AttributeMetadata {
  /**
   * The earlier choice for the row's key, however long ago it was made. Absent where
   * the user made none, or shared another value for the key.
   */
  'previous_choice' : [] | [PreviousAttributeChoice],
  /**
   * The same for the row's unscoped attribute name (`email` for
   * `openid:https://accounts.google.com:email`), which the app asks for to get the
   * row without its scope. Equals `previous_choice` for an unscoped key.
   */
  'previous_choice_unscoped' : [] | [PreviousAttributeChoice],
}
/**
 * A specification of an attribute to be certified.
 */
export interface AttributeSpec {
  /**
   * `<attribute_scope>:<attribute_name>` where `<attribute_scope>` is
   * either `openid:<issuer>` or `sso:<domain>`.
   * 
   * Examples:
   * - `openid:https://accounts.google.com:email`
   * - `sso:dfinity.org:email`
   */
  'key' : string,
  /**
   * If `value` is set, this attribute should be certified only if it matches
   * the current value. This enables the II frontend to request a certificate
   * for a set of attributes that is guaranteed to be approved by the user.
   * 
   * If `value` is absent, II goes by what this account chose for this key within
   * the past 30 days: it certifies the value the account agreed to share, or
   * leaves the key out if the account declined it. The key here is the attribute
   * name if `omit_scope` is true, and `key` otherwise. A key the identity holds no
   * value for that this sign-in can certify is left out, except an unscoped
   * `email` or `verified_email` key the account did not decline.
   * If the account made no such choice, a new value for the attribute was added
   * after it, the value it shared is no longer one this sign-in can certify, or
   * the identity holds no email for an unscoped email key the account did not
   * decline, the call fails with `ConsentRequired`.
   */
  'value' : [] | [Uint8Array | number[]],
  /**
   * Whether the attribute scope should be omitted before certification.
   * Certifying unscoped attributes is useful, e.g., when the user wants
   * to share their preferred email without revealing which OpenID
   * provider they use with II.
   * 
   * Examples (e.g., `key = "openid:https://accounts.google.com:email"`):
   * 1. If `omit_scope = true`, then the certified attribute key is `email`.
   * 2. Otherwise, the certified attribute key is literally the value of `key`.
   */
  'omit_scope' : boolean,
}
export type Aud = string;
/**
 * The authentication methods currently supported by II.
 */
export type AuthnMethod = { 'PubKey' : PublicKeyAuthn } |
  { 'WebAuthn' : WebAuthn };
export type AuthnMethodAddError = { 'InvalidMetadata' : string };
export interface AuthnMethodConfirmationCode {
  'confirmation_code' : string,
  'expiration' : Timestamp,
}
export type AuthnMethodConfirmationError = {
    'InternalCanisterError' : string
  } |
  {
    /**
     * Authentication method registration mode is off, either due to timeout or because it was never enabled.
     */
    'RegistrationModeOff' : null
  } |
  { 'Unauthorized' : Principal } |
  {
    /**
     * There is no registered authentication method to be confirmed.
     */
    'NoAuthnMethodToConfirm' : null
  } |
  {
    /**
     * Wrong confirmation code entered. Retry with correct code.
     */
    'WrongCode' : { 'retries_left' : number }
  };
export interface AuthnMethodData {
  'security_settings' : AuthnMethodSecuritySettings,
  /**
   * contains the following fields of the DeviceWithUsage type:
   * - alias
   * - origin
   * - authenticator_attachment: data taken from key_type and reduced to "platform", "cross_platform" or absent on migration
   * - usage: data taken from key_type and reduced to "recovery_phrase", "browser_storage_key" or absent on migration
   * Note: for compatibility reasons with the v1 API, the entries above (if present)
   * must be of the `String` variant. This restriction may be lifted in the future.
   */
  'metadata' : MetadataMapV2,
  /**
   * When the method was added. Absent if it was added before II recorded it.
   * Ignored on write: the canister sets it when the method is added.
   */
  'created_at' : [] | [Timestamp],
  'last_authentication' : [] | [Timestamp],
  'authn_method' : AuthnMethod,
}
export type AuthnMethodMetadataReplaceError = {
    /**
     * No authentication method found with the given public key.
     */
    'AuthnMethodNotFound' : null
  } |
  { 'InvalidMetadata' : string };
/**
 * This describes whether an authentication method is "protected" or not.
 * When protected, a authentication method can only be updated or removed if the
 * user is authenticated with that very authentication method.
 */
export type AuthnMethodProtection = { 'Protected' : null } |
  { 'Unprotected' : null };
export type AuthnMethodPurpose = { 'Recovery' : null } |
  { 'Authentication' : null };
export type AuthnMethodRegisterError = {
    /**
     * Passkey with this public key is already used
     */
    'PasskeyWithThisPublicKeyIsAlreadyUsed' : null
  } |
  {
    /**
     * Authentication method registration mode is off, either due to timeout or because it was never enabled.
     */
    'RegistrationModeOff' : null
  } |
  {
    /**
     * There is another authentication method already registered that needs to be confirmed first.
     */
    'RegistrationAlreadyInProgress' : null
  } |
  {
    /**
     * The caller's principal is not self-authenticating.
     */
    'NotSelfAuthenticating' : Principal
  } |
  {
    /**
     * The metadata of the provided authentication method contains invalid entries.
     */
    'InvalidMetadata' : string
  };
/**
 * Extra information about registration status for new authentication methods
 */
export interface AuthnMethodRegistrationInfo {
  /**
   * The timestamp at which the identity will turn off registration mode
   * (and the authentication method will be forgotten, if any, and if not verified)
   */
  'expiration' : Timestamp,
  /**
   * If present, the user has registered a new session. This new session needs to be confirmed before
   * 'expiration' in order for it be authorized to register an authentication method to the identity.
   */
  'session' : [] | [Principal],
  /**
   * If present, the user has registered a new authentication method. This new authentication
   * method needs to be confirmed before 'expiration' in order to be added to the identity.
   */
  'authn_method' : [] | [AuthnMethodData],
}
export type AuthnMethodRegistrationModeEnterError = {
    'InvalidRegistrationId' : string
  } |
  { 'InternalCanisterError' : string } |
  { 'AlreadyInProgress' : null } |
  { 'Unauthorized' : Principal };
export type AuthnMethodRegistrationModeExitError = {
    'PasskeyWithThisPublicKeyIsAlreadyUsed' : null
  } |
  { 'InternalCanisterError' : string } |
  { 'RegistrationModeOff' : null } |
  { 'Unauthorized' : Principal } |
  { 'InvalidMetadata' : string };
export type AuthnMethodReplaceError = {
    /**
     * Passkey with this public key is already used
     */
    'PasskeyWithThisPublicKeyIsAlreadyUsed' : null
  } |
  {
    /**
     * No authentication method found with the given public key.
     */
    'AuthnMethodNotFound' : null
  } |
  { 'InvalidMetadata' : string };
export interface AuthnMethodSecuritySettings {
  'protection' : AuthnMethodProtection,
  'purpose' : AuthnMethodPurpose,
}
export type AuthnMethodSecuritySettingsReplaceError = {
    /**
     * No authentication method found with the given public key.
     */
    'AuthnMethodNotFound' : null
  };
export interface AuthnMethodSessionInfo {
  'name' : [] | [string],
  'created_at' : [] | [Timestamp],
}
/**
 * Which browser a sign-in came from, as a token rather than a name to show. Products
 * get renamed — "Chrome OS" became "ChromeOS", "Mac OS X" became "macOS" — so the name
 * the user reads is derived in the frontend, where a rename reaches every stored record
 * at once. "Brand" is what the client hints call this, and BrowserInfo below is the
 * entry it describes.
 */
export type BrowserBrand = { 'Edge' : null } |
  { 'Firefox' : null } |
  { 'Safari' : null } |
  { 'SamsungInternet' : null } |
  { 'Opera' : null } |
  {
    /**
     * A browser this list does not name, shown as the client resolved it. Worth seeing
     * rather than hiding behind a generic label. Named variants are the six that hold
     * 97% of the web between them, because a variant is what earns an icon.
     */
    'Other' : string
  } |
  { 'Chrome' : null };
/**
 * What a browser reported about itself when it registered. Self-reported, so it is
 * something the user reads to recognise their own browser rather than evidence about
 * where a session came from. The canister stores these and never interprets them.
 */
export interface BrowserDescription {
  'os' : OperatingSystem,
  /**
   * The hardware, where the client can name it — Android is the only place that does.
   */
  'model' : [] | [string],
  'form_factor' : FormFactor,
  'brand' : BrowserBrand,
}
export interface BrowserInfo {
  'id' : number,
  /**
   * Sessions this browser holds. Zero means it is signed in to nothing.
   */
  'session_count' : number,
  /**
   * The Home Screen app this browser points at, where it has one. Absent is "not
   * installed, or installed and never opened": the record is created by the app's
   * first open, so there is nothing to point at before that. Absent too where the
   * record this browser points at is gone, and where this deployment does not notify.
   */
  'notification_app' : [] | [NotificationAppInfo],
  /**
   * Fixed at registration. A sign-in reporting something else registers its own entry,
   * so this describes a registration rather than the last sign-in.
   */
  'description' : BrowserDescription,
  'created_at' : Timestamp,
  /**
   * Advanced by a sign-in from this browser and by every session refresh it drives.
   */
  'last_used' : Timestamp,
}
export interface BufferedArchiveEntry {
  'sequence_number' : bigint,
  'entry' : Uint8Array | number[],
  'anchor_number' : UserNumber,
  'timestamp' : Timestamp,
}
/**
 * Captcha configuration
 * Default:
 * - max_unsolved_captchas: 500
 * - captcha_trigger: Static, CaptchaEnabled
 */
export interface CaptchaConfig {
  /**
   * Maximum number of unsolved captchas.
   */
  'max_unsolved_captchas' : bigint,
  /**
   * Configuration for when captcha protection should kick in.
   */
  'captcha_trigger' : {
      /**
       * Based on the rate of registrations compared to some reference time frame and allowing some leeway.
       */
      'Dynamic' : {
        /**
         * Length of the interval in seconds used to sample the reference rate of registrations.
         */
        'reference_rate_sampling_interval_s' : bigint,
        /**
         * Percentage of increased registration rate observed in the current rate sampling interval (compared to
         * reference rate) at which II will enable captcha for new registrations.
         */
        'threshold_pct' : number,
        /**
         * Length of the interval in seconds used to sample the current rate of registrations.
         */
        'current_rate_sampling_interval_s' : bigint,
      }
    } |
    {
      /**
       * Statically enable / disable captcha
       */
      'Static' : { 'CaptchaDisabled' : null } |
        { 'CaptchaEnabled' : null }
    },
}
export type CaptchaResult = ChallengeResult;
export interface CertifiedAttribute {
  'key' : string,
  'signature' : Uint8Array | number[],
  'value' : Uint8Array | number[],
}
export interface CertifiedAttributes {
  'expires_at_timestamp_ns' : Timestamp,
  'certified_attributes' : Array<CertifiedAttribute>,
}
export interface Challenge {
  'png_base64' : string,
  'challenge_key' : ChallengeKey,
}
export type ChallengeKey = string;
export interface ChallengeResult { 'key' : ChallengeKey, 'chars' : string }
export interface CheckCaptchaArg { 'solution' : string }
export type CheckCaptchaError = {
    /**
     * No registration flow ongoing for the caller.
     */
    'NoRegistrationFlow' : null
  } |
  {
    /**
     * This call is unexpected, see next_step.
     */
    'UnexpectedCall' : { 'next_step' : RegistrationFlowNextStep }
  } |
  {
    /**
     * The supplied solution was wrong. Try again with the new captcha.
     */
    'WrongSolution' : { 'new_captcha_png_base64' : string }
  };
export type ClaimNotificationAppError = {
    /**
     * The offering identity's browser points at no app to hand over.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The key the caller signed with is no browser key of the identity it named.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * No browser of the offering identity signed this, or the one that did has
     * rotated its key past it since.
     */
    'InvalidClaimToken' : null
  } |
  { 'ClaimTokenExpired' : null };
/**
 * Points a browser of the identity being added at the Home Screen app another identity on
 * the same device already has. One device has one such app, so a second identity joins the
 * existing one rather than installing its own.
 * 
 * The signature is the whole authority and nothing is stored between the two halves: a
 * browser of the offering identity signs over both anchor numbers and the expiry, and this
 * call spends it. Only a key that identity still holds verifies, and the expiry is bounded
 * from above, so an old signature is worthless.
 */
export interface ClaimNotificationAppRequest {
  'signature' : Uint8Array | number[],
  'offering_anchor_number' : UserNumber,
  'anchor_number' : UserNumber,
  'expires_at_ns' : bigint,
}
export type ClaimSameDeviceLinkError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  {
    /**
     * Also what the text names when an entry is already linked, the caller holds an
     * installed web app of its own, or the signature is not that key's over this claim.
     */
    'InternalCanisterError' : string
  } |
  {
    /**
     * No other entry of this identity awaits that key, or its 30 minutes are up.
     */
    'NoPendingLink' : null
  };
export interface ClaimSameDeviceLinkRequest {
  /**
   * By the one-shot key, over "ii-same-device-link", anchor_number as 8 big-endian
   * bytes, the length of the caller's principal as one byte, and that principal.
   */
  'signature' : Uint8Array | number[],
  'link_public_key' : Uint8Array | number[],
  'anchor_number' : UserNumber,
}
export type CreateAccountError = { 'AccountLimitReached' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal } |
  { 'NameTooLong' : null };
export type CredentialId = Uint8Array | number[];
export interface Delegation {
  /**
   * Restricts the kinds of calls the delegation permits: `"queries"`
   * restricts the sender to query calls (the IC rejects update calls
   * authenticated through such a delegation). Absent means unrestricted.
   */
  'permissions' : [] | [string],
  'pubkey' : PublicKey,
  'targets' : [] | [Array<Principal>],
  'expiration' : Timestamp,
}
export interface DelegationChain { 'links' : Array<DelegationLink> }
export interface DelegationLink {
  'child_dnskey' : SignedRRset,
  'child_ds' : SignedRRset,
}
export type DeployArchiveResult = {
    /**
     * Initial archive creation is already in progress.
     */
    'creation_in_progress' : null
  } |
  {
    /**
     * The archive was deployed successfully and the supplied wasm module has been installed. The principal of the archive
     * canister is returned.
     */
    'success' : Principal
  } |
  {
    /**
     * Archive deployment failed. An error description is returned.
     */
    'failed' : string
  };
export interface DeviceData {
  'alias' : string,
  /**
   * Metadata map for additional device information.
   * 
   * Note: some fields above will be moved to the metadata map in the future.
   * All field names of `DeviceData` (such as 'alias', 'origin, etc.) are
   * reserved and cannot be written.
   * In addition, the keys "usage" and "authenticator_attachment" are reserved as well.
   */
  'metadata' : [] | [MetadataMap],
  'origin' : [] | [string],
  'protection' : DeviceProtection,
  'pubkey' : DeviceKey,
  'key_type' : KeyType,
  'aaguid' : [] | [Aaguid],
  'purpose' : Purpose,
  'credential_id' : [] | [CredentialId],
}
export type DeviceKey = PublicKey;
export interface DeviceKeyWithAnchor {
  'pubkey' : DeviceKey,
  'anchor_number' : UserNumber,
}
/**
 * This describes whether a device is "protected" or not.
 * When protected, a device can only be updated or removed if the
 * user is authenticated with that very device.
 */
export type DeviceProtection = { 'unprotected' : null } |
  { 'protected' : null };
/**
 * Extra information about registration status for new devices
 */
export interface DeviceRegistrationInfo {
  /**
   * If present, the user has registered a new authentication method. This new authentication
   * method needs to be confirmed before 'expiration' in order to be added to the identity.
   */
  'tentative_device' : [] | [DeviceData],
  /**
   * The timestamp at which the anchor will turn off registration mode
   * (and the tentative device will be forgotten, if any, and if not verified)
   */
  'expiration' : Timestamp,
  /**
   * If present, the user has registered a new session. This new session needs to be confirmed before
   * 'expiration' in order for it be authorized to register an authentication method to the identity.
   */
  'tentative_session' : [] | [Principal],
}
/**
 * The same as `DeviceData` but with the `last_usage` field.
 * This field cannot be written, hence the separate type.
 */
export interface DeviceWithUsage {
  'alias' : string,
  'last_usage' : [] | [Timestamp],
  'metadata' : [] | [MetadataMap],
  'origin' : [] | [string],
  'protection' : DeviceProtection,
  'pubkey' : DeviceKey,
  'key_type' : KeyType,
  'aaguid' : [] | [Aaguid],
  'purpose' : Purpose,
  'credential_id' : [] | [CredentialId],
}
export type DisableNotificationAppError = {
    /**
     * This browser points at no app.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
/**
 * This identity asking the app its browser points at to stop delivering for it. Never a
 * subscription removal: the subscription is the app's and is shared with every other
 * identity pointing at it.
 */
export interface DisableNotificationAppRequest { 'anchor_number' : UserNumber }
export interface DnsProofBundle {
  'root_dnskey' : SignedRRset,
  /**
   * The RRsets being authenticated, in CNAME-resolution order.
   * Single-leaf case: one hop. CNAME case: intermediate CNAMEs,
   * then the final TXT.
   */
  'hops' : Array<SignedRRset>,
  /**
   * One delegation chain per signing zone the bundle touches.
   * Single-zone direct case (Gmail, iCloud, …): one chain.
   * Cross-zone CNAME case (Proton, Tutanota, M365 custom domains):
   * one chain per signing zone touched.
   */
  'chains' : Array<DelegationChain>,
}
/**
 * DNSSEC trust-anchor list. Any feature that needs DNSSEC-verified DNS
 * records consumes the same anchors; not specific to email recovery.
 */
export interface DnssecConfig {
  /**
   * IANA root KSK trust anchors. Multiple are accepted simultaneously so
   * KSK rollover is a single config change in the next upgrade arg.
   */
  'root_anchors' : Array<DnssecRootAnchor>,
}
/**
 * One IANA root KSK trust anchor, in the same shape IANA publishes at
 * `data.iana.org/root-anchors/root-anchors.xml`. Only `digest_type = 2`
 * (SHA-256) is accepted; the legacy SHA-1 form is rejected at the
 * verifier boundary.
 */
export interface DnssecRootAnchor {
  'algorithm' : number,
  'key_tag' : number,
  'digest_type' : number,
  'digest' : Uint8Array | number[],
}
/**
 * DoH (DNS-over-HTTPS) configuration.
 * 
 * Lookups for a registered domain in `reserved_domains` (matched
 * case-insensitively) draw from an outcall budget of their own, so lookups
 * for other domains can never use up the capacity these domains rely on.
 * Null reserves no domain. Cache entries are populated on demand and re-used
 * until `max_cache_age_secs` elapses (default 3600s when null).
 */
export interface DohConfig {
  'reserved_domains' : [] | [Array<string>],
  'max_cache_age_secs' : [] | [bigint],
}
/**
 * Why a DoH resolution failed, as a typed discriminant rather than a
 * free-form string. The FE reads this directly to segment the
 * `doh_reason` analytics property — no string parsing.
 */
export type DohFailureReason = { 'AllProvidersFailed' : null } |
  { 'ResponseMalformed' : string } |
  { 'QuorumFailed' : { 'total' : number, 'agreeing' : number } };
export interface DummyAuthConfig {
  /**
   * Prompts user for a index value (0 - 255) when set to true,
   * this is used in e2e to have multiple dummy auth identities.
   */
  'prompt_for_index' : boolean,
}
export interface EmailChallenge { 'nonce' : string, 'expires_at' : Timestamp }
/**
 * Strictly-public, user-copyable diagnostics for one pending challenge
 * (see email_challenge_diagnostics). Intended for a support ticket so a
 * case can be lined up across the SMTP gateway logs and the canister's
 * production logs via message_id. NO email address, anchor, principal,
 * delegation/seed, or inner error string — reason_code is the failing
 * variant's name only.
 */
export interface EmailChallengeDiagnostics {
  'created_at' : Timestamp,
  'verification_path' : VerificationPath,
  'message_id' : [] | [string],
  'reason_code' : string,
}
export interface EmailChallengeDnsInput {
  'dns_proof' : [] | [DnsProofBundle],
  'address' : string,
}
/**
 * Shared by both flows (recovery + verified emails). The variants
 * describe inbound-DKIM-challenge failure modes; none are
 * recovery-specific.
 */
export type EmailChallengeError = { 'EmailVerificationFailed' : string } |
  { 'DkimLeafMismatch' : null } |
  { 'InternalCanisterError' : string } |
  { 'NonceUnknown' : null } |
  { 'DohFetchFailed' : DohFailureReason } |
  { 'NoDkimLeafExpected' : null } |
  {
    /**
     * The anchor has reached its per-bucket cap (currently only fires
     * for the verified-emails bucket). FE shows a "limit reached"
     * notice; user must remove an existing entry to add another.
     */
    'LimitReached' : { 'limit' : number }
  } |
  { 'DomainNotSupported' : string } |
  { 'AddressNotRegistered' : null } |
  {
    /**
     * email_challenge_submit_dkim_leaf was called with an empty `hops`
     * vector; an FE that can't walk DNSSEC must drive
     * email_challenge_resolve_via_doh instead.
     */
    'EmptyDkimLeafHops' : null
  } |
  { 'Unauthorized' : Principal } |
  { 'NonceExpired' : null } |
  { 'AddressMismatch' : null } |
  {
    /**
     * The submitted address didn't pass shape validation (missing `@`,
     * empty local-part or domain, whitespace, oversized parts). Distinct
     * from DomainNotSupported, which is about a valid address whose
     * registered domain can't be verified.
     */
    'InvalidEmailAddress' : string
  } |
  { 'SubjectNotSigned' : null } |
  { 'AddressAlreadyRegistered' : null };
/**
 * Argument to email_challenge_resolve_via_doh. Wrapped in a record (like
 * EmailChallengeSubmitDkimLeafArg) so the method can grow fields without a
 * breaking interface change; nonce is the lookup key and is always
 * required.
 */
export interface EmailChallengeResolveViaDohArg { 'nonce' : string }
/**
 * Polling status returned by `email_challenge_status` — shared between
 * the recovery flow and the verified-emails flow. `RegistrationSucceeded`
 * covers both "recovery email bound" and "verified email bound";
 * `RecoveryReady` is recovery-only and only emitted when the pending
 * entry's `PendingKind` is `Recover`.
 */
export type EmailChallengeStatus = { 'Failed' : EmailChallengeError } |
  { 'ResolvingDoh' : null } |
  { 'NeedDkimLeaf' : { 'selector' : string } } |
  {
    'RecoveryReady' : {
      'user_key' : UserKey,
      'expiration' : Timestamp,
      'anchor_number' : IdentityNumber,
    }
  } |
  { 'RegistrationSucceeded' : null } |
  { 'Expired' : null } |
  { 'Pending' : null };
/**
 * Used by both the recovery flow and the verified-emails flow. The
 * pending entry's `PendingKind` dispatches to the right anchor sink
 * after the cryptographic check; the argument itself is flow-neutral.
 */
export interface EmailChallengeSubmitDkimLeafArg {
  /**
   * Delegation chains for signed zones touched by `hops` that
   * weren't already covered by the skeleton chain anchored at
   * prepare time. Empty for same-zone resolution.
   */
  'extra_chains' : Array<DelegationChain>,
  /**
   * The DKIM resolution chain in CNAME order, ending in a TXT. At
   * least one hop required; bounded by `MAX_CNAME_HOPS = 4` at the
   * canister side. For the Gmail-style direct-TXT case this is a
   * single-element vec.
   * 
   * When the FE cannot walk a fully-signed DNSSEC resolution for the
   * leaf — the DKIM record CNAMEs into an unsigned zone (e.g.
   * `selector1._domainkey.outlook.com` is a signed CNAME into the
   * unsigned `outbound.protection.outlook.com`) — it must NOT submit
   * an empty vec here; it drives `email_challenge_resolve_via_doh`
   * instead, which resolves the key over the canister's DoH path.
   */
  'hops' : Array<SignedRRset>,
  'nonce' : string,
}
export interface EmailRecoveryCredential {
  'created_at' : Timestamp,
  'address' : string,
  'last_used' : [] | [Timestamp],
}
export interface EmailRecoveryGetDelegationArgs {
  'session_key' : SessionKey,
  'expiration' : Timestamp,
  'nonce' : string,
}
export type EnableNotificationAppError = {
    /**
     * This browser points at no app.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * Nothing could be woken, so nothing was switched on: the app has registered
     * nothing, the browser counts as gone, or there was no room for another outcall.
     */
    'NotReachable' : null
  };
/**
 * This identity asking the app its browser points at to deliver for it, which is also
 * what asks the app to prove it is still there: a reference that is off is skipped when
 * the canister picks who to send to, so the two cannot be separated. Probing first would
 * find nothing to wake, and switching on first would announce it and then say the same
 * thing again on the probe. The probe is the announcement. Where nothing can be woken the
 * switch does not stay on.
 * 
 * Never a subscription write: the subscription is the app's and is shared.
 */
export interface EnableNotificationAppRequest { 'anchor_number' : UserNumber }
export type ForgetApplicationsError = { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export interface ForgetApplicationsRequest {
  /**
   * As list_applications spells them.
   */
  'origins' : Array<FrontendHostname>,
  'anchor_number' : UserNumber,
}
/**
 * Reported where the client can state it and inferred where it cannot, so unknown is a
 * real answer: the browsers exposing no client hints are the ones this is least sure of.
 */
export type FormFactor = { 'Unknown' : null } |
  { 'Tablet' : null } |
  { 'Desktop' : null } |
  { 'Mobile' : null };
export type FrontendHostname = string;
export type GetAccountError = {
    'NoSuchOrigin' : { 'anchor_number' : UserNumber }
  } |
  {
    'NoSuchAccount' : {
      'origin' : FrontendHostname,
      'anchor_number' : UserNumber,
    }
  };
export interface GetAccountSessionRequest {
  /**
   * The session prepare_account_session created.
   */
  'session_id' : bigint,
  'session_key' : SessionKey,
  'origin' : FrontendHostname,
  'account_number' : [] | [AccountNumber],
  'expiration' : Timestamp,
  'identity_number' : UserNumber,
}
export interface GetAccountSessionResponse {
  'signed_delegation' : SignedDelegation,
}
export type GetAccountsError = { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export type GetAttributesError = { 'AuthorizationError' : Principal } |
  { 'ValidationError' : { 'problems' : Array<string> } } |
  { 'GetAccountError' : GetAccountError };
export interface GetAttributesRequest {
  /**
   * Origin of the relying party in the attribute sharing flow.
   */
  'origin' : FrontendHostname,
  /**
   * II account for the relying party.
   */
  'account_number' : [] | [AccountNumber],
  /**
   * The attribute to be retrieved, must be a subset of certified_attributes from
   * the prepare_attributes response.
   */
  'attributes' : Array<[string, Uint8Array | number[]]>,
  /**
   * Timestamp received from the prepare_attributes call.
   */
  'issued_at_timestamp_ns' : Timestamp,
  /**
   * Identity for which the attributes should be prepared.
   */
  'identity_number' : IdentityNumber,
}
export type GetDefaultAccountError = {
    'NoSuchOrigin' : { 'anchor_number' : UserNumber }
  } |
  { 'NoSuchAnchor' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export type GetDelegationResponse = {
    /**
     * The signature is not ready. Maybe retry by calling `prepare_delegation`
     */
    'no_such_delegation' : null
  } |
  {
    /**
     * The signed delegation was successfully retrieved.
     */
    'signed_delegation' : SignedDelegation
  };
export type GetIcrc3AttributeError = { 'AuthorizationError' : Principal } |
  { 'NoSuchSignature' : null } |
  { 'ValidationError' : { 'problems' : Array<string> } } |
  { 'GetAccountError' : GetAccountError };
export interface GetIcrc3AttributeRequest {
  /**
   * Origin of the relying party in the attribute sharing flow.
   */
  'origin' : FrontendHostname,
  /**
   * II account for the relying party.
   */
  'account_number' : [] | [AccountNumber],
  /**
   * The message blob from PrepareIcrc3AttributeResponse.
   */
  'message' : Uint8Array | number[],
  /**
   * Identity for which the attributes were prepared.
   */
  'identity_number' : IdentityNumber,
}
export interface GetIcrc3AttributeResponse {
  'signature' : Uint8Array | number[],
}
export type GetIdAliasError = {
    /**
     * Internal canister error. See the error message for details.
     */
    'InternalCanisterError' : string
  } |
  {
    /**
     * The principal is not authorized to call this method with the given arguments.
     */
    'Unauthorized' : Principal
  } |
  {
    /**
     * The credential(s) are not available: may be expired or not prepared yet (call prepare_id_alias to prepare).
     */
    'NoSuchCredentials' : string
  };
/**
 * The request to retrieve the actual signed id alias credentials.
 * The field values should be equal to the values of corresponding
 * fields from the preceding `PrepareIdAliasRequest` and `PrepareIdAliasResponse`.
 */
export interface GetIdAliasRequest {
  'rp_id_alias_jwt' : string,
  'issuer' : FrontendHostname,
  'issuer_id_alias_jwt' : string,
  'relying_party' : FrontendHostname,
  'identity_number' : IdentityNumber,
}
/**
 * Asks what this browser's entry says about the app it points at, for a page that has
 * the browser key and no session.
 */
export interface GetNotificationAppStatusRequest {
  'anchor_number' : UserNumber,
}
export interface GetNotificationDelegationRequest {
  'session_key' : SessionKey,
  'origin' : FrontendHostname,
  'account_number' : [] | [AccountNumber],
  'expiration' : Timestamp,
  'anchor_number' : UserNumber,
}
export interface GetNotificationDelegationResponse {
  /**
   * Authenticates sender_info on those calls.
   */
  'sender_info_signature' : Uint8Array | number[],
  'signed_delegation' : SignedDelegation,
}
export type GetNotificationError = {
    /**
     * The caller signs with no key this identity is signed in from, and with no key of
     * an app one of its browsers routes through.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
export type GetNotificationPathStatusError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
export interface GetNotificationPathStatusRequest {
  'path' : NotificationPath,
  'anchor_number' : UserNumber,
}
export interface GetNotificationRequest {
  'inbox_notification_id' : InboxNotificationId,
  /**
   * Whose inbox holds it. An app's key signs for every browser pointing at the app, so
   * the browser cannot be taken from the caller alone.
   */
  'browser_id' : number,
  'anchor_number' : UserNumber,
}
/**
 * Null where the named entry is gone: taken, expired, or dropped with the registration.
 */
export interface GetNotificationResponse {
  'notification' : [] | [NotificationToShow],
}
/**
 * Request for `get_sso_discovery_status`.
 */
export interface GetSsoDiscoveryStatusRequest {
  'target_app_origin' : [] | [FrontendHostname],
  'org_domain' : string,
}
export interface GetWebPushSubscriptionStatusRequest {
  'anchor_number' : UserNumber,
}
export type HeaderField = [string, string];
export interface HttpRequest {
  'url' : string,
  'method' : string,
  'body' : Uint8Array | number[],
  'headers' : Array<HeaderField>,
  'certificate_version' : [] | [number],
}
export interface HttpResponse {
  'body' : Uint8Array | number[],
  'headers' : Array<HeaderField>,
  'upgrade' : [] | [boolean],
  'status_code' : number,
}
export type Icrc3Value = { 'Int' : bigint } |
  { 'Map' : Array<[string, Icrc3Value]> } |
  { 'Nat' : bigint } |
  { 'Blob' : Uint8Array | number[] } |
  { 'Text' : string } |
  { 'Array' : Array<Icrc3Value> };
/**
 * The signed id alias credentials for each involved party.
 */
export interface IdAliasCredentials {
  'rp_id_alias_credential' : SignedIdAlias,
  'issuer_id_alias_credential' : SignedIdAlias,
}
export interface IdRegFinishArg {
  'name' : [] | [string],
  'authn_method' : AuthnMethodData,
}
export type IdRegFinishError = {
    /**
     * A gated SSO login for a non-`sub` org: the user must first sign in
     * through the org's primary client.
     */
    'SsoNormalLoginRequired' : null
  } |
  {
    /**
     * No registration flow ongoing for the caller.
     */
    'NoRegistrationFlow' : null
  } |
  {
    /**
     * This call is unexpected, see next_step.
     */
    'UnexpectedCall' : { 'next_step' : RegistrationFlowNextStep }
  } |
  {
    /**
     * The supplied authn_method is not valid.
     */
    'InvalidAuthnMethod' : string
  } |
  {
    /**
     * Error while persisting the new identity.
     */
    'StorageError' : string
  };
export interface IdRegFinishResult { 'identity_number' : bigint }
export interface IdRegNextStepResult {
  /**
   * The next step in the registration flow
   */
  'next_step' : RegistrationFlowNextStep,
}
export type IdRegStartError = {
    /**
     * The method was called anonymously, which is not supported.
     */
    'InvalidCaller' : null
  } |
  {
    /**
     * A registration flow is already in progress.
     */
    'AlreadyInProgress' : null
  } |
  {
    /**
     * Too many registrations. Please try again later.
     */
    'RateLimitExceeded' : null
  };
/**
 * Information about the anchor
 */
export interface IdentityAnchorInfo {
  /**
   * The name of the Internet Identity
   */
  'name' : [] | [string],
  /**
   * The timestamp at which the anchor was created
   */
  'created_at' : [] | [Timestamp],
  /**
   * All devices that can authenticate to this anchor
   */
  'devices' : Array<DeviceWithUsage>,
  /**
   * OpenID accounts linked to this anchor
   */
  'openid_credentials' : [] | [Array<OpenIdCredential>],
  /**
   * Device registration status used when adding devices, see DeviceRegistrationInfo
   */
  'device_registration' : [] | [DeviceRegistrationInfo],
}
export interface IdentityAuthnInfo {
  'authn_methods' : Array<AuthnMethod>,
  'recovery_authn_methods' : Array<AuthnMethod>,
}
/**
 * Which identity a notification is about, in the terms the user knows it by: nobody
 * recognises an identity by its number.
 */
export interface IdentityForNotification {
  'name' : [] | [string],
  'anchor_number' : UserNumber,
}
export interface IdentityInfo {
  'authn_methods' : Array<AuthnMethodData>,
  /**
   * Verified emails bound to this anchor (absent when none is
   * configured). Capped at MAX_VERIFIED_EMAILS_PER_ANCHOR; the FE
   * shows a "limit reached" notice in the wizard when adding
   * beyond the cap.
   */
  'verified_emails' : [] | [Array<VerifiedEmail>],
  /**
   * Authentication method independent metadata
   */
  'metadata' : MetadataMapV2,
  'name' : [] | [string],
  /**
   * Email-recovery credentials bound to this anchor (absent when
   * none is configured). The canister API currently caps the list
   * at one entry — the FE renders the recovery-email card from
   * the first one — but exposing it as a `vec` lets future
   * multi-credential support land without a candid schema bump.
   */
  'email_recovery' : [] | [Array<EmailRecoveryCredential>],
  /**
   * The timestamp at which the anchor was created
   */
  'created_at' : [] | [Timestamp],
  /**
   * Browsers this anchor has signed in from (absent when it has never
   * created a session), so the Settings UI can offer "sign this browser
   * out" without a separate call.
   */
  'browsers' : [] | [Array<BrowserInfo>],
  /**
   * The anchor's synced trusted-MCP-server config (absent when the
   * anchor never wrote one). Carried here rather than read from the
   * mcp_get_config query so the Settings UI has a certified value to
   * render and to base its writes on: identity_info is an update
   * call, so its response is certified through consensus, whereas a
   * query reply a single malicious node could forge is not.
   */
  'mcp_config' : [] | [McpConfig],
  'authn_method_registration' : [] | [AuthnMethodRegistrationInfo],
  'openid_credentials' : [] | [Array<OpenIdCredential>],
}
export type IdentityInfoError = {
    /**
     * Internal canister error. See the error message for details.
     */
    'InternalCanisterError' : string
  } |
  {
    /**
     * The principal is not authorized to call this method with the given arguments.
     */
    'Unauthorized' : Principal
  };
export type IdentityMetadataReplaceError = {
    /**
     * Internal canister error. See the error message for details.
     */
    'InternalCanisterError' : string
  } |
  {
    /**
     * The principal is not authorized to call this method with the given arguments.
     */
    'Unauthorized' : Principal
  } |
  {
    /**
     * The identity including the new metadata exceeds the maximum allowed size.
     */
    'StorageSpaceExceeded' : {
      'space_required' : bigint,
      'space_available' : bigint,
    }
  };
/**
 * API V2 specific types
 * WARNING: These type are experimental and may change in the future.
 */
export type IdentityNumber = bigint;
export interface IdentityPropertiesReplace { 'name' : [] | [string] }
export type IdentityPropertiesReplaceError = {
    'InternalCanisterError' : string
  } |
  { 'Unauthorized' : Principal } |
  { 'NameTooLong' : { 'limit' : bigint } } |
  {
    'StorageSpaceExceeded' : {
      'space_required' : bigint,
      'space_available' : bigint,
    }
  };
/**
 * Internet Identity's own id for one entry in one browser's inbox, assigned when the entry
 * is deposited and unique within that inbox. A wake-up names its entry by this, so the
 * service worker shows the notification the push was sent for.
 */
export type InboxNotificationId = bigint;
export interface InstalledAppsPath {
  'origin' : FrontendHostname,
  /**
   * The frontend of that app the installed web apps are served from, where it is not the
   * app's own origin: one the app lists in its /.well-known/ii-alternative-origins. Null
   * is the app's own origin.
   */
  'frontend_origin' : [] | [FrontendHostname],
  /**
   * The account at that app whose installed web apps these are.
   */
  'account_principal' : Principal,
}
/**
 * Init arguments of II which can be supplied on install and upgrade.
 * 
 * Each field is wrapped is `opt` to indicate whether the field should
 * keep the previous value or update to a new value (e.g. `null` keeps the previous value).
 * 
 * Some fields, like `analytics_config`, have an additional nested `opt`, this indicates
 * enable/disable status (e.g. `opt null` disables a feature while `null` leaves it untouched).
 */
export interface InternetIdentityInit {
  /**
   * DoH (DNS-over-HTTPS) configuration. While set, the canister fetches
   * DKIM/DMARC TXT records via HTTP outcalls for any email domain when no
   * DNSSEC chain is available; while unset, it doesn't. Same set/clear
   * pattern.
   */
  'doh_config' : [] | [[] | [DohConfig]],
  /**
   * Configuration to set the canister as production mode.
   * For now, this is used only to show or hide the banner.
   */
  'is_production' : [] | [boolean],
  /**
   * Backend canister ID, needed for backward compatibility.
   */
  'backend_canister_id' : [] | [Principal],
  /**
   * Configuration to show dapps explorer or not
   */
  'enable_dapps_explorer' : [] | [boolean],
  /**
   * Set lowest and highest anchor
   */
  'assigned_user_number_range' : [] | [[bigint, bigint]],
  /**
   * Configuration for New Origin Flows.
   * If present, list of origins using the new authentication flow.
   */
  'new_flow_origins' : [] | [Array<string>],
  /**
   * DNSSEC verification configuration. Trust anchors used by any feature
   * that verifies DNS records against the IANA-rooted DNSSEC chain
   * (currently the email-recovery DKIM/DMARC flow). See
   * `docs/ongoing/email-recovery.md` §7.5.
   * 
   * Wrapped in `opt opt` to match the same set/clear pattern as
   * `analytics_config` / `dummy_auth`: outer null keeps the previously
   * stored value across an upgrade, `opt null` clears it, `opt opt c`
   * sets it to `c`.
   */
  'dnssec_config' : [] | [[] | [DnssecConfig]],
  /**
   * Deploy flag relaxing the https requirement for the Web Push endpoint a
   * browser registers, for a deployment whose relay is a local server rather
   * than a push service. As above, only loopback hosts (localhost / 127.0.0.1)
   * may then be plain http; null / opt false (the default) require https.
   */
  'notifications_allow_insecure_endpoint' : [] | [boolean],
  /**
   * Server-side switch for the notifications feature. `opt true` enables every
   * notification endpoint, for any app; `opt false` disables them. Omitting it on
   * upgrade keeps the stored value, and a canister that never stored one has them
   * disabled.
   */
  'notifications_enabled' : [] | [boolean],
  /**
   * Configuration parameters related to the II archive.
   * Note: some parameters changes (like the polling interval) will only take effect after an archive deployment.
   * See ArchiveConfig for details.
   */
  'archive_config' : [] | [ArchiveConfig],
  /**
   * Set the amounts of cycles sent with the create canister message.
   * This is configurable because in the staging environment cycles are required.
   * The canister creation cost on mainnet is currently 100'000'000'000 cycles. If this value is higher thant the
   * canister creation cost, the newly created canister will keep extra cycles.
   */
  'canister_creation_cycles_cost' : [] | [bigint],
  /**
   * Configuration for Web Analytics
   */
  'analytics_config' : [] | [[] | [AnalyticsConfig]],
  /**
   * Deploy flag for the legacy DNSSEC email-recovery path. Defaults to
   * off (DoH-only); `opt true` re-enables it.
   */
  'enable_dnssec_email_recovery' : [] | [boolean],
  /**
   * Configuration for Related Origins Requests.
   * If present, list of origins from where registration is allowed.
   */
  'related_origins' : [] | [Array<string>],
  /**
   * Configurations for OpenID clients
   */
  'openid_configs' : [] | [Array<OpenIdConfig>],
  /**
   * Backend origin, needed to sync configuration with frontend.
   */
  'backend_origin' : [] | [string],
  /**
   * Configuration of the captcha in the registration flow.
   */
  'captcha_config' : [] | [CaptchaConfig],
  /**
   * URL of the official MCP connector the deployment ships, if any. Same
   * set/clear pattern as `dnssec_config`: null keeps the previously stored
   * value, `opt null` clears it, `opt opt "https://..."` sets it.
   */
  'mcp_official_url' : [] | [[] | [string]],
  /**
   * Configuration for dummy authentication used in e2e tests.
   */
  'dummy_auth' : [] | [[] | [DummyAuthConfig]],
  /**
   * Deploy flag relaxing the https requirement for sender-list outcalls to
   * loopback hosts (localhost / 127.0.0.1) so e2e tests and local development can
   * serve the list over plain http. null / opt false (the default) require https
   * for every notifying origin, and a non-loopback origin always requires https.
   */
  'notifications_allow_insecure_sender_list' : [] | [boolean],
  /**
   * Deploy flag relaxing the `https` requirement for SSO discovery outcalls to
   * loopback hosts (`localhost` / `127.0.0.1`) so e2e tests can point at local
   * mock IdPs served over plain `http`. Unset / `false` (the default) require
   * `https` for every discovery host. Never enable in production — non-loopback
   * hosts always require `https` regardless.
   */
  'sso_allow_insecure_discovery' : [] | [boolean],
  /**
   * Rate limit for the `register` call.
   */
  'register_rate_limit' : [] | [RateLimitConfig],
}
export interface InternetIdentityStats {
  'storage_layout_version' : number,
  'users_registered' : bigint,
  'assigned_user_number_range' : [bigint, bigint],
  'archive_info' : ArchiveInfo,
  'canister_creation_cycles_cost' : bigint,
  /**
   * Map from event aggregation to a sorted list of top 100 sub-keys to their weights.
   * Example: {"prepare_delegation_count 24h ic0.app": [{"https://dapp.com", 100}, {"https://dapp2.com", 50}]}
   */
  'event_aggregations' : Array<[string, Array<[string, bigint]>]>,
}
/**
 * OpenID specific types
 */
export type Iss = string;
export type JWT = string;
export type KeyType = { 'platform' : null } |
  { 'seed_phrase' : null } |
  { 'cross_platform' : null } |
  { 'unknown' : null } |
  { 'browser_storage_key' : null };
export type LinkNotificationAppError = { 'InternalCanisterError' : string } |
  {
    /**
     * A browser of this identity already signs as that principal.
     */
    'PrincipalAlreadyInUse' : null
  } |
  {
    /**
     * No browser of this identity is waiting for this caller, or the install it started
     * has expired.
     */
    'NoPendingLink' : null
  } |
  {
    /**
     * The record is keyed by this principal, and the anonymous one is held by everyone,
     * so any caller at all would resolve to that record.
     */
    'AppPrincipalIsAnonymous' : null
  };
export interface LinkNotificationAppRequest {
  /**
   * The principal the app signs as, over the key it generated in its own partition.
   */
  'app_principal' : Principal,
  /**
   * The record this app already has, where it is linking a second identity to the app
   * it is running as. Null is a first install and takes a record of its own.
   */
  'app_id' : [] | [NotificationAppId],
  'anchor_number' : UserNumber,
}
export interface LinkNotificationAppResponse {
  /**
   * Kept by the app, so a later link names the record it already has.
   */
  'app_id' : NotificationAppId,
}
export type ListApplicationsError = { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export interface ListApplicationsRequest { 'anchor_number' : UserNumber }
export type ListAvailableAttributesError = {
    'AuthorizationError' : Principal
  } |
  { 'ValidationError' : { 'problems' : Array<string> } };
/**
 * List available attributes
 */
export interface ListAvailableAttributesRequest {
  /**
   * The app and the account at it to report earlier choices for, in each row's
   * `AttributeMetadata`. Absent `origin` reports none. Absent `account_number` is the
   * unnumbered account at that app, not the account set as its default, as in
   * `prepare_icrc3_attributes`. An `account_number` needs an `origin`.
   */
  'origin' : [] | [FrontendHostname],
  'account_number' : [] | [AccountNumber],
  /**
   * Optional list of attribute keys to filter by.
   * Each key is either a fully-scoped key (e.g.,
   * `"openid:https://accounts.google.com:email"` or
   * `"sso:dfinity.org:email"`) or an unscoped attribute name (e.g.,
   * `"email"`) which matches all scopes.
   * If not provided, all available attributes are returned.
   */
  'attributes' : [] | [Array<string>],
  /**
   * Identity for which available attributes should be listed.
   */
  'identity_number' : IdentityNumber,
  /**
   * Whether Apple private relay addresses are listed, as `email` and
   * `verified_email` rows. They only take mail from senders registered with
   * II's Apple developer team. Absent or `false` leaves them out.
   */
  'include_private_relay_emails' : [] | [boolean],
}
export type ListAvailableAttributesResponse = Array<
  [string, Uint8Array | number[], [] | [AttributeMetadata]]
>;
export type ListNotificationAppApplicationsError = {
    /**
     * No signed-in browser of the identity has ICP Alerts delivering through that key.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The caller signs with no key this identity is signed in from, nor with that of an ICP
     * Alerts install one of its browsers points at.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
/**
 * Asks which apps may notify this identity in one ICP Alerts install.
 */
export interface ListNotificationAppApplicationsRequest {
  'anchor_number' : UserNumber,
}
export type LookupByRegistrationIdError = { 'InvalidRegistrationId' : string };
/**
 * The identity's synced trusted-MCP-server configuration: a master toggle and
 * the single MCP server URL the user trusts. Persisted on-chain (keyed by
 * anchor), so it follows the identity across all of its devices — unlike the
 * device-local CLI-access toggle. `url` is kept verbatim so the Settings UI can
 * display/re-probe a path-based endpoint; the connect flow matches trust by
 * origin.
 */
export interface McpConfig { 'url' : [] | [string], 'enabled' : boolean }
export type McpFilterLiveSessionsError = {
    /**
     * The request named more session principals than one call may look up.
     */
    'TooManySessions' : { 'limit' : bigint }
  };
export interface McpFilterLiveSessionsRequest {
  /**
   * The MCP session principals to look up: the self-authenticating principals
   * of MCP servers' session keys. At most 1000.
   */
  'session_principals' : Array<Principal>,
}
export interface McpFilterLiveSessionsResponse {
  /**
   * The requested session principals that hold a live MCP session, in
   * request order and without repeats.
   */
  'live_sessions' : Array<McpLiveSession>,
}
export interface McpLiveSession {
  /**
   * When the session's grant expires, in ns since the epoch.
   */
  'expiration' : Timestamp,
  'session_principal' : Principal,
}
/**
 * Result of mcp_prepare_delegation. Carries the account_number the canister
 * used (the one named in the request, or the anchor's default account at
 * target_origin when none was named) so the MCP server can thread the same
 * account into mcp_get_delegation — the default is mutable, so re-resolving
 * it in `get` could otherwise diverge and yield NoSuchDelegation.
 */
export interface McpPrepareDelegation {
  'user_key' : UserKey,
  'account_number' : [] | [AccountNumber],
  'expiration' : Timestamp,
}
/**
 * Result of mcp_register_v2: the expiration (ns since epoch) of the MCP session
 * grant, plus the access level the user chose at connect (queries = read-only,
 * all = full). The server reads permissions to learn the read-only state up
 * front (the v2 flow has no completion POST carrying it).
 */
export interface McpRegistrationV2 {
  'permissions' : Permissions,
  'expiration' : Timestamp,
}
/**
 * Map with some variants for the value type.
 * Note, due to the Candid mapping this must be a tuple type thus we cannot name the fields `key` and `value`.
 */
export type MetadataMap = Array<
  [
    string,
    { 'map' : MetadataMap } |
      { 'string' : string } |
      { 'bytes' : Uint8Array | number[] },
  ]
>;
/**
 * Map with some variants for the value type.
 * Note, due to the Candid mapping this must be a tuple type thus we cannot name the fields `key` and `value`.
 */
export type MetadataMapV2 = Array<
  [
    string,
    { 'Map' : MetadataMapV2 } |
      { 'String' : string } |
      { 'Bytes' : Uint8Array | number[] },
  ]
>;
export interface NotAccepted {
  'id' : NotificationId,
  'recipient' : Principal,
  'reason' : NotAcceptedReason,
}
export type NotAcceptedReason = { 'NoSuchRecipient' : null } |
  { 'NoChannel' : null } |
  { 'Deferred' : { 'retry_after' : Timestamp } };
/**
 * Why the service worker could not show a notification: its call to the app's canister
 * for the content failed, which only the device sees.
 */
export type NotShownReason = {
    /**
     * The call got no answer.
     */
    'PayloadUnreachable' : null
  } |
  {
    /**
     * The app's canister rejected the call or trapped.
     */
    'PayloadRejected' : null
  };
export interface Notification {
  'id' : NotificationId,
  /**
   * Null means Normal.
   */
  'urgency' : [] | [Urgency],
  'recipient' : Principal,
  /**
   * Null means II's default retention, which is also the ceiling.
   */
  'expires_at' : [] | [Timestamp],
}
/**
 * Asks which identities a Home Screen app delivers for, named by the app's own record.
 */
export interface NotificationAppAnchorsRequest { 'app_id' : NotificationAppId }
export interface NotificationAppApplication {
  /**
   * Whether set_notification_app_application_muted switched it off here.
   */
  'muted' : boolean,
  /**
   * As list_applications spells it.
   */
  'origin' : FrontendHostname,
  /**
   * When the app last had a notification queued for one of the identity's browsers, or
   * null where it never has.
   */
  'last_notified' : [] | [Timestamp],
  /**
   * The devices of the app's installed web apps that are signed out but still have their
   * notifications set up, and are not known to be on another device than this ICP Alerts
   * install. Not one that stopped answering its notifications, or whose browser the
   * identity has not used for 60 days. One known to be on this device is only listed where
   * it and the others there notify all of the identity's accounts at the app once signed in.
   */
  'signed_out_installed_apps' : [] | [Array<BrowserDescription>],
  /**
   * The devices of the app's installed web apps that notify this identity and are not
   * known to be on another device than this ICP Alerts install. One of them may be on
   * the same device, which is then notified twice where ICP Alerts delivers the app too.
   */
  'unlinked_installed_apps' : Array<BrowserDescription>,
  'delivery' : NotificationAppApplicationDelivery,
}
/**
 * What notifies this identity for an app on the device of the ICP Alerts install.
 */
export type NotificationAppApplicationDelivery = {
    /**
     * Nothing: the app turned its installed web app's notifications off for all of them.
     */
    'InstalledAppDisabled' : null
  } |
  {
    /**
     * ICP Alerts, unless the app is switched off, for at least some of the identity's
     * accounts at the app.
     */
    'NotificationApp' : null
  } |
  {
    /**
     * Only the app's own installed web app, for all of them but the ones it turned off.
     */
    'InstalledApp' : null
  };
export interface NotificationAppApplications {
  /**
   * What tells this identity apart from the others the same install notifies.
   */
  'identity_name' : [] | [string],
  'identity_created_at' : [] | [Timestamp],
  /**
   * Every app this identity allows to notify it.
   */
  'applications' : Array<NotificationAppApplication>,
}
/**
 * Numbers a Home Screen app's record. Public, so every call naming one is checked
 * against the principal the record belongs to.
 */
export type NotificationAppId = bigint;
export interface NotificationAppInfo {
  /**
   * When the app last called, which is the only evidence there is that it still
   * exists: nothing says when a user deletes a web app from their Home Screen.
   */
  'last_seen_ns' : bigint,
  /**
   * Whether this identity wants it to deliver.
   */
  'enabled' : boolean,
  /**
   * Whether the app has registered for Web Push. False means it has been opened and
   * the permission has not been given yet.
   */
  'subscribed' : boolean,
}
/**
 * What a browser has. An install reads as AwaitingInstall only while its key can still be
 * spent; past that the app holding it can never finish, so it reads as nothing.
 */
export type NotificationAppStatus = { 'Linked' : NotificationAppInfo } |
  { 'NoApp' : null } |
  {
    /**
     * When the key this browser handed its install stops being spendable.
     */
    'AwaitingInstall' : bigint
  };
export interface NotificationConsentGrantedRequest {
  'origin' : string,
  'anchor_number' : UserNumber,
}
export type NotificationDelegationError = {
    /**
     * The caller is no browser of this identity, that browser is not registered
     * for Web Push, or the identity has not allowed this app to notify it.
     */
    'NoNotificationAccess' : null
  } |
  { 'NoSuchDelegation' : null } |
  { 'InternalCanisterError' : string };
/**
 * Something Internet Identity has to tell the user about their own identity.
 */
export type NotificationEvent = {
    /**
     * This device now receives this identity's notifications.
     */
    'NotificationsOn' : IdentityForNotification
  };
/**
 * Why a notification call was refused.
 */
export type NotificationGrantConsentError = {
    'InternalCanisterError' : string
  } |
  { 'Unauthorized' : Principal };
export interface NotificationGrantConsentRequest {
  'origin' : string,
  'anchor_number' : UserNumber,
}
/**
 * Scoped to the recipient and the canister sending it: two canisters may each use
 * one id for one recipient.
 */
export type NotificationId = bigint;
/**
 * A way this identity's notifications reach the calling browser's device.
 */
export type NotificationPath = {
    /**
     * Where this browser's wake-ups go: its own subscription, or the ICP Alerts app it
     * routes through.
     */
    'ThisBrowser' : null
  } |
  {
    /**
     * That app's installed web apps of one of its frontends that deliver for one account:
     * on the entries linked to this browser entry as sharing its device, and on this
     * browser entry itself where the app disabled them. One that shares this browser entry
     * and is not disabled checks its own path, and is not on this one.
     */
    'InstalledApps' : InstalledAppsPath
  };
export interface NotificationPathStatus {
  /**
   * One per subscription on the path that can deliver now, and one per installed web
   * app on it that its app disabled. Empty where there is none.
   */
  'subscriptions' : Array<SubscriptionDeliveryStatus>,
}
export type NotificationRevokeConsentError = {
    'InternalCanisterError' : string
  } |
  { 'Unauthorized' : Principal };
export interface NotificationRevokeConsentRequest {
  'origin' : string,
  'anchor_number' : UserNumber,
}
/**
 * What a service worker shows for one wake-up: the app and account it is for, the
 * canister holding its content, and which notification.
 */
export interface NotificationToShow {
  'id' : NotificationId,
  /**
   * Null where Internet Identity sent this itself: it is about the identity rather
   * than an app, so there is no origin to name and none is looked up.
   */
  'origin' : [] | [FrontendHostname],
  'canister_id' : Principal,
  /**
   * Set where Internet Identity sent this itself, and what it has to say. An app's
   * notification carries no text: the service worker fetches it from the app with a
   * delegation it mints for the purpose, which is what keeps the content off the push
   * service. One of these carries no text either, for the same reason, but there is
   * nothing to fetch and nobody to mint for. The words are the frontend's, so this
   * says what happened rather than what to show.
   */
  'event' : [] | [NotificationEvent],
  'account_number' : [] | [AccountNumber],
}
export type OfferNotificationAppError = {
    /**
     * This browser has no app to offer.
     */
    'NoNotificationApp' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * The caller is no browser of this identity.
     */
    'Unauthorized' : Principal
  };
/**
 * Offers the Home Screen app this browser has to another identity signed in on the
 * same browser, which is the only party that can reach both. The handle says nothing
 * about which app it is.
 */
export interface OfferNotificationAppRequest { 'anchor_number' : UserNumber }
export interface OpenIDRegFinishArg {
  'jwt' : JWT,
  'name' : string,
  /**
   * Target dapp origin, set only for a first gated SSO login.
   */
  'origin' : [] | [string],
  'salt' : Salt,
  /**
   * SSO discovery domain the JWT was obtained through, or null for a direct
   * provider (Google / Microsoft / Apple). Selects the JWK source.
   */
  'discovery_domain' : [] | [string],
}
export interface OpenIdConfig {
  'auth_uri' : string,
  'jwks_uri' : string,
  'logo' : string,
  'name' : string,
  'fedcm_uri' : [] | [string],
  'email_verification' : [] | [OpenIdEmailVerification],
  'issuer' : string,
  'auth_scope' : Array<string>,
  /**
   * Optional initial set of JWKs used to seed this provider's JWK cache on
   * install, so JWT verification works before the first jwks_uri fetch and
   * across upgrades (the cache is persisted in stable memory). The outer vec
   * is the set of JWKs; each inner vec is one JWK, given as the list of its
   * JSON (field, value) pairs, e.g. a single RSA key is
   * vec { vec { record { "kty"; "RSA" }; record { "kid"; "..." };
   * record { "n"; "..." }; record { "e"; "AQAB" } } }.
   */
  'seed_jwks' : [] | [Array<Array<[string, string]>>],
  'client_id' : string,
}
export interface OpenIdCredential {
  'aud' : Aud,
  'iss' : Iss,
  'sub' : Sub,
  'metadata' : MetadataMapV2,
  /**
   * When the account was linked. Absent if it was linked before II recorded it.
   */
  'created_at' : [] | [Timestamp],
  /**
   * SSO discovery domain this credential was verified through. `None` for
   * direct-provider credentials (Google / Apple / Microsoft).
   */
  'sso_domain' : [] | [string],
  /**
   * Human-readable SSO name from the domain's
   * `/.well-known/ii-openid-configuration`. `None` when the domain
   * doesn't publish one — callers should fall back to `sso_domain`
   * for the label.
   */
  'sso_name' : [] | [string],
  'last_usage_timestamp' : [] | [Timestamp],
}
export type OpenIdCredentialAddError = {
    'OpenIdCredentialAlreadyRegistered' : null
  } |
  { 'InternalCanisterError' : string } |
  { 'JwtExpired' : null } |
  { 'Unauthorized' : Principal } |
  { 'JwtVerificationFailed' : null };
export type OpenIdCredentialKey = [Iss, Sub, Aud];
export type OpenIdCredentialRemoveError = { 'InternalCanisterError' : string } |
  { 'OpenIdCredentialNotFound' : null } |
  { 'Unauthorized' : Principal };
export type OpenIdDelegationError = {
    /**
     * The credential is registered on an anchor, but through a different SSO
     * discovery domain than the one this login was verified through, so the
     * domain-scoped anchor lookup cannot resolve it. `registered_sso_domain` is
     * the domain the credential is registered through (`null` for a credential
     * stored without a domain stamp). A sign-up with the same credential would be
     * rejected with `OpenIdCredentialAlreadyRegistered`, since registration
     * uniqueness spans all discovery domains.
     */
    'SsoDomainMismatch' : { 'registered_sso_domain' : [] | [string] }
  } |
  { 'NoSuchDelegation' : null } |
  { 'NoSuchAnchor' : null } |
  { 'JwtExpired' : null } |
  { 'JwtVerificationFailed' : null };
export type OpenIdEmailVerification = { 'Google' : null } |
  { 'Unknown' : null } |
  {
    /**
     * Trusts email_verified like Google. Apple's private relay addresses,
     * which only senders registered with II's Apple developer team can deliver
     * mail to, are listed by `list_available_attributes` only on request.
     */
    'Apple' : null
  } |
  { 'Microsoft' : null };
export interface OpenIdPrepareDelegationResponse {
  'user_key' : UserKey,
  'expiration' : Timestamp,
  'anchor_number' : UserNumber,
}
export type OperatingSystem = { 'Ios' : null } |
  { 'Linux' : null } |
  { 'Android' : null } |
  { 'Macos' : null } |
  { 'ChromeOs' : null } |
  { 'Windows' : null } |
  { 'Other' : string } |
  { 'Ipados' : null };
/**
 * The delegation permissions a caller requests, mirroring the ICP protocol's
 * request-delegation `permissions` values. `queries` yields a queries-only
 * delegation (the issued `Delegation` carries `permissions = "queries"`);
 * `all` yields an unrestricted, update-capable delegation. Passed as an
 * optional argument; an absent argument means `all`, preserving the
 * pre-feature behavior and matching the interface spec's default for an
 * absent `permissions` field.
 */
export type Permissions = { 'all' : null } |
  { 'queries' : null };
export interface PrepareAccountDelegation {
  'user_key' : UserKey,
  'expiration' : Timestamp,
}
export interface PrepareAccountSessionRequest {
  /**
   * The consented access level, fixed for the session's life.
   */
  'permissions' : [] | [Permissions],
  /**
   * What this browser is, for the user's session list.
   */
  'browser_description' : BrowserDescription,
  /**
   * How long the session may go unminted before it is over, clamped to between
   * 10 minutes and the session's own granted length. Absent leaves the
   * canister's own default.
   */
  'max_idle' : [] | [bigint],
  /**
   * The II frontend's own public key.
   */
  'session_key' : SessionKey,
  /**
   * Clamped to the session maximum.
   */
  'valid_for' : [] | [bigint],
  'origin' : FrontendHostname,
  'account_number' : [] | [AccountNumber],
  /**
   * What the browser rotates to once this sign-in succeeds. Must differ from
   * current_browser_key: a browser that never rotates keeps a leaked key useful.
   */
  'next_browser_key' : PublicKey,
  /**
   * Signature by next_browser_key over session_key and current_browser_key, proving the
   * browser holds the key it is announcing.
   */
  'next_browser_key_signature' : Uint8Array | number[],
  /**
   * Signature over session_key and next_browser_key, verified with current_browser_key.
   */
  'current_browser_key_signature' : Uint8Array | number[],
  /**
   * The browser's own public key, DER-encoded, as the registry currently holds it. A
   * key this anchor has not seen registers a browser under it.
   */
  'current_browser_key' : PublicKey,
  'identity_number' : UserNumber,
}
export interface PrepareAccountSessionResponse {
  'user_key' : PublicKey,
  /**
   * Which browser this sign-in was attributed to, so the settings list can mark the one
   * the user is looking at, and so the browser knows which registration its key now
   * belongs to. Not a credential: a caller never presents it.
   */
  'browser_id' : number,
  /**
   * Names the session this ceremony created, and is what get_account_session is given
   * to collect the delegation signed for it. Not a credential: it names a session, it
   * does not authorise one.
   */
  'session_id' : bigint,
  /**
   * The session's valid_till.
   */
  'expiration' : Timestamp,
  /**
   * The principal apps see for this account, so the frontend can tell its own
   * sessions apart without minting a delegation to learn it.
   */
  'account_principal' : Principal,
}
export type PrepareAttributeError = { 'AuthorizationError' : Principal } |
  { 'ValidationError' : { 'problems' : Array<string> } } |
  { 'GetAccountError' : GetAccountError };
export interface PrepareAttributeRequest {
  /**
   * Origin of the relying party in the attribute sharing flow.
   */
  'origin' : FrontendHostname,
  /**
   * The attributes to be prepared. Each key has the form
   * `<scope>:<attribute_name>`, where `<scope>` is either
   * `openid:<issuer>` (e.g. `openid:https://accounts.google.com:email`)
   * or `sso:<domain>` (e.g. `sso:dfinity.org:email`).
   * 
   * Each linked credential is addressable via exactly one scope:
   * credentials obtained through SSO two-hop discovery are reachable only
   * via `sso:<domain>`; credentials from hardcoded OIDC providers (Google,
   * Microsoft, …) are reachable only via `openid:<issuer>`. Under `sso:`
   * only `email` and `name` are supported;
   * under `openid:` `email`, `name`, and `verified_email` are supported.
   */
  'attribute_keys' : Array<string>,
  /**
   * II account for the relying party.
   */
  'account_number' : [] | [AccountNumber],
  /**
   * Identity for which the attributes should be prepared.
   */
  'identity_number' : IdentityNumber,
}
export interface PrepareAttributeResponse {
  'attributes' : Array<[string, Uint8Array | number[]]>,
  'issued_at_timestamp_ns' : Timestamp,
}
export type PrepareIcrc3AttributeError = { 'AuthorizationError' : Principal } |
  {
    /**
     * II could not remember the choices of this call, so it certified nothing.
     */
    'InternalCanisterError' : string
  } |
  { 'ValidationError' : { 'problems' : Array<string> } } |
  { 'GetAccountError' : GetAccountError } |
  {
    /**
     * An attribute without a `value` has no choice by this account within the past
     * 30 days, a new value for it was added since, the value the account shared is
     * no longer one this sign-in can certify, or it is an unscoped email key the
     * identity holds no email for and the account did not decline: ask the user.
     * Nothing was certified.
     */
    'ConsentRequired' : null
  } |
  { 'AttributeMismatch' : { 'problems' : Array<string> } };
export interface PrepareIcrc3AttributeRequest {
  /**
   * The relying party's actual origin, before the legacy `icp0.io →
   * ic0.app` remap that `origin` may have gone through. When set, this
   * value is what gets certified as `implicit:origin` instead of `origin`,
   * so that an RP signed in via the icp0.io domain sees its real origin
   * in the certified message. The canister verifies that mapping
   * `unmapped_origin` through the same legacy remap yields `origin`,
   * so an RP can't certify an arbitrary value here.
   */
  'unmapped_origin' : [] | [FrontendHostname],
  /**
   * Attribute keys the app asked for, as it asked for them, that the user chose not to
   * share. II remembers them as declined for this account. This method certifies
   * attributes for sharing with the app at `origin`, so whoever the caller, II also
   * remembers every attribute certified here as shared for this account, under the key
   * as the app asked for it: the attribute name where `omit_scope` is true, `key`
   * otherwise. A declined key whose scope the identity holds no linked account for is
   * a `ValidationError`.
   */
  'declined_attributes' : [] | [Array<string>],
  /**
   * Origin of the relying party in the attribute sharing flow. May have
   * been remapped from `<sub>.icp0.io` to `<sub>.ic0.app` for principal
   * stability — see `unmapped_origin`.
   */
  'origin' : FrontendHostname,
  /**
   * II account for the relying party.
   */
  'account_number' : [] | [AccountNumber],
  /**
   * The attributes to be certified. An `email` or `verified_email` value
   * that is an Apple private relay address is certified together with the
   * same key suffixed `_private_relay`, set to "true" (e.g. `email` and
   * `email_private_relay`). Other values get no such key.
   */
  'attributes' : Array<AttributeSpec>,
  /**
   * The nonce is a 32-byte value generated by the relying party.
   * The purpose of the nonce is to prevent replay attacks and
   * enable the relying party to expire attributes issued for a given flow.
   * The value of the nonce will be included into the signed ICRC-3
   * message as a separate attribute with the key `implicit:nonce`.
   */
  'nonce' : Uint8Array | number[],
  /**
   * Identity for which the attributes should be prepared.
   */
  'identity_number' : IdentityNumber,
  /**
   * Whether Apple private relay addresses count as values the identity holds
   * for an `AttributeSpec` without a `value`, as `email` and `verified_email`.
   * They only take mail from senders registered with II's Apple developer
   * team. Absent or `false` leaves them out.
   */
  'include_private_relay_emails' : [] | [boolean],
}
export interface PrepareIcrc3AttributeResponse {
  /**
   * Candid-encoded ICRC-3 Value map. Pass this to get_icrc3_attributes.
   */
  'message' : Uint8Array | number[],
}
export type PrepareIdAliasError = {
    /**
     * Internal canister error. See the error message for details.
     */
    'InternalCanisterError' : string
  } |
  {
    /**
     * The principal is not authorized to call this method with the given arguments.
     */
    'Unauthorized' : Principal
  };
export interface PrepareIdAliasRequest {
  /**
   * Origin of the issuer in the attribute sharing flow.
   */
  'issuer' : FrontendHostname,
  /**
   * Origin of the relying party in the attribute sharing flow.
   */
  'relying_party' : FrontendHostname,
  /**
   * Identity for which the IdAlias should be generated.
   */
  'identity_number' : IdentityNumber,
}
/**
 * Result of prepare_mcp_registration_delegation: the canister-signature public
 * key the registration delegation is rooted at (P_reg), the (short) expiration
 * of that delegation, and the identity's resolved trusted_url (the anchor's own
 * server if set, else the official connector). trusted_url is certified (this
 * is an update call), so the frontend can gate delivery on it - delivering the
 * chain only when the connect link's origin matches - rather than trusting an
 * uncertified mcp_get_config query. The frontend fetches the signed delegation
 * via get_mcp_registration_delegation and delivers the chain to the trusted MCP
 * server, which redeems it with mcp_register_v2.
 */
export interface PrepareMcpRegistrationDelegation {
  'user_key' : UserKey,
  'trusted_url' : string,
  'expiration' : Timestamp,
}
export type PrepareNotificationAppLinkError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * The anonymous principal is held by everyone, so an install offered to it is one
     * anybody could complete.
     */
    'LinkPrincipalIsAnonymous' : null
  } |
  {
    /**
     * This browser already points at an app that is delivering for this identity, and
     * an install takes delivery off it.
     */
    'AppAlreadyDelivering' : null
  };
/**
 * Registers the one-shot key a browser is about to hand its install, so the app that
 * spends it is the one this browser sent. Authorized by the caller being a browser this
 * identity is signed in from; the principal named here is what authorizes the
 * link_notification_app call that follows.
 */
export interface PrepareNotificationAppLinkRequest {
  /**
   * The principal of the one-shot key this browser puts in the install URL.
   */
  'link_principal' : Principal,
  'anchor_number' : UserNumber,
}
export interface PrepareNotificationDelegationRequest {
  'session_key' : SessionKey,
  'origin' : FrontendHostname,
  'account_number' : [] | [AccountNumber],
  'anchor_number' : UserNumber,
}
export interface PrepareNotificationDelegationResponse {
  'user_key' : UserKey,
  'expiration' : Timestamp,
  /**
   * Goes in the sender_info field of every call made with this delegation;
   * tells the app which account it is being called for.
   */
  'sender_info' : Uint8Array | number[],
}
export interface PrepareSessionDelegation {
  'user_key' : UserKey,
  'expiration' : Timestamp,
}
export type PrepareWebPushSubscriptionError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
/**
 * Both keys a browser needs before it can subscribe.
 */
export interface PrepareWebPushSubscriptionResponse {
  'vapid_public_key' : Uint8Array | number[],
  'transport_public_key' : Uint8Array | number[],
}
/**
 * The prepared id alias contains two (still unsigned) credentials in JWT format,
 * certifying the id alias for the issuer resp. the relying party.
 */
export interface PreparedIdAlias {
  'rp_id_alias_jwt' : string,
  'issuer_id_alias_jwt' : string,
  'canister_sig_pk_der' : PublicKey,
}
/**
 * What the user chose for an attribute earlier, for one account at an app.
 */
export type PreviousAttributeChoice = {
    /**
     * The user chose to share this value and II certified it for the app. Says nothing
     * about whether the app received it.
     */
    'Shared' : null
  } |
  {
    /**
     * The user chose not to share the attribute.
     */
    'Declined' : null
  };
export type ProbeNotificationAppError = {
    /**
     * This browser points at no app, so there is nothing to wake.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * Nothing was sent, so there is nothing to watch for: the app has registered
     * nothing, this identity has it switched off or is signed out on this browser, the
     * browser counts as gone, or there was no room for another outcall. The browser's
     * own registration is never woken instead.
     */
    'NotReachable' : null
  };
/**
 * Asks the canister to wake the Home Screen app this browser points at, so the browser
 * can learn whether it is still there. Nothing says when a user deletes a web app, so
 * the only way to find out is to send it something and see what happens.
 */
export interface ProbeNotificationAppRequest { 'anchor_number' : UserNumber }
export type ProbeNotificationPathError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * Nothing on the path can be woken now.
     */
    'NotReachable' : null
  };
export interface ProbeNotificationPathRequest {
  'path' : NotificationPath,
  'anchor_number' : UserNumber,
}
export type PublicKey = Uint8Array | number[];
/**
 * Authentication method using generic signatures
 * See https://internetcomputer.org/docs/current/references/ic-interface-spec/#signatures for
 * supported signature schemes.
 */
export interface PublicKeyAuthn { 'pubkey' : PublicKey }
export type Purpose = { 'authentication' : null } |
  { 'recovery' : null };
/**
 * Which notification to fetch the content of, and from which canister.
 */
export interface PwaNotification {
  'id' : NotificationId,
  'canister_id' : Principal,
}
/**
 * Something Internet Identity tells an installed web app's user.
 */
export type PwaNotificationEvent = {
    /**
     * This installed web app receives notifications.
     */
    'NotificationsOn' : null
  };
/**
 * The fields and encodings of SetWebPushSubscriptionRequest, with sealed_auth encrypted
 * to the transport key app_prepare_pwa_webpush_subscription answered.
 */
export interface PwaWebPushSubscription {
  'sealed_auth' : Uint8Array | number[],
  'endpoint' : string,
  'p256dh' : Uint8Array | number[],
  'transport_key' : Uint8Array | number[],
}
/**
 * Whether the session's browser, account and frontend are subscribed, and at which
 * endpoint.
 */
export type PwaWebPushSubscriptionStatus = {
    /**
     * The app disabled it for the session's account with
     * app_disable_pwa_webpush_subscription. Nothing is sent to it until a subscription is
     * prepared or set again, or the user allows notifications on the device again.
     */
    'Disabled' : null
  } |
  { 'Subscribed' : WebPushSubscriptionStatus } |
  {
    /**
     * Nothing is subscribed for the session's account, the subscription awaits its
     * app_set_pwa_webpush_subscription, or it delivers for another account.
     */
    'NotSubscribed' : null
  };
/**
 * Rate limit configuration.
 * Currently only used for `register`.
 */
export interface RateLimitConfig {
  /**
   * How many tokens are at most generated (to accommodate peaks).
   */
  'max_tokens' : bigint,
  /**
   * Time it takes (in ns) for a rate limiting token to be replenished.
   */
  'time_per_token_ns' : bigint,
}
export type RegisterResponse = {
    /**
     * The device (its public key or credential id) is already used by an identity.
     */
    'device_already_used' : null
  } |
  {
    /**
     * The challenge was not successful.
     */
    'bad_challenge' : null
  } |
  {
    /**
     * No more registrations are possible in this instance of the II service canister.
     */
    'canister_full' : null
  } |
  {
    /**
     * A new user was successfully registered.
     */
    'registered' : { 'user_number' : UserNumber }
  };
/**
 * The next step in the registration flow:
 * - CheckCaptcha: supply the solution to the captcha using `check_captcha`
 * - Finish: finish the registration using `identity_registration_finish`
 */
export type RegistrationFlowNextStep = {
    /**
     * Supply the captcha solution using check_captcha
     */
    'CheckCaptcha' : { 'captcha_png_base64' : string }
  } |
  {
    /**
     * Finish the registration using identity_registration_finish
     */
    'Finish' : null
  };
export type RegistrationId = string;
export type RemoveNotificationError = {
    /**
     * The caller signs with no key this identity is signed in from, and with no key of
     * an app one of its browsers routes through.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
export interface RemoveNotificationRequest {
  /**
   * As the wake-up that announced it named it.
   */
  'inbox_notification_id' : InboxNotificationId,
  'browser_id' : number,
  'anchor_number' : UserNumber,
  /**
   * Why the worker could not show it. Absent where it did.
   */
  'not_shown' : [] | [NotShownReason],
}
export type RemoveNotificationResponse = {};
export type RemoveUnansweredPwaWebPushSubscriptionsError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string };
export interface RemoveUnansweredPwaWebPushSubscriptionsRequest {
  'origin' : FrontendHostname,
  /**
   * The frontend of that app the installed web apps are served from, where it is not the
   * app's own origin: one the app lists in its /.well-known/ii-alternative-origins. Null
   * is the app's own origin.
   */
  'frontend_origin' : [] | [FrontendHostname],
  /**
   * The account at that app whose installed web apps to remove.
   */
  'account_principal' : Principal,
  'anchor_number' : UserNumber,
}
export type RemoveWebPushSubscriptionError = {
    'InternalCanisterError' : string
  } |
  { 'Unauthorized' : Principal };
export interface RemoveWebPushSubscriptionRequest {
  'browser_id' : number,
  'anchor_number' : UserNumber,
}
export interface RevokeBrowserSessionsRequest {
  'browser_id' : number,
  'identity_number' : UserNumber,
}
/**
 * DNSSEC proof bundle and supporting types — see
 * `internet_identity_interface::types::dnssec`.
 */
export interface Rrsig {
  'algorithm' : number,
  'signature' : Uint8Array | number[],
  'original_ttl' : number,
  'signer_name' : Uint8Array | number[],
  'labels' : number,
  'inception' : number,
  'expiration' : number,
  'key_tag' : number,
  'type_covered' : number,
}
export type Salt = Uint8Array | number[];
/**
 * Whether the calling installed web app's browser entry shares its device with another
 * way this identity is notified. NoOtherPath wherever the identity has not allowed the
 * app to notify it.
 */
export type SameDeviceLinkStatus = {
    /**
     * Another signed-in entry of the identity may deliver this app's notifications:
     * through ICP Alerts it has switched on, where this app is not switched off, or through
     * its own subscription.
     */
    'OtherPathMayDeliver' : null
  } |
  {
    /**
     * This entry is already linked to another entry of the identity.
     */
    'Linked' : null
  } |
  { 'NoOtherPath' : null };
/**
 * Applies in order: a later entry for a (recipient, id) replaces an earlier
 * one, as a re-send replaces a notification that is still pending.
 */
export interface SendNotificationArg {
  /**
   * The application whose users receive the notifications, where origin is one of
   * its frontends: the derivation origin that frontend signs in with. The
   * application must list origin in its /.well-known/ii-alternative-origins, and
   * its sender list must name the caller.
   */
  'derivation_origin' : [] | [FrontendHostname],
  'notifications' : Array<Notification>,
  /**
   * The frontend the notifications are sent for. Without derivation_origin, also
   * the application whose users receive them.
   */
  'origin' : FrontendHostname,
}
export type SendNotificationError = {
    /**
     * The application at derivation_origin lists no such frontend: no file, an
     * unusable one, or one that does not name it.
     */
    'NoSuchFrontend' : null
  } |
  { 'TooManyNotifications' : { 'limit' : number } } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * The application lists no such sender: no file, an empty or unusable one,
     * or one that does not name the caller.
     */
    'NoSuchSender' : null
  };
/**
 * Anything not_accepted does not name was accepted.
 */
export interface SendNotificationResponse {
  'not_accepted' : Array<NotAccepted>,
}
export type SessionDelegationError = { 'NoSuchDelegation' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal };
export type SessionKey = PublicKey;
export type SessionRevokeError = {
    /**
     * Raised before the sweep writes anything, so a browser is never left signed out of
     * some of its applications and not others.
     */
    'InternalCanisterError' : string
  } |
  { 'Unauthorized' : Principal };
export type SetDefaultAccountError = {
    'NoSuchOrigin' : { 'anchor_number' : UserNumber }
  } |
  { 'NoSuchAnchor' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal } |
  {
    'NoSuchAccount' : {
      'origin' : FrontendHostname,
      'anchor_number' : UserNumber,
    }
  };
export type SetNotificationAppApplicationMutedError = {
    /**
     * No signed-in browser of the identity has ICP Alerts delivering through that key.
     */
    'NoNotificationApp' : null
  } |
  {
    /**
     * The caller signs with no key this identity is signed in from, nor with that of an ICP
     * Alerts install one of its browsers points at.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * The identity has not allowed this app to notify it. Switching it back on is never refused for that.
     */
    'NotificationsNotAllowed' : null
  };
/**
 * Switches one app off, or back on, for this identity in one ICP Alerts install. The
 * identity's other devices, and the app's permission to notify it, stay as they are.
 */
export interface SetNotificationAppApplicationMutedRequest {
  /**
   * Whether ICP Alerts stops notifying this identity for the app on this device.
   */
  'muted' : boolean,
  /**
   * The app's origin.
   */
  'origin' : FrontendHostname,
  'anchor_number' : UserNumber,
}
export type SetWebPushSubscriptionError = {
    /**
     * The caller signs with no key this identity is signed in from.
     */
    'InvalidBrowserKey' : null
  } |
  { 'InternalCanisterError' : string } |
  {
    /**
     * Nothing here can open sealed_auth: the transport key it was encrypted to has
     * expired, or a later prepare_webpush_subscription from this browser replaced it. Fetch the
     * keys again and re-send.
     */
    'TransportKeyExpired' : null
  };
/**
 * What a browser uploads when it registers for Web Push. Signed with the browser key it
 * signs in with, which is what says the subscription is this browser's.
 */
export interface SetWebPushSubscriptionRequest {
  /**
   * The subscription's 16-byte auth secret under AES-128-GCM, 32 bytes with its tag.
   * Encrypted because an ingress call is not confidential, and (endpoint, p256dh, auth)
   * is all a forged push the browser will decrypt needs. It is encrypted to the
   * transport key prepare_webpush_subscription minted for this caller, whose private half
   * never leaves the canister and is dropped as soon as this call spends it.
   */
  'sealed_auth' : Uint8Array | number[],
  'endpoint' : string,
  'anchor_number' : UserNumber,
  /**
   * The subscription's own public key, uncompressed SEC1 P-256. Public: it decrypts
   * nothing without a private scalar and forges nothing without the auth secret.
   */
  'p256dh' : Uint8Array | number[],
  /**
   * The public half of the pair the browser minted to encrypt the auth secret with,
   * uncompressed SEC1 P-256. The canister needs it to run its half of the agreement.
   */
  'transport_key' : Uint8Array | number[],
}
export interface SignedDelegation {
  'signature' : Uint8Array | number[],
  'delegation' : Delegation,
}
export interface SignedIdAlias {
  'credential_jws' : string,
  'id_alias' : Principal,
  'id_dapp' : Principal,
}
export interface SignedRRset {
  'ttl' : number,
  'name' : Uint8Array | number[],
  'rdata' : Array<Uint8Array | number[]>,
  'rrsig' : Rrsig,
  'rtype' : number,
}
export interface SmtpAddress { 'domain' : string, 'user' : string }
export interface SmtpEnvelope {
  /**
   * SMTP allows multiple `RCPT TO` recipients per envelope, so this
   * is a vec at the wire level. For the recovery flows this canister
   * serves, however, we require *exactly one* recipient and it must
   * be `register@<domain>` or `recover@<domain>` — a legitimate
   * recovery email never targets a CC/BCC alongside us, so any
   * additional recipient can only come from a phishy forwarder
   * trying to exfiltrate the user's canister-signed challenge.
   * Multi-recipient envelopes (and empty ones) are rejected with
   * code 551 ("User not local"); single-recipient envelopes whose
   * recipient isn't one of our reserved mailboxes get 550 ("No
   * such user here"). The vec is also capped at 100 entries (RFC
   * 5321 §4.5.3.1.10); envelopes exceeding the cap are rejected
   * with code 555.
   */
  'to' : Array<SmtpAddress>,
  'from' : SmtpAddress,
}
/**
 * SMTP gateway types — see `internet_identity_interface::smtp`. Carried
 * forward from PoC #3760 surface (the existing gateway can target this
 * canister without changes).
 */
export interface SmtpHeader { 'value' : string, 'name' : string }
export interface SmtpMessage {
  'body' : Uint8Array | number[],
  'headers' : Array<SmtpHeader>,
}
export interface SmtpRequest {
  'envelope' : [] | [SmtpEnvelope],
  'message' : [] | [SmtpMessage],
  'gateway_flags' : [] | [Array<string>],
  /**
   * Optional gateway-supplied correlation id for one inbound message
   * (e.g. the RFC 5322 Message-ID or a gateway-assigned tracking id).
   * The canister does not interpret it; it lets a reported case be
   * lined up across the SMTP gateway logs and the canister's production
   * logs during support investigations. Capped at 256 bytes; oversize
   * values are rejected with code 555.
   */
  'message_id' : [] | [string],
}
/**
 * Error returned by `smtp_request` / `smtp_request_validate`.
 * 
 * `code` mirrors the SMTP reply codes the off-chain gateway should
 * emit upstream:
 * - `550` (mailbox unavailable) — "No such user here". Returned when
 * the envelope carries exactly one recipient but it isn't a mailbox
 * this canister handles (i.e. neither `register@<domain>` nor
 * `recover@<domain>` for any `<domain>` in `related_origins`).
 * - `551` (user not local) — envelope-shape rejection. Returned for
 * empty `to` and for multi-recipient envelopes, even when one of
 * the recipients is ours. Distinct from 550 so the gateway can tell
 * "this envelope shape isn't accepted" from "we don't know this
 * user". Recovery emails never legitimately address a CC/BCC
 * alongside `register@…` / `recover@…`.
 * - `555` (syntax error) — the request shape itself is malformed
 * (e.g. missing envelope, oversize address/header/body, recipient
 * list exceeds the 100-entry cap).
 */
export interface SmtpRequestError { 'code' : bigint, 'message' : string }
export type SmtpResponse = { 'Ok' : {} } |
  { 'Err' : SmtpRequestError };
/**
 * Fully resolved SSO discovery result for the sign-in initiation flow,
 * returned by `discover_sso` / `discover_sso_query`. The canister resolves it
 * from the domain's two-hop discovery documents, on demand and cached.
 */
export interface SsoDiscovery {
  'scopes' : Array<string>,
  'name' : [] | [string],
  'authorization_endpoint' : string,
  'issuer' : string,
  /**
   * Client the target origin runs its ceremony against; `null` when denied.
   */
  'resolved_client_id' : [] | [string],
  'discovery_domain' : string,
  /**
   * The org's primary OIDC client.
   */
  'client_id' : string,
  /**
   * How long a sign-in through this domain stays valid, in nanoseconds, from
   * the domain's optional `session_max_age_seconds` (8 hours when unset).
   */
  'session_max_age_ns' : bigint,
}
/**
 * Status of a domain's SSO discovery, read by `get_sso_discovery_status`.
 * `Failed.retry_after` is when II fetches the domain again (a retry before then
 * fails the same way), and is absent when no retry can help, such as a value
 * that is not a domain. `reason` explains the failure, to show as is, when II
 * has one.
 */
export type SsoDiscoveryStatus = {
    'Failed' : { 'retry_after' : [] | [Timestamp], 'reason' : [] | [string] }
  } |
  { 'Resolved' : SsoDiscovery } |
  { 'Pending' : null };
/**
 * Request for `sso_get_delegation`.
 */
export interface SsoGetDelegationRequest {
  'jwt' : JWT,
  'session_key' : SessionKey,
  'salt' : Salt,
  'sso_attr_bundle' : Uint8Array | number[],
  'target_app_origin' : FrontendHostname,
  'expiration' : Timestamp,
  'org_domain' : string,
}
/**
 * Response of `sso_get_delegation`.
 */
export interface SsoGetDelegationResponse {
  'signed_delegation' : SignedDelegation,
  'sso_attr_bundle_signature' : Uint8Array | number[],
}
/**
 * Request for `sso_prepare_delegation`.
 */
export interface SsoPrepareDelegationRequest {
  'jwt' : JWT,
  'session_key' : SessionKey,
  'salt' : Salt,
  'target_app_origin' : FrontendHostname,
  'org_domain' : string,
}
/**
 * Response of `sso_prepare_delegation`.
 */
export interface SsoPrepareDelegationResponse {
  'user_key' : UserKey,
  'sso_attr_bundle' : Uint8Array | number[],
  'expiration' : Timestamp,
  'anchor_number' : UserNumber,
}
export interface StreamingCallbackHttpResponse {
  'token' : [] | [Token],
  'body' : Uint8Array | number[],
}
export type StreamingStrategy = {
    'Callback' : { 'token' : Token, 'callback' : [Principal, string] }
  };
export type Sub = string;
export interface SubscriptionDeliveryStatus {
  /**
   * Whether the app disabled this installed web app subscription on its device: nothing
   * is sent to it, and the device is not notified another way.
   */
  'is_disabled' : [] | [boolean],
  /**
   * Null where the notification of every push posted through it has been removed since.
   */
  'unanswered_pushes' : [] | [UnansweredPushes],
  /**
   * Whether that probe, unanswered, has been out 10 seconds by the canister's clock, the
   * least time it is given to be answered before remove_unanswered_pwa_webpush_subscriptions
   * removes its subscription. False where no probe is outstanding.
   */
  'has_probe_had_its_answer_time' : boolean,
  /**
   * When the push service last accepted Internet Identity's own notification, sent
   * through it to check it. Null once a notification pushed through it has been
   * removed since: that is the answer.
   */
  'probe_sent_at_ns' : [] | [Timestamp],
}
/**
 * Nanoseconds since the Unix epoch.
 */
export type Timestamp = bigint;
export type Token = {};
/**
 * Pushes posted through one subscription whose notifications nothing has removed since.
 */
export interface UnansweredPushes {
  'first_sent_at_ns' : Timestamp,
  'count' : number,
  /**
   * At least 3 of them, the first sent at least an hour ago: worth a probe.
   */
  'is_past_limit' : boolean,
}
export type UpdateAccountError = { 'AccountLimitReached' : null } |
  { 'InternalCanisterError' : string } |
  { 'Unauthorized' : Principal } |
  { 'NameTooLong' : null };
export type Urgency = { 'Low' : null } |
  { 'High' : null } |
  { 'VeryLow' : null } |
  { 'Normal' : null };
export type UserKey = PublicKey;
export type UserNumber = bigint;
/**
 * Which trust path the canister used (or will use) to verify the
 * challenge email. Public — already chosen by the FE and derivable
 * from the public deploy config.
 */
export type VerificationPath = { 'Doh' : null } |
  { 'Dnssec' : null };
/**
 * A verified email address bound to an anchor. Parallel to
 * `EmailRecoveryCredential` but used as an attribute source (and
 * surfaced in the smart-routing UI) rather than a recovery
 * credential. The `verified_at` timestamp is when DKIM/DMARC
 * verification completed successfully.
 */
export interface VerifiedEmail {
  /**
   * `opt true` for an Apple private relay address; absent counts as not one.
   */
  'is_private_relay' : [] | [boolean],
  'address' : string,
  'verified_at' : Timestamp,
}
export type VerifyTentativeDeviceResponse = {
    /**
     * Device registration mode is off, either due to timeout or because it was never enabled.
     */
    'device_registration_mode_off' : null
  } |
  {
    /**
     * The device was successfully verified.
     */
    'verified' : null
  } |
  {
    /**
     * Wrong verification code entered. Retry with correct code.
     */
    'wrong_code' : { 'retries_left' : number }
  } |
  {
    /**
     * There is no tentative device to be verified.
     */
    'no_device_to_verify' : null
  };
/**
 * Authentication method using WebAuthn signatures
 * See https://www.w3.org/TR/webauthn-2/
 * This is a separate type because WebAuthn requires to also store
 * the credential id (in addition to the public key).
 */
export interface WebAuthn {
  'pubkey' : PublicKey,
  /**
   * Authenticator Attestation Global Unique Identifier (AAGUID)
   */
  'aaguid' : [] | [Aaguid],
  'credential_id' : CredentialId,
}
export interface WebAuthnCredential {
  'pubkey' : PublicKey,
  'credential_id' : CredentialId,
}
/**
 * What a browser is registered with, so the frontend can tell a registration that is
 * still live from one another identity's re-subscribe left behind.
 */
export interface WebPushSubscriptionStatus {
  'endpoint' : string,
  /**
   * Null where the notification of every push posted through it has been removed since.
   */
  'unanswered_pushes' : [] | [UnansweredPushes],
  /**
   * When the push service last accepted Internet Identity's own notification, sent
   * through it to check it. Null once a notification pushed through it has been
   * removed since: that is the answer.
   */
  'probe_sent_at_ns' : [] | [Timestamp],
}
export interface _SERVICE {
  'acknowledge_entries' : ActorMethod<[bigint], undefined>,
  'add' : ActorMethod<[UserNumber, DeviceData], undefined>,
  'add_tentative_device' : ActorMethod<
    [UserNumber, DeviceData],
    AddTentativeDeviceResponse
  >,
  /**
   * Disables the subscription of the session's browser, account and frontend: nothing
   * is sent to it, and the device it is on is not notified another way. Already
   * disabled is Ok. With nothing subscribed, the frontend is recorded as disabled for
   * the session's account, so its status reads Disabled. It stays disabled until a
   * subscription is prepared or set again, or the user allows notifications on the
   * device again.
   * Pending: II is fetching the app's alternative origins, which a frontend other than
   * the app's own origin with nothing subscribed is checked against. Call again shortly.
   */
  'app_disable_pwa_webpush_subscription' : ActorMethod<
    [AppDisablePwaWebPushSubscriptionRequest],
    { 'Ok' : null } |
      { 'Err' : AppDisablePwaWebPushSubscriptionError } |
      { 'Pending' : null }
  >,
  'app_get_delegation' : ActorMethod<
    [AppGetDelegationRequest],
    { 'Ok' : SignedDelegation } |
      { 'Err' : AppSessionError }
  >,
  /**
   * The notification a wake-up named, where it is this app's for the session's browser
   * and account.
   */
  'app_get_pwa_notification' : ActorMethod<
    [AppGetPwaNotificationRequest],
    { 'Ok' : AppGetPwaNotificationResponse } |
      { 'Err' : AppGetPwaNotificationError }
  >,
  /**
   * Whether the session's browser, account and frontend are subscribed, disabled by the
   * app, or not subscribed.
   */
  'app_get_pwa_webpush_subscription_status' : ActorMethod<
    [AppGetPwaWebPushSubscriptionStatusRequest],
    { 'Ok' : PwaWebPushSubscriptionStatus } |
      { 'Err' : AppGetPwaWebPushSubscriptionStatusError }
  >,
  'app_get_same_device_link_status' : ActorMethod<
    [],
    { 'Ok' : SameDeviceLinkStatus } |
      { 'Err' : AppGetSameDeviceLinkStatusError }
  >,
  /**
   * Called by an app's frontend, as its session.
   */
  'app_notification_consent_status' : ActorMethod<
    [],
    { 'Ok' : AppNotificationConsentStatusResponse } |
      { 'Err' : AppNotificationConsentStatusError }
  >,
  /**
   * Mints a short-lived app delegation from a live session. Called by app frontends
   * with the session chain, so revoking the session ends access within one delegation
   * lifetime.
   */
  'app_prepare_delegation' : ActorMethod<
    [AppPrepareDelegationRequest],
    { 'Ok' : AppPrepareDelegationResponse } |
      { 'Err' : AppSessionError }
  >,
  /**
   * Called by an app's installed web app, signed by its session. The identity, browser
   * and account are the session's; the frontend is the one the request names. An app's
   * notification wakes only the installed web app of the frontend it was sent for.
   * 
   * Returns II's VAPID public key, which the app passes to PushManager.subscribe, and a
   * new one-time transport public key. The app encrypts the subscription's auth secret
   * to that key and sends it with app_set_pwa_webpush_subscription within 5 minutes.
   * It replaces this browser's existing subscription for that frontend, if any, so the
   * installed web app gets no pushes until app_set_pwa_webpush_subscription succeeds.
   * Pending: II is fetching its VAPID key or the app's alternative origins, or has no
   * fresh randomness to make the transport key. Call again shortly. Once a fetch of the
   * VAPID key has failed, this answers InternalCanisterError with the reason.
   */
  'app_prepare_pwa_webpush_subscription' : ActorMethod<
    [AppPreparePwaWebPushSubscriptionRequest],
    { 'Ok' : PrepareWebPushSubscriptionResponse } |
      { 'Err' : AppPreparePwaWebPushSubscriptionError } |
      { 'Pending' : null }
  >,
  /**
   * Registers a one-shot key for this entry, replacing any earlier one. Another entry of
   * the identity on the same device proves it with claim_same_device_link.
   */
  'app_prepare_same_device_link' : ActorMethod<
    [AppPrepareSameDeviceLinkRequest],
    { 'Ok' : null } |
      { 'Err' : AppPrepareSameDeviceLinkError }
  >,
  /**
   * Sends Internet Identity's own notification to the session's installed web app of the
   * frontend. Removing it with app_remove_pwa_notification, naming that frontend, resets
   * its unanswered pushes.
   */
  'app_probe_pwa_webpush_subscription' : ActorMethod<
    [AppProbePwaWebPushSubscriptionRequest],
    { 'Ok' : null } |
      { 'Err' : AppProbePwaWebPushSubscriptionError }
  >,
  /**
   * Removes the notification a wake-up named once the worker has handled it.
   */
  'app_remove_pwa_notification' : ActorMethod<
    [AppRemovePwaNotificationRequest],
    { 'Ok' : RemoveNotificationResponse } |
      { 'Err' : AppRemovePwaNotificationError }
  >,
  'app_revoke_notification_consent' : ActorMethod<
    [],
    { 'Ok' : null } |
      { 'Err' : AppRevokeNotificationConsentError }
  >,
  /**
   * Signs the calling session out. A session that is already gone is success, so a
   * client that retries, or that signs out twice, does not have to reason about whether
   * its session was still there. An app can revoke only its own session.
   */
  'app_revoke_session' : ActorMethod<
    [],
    { 'Ok' : null } |
      { 'Err' : AppSessionError }
  >,
  /**
   * Called by an app's backend canister for the origin it names.
   */
  'app_send_notification' : ActorMethod<
    [SendNotificationArg],
    { 'Ok' : SendNotificationResponse } |
      { 'Err' : SendNotificationError }
  >,
  /**
   * Sets or, with null, removes the subscription of the session's browser, account and
   * frontend. Null leaves one the app disabled as it is.
   */
  'app_set_pwa_webpush_subscription' : ActorMethod<
    [AppSetPwaWebPushSubscriptionRequest],
    { 'Ok' : null } |
      { 'Err' : AppSetPwaWebPushSubscriptionError }
  >,
  /**
   * Whether an organization domain can be used for SSO sign-in, for apps that
   * check a domain before sending the user into the flow. Call
   * `app_sso_domain_check` (update) once to start the fetch, then poll
   * `app_sso_domain_status` (query) until it reads `Available` or
   * `Unavailable`.
   */
  'app_sso_domain_check' : ActorMethod<[string], undefined>,
  'app_sso_domain_status' : ActorMethod<[string], AppSsoDomainStatus>,
  /**
   * Adds a new authentication method to the identity.
   * Requires authentication.
   */
  'authn_method_add' : ActorMethod<
    [IdentityNumber, AuthnMethodData],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodAddError }
  >,
  /**
   * Confirms a previously registered authentication method.
   * On successful confirmation, the authentication method is permanently added to the identity and can
   * subsequently be used for authentication for that identity.
   * Requires authentication.
   */
  'authn_method_confirm' : ActorMethod<
    [IdentityNumber, string],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodConfirmationError }
  >,
  /**
   * Replaces the authentication method metadata map.
   * The existing metadata map will be overwritten.
   * Requires authentication.
   */
  'authn_method_metadata_replace' : ActorMethod<
    [IdentityNumber, PublicKey, MetadataMapV2],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodMetadataReplaceError }
  >,
  /**
   * Registers a new authentication method to the identity.
   * This authentication method needs to be confirmed before it can be used for authentication on this identity.
   */
  'authn_method_register' : ActorMethod<
    [IdentityNumber, AuthnMethodData],
    { 'Ok' : AuthnMethodConfirmationCode } |
      { 'Err' : AuthnMethodRegisterError }
  >,
  /**
   * Enters the authentication method registration mode for the identity.
   * In this mode, a new authentication method can be registered, which then needs to be
   * confirmed before it can be used for authentication on this identity.
   * The registration mode is automatically exited after the returned expiration timestamp.
   * Requires authentication.
   */
  'authn_method_registration_mode_enter' : ActorMethod<
    [IdentityNumber, [] | [RegistrationId]],
    { 'Ok' : { 'expiration' : Timestamp } } |
      { 'Err' : AuthnMethodRegistrationModeEnterError }
  >,
  /**
   * Exits the authentication method registration mode for the identity.
   * Requires authentication.
   */
  'authn_method_registration_mode_exit' : ActorMethod<
    [IdentityNumber, [] | [AuthnMethodData]],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodRegistrationModeExitError }
  >,
  /**
   * Removes the authentication method associated with the public key from the identity.
   * Requires authentication.
   */
  'authn_method_remove' : ActorMethod<
    [IdentityNumber, PublicKey],
    { 'Ok' : null } |
      { 'Err' : null }
  >,
  /**
   * Atomically replaces the authentication method matching the supplied public key with the new authentication method
   * provided.
   * Requires authentication.
   */
  'authn_method_replace' : ActorMethod<
    [IdentityNumber, PublicKey, AuthnMethodData],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodReplaceError }
  >,
  /**
   * Replaces the authentication method security settings.
   * The existing security settings will be overwritten.
   * Requires authentication.
   */
  'authn_method_security_settings_replace' : ActorMethod<
    [IdentityNumber, PublicKey, AuthnMethodSecuritySettings],
    { 'Ok' : null } |
      { 'Err' : AuthnMethodSecuritySettingsReplaceError }
  >,
  /**
   * Returns session info when session is confirmed and caller matches session.
   */
  'authn_method_session_info' : ActorMethod<
    [IdentityNumber],
    [] | [AuthnMethodSessionInfo]
  >,
  /**
   * Registers a new session for the identity.
   * This session needs to be confirmed before it can be used to register an authentication method on this identity.
   */
  'authn_method_session_register' : ActorMethod<
    [IdentityNumber],
    { 'Ok' : AuthnMethodConfirmationCode } |
      { 'Err' : AuthnMethodRegisterError }
  >,
  /**
   * Called by the service worker on a wake-up, signed with the browser key: the entry
   * that wake-up named, where it has not expired and the identity still allows it.
   */
  'browser_get_notification' : ActorMethod<
    [GetNotificationRequest],
    { 'Ok' : GetNotificationResponse } |
      { 'Err' : GetNotificationError }
  >,
  /**
   * Called by the service worker for the one it shows, while it fetches the content.
   */
  'browser_remove_notification' : ActorMethod<
    [RemoveNotificationRequest],
    { 'Ok' : RemoveNotificationResponse } |
      { 'Err' : RemoveNotificationError }
  >,
  /**
   * Check the captcha challenge
   * If successful, the registration can be finished with `identity_registration_finish`.
   */
  'check_captcha' : ActorMethod<
    [CheckCaptchaArg],
    { 'Ok' : IdRegNextStepResult } |
      { 'Err' : CheckCaptchaError }
  >,
  /**
   * Whether the calling session is still usable. For the II frontend's silent
   * re-auth path, which must decide whether it can answer without rendering
   * anything. Advisory: a query reply is not certified, and every mint enforces
   * the same conditions regardless of the answer here.
   */
  'check_session' : ActorMethod<[], boolean>,
  /**
   * Called by the identity being added, from its own browser on the device, with a
   * token the identity that has the app signed for it.
   */
  'claim_notification_app' : ActorMethod<
    [ClaimNotificationAppRequest],
    { 'Ok' : null } |
      { 'Err' : ClaimNotificationAppError }
  >,
  /**
   * Called by the browser that the installed web app's link names. Links the entry
   * that registered the key to the caller's: an app's notification skips the caller's
   * entry while that entry's installed web app can deliver it, or the app disabled it.
   */
  'claim_same_device_link' : ActorMethod<
    [ClaimSameDeviceLinkRequest],
    { 'Ok' : null } |
      { 'Err' : ClaimSameDeviceLinkError }
  >,
  'config' : ActorMethod<[], InternetIdentityInit>,
  'create_account' : ActorMethod<
    [UserNumber, FrontendHostname, string],
    { 'Ok' : AccountInfo } |
      { 'Err' : CreateAccountError }
  >,
  /**
   * Legacy identity management API
   * ==============================
   */
  'create_challenge' : ActorMethod<[], Challenge>,
  'deploy_archive' : ActorMethod<[Uint8Array | number[]], DeployArchiveResult>,
  'disable_notification_app' : ActorMethod<
    [DisableNotificationAppRequest],
    { 'Ok' : null } |
      { 'Err' : DisableNotificationAppError }
  >,
  /**
   * SSO discovery for the sign-in initiation flow. The frontend calls
   * `discover_sso` (update) once, which starts the two-hop discovery fetch and
   * the domain's key fetch, or refreshes a stale result, then polls
   * `get_sso_discovery_status` (query) until it reads `Resolved` or `Failed`.
   * 
   * The optional second argument is the target dapp origin; when supplied,
   * `resolved_client_id` reports the client that origin must use (`null` = denied).
   */
  'discover_sso' : ActorMethod<[string], undefined>,
  'email_challenge_diagnostics' : ActorMethod<
    [string],
    [] | [EmailChallengeDiagnostics]
  >,
  'email_challenge_resolve_via_doh' : ActorMethod<
    [EmailChallengeResolveViaDohArg],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  /**
   * FE-side polling — the wizard / panel calls these repeatedly to
   * drive the "waiting for your email" UI. Status flips through
   * `Pending` → `ResolvingDoh` / `NeedDkimLeaf` → terminal.
   * Diagnostics returns strictly-public, user-copyable failure
   * detail for support tickets (no PII, no address, no anchor).
   */
  'email_challenge_status' : ActorMethod<[string], EmailChallengeStatus>,
  /**
   * DNSSEC-path completion (`submit_dkim_leaf`) and DoH-path
   * completion (`resolve_via_doh`). One or the other runs per
   * challenge depending on which path the canister picked at
   * prepare-time. Both are polled by the FE while the status is
   * `NeedDkimLeaf` / `ResolvingDoh`.
   */
  'email_challenge_submit_dkim_leaf' : ActorMethod<
    [EmailChallengeSubmitDkimLeafArg],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  /**
   * ===================================================================
   * Email-recovery flow (recovery-as-login)
   * ===================================================================
   * Recovery-specific surface built on top of the shared challenge
   * primitive above. See `docs/ongoing/email-recovery.md` for the
   * full design.
   * - Setup: `credential_prepare_add` (authenticated) →
   * `smtp_request` for `register@<domain>` → credential bound to
   * the anchor's `email_recovery`. Removed via `credential_remove`.
   * - Recovery: `prepare_delegation` (anonymous, bound to a
   * `session_key`) → `smtp_request` for `recover@<domain>` →
   * canister stamps a signed delegation seed. The FE then calls
   * `get_delegation` to retrieve the `SignedDelegation`.
   */
  'email_recovery_credential_prepare_add' : ActorMethod<
    [IdentityNumber, EmailChallengeDnsInput],
    { 'Ok' : EmailChallenge } |
      { 'Err' : EmailChallengeError }
  >,
  'email_recovery_credential_remove' : ActorMethod<
    [IdentityNumber, string],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  'email_recovery_diagnostics' : ActorMethod<
    [string],
    [] | [EmailChallengeDiagnostics]
  >,
  'email_recovery_get_delegation' : ActorMethod<
    [EmailRecoveryGetDelegationArgs],
    { 'Ok' : SignedDelegation } |
      { 'Err' : EmailChallengeError }
  >,
  'email_recovery_prepare_delegation' : ActorMethod<
    [EmailChallengeDnsInput, SessionKey],
    { 'Ok' : EmailChallenge } |
      { 'Err' : EmailChallengeError }
  >,
  'email_recovery_resolve_via_doh' : ActorMethod<
    [EmailChallengeResolveViaDohArg],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  /**
   * ===================================================================
   * DEPRECATED — remove in a follow-up PR
   * ===================================================================
   * Legacy aliases for the four `email_challenge_*` methods, kept so
   * a stale FE bundle in a browser cache — or any FE build that
   * lands before this canister's renamed methods — can still drive
   * the inbound-DKIM flow without a "method not found" break
   * mid-verification.
   * 
   * The wire bytes are identical to the new methods (Candid is
   * structurally typed; the renamed return types match the old
   * types' shapes field-for-field), so old clients with bindings
   * against the old type names deserialize successfully.
   * 
   * **All methods below must be removed together in a single
   * follow-up `chore(be): remove deprecated email_recovery_* method
   * aliases` PR**, once every deployed FE has refreshed to the
   * `email_challenge_*` names. See `TASKS.md` for the tracked
   * follow-up.
   */
  'email_recovery_status' : ActorMethod<[string], EmailChallengeStatus>,
  'email_recovery_submit_dkim_leaf' : ActorMethod<
    [EmailChallengeSubmitDkimLeafArg],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  /**
   * Called by the identity, from the browser that points at the app.
   */
  'enable_notification_app' : ActorMethod<
    [EnableNotificationAppRequest],
    { 'Ok' : NotificationId } |
      { 'Err' : EnableNotificationAppError }
  >,
  'enter_device_registration_mode' : ActorMethod<[UserNumber], Timestamp>,
  'exit_device_registration_mode' : ActorMethod<[UserNumber], undefined>,
  /**
   * Returns a batch of entries _sorted by sequence number_ to be archived.
   * This is an update call because the archive information _must_ be certified.
   * Only callable by this IIs archive canister.
   */
  'fetch_entries' : ActorMethod<[], Array<BufferedArchiveEntry>>,
  /**
   * Undoes every permission decision for the apps, deletes the remembered attribute
   * choices of all accounts at them, drops what they queued for the identity's browsers
   * and signs out every session at them, as one write. Later consent screens start
   * without remembered choices. Accounts and the default account stay. An origin the
   * identity holds nothing at is already forgotten.
   */
  'forget_applications' : ActorMethod<
    [ForgetApplicationsRequest],
    { 'Ok' : null } |
      { 'Err' : ForgetApplicationsError }
  >,
  'get_account_delegation' : ActorMethod<
    [
      UserNumber,
      FrontendHostname,
      [] | [AccountNumber],
      SessionKey,
      Timestamp,
      [] | [Permissions],
    ],
    { 'Ok' : SignedDelegation } |
      { 'Err' : AccountDelegationError }
  >,
  'get_account_session' : ActorMethod<
    [GetAccountSessionRequest],
    { 'Ok' : GetAccountSessionResponse } |
      { 'Err' : AccountSessionError }
  >,
  /**
   * Multiple accounts
   */
  'get_accounts' : ActorMethod<
    [UserNumber, FrontendHostname],
    { 'Ok' : Array<AccountInfo> } |
      { 'Err' : GetAccountsError }
  >,
  'get_anchor_credentials' : ActorMethod<[UserNumber], AnchorCredentials>,
  'get_anchor_info' : ActorMethod<[UserNumber], IdentityAnchorInfo>,
  'get_attributes' : ActorMethod<
    [GetAttributesRequest],
    { 'Ok' : CertifiedAttributes } |
      { 'Err' : GetAttributesError }
  >,
  'get_default_account' : ActorMethod<
    [UserNumber, FrontendHostname],
    { 'Ok' : AccountInfo } |
      { 'Err' : GetDefaultAccountError }
  >,
  'get_delegation' : ActorMethod<
    [UserNumber, FrontendHostname, SessionKey, Timestamp],
    GetDelegationResponse
  >,
  'get_icrc3_attributes' : ActorMethod<
    [GetIcrc3AttributeRequest],
    { 'Ok' : GetIcrc3AttributeResponse } |
      { 'Err' : GetIcrc3AttributeError }
  >,
  'get_id_alias' : ActorMethod<
    [GetIdAliasRequest],
    { 'Ok' : IdAliasCredentials } |
      { 'Err' : GetIdAliasError }
  >,
  /**
   * Fetch the signed registration delegation prepared above, to deliver to the
   * trusted MCP server. Authenticated as the identity, like the prepare call.
   * user_key is the value the prepare call returned; the seed is recovered
   * from it, so no consent parameters need re-passing.
   */
  'get_mcp_registration_delegation' : ActorMethod<
    [UserNumber, SessionKey, PublicKey, Timestamp],
    { 'Ok' : SignedDelegation } |
      { 'Err' : string }
  >,
  /**
   * Called by the browser, which may hold nothing but its key: the install page is a
   * tab of its own with no session.
   */
  'get_notification_app_status' : ActorMethod<
    [GetNotificationAppStatusRequest],
    NotificationAppStatus
  >,
  'get_notification_delegation' : ActorMethod<
    [GetNotificationDelegationRequest],
    { 'Ok' : GetNotificationDelegationResponse } |
      { 'Err' : NotificationDelegationError }
  >,
  /**
   * Called by the browser. The path's subscriptions and their unanswered pushes.
   */
  'get_notification_path_status' : ActorMethod<
    [GetNotificationPathStatusRequest],
    { 'Ok' : NotificationPathStatus } |
      { 'Err' : GetNotificationPathStatusError }
  >,
  'get_principal' : ActorMethod<[UserNumber, FrontendHostname], Principal>,
  'get_session_delegation' : ActorMethod<
    [UserNumber, SessionKey, Timestamp],
    { 'Ok' : SignedDelegation } |
      { 'Err' : SessionDelegationError }
  >,
  'get_sso_discovery_status' : ActorMethod<
    [GetSsoDiscoveryStatusRequest],
    SsoDiscoveryStatus
  >,
  'get_webpush_subscription_status' : ActorMethod<
    [GetWebPushSubscriptionStatusRequest],
    [] | [WebPushSubscriptionStatus]
  >,
  /**
   * HTTP Gateway protocol
   * =====================
   */
  'http_request' : ActorMethod<[HttpRequest], HttpResponse>,
  /**
   * Returns information about the authentication methods of the identity with the given number.
   * Only returns the minimal information required for authentication without exposing any metadata such as aliases.
   */
  'identity_authn_info' : ActorMethod<
    [IdentityNumber],
    { 'Ok' : IdentityAuthnInfo } |
      { 'Err' : null }
  >,
  /**
   * Returns information about the identity with the given number.
   * Requires authentication.
   */
  'identity_info' : ActorMethod<
    [IdentityNumber],
    { 'Ok' : IdentityInfo } |
      { 'Err' : IdentityInfoError }
  >,
  /**
   * Replaces the authentication method independent metadata map.
   * The existing metadata map will be overwritten.
   * Requires authentication.
   */
  'identity_metadata_replace' : ActorMethod<
    [IdentityNumber, MetadataMapV2],
    { 'Ok' : null } |
      { 'Err' : IdentityMetadataReplaceError }
  >,
  /**
   * Replaces the identity properties.
   * The existing properties will be overwritten.
   * Requires authentication.
   */
  'identity_properties_replace' : ActorMethod<
    [IdentityNumber, IdentityPropertiesReplace],
    { 'Ok' : null } |
      { 'Err' : IdentityPropertiesReplaceError }
  >,
  /**
   * Starts the identity registration flow to create a new identity.
   */
  'identity_registration_finish' : ActorMethod<
    [IdRegFinishArg],
    { 'Ok' : IdRegFinishResult } |
      { 'Err' : IdRegFinishError }
  >,
  /**
   * V2 Identity Management API
   * ==========================
   * WARNING: The following methods are experimental and may ch 0ange in the future.
   * Starts the identity registration flow to create a new identity.
   */
  'identity_registration_start' : ActorMethod<
    [],
    { 'Ok' : IdRegNextStepResult } |
      { 'Err' : IdRegStartError }
  >,
  /**
   * Internal Methods
   * ================
   */
  'init_salt' : ActorMethod<[], undefined>,
  /**
   * Called by the Home Screen app on its first open, signed with that one-shot key.
   * Creates the app's record where its key has none, and points the browser at it.
   */
  'link_notification_app' : ActorMethod<
    [LinkNotificationAppRequest],
    { 'Ok' : LinkNotificationAppResponse } |
      { 'Err' : LinkNotificationAppError }
  >,
  /**
   * Every app the identity decided a permission for, so the user can change or forget
   * what they decided. Authorized by the identity's own access methods.
   */
  'list_applications' : ActorMethod<
    [ListApplicationsRequest],
    { 'Ok' : Array<ApplicationInfo> } |
      { 'Err' : ListApplicationsError }
  >,
  'list_available_attributes' : ActorMethod<
    [ListAvailableAttributesRequest],
    { 'Ok' : ListAvailableAttributesResponse } |
      { 'Err' : ListAvailableAttributesError }
  >,
  'list_notification_app_applications' : ActorMethod<
    [ListNotificationAppApplicationsRequest],
    { 'Ok' : NotificationAppApplications } |
      { 'Err' : ListNotificationAppApplicationsError }
  >,
  /**
   * Returns all devices of the user (authentication and recovery) but no information about device registrations.
   * Note: Clears out the 'alias' fields on the devices. Use 'get_anchor_info' to obtain the full information.
   * Deprecated: Use 'get_anchor_credentials' instead.
   */
  'lookup' : ActorMethod<[UserNumber], Array<DeviceData>>,
  'lookup_by_registration_mode_id' : ActorMethod<
    [RegistrationId],
    [] | [IdentityNumber]
  >,
  /**
   * Looks up identity number when called with a recovery phrase
   */
  'lookup_caller_identity_by_recovery_phrase' : ActorMethod<
    [],
    [] | [IdentityNumber]
  >,
  /**
   * Discoverable passkeys protocol
   */
  'lookup_device_key' : ActorMethod<
    [Uint8Array | number[]],
    [] | [DeviceKeyWithAnchor]
  >,
  /**
   * Public: which of the given MCP session principals hold a live MCP session,
   * one that can still call the server-facing mcp_* methods. A session stops
   * being live when its grant expires, when the identity registers a new
   * session (replacing it), or when the identity disables MCP or changes its
   * trusted server. Lets an MCP server learn which of its sessions have
   * ended. A principal that is not a live session is left out.
   * Being a query, the reply is signed by a single node, which may lag
   * behind or misreport. Before ending a session the reply left out, confirm
   * by making the same call as an update call.
   */
  'mcp_filter_live_sessions' : ActorMethod<
    [McpFilterLiveSessionsRequest],
    { 'Ok' : McpFilterLiveSessionsResponse } |
      { 'Err' : McpFilterLiveSessionsError }
  >,
  /**
   * Called by the MCP server (anchor recovered from caller()'s grant): list
   * the anchor's accounts at target_origin so the agent can pick which
   * account_number to request a delegation for via mcp_prepare_delegation.
   */
  'mcp_get_accounts' : ActorMethod<
    [FrontendHostname],
    { 'Ok' : Array<AccountInfo> } |
      { 'Err' : AccountDelegationError }
  >,
  /**
   * Read the identity's synced trusted-MCP-server config (master toggle + the
   * trusted server URL). Persisted on-chain, so it follows the identity across
   * devices. Being a query, the reply is signed by a single node: the /mcp
   * connect flow uses it only to pick which screen to show, and gates delivery
   * on the certified trusted_url from prepare_mcp_registration_delegation.
   * Callers that render trust, or write the config back, take it from
   * IdentityInfo.mcp_config on the identity_info update call instead. Returns
   * the disabled, no-server default for an unauthorized caller or an anchor
   * that never wrote a config.
   * `null` means the identity has never written a config — distinct from a
   * stored one that is switched off. The two behave differently at /mcp: the
   * first may connect the deployment's official connector (completing the
   * consent is what enables it), the second is sent back to Settings.
   */
  'mcp_get_config' : ActorMethod<[UserNumber], [] | [McpConfig]>,
  /**
   * Fetch the delegation prepared above; the anchor is recovered from
   * caller()'s grant. account_number and expiration must be the values
   * returned by the matching mcp_prepare_delegation, else this returns
   * NoSuchDelegation.
   */
  'mcp_get_delegation' : ActorMethod<
    [FrontendHostname, [] | [AccountNumber], SessionKey, Timestamp],
    { 'Ok' : SignedDelegation } |
      { 'Err' : AccountDelegationError }
  >,
  /**
   * Called by the MCP server, signed with its registered session key and
   * authorized by caller()'s unexpired grant; the anchor is recovered from
   * the caller. Mints a per-app delegation at target_origin. account_number
   * names one of the anchor's accounts there to act as (discover them with
   * mcp_get_accounts), and null uses the anchor's default account there; an
   * account_number that isn't the anchor's at target_origin is rejected as
   * Unauthorized. max_ttl is the requested lifetime in ns, defaulting to and
   * capped at 5 minutes, and never outliving the session grant. The cap is
   * short because it is the residual window revocation cannot reach: once the
   * session is revoked no further delegation can be minted, but one already
   * minted stays usable until it expires. Re-minting is unattended (a fresh
   * prepare/get pair signed by the session key, no user interaction), so
   * re-mint rather than holding a delegation for the life of the session. The
   * resolved account_number is returned in McpPrepareDelegation so it can be
   * threaded into mcp_get_delegation (the default account at an origin is
   * mutable).
   */
  'mcp_prepare_delegation' : ActorMethod<
    [FrontendHostname, [] | [AccountNumber], SessionKey, [] | [bigint]],
    { 'Ok' : McpPrepareDelegation } |
      { 'Err' : AccountDelegationError }
  >,
  /**
   * Called by the trusted MCP server, authenticated by the registration
   * delegation chain: bind the server's long-lived session_key to the
   * consenting anchor. The entire consent — anchor, read-only choice, grant
   * lifetime — is recovered from the entry keyed by caller() (the registration
   * principal), so the server passes only session_key: it cannot name a
   * different anchor, upgrade the access level or stretch the grant, and never
   * learns the anchor number. A trusted-server switch or disable since consent
   * invalidates the delegation. Usable until the registration delegation
   * expires (~5 min); re-registration within that window replaces the anchor's
   * single MCP session.
   */
  'mcp_register_v2' : ActorMethod<
    [SessionKey],
    { 'Ok' : McpRegistrationV2 } |
      { 'Err' : string }
  >,
  /**
   * Persist the identity's trusted-MCP-server config so it syncs across the
   * identity's devices. Authenticated as the identity, so only the user — never
   * a page that initiates a connect request — can change what it trusts.
   * Disabling MCP or changing the trusted server URL revokes the identity's
   * active MCP session in the same message.
   */
  'mcp_set_config' : ActorMethod<
    [UserNumber, McpConfig],
    { 'Ok' : null } |
      { 'Err' : string }
  >,
  /**
   * Called by the Home Screen app, naming the record it holds and signing as the
   * principal that record belongs to. The identities whose browsers point at it, which
   * is the whole of what it can deliver for. Empty in four cases, which all mean the
   * same thing to the app: the id names nothing, nothing points at it, this deployment
   * does not notify, or the caller is not the app that record belongs to.
   */
  'notification_app_anchors' : ActorMethod<
    [NotificationAppAnchorsRequest],
    BigUint64Array | bigint[]
  >,
  'notification_consent_granted' : ActorMethod<
    [NotificationConsentGrantedRequest],
    boolean
  >,
  /**
   * ===== Notifications =====
   */
  'notification_grant_consent' : ActorMethod<
    [NotificationGrantConsentRequest],
    { 'Ok' : null } |
      { 'Err' : NotificationGrantConsentError }
  >,
  'notification_revoke_consent' : ActorMethod<
    [NotificationRevokeConsentRequest],
    { 'Ok' : null } |
      { 'Err' : NotificationRevokeConsentError }
  >,
  /**
   * The trailing `opt text` is the SSO discovery domain (null for a direct
   * provider). For SSO sign-ins a cold discovery/JWKS cache yields the
   * `Pending` result arm — a retry signal, not an error: the caller re-calls
   * the method (and for delegations, polls `openid_get_delegation`, re-calling
   * `openid_prepare_delegation` on a `Pending` poll result).
   */
  'openid_credential_add' : ActorMethod<
    [IdentityNumber, JWT, Salt, [] | [string]],
    { 'Ok' : null } |
      { 'Err' : OpenIdCredentialAddError } |
      { 'Pending' : null }
  >,
  'openid_credential_remove' : ActorMethod<
    [IdentityNumber, OpenIdCredentialKey],
    { 'Ok' : null } |
      { 'Err' : OpenIdCredentialRemoveError }
  >,
  'openid_get_delegation' : ActorMethod<
    [JWT, Salt, SessionKey, Timestamp, [] | [string]],
    { 'Ok' : SignedDelegation } |
      { 'Err' : OpenIdDelegationError } |
      { 'Pending' : null }
  >,
  /**
   * OpenID credentials protocol
   * ===========================
   */
  'openid_identity_registration_finish' : ActorMethod<
    [OpenIDRegFinishArg],
    { 'Ok' : IdRegFinishResult } |
      { 'Err' : IdRegFinishError } |
      { 'Pending' : null }
  >,
  'openid_prepare_delegation' : ActorMethod<
    [JWT, Salt, SessionKey, [] | [string]],
    { 'Ok' : OpenIdPrepareDelegationResponse } |
      { 'Err' : OpenIdDelegationError } |
      { 'Pending' : null }
  >,
  'prepare_account_delegation' : ActorMethod<
    [
      UserNumber,
      FrontendHostname,
      [] | [AccountNumber],
      SessionKey,
      [] | [bigint],
      [] | [Permissions],
    ],
    { 'Ok' : PrepareAccountDelegation } |
      { 'Err' : AccountDelegationError }
  >,
  /**
   * Creates or reuses a revocable session at one account and signs its identity to
   * the II frontend's own key. Called only by the II frontend, which ships with the
   * canister; requires an anchor access method, so a session can neither spawn nor
   * extend itself.
   */
  'prepare_account_session' : ActorMethod<
    [PrepareAccountSessionRequest],
    { 'Ok' : PrepareAccountSessionResponse } |
      { 'Err' : AccountSessionError }
  >,
  /**
   * Attribute sharing protocol
   * ==========================
   */
  'prepare_attributes' : ActorMethod<
    [PrepareAttributeRequest],
    { 'Ok' : PrepareAttributeResponse } |
      { 'Err' : PrepareAttributeError }
  >,
  /**
   * Authentication protocol
   * =======================
   */
  'prepare_delegation' : ActorMethod<
    [UserNumber, FrontendHostname, SessionKey, [] | [bigint]],
    [UserKey, Timestamp]
  >,
  /**
   * ICRC-3 Attribute sharing protocol
   * ==================================
   */
  'prepare_icrc3_attributes' : ActorMethod<
    [PrepareIcrc3AttributeRequest],
    { 'Ok' : PrepareIcrc3AttributeResponse } |
      { 'Err' : PrepareIcrc3AttributeError }
  >,
  /**
   * Old Verifiable Credentials API
   * ==============================
   * The methods below are used to generate ID-alias credentials during attribute sharing flow.
   */
  'prepare_id_alias' : ActorMethod<
    [PrepareIdAliasRequest],
    { 'Ok' : PreparedIdAlias } |
      { 'Err' : PrepareIdAliasError }
  >,
  /**
   * Mint a short-lived MCP registration delegation (P_reg -> registration_key).
   * Authenticated as the identity (only the consenting user can create one).
   * registration_key is an ephemeral key the II frontend generates for this
   * connect (browser-held — the canister never delegates to a key taken from
   * the connect link; the frontend extends the chain to the server's key
   * browser-side). P_reg is derived from a fresh random nonce, and the whole
   * consent — the anchor, permissions (read-only choice), max_ttl (session-
   * grant lifetime), and the identity's current trusted-server URL — is
   * recorded on an index entry keyed by P_reg, so mcp_register_v2 recovers it
   * server-side and the server cannot alter any of it.
   */
  'prepare_mcp_registration_delegation' : ActorMethod<
    [UserNumber, SessionKey, [] | [Permissions], [] | [bigint]],
    { 'Ok' : PrepareMcpRegistrationDelegation } |
      { 'Err' : string }
  >,
  /**
   * Called by the browser starting an install, naming the one-shot key it puts in the
   * install URL as the only caller that may complete the link.
   */
  'prepare_notification_app_link' : ActorMethod<
    [PrepareNotificationAppLinkRequest],
    { 'Ok' : null } |
      { 'Err' : PrepareNotificationAppLinkError }
  >,
  /**
   * Authorized by the browser key the caller signs with.
   */
  'prepare_notification_delegation' : ActorMethod<
    [PrepareNotificationDelegationRequest],
    { 'Ok' : PrepareNotificationDelegationResponse } |
      { 'Err' : NotificationDelegationError }
  >,
  'prepare_session_delegation' : ActorMethod<
    [UserNumber, SessionKey, [] | [bigint]],
    { 'Ok' : PrepareSessionDelegation } |
      { 'Err' : SessionDelegationError }
  >,
  /**
   * The key a browser subscribes with and every push names. Absent only in the moment
   * between the install returning and the answer to the read it starts.
   * Both keys a browser needs before it subscribes: the one every push is signed with,
   * and a one-shot key it encrypts this subscription's auth secret to.
   * 
   * An update call, because a query reply is signed by one replica. One that answered
   * with a VAPID key of its own choosing would bind the subscription to it permanently,
   * and the browser has nothing to check the answer against.
   * Pending: II is fetching its VAPID key, or has no fresh randomness to make the
   * transport key. Asking puts what is missing in flight, so call again shortly. Once a
   * fetch of the VAPID key has failed, this answers InternalCanisterError with the reason.
   */
  'prepare_webpush_subscription' : ActorMethod<
    [UserNumber],
    { 'Ok' : PrepareWebPushSubscriptionResponse } |
      { 'Err' : PrepareWebPushSubscriptionError } |
      { 'Pending' : null }
  >,
  /**
   * Called by the browser, which watches for the answer leaving its own queue: that
   * is what says the app this browser points at is still installed.
   */
  'probe_notification_app' : ActorMethod<
    [ProbeNotificationAppRequest],
    { 'Ok' : NotificationId } |
      { 'Err' : ProbeNotificationAppError }
  >,
  /**
   * Sends Internet Identity's own notification through every subscription on the path
   * that can deliver now and was not disabled. Removing a notification pushed through
   * one resets its unanswered pushes.
   */
  'probe_notification_path' : ActorMethod<
    [ProbeNotificationPathRequest],
    { 'Ok' : null } |
      { 'Err' : ProbeNotificationPathError }
  >,
  'register' : ActorMethod<
    [DeviceData, ChallengeResult, [] | [Principal]],
    RegisterResponse
  >,
  'remove' : ActorMethod<[UserNumber, DeviceKey], undefined>,
  /**
   * Removes that app's installed web app subscriptions of the frontend on the path:
   * those the app disabled, and those that can deliver now and have a probe nobody
   * removed in the 10 seconds after the push service accepted it.
   */
  'remove_unanswered_pwa_webpush_subscriptions' : ActorMethod<
    [RemoveUnansweredPwaWebPushSubscriptionsRequest],
    { 'Ok' : null } |
      { 'Err' : RemoveUnansweredPwaWebPushSubscriptionsError }
  >,
  /**
   * Called by the identity, so one browser can silence another.
   */
  'remove_webpush_subscription' : ActorMethod<
    [RemoveWebPushSubscriptionRequest],
    { 'Ok' : null } |
      { 'Err' : RemoveWebPushSubscriptionError }
  >,
  /**
   * Atomically replace device matching the device key with the new device data
   */
  'replace' : ActorMethod<[UserNumber, DeviceKey, DeviceData], undefined>,
  'revoke_browser_sessions' : ActorMethod<
    [RevokeBrowserSessionsRequest],
    { 'Ok' : null } |
      { 'Err' : SessionRevokeError }
  >,
  'set_default_account' : ActorMethod<
    [UserNumber, FrontendHostname, [] | [AccountNumber]],
    { 'Ok' : AccountInfo } |
      { 'Err' : SetDefaultAccountError }
  >,
  /**
   * Called by the browser that points at ICP Alerts, or by ICP Alerts itself.
   */
  'set_notification_app_application_muted' : ActorMethod<
    [SetNotificationAppApplicationMutedRequest],
    { 'Ok' : null } |
      { 'Err' : SetNotificationAppApplicationMutedError }
  >,
  /**
   * Called by the browser, or by the Home Screen app it points at: what the app
   * registers belongs to its own record, which every identity pointing at it is
   * delivered through, so the anchor named here is what authorized the call rather
   * than where the subscription goes.
   */
  'set_webpush_subscription' : ActorMethod<
    [SetWebPushSubscriptionRequest],
    { 'Ok' : null } |
      { 'Err' : SetWebPushSubscriptionError }
  >,
  /**
   * ===================================================================
   * Email-challenge protocol (shared inbound-DKIM primitive)
   * ===================================================================
   * The flow-neutral surface — used by both the email-recovery flow
   * and the verified-emails flow. Methods here are keyed by the
   * canister-issued nonce; dispatch to the right anchor sink happens
   * inside the canister via `PendingKind` on the pending entry.
   * 
   * The off-chain SMTP gateway forwards every inbound message via
   * `smtp_request`. The canister verifies the email cryptographically
   * and dispatches by recipient: `register@<domain>` → setup
   * completion (either flow), `recover@<domain>` → recovery
   * delegation stamping. Always returns Ok — the gateway shouldn't
   * get a per-message verification signal back. The FE sees outcomes
   * via `email_challenge_status`.
   */
  'smtp_request' : ActorMethod<[SmtpRequest], SmtpResponse>,
  /**
   * Called by the gateway at RCPT TO time to decide whether to
   * accept the connection before pulling the message body. Returns
   * Ok for `register@<domain>` / `recover@<domain>` (case-
   * insensitive), and 550 (mailbox unavailable) for everything else.
   */
  'smtp_request_validate' : ActorMethod<[SmtpRequest], SmtpResponse>,
  'sso_get_delegation' : ActorMethod<
    [SsoGetDelegationRequest],
    { 'Ok' : SsoGetDelegationResponse } |
      { 'Err' : OpenIdDelegationError } |
      { 'Pending' : null }
  >,
  /**
   * SSO sign-in path. Mints a delegation only if the JWT's `aud` matches the
   * client the target origin resolves to. `Pending` means the discovery/JWKS
   * cache is cold — re-call to drive the fetch.
   */
  'sso_prepare_delegation' : ActorMethod<
    [SsoPrepareDelegationRequest],
    { 'Ok' : SsoPrepareDelegationResponse } |
      { 'Err' : OpenIdDelegationError } |
      { 'Pending' : null }
  >,
  'stats' : ActorMethod<[], InternetIdentityStats>,
  'update' : ActorMethod<[UserNumber, DeviceKey, DeviceData], undefined>,
  'update_account' : ActorMethod<
    [UserNumber, FrontendHostname, [] | [AccountNumber], AccountUpdate],
    { 'Ok' : AccountInfo } |
      { 'Err' : UpdateAccountError }
  >,
  /**
   * ===================================================================
   * Verified-emails flow (attribute source)
   * ===================================================================
   * Parallel to the recovery flow but the verified address is stored
   * on `Anchor::verified_emails` rather than `Anchor::email_recovery`.
   * Reuses the same SMTP gateway, DKIM verifier and DMARC alignment,
   * but issues nonces with the `II-Verify-` prefix so an inbound
   * challenge can never be cross-applied between the two flows.
   * Capped at MAX_VERIFIED_EMAILS_PER_ANCHOR (5) addresses per anchor.
   */
  'verified_email_prepare_add' : ActorMethod<
    [IdentityNumber, EmailChallengeDnsInput],
    { 'Ok' : EmailChallenge } |
      { 'Err' : EmailChallengeError }
  >,
  'verified_email_remove' : ActorMethod<
    [IdentityNumber, string],
    { 'Ok' : null } |
      { 'Err' : EmailChallengeError }
  >,
  'verify_tentative_device' : ActorMethod<
    [UserNumber, string],
    VerifyTentativeDeviceResponse
  >,
  'whoami' : ActorMethod<[], Principal>,
}
export declare const idlFactory: IDL.InterfaceFactory;
export declare const init: (args: { IDL: typeof IDL }) => IDL.Type[];
