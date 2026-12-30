use candid::Principal;
use ic_cdk::api::management_canister::main::CanisterId;
use internet_identity_interface::internet_identity::types::*;
use pocket_ic::common::rest::RawEffectivePrincipal;
use pocket_ic::{
    call_candid, call_candid_as, query_candid, query_candid_as, PocketIc, RejectResponse,
};
use std::collections::HashMap;

pub fn identity_registration_start(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
) -> Result<Result<IdRegNextStepResult, IdRegStartError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "identity_registration_start",
        (),
    )
    .map(|(x,)| x)
}

pub fn check_captcha(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    solution: String,
) -> Result<Result<IdRegNextStepResult, CheckCaptchaError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "check_captcha",
        (CheckCaptchaArg { solution },),
    )
    .map(|(x,)| x)
}

pub fn identity_registration_finish(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    authn_method: &AuthnMethodData,
    name: Option<String>,
) -> Result<Result<IdRegFinishResult, IdRegFinishError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "identity_registration_finish",
        (IdRegFinishArg {
            authn_method: authn_method.clone(),
            name,
        },),
    )
    .map(|(x,)| x)
}

pub fn openid_identity_registration_finish(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    openid_arg: &OpenIDRegFinishArg,
) -> Result<Result<IdRegFinishResult, IdRegFinishError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "openid_identity_registration_finish",
        (openid_arg.clone(),),
    )
    .map(|(x,)| super::settled(x))
}

pub fn identity_authn_info(
    env: &PocketIc,
    canister_id: CanisterId,
    identity_number: IdentityNumber,
) -> Result<Result<IdentityAuthnInfo, ()>, RejectResponse> {
    query_candid(env, canister_id, "identity_authn_info", (identity_number,)).map(|(x,)| x)
}

pub fn identity_info(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
) -> Result<Result<IdentityInfo, IdentityInfoError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "identity_info",
        (identity_number,),
    )
    .map(|(x,)| x)
}

pub fn identity_metadata_replace(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    metadata: &HashMap<String, MetadataEntryV2>,
) -> Result<Result<(), IdentityMetadataReplaceError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "identity_metadata_replace",
        (identity_number, metadata),
    )
    .map(|(x,)| x)
}

pub fn identity_properties_replace(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    properties: &IdentityPropertiesReplace,
) -> Result<Result<(), IdentityPropertiesReplaceError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "identity_properties_replace",
        (identity_number, properties),
    )
    .map(|(x,)| x)
}

pub fn authn_method_add(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    authn_method: &AuthnMethodData,
) -> Result<Result<(), AuthnMethodAddError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_add",
        (identity_number, authn_method),
    )
    .map(|(x,)| x)
}

pub fn authn_method_replace(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    public_key: &PublicKey,
    authn_method: &AuthnMethodData,
) -> Result<Result<(), AuthnMethodReplaceError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_replace",
        (identity_number, public_key, authn_method),
    )
    .map(|(x,)| x)
}

pub fn authn_method_metadata_replace(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    public_key: &PublicKey,
    metadata: &HashMap<String, MetadataEntryV2>,
) -> Result<Result<(), AuthnMethodMetadataReplaceError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_metadata_replace",
        (identity_number, public_key, metadata),
    )
    .map(|(x,)| x)
}

pub fn authn_method_security_settings_replace(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    public_key: &PublicKey,
    security_settings: &AuthnMethodSecuritySettings,
) -> Result<Result<(), AuthnMethodSecuritySettingsReplaceError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_security_settings_replace",
        (identity_number, public_key, security_settings),
    )
    .map(|(x,)| x)
}

pub fn authn_method_remove(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    public_key: &PublicKey,
) -> Result<Result<(), ()>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_remove",
        (identity_number, public_key),
    )
    .map(|(x,)| x)
}

pub fn authn_method_registration_mode_enter(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    id: Option<String>,
) -> Result<Result<RegistrationModeInfo, AuthnMethodRegistrationModeEnterError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_registration_mode_enter",
        (identity_number, id),
    )
    .map(|(x,)| x)
}

pub fn authn_method_registration_mode_exit(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    authn_method: Option<AuthnMethodData>,
) -> Result<Result<(), AuthnMethodRegistrationModeExitError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_registration_mode_exit",
        (identity_number, authn_method),
    )
    .map(|(x,)| x)
}

pub fn authn_method_register(
    env: &PocketIc,
    canister_id: CanisterId,
    identity_number: IdentityNumber,
    authn_method: &AuthnMethodData,
    registration_id: Option<String>,
) -> Result<Result<AuthnMethodConfirmationCode, AuthnMethodRegisterError>, RejectResponse> {
    call_candid(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        "authn_method_register",
        (identity_number, authn_method, registration_id),
    )
    .map(|(x,)| x)
}

pub fn authn_method_session_register(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    registration_id: Option<String>,
) -> Result<Result<AuthnMethodConfirmationCode, AuthnMethodRegisterError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_session_register",
        (identity_number, registration_id),
    )
    .map(|(x,)| x)
}

pub fn authn_method_confirm(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    confirmation_code: &str,
) -> Result<Result<(), AuthnMethodConfirmationError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "authn_method_confirm",
        (identity_number, confirmation_code),
    )
    .map(|(x,)| x)
}

pub fn lookup_by_registration_mode_id(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    id: String,
) -> Result<Option<IdentityNumber>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "lookup_by_registration_mode_id",
        (id,),
    )
    .map(|(x,)| x)
}

pub fn create_account(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    origin: FrontendHostname,
    name: String,
) -> Result<Result<AccountInfo, CreateAccountError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "create_account",
        (identity_number, origin, name),
    )
    .map(|(x,)| x)
}

pub fn get_accounts(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    origin: FrontendHostname,
) -> Result<Result<Vec<AccountInfo>, GetAccountsError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "get_accounts",
        (identity_number, origin),
    )
    .map(|(x,)| x)
}

pub fn list_applications(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
) -> Result<Result<Vec<ApplicationInfo>, ListApplicationsError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "list_applications",
        (ListApplicationsRequest { anchor_number },),
    )
    .map(|(x,)| x)
}

pub fn forget_applications(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
    origins: Vec<FrontendHostname>,
) -> Result<Result<(), ForgetApplicationsError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "forget_applications",
        (ForgetApplicationsRequest {
            anchor_number,
            origins,
        },),
    )
    .map(|(x,)| x)
}

pub fn get_default_account(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    origin: FrontendHostname,
) -> Result<Result<AccountInfo, GetDefaultAccountError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "get_default_account",
        (identity_number, origin),
    )
    .map(|(x,)| x)
}

pub fn set_default_account(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    origin: FrontendHostname,
    account_number: Option<AccountNumber>,
) -> Result<Result<AccountInfo, SetDefaultAccountError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "set_default_account",
        (identity_number, origin, account_number),
    )
    .map(|(x,)| x)
}

pub fn prepare_session_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
    session_key: SessionKey,
    max_ttl: Option<u64>,
) -> Result<Result<PrepareSessionDelegation, SessionDelegationError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "prepare_session_delegation",
        (anchor_number, session_key, max_ttl),
    )
    .map(|(x,)| x)
}

pub fn get_session_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
    session_key: SessionKey,
    expiration: Timestamp,
) -> Result<Result<SignedDelegation, SessionDelegationError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "get_session_delegation",
        (anchor_number, session_key, expiration),
    )
    .map(|(x,)| x)
}

pub fn update_account(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    origin: FrontendHostname,
    account_number: Option<AccountNumber>,
    update: AccountUpdate,
) -> Result<Result<AccountInfo, UpdateAccountError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "update_account",
        (identity_number, origin, account_number, update),
    )
    .map(|(x,)| x)
}

/// Test-ergonomics converter: `read_only` as `Option<bool>` (None = omit the
/// arg = unrestricted) mapped to the canister's `permissions : opt Permissions`
/// argument.
fn permissions_arg(read_only: Option<bool>) -> Option<Permissions> {
    read_only.map(|ro| {
        if ro {
            Permissions::Queries
        } else {
            Permissions::All
        }
    })
}

pub fn prepare_mcp_registration_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
    registration_key: SessionKey,
    read_only: Option<bool>,
    max_ttl: Option<u64>,
) -> Result<Result<PrepareMcpRegistrationDelegation, String>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "prepare_mcp_registration_delegation",
        (
            anchor_number,
            registration_key,
            permissions_arg(read_only),
            max_ttl,
        ),
    )
    .map(|(x,)| x)
}

pub fn get_mcp_registration_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    anchor_number: AnchorNumber,
    registration_key: SessionKey,
    user_key: UserKey,
    expiration: Timestamp,
) -> Result<Result<SignedDelegation, String>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "get_mcp_registration_delegation",
        (anchor_number, registration_key, user_key, expiration),
    )
    .map(|(x,)| x)
}

pub fn mcp_register_v2(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    session_key: SessionKey,
) -> Result<Result<McpRegistrationV2, String>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "mcp_register_v2",
        (session_key,),
    )
    .map(|(x,)| x)
}

pub fn mcp_get_accounts(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    target_origin: FrontendHostname,
) -> Result<Result<Vec<AccountInfo>, AccountDelegationError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "mcp_get_accounts",
        (target_origin,),
    )
    .map(|(x,)| x)
}

pub fn mcp_filter_live_sessions(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: McpFilterLiveSessionsRequest,
) -> Result<Result<McpFilterLiveSessionsResponse, McpFilterLiveSessionsError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "mcp_filter_live_sessions",
        (request,),
    )
    .map(|(x,)| x)
}

/// [`mcp_filter_live_sessions`] sent as an update call, so the reply reflects
/// the subnet's agreed state rather than one replica's.
pub fn mcp_filter_live_sessions_replicated(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: McpFilterLiveSessionsRequest,
) -> Result<Result<McpFilterLiveSessionsResponse, McpFilterLiveSessionsError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "mcp_filter_live_sessions",
        (request,),
    )
    .map(|(x,)| x)
}

pub fn mcp_set_config(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
    config: McpConfig,
) -> Result<Result<(), String>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "mcp_set_config",
        (identity_number, config),
    )
    .map(|(x,)| x)
}

pub fn mcp_get_config(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    identity_number: IdentityNumber,
) -> Result<Option<McpConfig>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "mcp_get_config",
        (identity_number,),
    )
    .map(|(x,)| x)
}

pub fn mcp_prepare_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    target_origin: FrontendHostname,
    account_number: Option<AccountNumber>,
    session_key: SessionKey,
    max_ttl: Option<u64>,
) -> Result<Result<McpPrepareDelegation, AccountDelegationError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "mcp_prepare_delegation",
        (target_origin, account_number, session_key, max_ttl),
    )
    .map(|(x,)| x)
}

pub fn mcp_get_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    target_origin: FrontendHostname,
    account_number: Option<AccountNumber>,
    session_key: SessionKey,
    expiration: u64,
) -> Result<Result<SignedDelegation, AccountDelegationError>, RejectResponse> {
    query_candid_as(
        env,
        canister_id,
        sender,
        "mcp_get_delegation",
        (target_origin, account_number, session_key, expiration),
    )
    .map(|(x,)| x)
}

#[derive(Clone)]
pub struct AccountDelegationParams<'a> {
    pub env: &'a PocketIc,
    pub canister_id: CanisterId,
    pub sender: Principal,
    pub identity_number: IdentityNumber,
    pub origin: FrontendHostname,
    pub account_number: Option<AccountNumber>,
    pub session_key: SessionKey,
}

impl<'a> AccountDelegationParams<'a> {
    pub fn new(
        env: &'a PocketIc,
        canister_id: CanisterId,
        sender: Principal,
        identity_number: IdentityNumber,
        origin: FrontendHostname,
        account_number: Option<AccountNumber>,
        session_key: SessionKey,
    ) -> Self {
        Self {
            env,
            canister_id,
            sender,
            identity_number,
            origin,
            account_number,
            session_key,
        }
    }
}

pub fn prepare_account_delegation(
    params: &AccountDelegationParams,
    max_ttl: Option<u64>,
) -> Result<Result<PrepareAccountDelegation, AccountDelegationError>, RejectResponse> {
    call_candid_as(
        params.env,
        params.canister_id,
        RawEffectivePrincipal::None,
        params.sender,
        "prepare_account_delegation",
        (
            params.identity_number,
            params.origin.clone(),
            params.account_number,
            params.session_key.clone(),
            max_ttl,
        ),
    )
    .map(|(x,)| x)
}

pub fn get_account_delegation(
    params: &AccountDelegationParams,
    expiration: u64,
) -> Result<Result<SignedDelegation, AccountDelegationError>, RejectResponse> {
    query_candid_as(
        params.env,
        params.canister_id,
        params.sender,
        "get_account_delegation",
        (
            params.identity_number,
            params.origin.clone(),
            params.account_number,
            params.session_key.clone(),
            expiration,
        ),
    )
    .map(|(x,)| x)
}

pub fn prepare_account_delegation_with_read_only(
    params: &AccountDelegationParams,
    max_ttl: Option<u64>,
    read_only: Option<bool>,
) -> Result<Result<PrepareAccountDelegation, AccountDelegationError>, RejectResponse> {
    call_candid_as(
        params.env,
        params.canister_id,
        RawEffectivePrincipal::None,
        params.sender,
        "prepare_account_delegation",
        (
            params.identity_number,
            params.origin.clone(),
            params.account_number,
            params.session_key.clone(),
            max_ttl,
            permissions_arg(read_only),
        ),
    )
    .map(|(x,)| x)
}

pub fn get_account_delegation_with_read_only(
    params: &AccountDelegationParams,
    expiration: u64,
    read_only: Option<bool>,
) -> Result<Result<SignedDelegation, AccountDelegationError>, RejectResponse> {
    query_candid_as(
        params.env,
        params.canister_id,
        params.sender,
        "get_account_delegation",
        (
            params.identity_number,
            params.origin.clone(),
            params.account_number,
            params.session_key.clone(),
            expiration,
            permissions_arg(read_only),
        ),
    )
    .map(|(x,)| x)
}

pub fn prepare_account_session(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: PrepareAccountSessionRequest,
) -> Result<Result<PrepareAccountSessionResponse, AccountSessionError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "prepare_account_session",
        (request,),
    )
    .map(|(x,)| x)
}

pub fn get_account_session(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: GetAccountSessionRequest,
) -> Result<Result<GetAccountSessionResponse, AccountSessionError>, RejectResponse> {
    query_candid_as(env, canister_id, sender, "get_account_session", (request,)).map(|(x,)| x)
}

/// The II frontend's liveness check, called as the query it is declared as.
pub fn check_session(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
) -> Result<bool, RejectResponse> {
    query_candid_as(env, canister_id, sender, "check_session", ()).map(|(x,)| x)
}

pub fn app_prepare_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: AppPrepareDelegationRequest,
) -> Result<Result<AppPrepareDelegationResponse, AppSessionError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "app_prepare_delegation",
        (request,),
    )
    .map(|(x,)| x)
}

pub fn app_get_delegation(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: AppGetDelegationRequest,
) -> Result<Result<SignedDelegation, AppSessionError>, RejectResponse> {
    query_candid_as(env, canister_id, sender, "app_get_delegation", (request,)).map(|(x,)| x)
}

pub fn app_revoke_session(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
) -> Result<Result<(), AppSessionError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "app_revoke_session",
        (),
    )
    .map(|(x,)| x)
}

pub fn revoke_browser_sessions(
    env: &PocketIc,
    canister_id: CanisterId,
    sender: Principal,
    request: RevokeBrowserSessionsRequest,
) -> Result<Result<(), SessionRevokeError>, RejectResponse> {
    call_candid_as(
        env,
        canister_id,
        RawEffectivePrincipal::None,
        sender,
        "revoke_browser_sessions",
        (request,),
    )
    .map(|(x,)| x)
}
