//! Integration tests for the backend `/mcp` path: an MCP server the user
//! authorizes for their identity fetches per-app account delegations without a
//! per-app browser flow. No account is chosen at connect (the connector isn't
//! an app); the server's own session-key principal is registered as a grant
//! via `mcp_register_v2` (the connect flow), recovered from `caller()` on every
//! server-facing call (checking expiry), and the app account is picked per call
//! against the
//! target origin. At most one session exists per identity, and changing the
//! synced config (disable, or a different trusted URL) revokes it.

use crate::v2_api::authn_method_test_helpers::{
    create_identity_with_authn_method, test_authn_method,
};
use candid::Principal;
use canister_tests::{
    api::internet_identity::api_v2::{
        create_account, get_mcp_registration_delegation, identity_info, mcp_filter_live_sessions,
        mcp_filter_live_sessions_replicated, mcp_get_accounts, mcp_get_config, mcp_get_delegation,
        mcp_prepare_delegation, mcp_register_v2, mcp_set_config, prepare_account_delegation,
        prepare_mcp_registration_delegation, set_default_account, AccountDelegationParams,
    },
    flows,
    framework::{
        assert_metric, device_data_2, env, get_metrics, install_ii_canister_with_arg, principal_1,
        principal_2, time, upgrade_ii_canister, upgrade_ii_canister_with_arg, verify_delegation,
        II_WASM,
    },
};
use internet_identity_interface::internet_identity::types::{
    AccountDelegationError, AnchorNumber, InternetIdentityInit, McpConfig,
    McpFilterLiveSessionsError, McpFilterLiveSessionsRequest, McpFilterLiveSessionsResponse,
    McpLiveSession, McpPrepareDelegation, Permissions,
};
use pocket_ic::{PocketIc, RejectResponse};
use pretty_assertions::assert_eq;
use serde_bytes::ByteBuf;
use std::time::Duration;

const MCP_ORIGIN: &str = "https://mcp.id.ai";
/// The backend caps MCP-minted per-app delegations at 5 minutes.
const MCP_MAX_TTL_NS: u64 = 5 * 60 * 1_000_000_000;
/// The backend clamps session-grant lifetimes to [10 min, 30 days].
const GRANT_MIN_TTL_NS: u64 = 10 * 60 * 1_000_000_000;
const GRANT_MAX_TTL_NS: u64 = 30 * 24 * 60 * 60 * 1_000_000_000;
/// Grant lifetime used by tests that don't probe the bounds: 1 day.
const GRANT_TTL_NS: u64 = 24 * 60 * 60 * 1_000_000_000;

// The `/mcp` path is not gated by a global config; each identity trusts the
// server it chooses via its synced config. So a plain install suffices.
fn install_with_mcp(env: &PocketIc) -> Principal {
    let canister_id = install_ii_canister_with_arg(env, II_WASM.clone(), None);
    // A deployment sets the salt once; account principals cannot be derived without it.
    canister_tests::api::internet_identity::init_salt(env, canister_id)
        .expect("failed to initialize the salt");
    canister_id
}

/// The official MCP connector a deployment can ship. Deliberately a different
/// origin from [`MCP_ORIGIN`], which stands in for a server the user adds
/// themselves.
const OFFICIAL_MCP_URL: &str = "https://official-mcp.id.ai/mcp";

/// II with an official connector configured, the way a real deployment ships.
fn install_with_official_mcp(env: &PocketIc) -> Principal {
    install_ii_canister_with_arg(
        env,
        II_WASM.clone(),
        Some(InternetIdentityInit {
            mcp_official_url: Some(Some(OFFICIAL_MCP_URL.to_string())),
            ..Default::default()
        }),
    )
}

/// Set the identity's synced config to trust `MCP_ORIGIN` — the precondition
/// for registering a session (and the lever that later revokes it).
fn trust_mcp_server(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    anchor: AnchorNumber,
) {
    mcp_set_config(
        env,
        canister_id,
        sender,
        anchor,
        McpConfig {
            enabled: true,
            url: Some(format!("{MCP_ORIGIN}/mcp")),
        },
    )
    .unwrap()
    .unwrap();
}

/// Register `session_key` as the anchor's MCP session through the connect path:
/// mint a registration delegation as the user (`prepare_mcp_registration_delegation`),
/// then redeem it as the registration principal with the server's session key
/// (`mcp_register_v2`) — exactly what the `/mcp` flow does after consent.
/// `read_only` fixes the whole session's access level. Returns the session
/// principal the server now calls with (the self-authenticating principal of the
/// key, exactly as the canister derives it) plus the grant expiration.
///
/// The anchor must already trust a server (a precondition of `prepare`); callers
/// set that up with [`trust_mcp_server`] first.
fn register_session_with_access(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    anchor: AnchorNumber,
    session_key: &ByteBuf,
    grant_ttl_ns: u64,
    read_only: bool,
) -> (Principal, u64) {
    let prepared = prepare_mcp_registration_delegation(
        env,
        canister_id,
        sender,
        anchor,
        ByteBuf::from("browser registration key Y (register_session helper)"),
        Some(read_only),
        Some(grant_ttl_ns),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);
    let registration = mcp_register_v2(env, canister_id, p_reg, session_key.clone())
        .unwrap()
        .unwrap();
    (
        Principal::self_authenticating(session_key),
        registration.expiration,
    )
}

/// [`register_session_with_access`] for an unrestricted (not read-only) session.
fn register_session(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    anchor: AnchorNumber,
    session_key: &ByteBuf,
    grant_ttl_ns: u64,
) -> (Principal, u64) {
    register_session_with_access(
        env,
        canister_id,
        sender,
        anchor,
        session_key,
        grant_ttl_ns,
        false,
    )
}

/// The trusted URL `prepare` resolves for `anchor` — the only endpoint that
/// reports it, and the value a connect is bound to.
fn prepared_trusted_url(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    anchor: AnchorNumber,
) -> String {
    prepare_mcp_registration_delegation(
        env,
        canister_id,
        sender,
        anchor,
        ByteBuf::from("browser registration key Z (prepared_trusted_url helper)"),
        None,
        None,
    )
    .unwrap()
    .unwrap()
    .trusted_url
}

/// The happy path: a registered session mints a per-app delegation by caller
/// alone (no `anchor_number` arg), capped at 5 minutes, acting as the same
/// principal the anchor's default account at that app gets via the regular API.
#[test]
fn mcp_mints_per_app_delegation_authorized_by_caller() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("mcp per-app session key");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, grant_expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );
    assert_eq!(grant_expiration, time(&env) + GRANT_TTL_NS);

    // Mint the per-app delegation as the MCP server — no anchor_number passed.
    let McpPrepareDelegation {
        user_key,
        expiration,
        account_number,
    } = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None, // account_number: use the anchor's default at the app
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();

    // Default TTL is the 5-minute cap.
    assert_eq!(expiration, time(&env) + MCP_MAX_TTL_NS);

    // `get` is handed back the same account `prepare` resolved.
    let signed = mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        account_number,
        session_key.clone(),
        expiration,
    )
    .unwrap()
    .unwrap();
    verify_delegation(&env, user_key.clone(), &signed, &env.root_key().unwrap());
    assert_eq!(signed.delegation.pubkey, session_key);
    assert_eq!(signed.delegation.expiration, expiration);

    // Parity: the MCP-minted delegation acts as the SAME principal the anchor's
    // default account at `target` gets via the regular account-delegation API.
    // (This is the per-app principal check that used to live in the e2e suite;
    // it is canister logic, so it belongs here.)
    let regular = AccountDelegationParams::new(
        &env,
        canister_id,
        principal_1(),
        anchor,
        target.clone(),
        None,
        ByteBuf::from("regular session key"),
    );
    let regular_user_key = prepare_account_delegation(&regular, None)
        .unwrap()
        .unwrap()
        .user_key;
    assert_eq!(
        Principal::self_authenticating(&user_key),
        Principal::self_authenticating(&regular_user_key),
    );

    Ok(())
}

/// A longer requested TTL is clamped to the 5-minute cap.
#[test]
fn mcp_delegation_ttl_capped_at_5_minutes() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        "https://some-app.com".to_string(),
        None,
        ByteBuf::from("k"),
        // Request the hour this cap used to be, so a regression to it can't pass.
        Some(Duration::from_secs(3600).as_nanos() as u64),
    )
    .unwrap()
    .unwrap();
    assert_eq!(prepared.expiration, time(&env) + MCP_MAX_TTL_NS);

    Ok(())
}

/// A per-app delegation never outlives the session grant: with less grant left
/// than the delegation cap, the delegation expires exactly when the grant does.
#[test]
fn mcp_delegation_never_outlives_the_grant() -> Result<(), RejectResponse> {
    /// How much grant to leave alive: less than the delegation cap, so the
    /// grant is what binds.
    const GRANT_REMAINING_NS: u64 = 60 * 1_000_000_000;

    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    // Even the shortest grant the backend will register outlives a freshly
    // minted delegation (10 minutes against the 5-minute cap, and requests
    // below the floor are clamped up — see `mcp_grant_ttl_is_clamped`), so the
    // grant has to be *worn down* rather than requested short.
    let (mcp, grant_expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_MIN_TTL_NS,
    );
    env.advance_time(Duration::from_nanos(GRANT_MIN_TTL_NS - GRANT_REMAINING_NS));
    // The premise, asserted so a future TTL change can't quietly make the cap
    // the binding constraint again and turn this into a tautology.
    let remaining = grant_expiration.saturating_sub(time(&env));
    assert!(
        remaining > 0 && remaining < MCP_MAX_TTL_NS,
        "the grant must still be live with less than a cap's worth left: {remaining} ns"
    );

    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        "https://some-app.com".to_string(),
        None,
        ByteBuf::from("k"),
        None, // default request is the full cap — more than the grant has left
    )
    .unwrap()
    .unwrap();
    // The grant, not the cap, is what bound.
    assert_eq!(prepared.expiration, grant_expiration);
    assert!(prepared.expiration < time(&env) + MCP_MAX_TTL_NS);

    Ok(())
}

/// Callers that hold no grant — a never-registered session key, or an
/// unrelated principal — are rejected.
#[test]
fn mcp_rejects_unregistered_callers() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    // A session key that was never registered.
    let unregistered = Principal::self_authenticating(ByteBuf::from("never registered"));
    match mcp_prepare_delegation(
        &env,
        canister_id,
        unregistered,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    {
        Err(AccountDelegationError::Unauthorized(p)) => assert_eq!(p, unregistered),
        Ok(_) => panic!("expected Unauthorized, got Ok"),
        Err(e) => panic!("expected Unauthorized, got {e:?}"),
    }

    // An unrelated principal is rejected too.
    match mcp_prepare_delegation(
        &env,
        canister_id,
        principal_2(),
        target,
        None,
        session_key,
        None,
    )
    .unwrap()
    {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected Unauthorized, got Ok"),
        Err(e) => panic!("expected Unauthorized, got {e:?}"),
    }

    Ok(())
}

/// Every server-facing `mcp_*` method is reachable *only* via the registered
/// session key. With a live session in place, a caller that is not that key —
/// the identity's own owner principal, an unrelated principal, or a
/// never-registered session key — is `Unauthorized` on `mcp_get_accounts`,
/// `mcp_prepare_delegation`, and `mcp_get_delegation` alike, and the rejection
/// names that caller. This locks in the single-gate invariant
/// (`authorize_mcp_session`) across the whole server-facing surface, so a new
/// method on that surface can't quietly ship without the check.
#[test]
fn mcp_server_facing_methods_reject_non_session_callers() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("per-app session key");

    // A live session exists; none of the callers probed below hold it.
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    // Sanity: the real session key IS authorized, so a blanket reject below
    // would be a false negative rather than the gate doing its job.
    assert!(mcp_get_accounts(&env, canister_id, mcp, target.clone())
        .unwrap()
        .is_ok());

    // Callers that are not the session key: the anchor's own owner principal
    // (even the user can't drive the server-facing methods directly), an
    // unrelated principal, and a session key that was never registered.
    let non_session_callers = [
        principal_1(),
        principal_2(),
        Principal::self_authenticating(ByteBuf::from("never registered")),
    ];

    for caller in non_session_callers {
        assert!(
            matches!(
                mcp_get_accounts(&env, canister_id, caller, target.clone()).unwrap(),
                Err(AccountDelegationError::Unauthorized(p)) if p == caller
            ),
            "mcp_get_accounts admitted a non-session caller: {caller}"
        );
        assert!(
            matches!(
                mcp_prepare_delegation(
                    &env,
                    canister_id,
                    caller,
                    target.clone(),
                    None,
                    session_key.clone(),
                    None,
                )
                .unwrap(),
                Err(AccountDelegationError::Unauthorized(p)) if p == caller
            ),
            "mcp_prepare_delegation admitted a non-session caller: {caller}"
        );
        assert!(
            matches!(
                mcp_get_delegation(
                    &env,
                    canister_id,
                    caller,
                    target.clone(),
                    None,
                    session_key.clone(),
                    expiration,
                )
                .unwrap(),
                Err(AccountDelegationError::Unauthorized(p)) if p == caller
            ),
            "mcp_get_delegation admitted a non-session caller: {caller}"
        );
    }

    Ok(())
}

/// The grant expires: the session can mint before its expiration, not after.
#[test]
fn mcp_grant_expires() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_MIN_TTL_NS, // 10 minutes
    );
    assert!(mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None
    )
    .unwrap()
    .is_ok());

    env.advance_time(Duration::from_secs(11 * 60));
    match mcp_prepare_delegation(&env, canister_id, mcp, target, None, session_key, None).unwrap() {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected Unauthorized after grant expiry, got Ok"),
        Err(e) => panic!("expected Unauthorized after grant expiry, got {e:?}"),
    }

    Ok(())
}

/// Disabling MCP in the synced config revokes the session — and re-enabling
/// does not resurrect it: the user reconnects through a fresh consent flow.
#[test]
fn mcp_disabling_config_revokes_the_session() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );
    assert!(mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None
    )
    .unwrap()
    .is_ok());

    // Un-toggle (same URL): the grant is deleted in the same message.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    match mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected Unauthorized after disabling, got Ok"),
        Err(e) => panic!("expected Unauthorized after disabling, got {e:?}"),
    }

    // Toggling back on restores nothing — the session is gone until the user
    // reconnects.
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    match mcp_prepare_delegation(&env, canister_id, mcp, target, None, session_key, None).unwrap() {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected Unauthorized after re-enable, got Ok"),
        Err(e) => panic!("expected Unauthorized after re-enable, got {e:?}"),
    }

    Ok(())
}

/// Changing the trusted server URL revokes the session: the previous server's
/// key must not survive a change of trust.
#[test]
fn mcp_changing_server_url_revokes_the_session() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );
    assert!(mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None
    )
    .unwrap()
    .is_ok());

    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: true,
            url: Some("https://other-mcp.example.com/mcp".to_string()),
        },
    )
    .unwrap()
    .unwrap();
    match mcp_prepare_delegation(&env, canister_id, mcp, target, None, session_key, None).unwrap() {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected Unauthorized after URL change, got Ok"),
        Err(e) => panic!("expected Unauthorized after URL change, got {e:?}"),
    }

    Ok(())
}

/// At most one session per identity: registering a new session key replaces
/// the previous grant immediately.
#[test]
fn mcp_registration_replaces_previous_session() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (first, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("first session key"),
        GRANT_TTL_NS,
    );
    let (second, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("second session key"),
        GRANT_TTL_NS,
    );

    match mcp_prepare_delegation(
        &env,
        canister_id,
        first,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    {
        Err(AccountDelegationError::Unauthorized(_)) => {}
        Ok(_) => panic!("expected the replaced session to be Unauthorized, got Ok"),
        Err(e) => panic!("expected the replaced session to be Unauthorized, got {e:?}"),
    }
    assert!(
        mcp_prepare_delegation(&env, canister_id, second, target, None, session_key, None)
            .unwrap()
            .is_ok()
    );

    Ok(())
}

/// One key serves one identity: redeeming a registration delegation with a
/// session key that already has a live grant for another anchor is rejected
/// (without echoing whose it is). Once that grant expires the key can be
/// re-registered by the other anchor — and the first anchor's stale config
/// pointer must not damage the new owner's session.
#[test]
fn mcp_register_v2_rejects_a_key_registered_to_another_identity() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor_1 = flows::register_anchor(&env, canister_id);
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    let shared_key = ByteBuf::from("shared session key");
    let target = "https://some-app.com".to_string();

    trust_mcp_server(&env, canister_id, principal_1(), anchor_1);
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);

    // Anchor 1 registers the key with a 10-minute grant.
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        &shared_key,
        GRANT_MIN_TTL_NS,
    );

    // While that grant is live, anchor 2 cannot bind the same key: it mints its
    // own registration delegation, but redeeming it with the shared key is
    // rejected — and the error must not leak whose it is.
    let prepared_2 = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        ByteBuf::from("browser registration key Y (anchor 2)"),
        Some(false),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let p_reg_2 = Principal::self_authenticating(&prepared_2.user_key);
    let err = mcp_register_v2(&env, canister_id, p_reg_2, shared_key.clone())
        .unwrap()
        .unwrap_err();
    assert!(!err.contains(&anchor_1.to_string()));

    // Once anchor 1's grant expires, anchor 2 can take the key over.
    env.advance_time(Duration::from_secs(11 * 60));
    register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &shared_key,
        GRANT_TTL_NS,
    );

    // Anchor 1's config still points at the same principal from before the
    // takeover; revoking through it must not delete anchor 2's session.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    assert!(mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target,
        None,
        ByteBuf::from("k"),
        None
    )
    .unwrap()
    .is_ok());

    Ok(())
}

/// Requested grant lifetimes are clamped to [10 min, 30 days], mirroring the
/// frontend, so the backend never trusts the frontend for the bounds.
#[test]
fn mcp_grant_ttl_is_clamped() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // Over the 30-day cap: clamped down.
    let (_, expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("long key"),
        GRANT_MAX_TTL_NS + GRANT_TTL_NS,
    );
    assert_eq!(expiration, time(&env) + GRANT_MAX_TTL_NS);

    // Under the 10-minute floor: clamped up.
    let (_, expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("short key"),
        1,
    );
    assert_eq!(expiration, time(&env) + GRANT_MIN_TTL_NS);

    Ok(())
}

/// The grant lives in stable memory: a registered session keeps working
/// across a canister upgrade (an upgrade must not disconnect agents).
#[test]
fn mcp_grant_persists_across_upgrade() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    upgrade_ii_canister(&env, canister_id, II_WASM.clone());

    assert!(mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        "https://some-app.com".to_string(),
        None,
        ByteBuf::from("k"),
        None
    )
    .unwrap()
    .is_ok());

    Ok(())
}

/// Regression: `get` must read the account `prepare` signed for, even if the
/// anchor's default account at the target origin changes in between. `prepare`
/// returns the resolved `account_number`; threading it into `get` keeps the two
/// consistent. Re-resolving the (mutable) default in `get` — as the code used to
/// — would derive a different seed and return `NoSuchDelegation`.
#[test]
fn mcp_get_uses_prepared_account_despite_default_change() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    // Prepare without naming an account resolves the default at `target`
    // (None = the synthetic default, since none is reserved yet) and reports it.
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    assert_eq!(prepared.account_number, None);

    // The user reserves a *different* default account at `target` after preparing,
    // so re-resolving the default would now point elsewhere.
    let new_default = create_account(
        &env,
        canister_id,
        principal_1(),
        anchor,
        target.clone(),
        "work".to_string(),
    )
    .unwrap()
    .unwrap()
    .account_number;
    set_default_account(
        &env,
        canister_id,
        principal_1(),
        anchor,
        target.clone(),
        new_default,
    )
    .unwrap()
    .unwrap();

    // `get` with the account `prepare` returned still finds the delegation...
    assert!(mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        prepared.account_number,
        session_key.clone(),
        prepared.expiration,
    )
    .unwrap()
    .is_ok());
    // ...while the now-current (changed) default has nothing prepared for it,
    // which is exactly the divergence the old re-resolving `get` would have hit.
    assert!(matches!(
        mcp_get_delegation(
            &env,
            canister_id,
            mcp,
            target,
            new_default,
            session_key,
            prepared.expiration,
        )
        .unwrap(),
        Err(AccountDelegationError::NoSuchDelegation)
    ));

    Ok(())
}

/// The MCP server can name a specific (non-default) account at the target app
/// when preparing; `prepare` mints for that account (validated as the anchor's
/// at that origin), reports it back, and `get` resolves it with the same number.
#[test]
fn mcp_prepares_for_an_explicitly_named_account() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    // A specific account the user holds at the target app.
    let account = create_account(
        &env,
        canister_id,
        principal_1(),
        anchor,
        target.clone(),
        "work".to_string(),
    )
    .unwrap()
    .unwrap()
    .account_number;
    assert!(account.is_some());

    // Naming it explicitly mints for exactly that account and echoes it back.
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        account,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    assert_eq!(prepared.account_number, account);

    // `get` resolves that same account's delegation.
    assert!(mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target,
        account,
        session_key,
        prepared.expiration,
    )
    .unwrap()
    .is_ok());

    Ok(())
}

/// The agent discovers the anchor's accounts at an app via `mcp_get_accounts`
/// (authorized as the registered session principal) and then prepares a
/// delegation for one of them — closing the loop with no out-of-band
/// knowledge. An unrelated principal cannot list.
#[test]
fn mcp_lists_accounts_then_prepares_for_one() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );

    // The user holds a named account at the target app (created via their device).
    let created = create_account(
        &env,
        canister_id,
        principal_1(),
        anchor,
        target.clone(),
        "work".to_string(),
    )
    .unwrap()
    .unwrap()
    .account_number;
    assert!(created.is_some());

    // The agent lists the anchor's accounts at the app as the session principal.
    let accounts = mcp_get_accounts(&env, canister_id, mcp, target.clone())
        .unwrap()
        .unwrap();
    assert!(accounts.iter().any(|a| a.account_number == created));

    // It can then prepare a delegation for a listed account.
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        created,
        ByteBuf::from("k"),
        None,
    )
    .unwrap()
    .unwrap();
    assert_eq!(prepared.account_number, created);

    // A principal that holds no grant cannot list.
    match mcp_get_accounts(&env, canister_id, principal_2(), target).unwrap() {
        Err(AccountDelegationError::Unauthorized(p)) => assert_eq!(p, principal_2()),
        Ok(_) => panic!("expected Unauthorized, got Ok"),
        Err(e) => panic!("expected Unauthorized, got {e:?}"),
    }

    Ok(())
}

/// The trusted-MCP-server config round-trips through the authenticated
/// get/set methods and survives a canister upgrade — it lives in stable
/// memory, which is what lets it sync across the identity's devices.
#[test]
fn mcp_config_round_trips_and_persists_across_upgrade() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    // This deployment ships no official connector, so registration wrote no
    // config and the identity starts out with nothing stored.
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        None
    );

    let config = McpConfig {
        enabled: true,
        url: Some(format!("{MCP_ORIGIN}/mcp")),
    };
    mcp_set_config(&env, canister_id, principal_1(), anchor, config.clone())
        .unwrap()
        .unwrap();
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        Some(config.clone())
    );

    // Persisted in stable memory: the same config reads back after an upgrade.
    upgrade_ii_canister(&env, canister_id, II_WASM.clone());
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        Some(config.clone())
    );

    Ok(())
}

/// `identity_info` carries the same config `mcp_get_config` serves. That is
/// what lets Settings render the trusted server — and base the config it
/// writes back — on a certified value: `identity_info` is an update call,
/// whereas a query reply is signed by a single node and can be forged.
#[test]
fn identity_info_carries_the_mcp_config() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let authn_method = test_authn_method();
    let anchor = create_identity_with_authn_method(&env, canister_id, &authn_method);

    // This deployment ships no official connector, so registration wrote no
    // config and the identity starts out with nothing stored.
    assert_eq!(
        identity_info(&env, canister_id, authn_method.principal(), anchor)
            .unwrap()
            .unwrap()
            .mcp_config,
        None
    );

    let config = McpConfig {
        enabled: true,
        url: Some(format!("{MCP_ORIGIN}/mcp")),
    };
    mcp_set_config(
        &env,
        canister_id,
        authn_method.principal(),
        anchor,
        config.clone(),
    )
    .unwrap()
    .unwrap();

    assert_eq!(
        identity_info(&env, canister_id, authn_method.principal(), anchor)
            .unwrap()
            .unwrap()
            .mcp_config,
        Some(config)
    );

    Ok(())
}

/// What `mcp_get_config` reports for an unauthorized caller: the switched-off
/// shape rather than `None`, so a read neither leaks the real config nor makes
/// the anchor look like it may connect.
fn hidden() -> Option<McpConfig> {
    Some(McpConfig {
        enabled: false,
        url: None,
    })
}

/// Registration puts the identity on the official connector, so AI access
/// reads on in Settings for someone who has never touched the feature. Covers
/// both anchor-creating paths: the legacy v1 `register` and the v2
/// `identity_registration_finish` every current client uses.
#[test]
fn mcp_registration_enables_the_official_connector() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_official_mcp(&env);
    let enabled_on_official = Some(McpConfig {
        enabled: true,
        url: None,
    });

    let v1_anchor = flows::register_anchor(&env, canister_id);
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), v1_anchor).unwrap(),
        enabled_on_official
    );

    let authn_method = test_authn_method();
    let v2_anchor = create_identity_with_authn_method(&env, canister_id, &authn_method);
    assert_eq!(
        mcp_get_config(&env, canister_id, authn_method.principal(), v2_anchor).unwrap(),
        enabled_on_official
    );

    Ok(())
}

/// `mcp_official_url` is the live source of the official connector, not a
/// one-time seed read at install: an identity storing "official" (`{ enabled:
/// true, url: None }`) resolves whatever URL the deployment currently ships, so
/// re-pointing it on upgrade reaches every such identity without touching a
/// single config row. This is what makes the arg sufficient on its own — there
/// is no companion migration to run when the URL changes.
#[test]
fn mcp_official_url_upgrade_repoints_the_official_connector() -> Result<(), RejectResponse> {
    const RELOCATED_OFFICIAL_MCP_URL: &str = "https://official-mcp.id.ai/v2/mcp";

    let env = env();
    let canister_id = install_with_official_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let on_official = Some(McpConfig {
        enabled: true,
        url: None,
    });

    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        on_official
    );
    assert_eq!(
        prepared_trusted_url(&env, canister_id, principal_1(), anchor),
        OFFICIAL_MCP_URL
    );

    upgrade_ii_canister_with_arg(
        &env,
        canister_id,
        II_WASM.clone(),
        Some(InternetIdentityInit {
            mcp_official_url: Some(Some(RELOCATED_OFFICIAL_MCP_URL.to_string())),
            ..Default::default()
        }),
    )
    .expect("upgrade re-pointing the official connector failed");

    // The identity's own row is untouched — `url: None` is a reference to the
    // deployment's connector, not a copy of its URL.
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        on_official
    );
    assert_eq!(
        prepared_trusted_url(&env, canister_id, principal_1(), anchor),
        RELOCATED_OFFICIAL_MCP_URL
    );

    Ok(())
}

/// Seeding is gated on the deployment shipping a connector. With no
/// `mcp_official_url` the row would say enabled while resolving to no trusted
/// URL — a switch that reads on with nothing behind it — so no row is written
/// and the identity stays untouched until it adds a server of its own.
#[test]
fn mcp_registration_writes_no_config_without_an_official_connector() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        None
    );

    Ok(())
}

/// The headline flow: an identity that has never configured MCP connects to the
/// deployment's official connector without visiting Settings first, and ends up
/// with a real stored config rather than a default.
///
/// Regression test. `prepare` materializes the anchor's config row for its
/// pending-registration bookkeeping, and when it wrote that row with `enabled`
/// still false the redemption refused the very connect it had just authorized.
/// Registration now seeds an enabled row, so that shape is only reachable for
/// identities that predate this, but `prepare` must still never switch one off.
#[test]
fn mcp_fresh_identity_connects_the_official_connector() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_official_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    // Registration already put the identity on the official connector.
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        Some(McpConfig {
            enabled: true,
            url: None,
        })
    );

    // Connecting works anyway — completing the consent is what enables it.
    let session_key = ByteBuf::from("official mcp server session key");
    let (session_principal, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &session_key,
        GRANT_TTL_NS,
    );

    // ...and leaves a real config behind, pointing at the official connector.
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        Some(McpConfig {
            enabled: true,
            url: None,
        })
    );

    // The session is live: it can act for the identity.
    assert!(mcp_get_accounts(
        &env,
        canister_id,
        session_principal,
        "https://some-app.example.com".to_string(),
    )
    .is_ok());

    Ok(())
}

/// Once the identity switches AI access off, a connect link can no longer
/// re-enable it — the official connector is only offered to someone who never
/// made that choice.
#[test]
fn mcp_switching_off_blocks_the_official_connector() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_official_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();

    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        ByteBuf::from("browser registration key Y"),
        Some(false),
        Some(GRANT_TTL_NS),
    )
    .unwrap();
    assert!(
        matches!(&prepared, Err(message) if message.contains("no trusted MCP server")),
        "a switched-off identity must not be able to connect: {prepared:?}"
    );

    Ok(())
}

/// Only the authenticated identity can change what it trusts. An unrelated
/// caller's write is rejected and an unrelated caller's read returns the
/// (safe) default rather than leaking the real config.
#[test]
fn mcp_config_is_gated_to_the_identity() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    let config = McpConfig {
        enabled: true,
        url: Some(format!("{MCP_ORIGIN}/mcp")),
    };
    mcp_set_config(&env, canister_id, principal_1(), anchor, config.clone())
        .unwrap()
        .unwrap();

    // A different caller can neither overwrite the config...
    assert!(mcp_set_config(
        &env,
        canister_id,
        principal_2(),
        anchor,
        McpConfig::default(),
    )
    .unwrap()
    .is_err());
    // ...nor read the real one back (gets the default instead).
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_2(), anchor).unwrap(),
        hidden()
    );
    // The owner's config is unchanged.
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor).unwrap(),
        Some(config.clone())
    );

    Ok(())
}

/// Read-only is a property of the whole session: registering with
/// `read_only = true` makes every per-app delegation the session mints
/// queries-only (it carries `permissions = "queries"`), while an unrestricted
/// session's delegations carry no `permissions` field. The choice is made once
/// at connect and stored on the grant — there is no per-call variant.
#[test]
fn mcp_read_only_grant_mints_queries_only_delegations() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("per-app session key");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // Register a read-only session.
    let server_key = ByteBuf::from("mcp server session key");
    let (mcp, _) = register_session_with_access(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &server_key,
        GRANT_TTL_NS,
        true,
    );

    // Every delegation the session mints is queries-only.
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    let signed = mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        prepared.account_number,
        session_key.clone(),
        prepared.expiration,
    )
    .unwrap()
    .unwrap();
    verify_delegation(&env, prepared.user_key, &signed, &env.root_key().unwrap());
    assert_eq!(signed.delegation.permissions, Some("queries".to_string()));

    // Contrast: an unrestricted session (the default helper) mints delegations
    // with no `permissions` restriction.
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);
    let (mcp_2, _) = register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &ByteBuf::from("full-access server key"),
        GRANT_TTL_NS,
    );
    let prepared_2 = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp_2,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    let signed_2 = mcp_get_delegation(
        &env,
        canister_id,
        mcp_2,
        target,
        prepared_2.account_number,
        session_key,
        prepared_2.expiration,
    )
    .unwrap()
    .unwrap();
    assert_eq!(signed_2.delegation.permissions, None);

    Ok(())
}

/// Expiry must hold on the pure QUERY gate too, not only on the update path:
/// `mcp_get_accounts` / `mcp_get_delegation` are queries authorized by
/// `authorize_mcp_session` directly, while the existing expiry test drives
/// `mcp_prepare_delegation` through the update wrapper. A regression that
/// moved the expiry check into the update-only wrapper would let an expired
/// session keep reading accounts and fetching signed delegations — this pins
/// the query gate independently.
#[test]
fn mcp_query_methods_reject_expired_grant() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("k");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_MIN_TTL_NS, // 10 minutes
    );
    // While live: prepare once (so a delegation exists to fetch) and confirm
    // both queries answer.
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    assert!(mcp_get_accounts(&env, canister_id, mcp, target.clone())
        .unwrap()
        .is_ok());

    env.advance_time(Duration::from_secs(11 * 60));
    // Queries read the certified time of the last executed round, so tick once
    // for the advanced clock to reach the query gate (the update-path expiry
    // test observes the advance via the update call's own round instead).
    env.tick();

    // Both query methods refuse the expired session — including fetching a
    // delegation that was validly prepared while the grant was live. (That
    // delegation has since expired on its own too — a per-app delegation never
    // outlives the grant — so what this pins is that the *session* gate refuses
    // before any signature lookup.)
    assert!(matches!(
        mcp_get_accounts(&env, canister_id, mcp, target.clone()).unwrap(),
        Err(AccountDelegationError::Unauthorized(p)) if p == mcp
    ));
    assert!(matches!(
        mcp_get_delegation(
            &env,
            canister_id,
            mcp,
            target,
            prepared.account_number,
            session_key,
            prepared.expiration,
        )
        .unwrap(),
        Err(AccountDelegationError::Unauthorized(p)) if p == mcp
    ));

    Ok(())
}

/// `get` fails closed on every mismatched lookup input, not just the account:
/// the signature is stored under (seed, session_key, expiration, permissions),
/// so a wrong `expiration` or a wrong per-app `session_key` must yield
/// `NoSuchDelegation` — never a delegation minted for different parameters.
/// (The mismatched-account case is covered by
/// `mcp_get_uses_prepared_account_despite_default_change`.)
#[test]
fn mcp_get_delegation_rejects_mismatched_expiration_and_session_key() -> Result<(), RejectResponse>
{
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("per-app session key");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (mcp, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("mcp server session key"),
        GRANT_TTL_NS,
    );
    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();

    // Wrong expiration (off by one nanosecond) finds nothing.
    assert!(matches!(
        mcp_get_delegation(
            &env,
            canister_id,
            mcp,
            target.clone(),
            prepared.account_number,
            session_key.clone(),
            prepared.expiration + 1,
        )
        .unwrap(),
        Err(AccountDelegationError::NoSuchDelegation)
    ));
    // Wrong per-app session key finds nothing.
    assert!(matches!(
        mcp_get_delegation(
            &env,
            canister_id,
            mcp,
            target.clone(),
            prepared.account_number,
            ByteBuf::from("a different per-app key"),
            prepared.expiration,
        )
        .unwrap(),
        Err(AccountDelegationError::NoSuchDelegation)
    ));
    // Sanity: the exact prepared triple resolves.
    assert!(mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target,
        prepared.account_number,
        session_key,
        prepared.expiration,
    )
    .unwrap()
    .is_ok());

    Ok(())
}

/// A read-only grant stays read-only across a canister upgrade: the persisted
/// `read_only` flag on the stored grant — not just the grant's existence —
/// must survive, so delegations minted after the upgrade still carry
/// `permissions = "queries"`. Composes the persistence test (grant survives)
/// with the read-only test (queries-only minting), which individually don't
/// cover the flag's persistence.
#[test]
fn mcp_read_only_grant_stays_queries_only_across_upgrade() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let target = "https://some-app.com".to_string();
    let session_key = ByteBuf::from("per-app session key");

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let server_key = ByteBuf::from("mcp server session key");
    let (mcp, _) = register_session_with_access(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &server_key,
        GRANT_TTL_NS,
        true,
    );

    upgrade_ii_canister(&env, canister_id, II_WASM.clone());

    let prepared = mcp_prepare_delegation(
        &env,
        canister_id,
        mcp,
        target.clone(),
        None,
        session_key.clone(),
        None,
    )
    .unwrap()
    .unwrap();
    let signed = mcp_get_delegation(
        &env,
        canister_id,
        mcp,
        target,
        prepared.account_number,
        session_key,
        prepared.expiration,
    )
    .unwrap()
    .unwrap();
    verify_delegation(&env, prepared.user_key, &signed, &env.root_key().unwrap());
    assert_eq!(signed.delegation.permissions, Some("queries".to_string()));

    Ok(())
}

/// Phase-2 registration delegation, happy path. The user consents by minting a
/// `P_reg -> Y` registration delegation (`prepare` + `get`); the delegation is a
/// valid II canister signature over the browser-held registration key `Y`; the
/// MCP server then redeems it — authenticated as `P_reg` (the chain root) — via
/// `mcp_register_v2` to bind its long-lived session key `S`. The whole consent
/// (anchor, read-only choice, grant lifetime) is recovered server-side from the
/// index entry keyed by `P_reg` — `mcp_register_v2` takes only the session key,
/// so none of it is a call argument and the anchor is never disclosed to the
/// server. The resulting grant authorizes the server-facing `mcp_*` methods.
#[test]
fn mcp_register_v2_binds_session_via_registration_delegation() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // The ephemeral registration key Y the II frontend generates for this
    // connect (browser-held; the chain is extended to the server's key
    // browser-side). The user consents (full auth) by minting the delegation.
    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key.clone(),
        Some(true), // read-only session
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();

    // The frontend fetches the signed P_reg -> Y delegation by handing back the
    // user_key prepare returned (the seed is recovered from it); it is a valid
    // II canister signature over exactly the registration key.
    let signed = get_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key.clone(),
        prepared.user_key.clone(),
        prepared.expiration,
    )
    .unwrap()
    .unwrap();
    verify_delegation(
        &env,
        prepared.user_key.clone(),
        &signed,
        &env.root_key().unwrap(),
    );
    assert_eq!(signed.delegation.pubkey, registration_key);
    assert_eq!(signed.delegation.permissions, None);

    // The MCP server redeems the delegation as P_reg with only its session key;
    // the canister recovers the anchor and the read-only choice from the entry,
    // so nothing about the consent is echoed by the server.
    let p_reg = Principal::self_authenticating(&prepared.user_key);
    let server_key = ByteBuf::from("mcp server session key S");
    let registration = mcp_register_v2(&env, canister_id, p_reg, server_key.clone())
        .unwrap()
        .unwrap();
    assert_eq!(registration.permissions, Permissions::Queries);

    // The grant is live and bound to `anchor`: the session key S now reaches
    // the server-facing methods.
    let accounts = mcp_get_accounts(
        &env,
        canister_id,
        Principal::self_authenticating(&server_key),
        MCP_ORIGIN.to_string(),
    )
    .unwrap();
    assert!(
        accounts.is_ok(),
        "the registered session should be authorized: {accounts:?}"
    );

    Ok(())
}

/// `get_mcp_registration_delegation` is scoped to the authenticated anchor: an
/// identity authorized for one anchor cannot fetch a *different* anchor's
/// certified `P_reg -> Y` hop, even presenting that anchor's `(user_key, Y,
/// expiration)`. The entry keyed by `P_reg` must belong to the anchor named in
/// the call. (The hop is inert without the browser-held `priv(Y)`, so this is
/// least-privilege hardening — but there is no reason to serve it across
/// anchors.)
#[test]
fn mcp_get_registration_delegation_is_scoped_to_the_authenticating_anchor(
) -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);

    // Two anchors, each controlled by its own device principal, both trusting
    // the MCP server.
    let anchor_1 = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor_1);
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);

    // Anchor 2 mints its own registration delegation.
    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        registration_key.clone(),
        Some(true),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();

    // Positive control: anchor 2 fetches its own delegation.
    let own = get_mcp_registration_delegation(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        registration_key.clone(),
        prepared.user_key.clone(),
        prepared.expiration,
    )
    .unwrap();
    assert!(
        own.is_ok(),
        "an anchor must fetch its own delegation: {own:?}"
    );

    // Anchor 1 (authenticated for its own anchor) presents anchor 2's key
    // material. Without the scoping check this returned anchor 2's certified
    // hop; now the entry's anchor doesn't match the call's, so it is reported
    // absent — indistinguishable from a delegation that never existed.
    let cross = get_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        registration_key.clone(),
        prepared.user_key.clone(),
        prepared.expiration,
    )
    .unwrap();
    assert!(
        matches!(&cross, Err(message) if message.contains("no such delegation")),
        "one anchor must not fetch another's registration delegation: {cross:?}"
    );

    Ok(())
}

/// The read-only choice and grant lifetime are recovered from the stored entry,
/// not passed by the server, so the server has no argument to alter — a
/// read-only consent yields a queries-only grant with no way for the redeemer
/// to request otherwise. (The happy path above already exercises the read-only
/// case end to end; there is deliberately no "upgrade" path to test, because
/// `mcp_register_v2` takes only the session key.)
///
/// A caller with no registration entry — anyone who did not receive a
/// `prepare`-minted delegation — cannot redeem, even against an anchor that has
/// MCP enabled. This is what keeps a chain minted for one anchor from binding a
/// session for another: the anchor is recovered from the entry keyed by
/// `caller()`, and only the consenting user's `prepare` created that entry.
#[test]
fn mcp_register_v2_rejects_caller_without_entry() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // A caller that never went through `prepare` (so no P_reg entry exists for
    // it), redeeming while the anchor has MCP enabled.
    let server_key = ByteBuf::from("mcp server session key S");
    let no_entry = mcp_register_v2(&env, canister_id, principal_2(), server_key).unwrap();
    assert!(
        matches!(&no_entry, Err(message) if message.contains("not authorized")),
        "a caller with no registration entry must be rejected: {no_entry:?}"
    );

    Ok(())
}

/// The trusted server URL is recorded on the index entry, so a config change
/// between consent and redemption — the user switching the trusted server, or
/// disabling MCP — invalidates an in-flight registration delegation:
/// `mcp_register_v2` finds the stored URL no longer equals the anchor's current
/// trusted URL and rejects.
#[test]
fn mcp_register_v2_rejects_after_config_change() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key,
        Some(false),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);

    // The user switches the trusted server before the delegation is redeemed.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: true,
            url: Some("https://other.example.com/mcp".to_string()),
        },
    )
    .unwrap()
    .unwrap();

    let server_key = ByteBuf::from("mcp server session key S");
    let stale = mcp_register_v2(&env, canister_id, p_reg, server_key.clone()).unwrap();
    assert!(
        matches!(&stale, Err(message) if message.contains("not authorized")),
        "a delegation minted under the old trusted URL must not redeem under the new one: {stale:?}"
    );

    // Disabling MCP outright rejects too — with the same generic error as any
    // other unauthorized case: `mcp_register_v2` is callable by anyone, so a
    // distinct config error would let arbitrary callers probe which anchors
    // have MCP enabled.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    let disabled = mcp_register_v2(&env, canister_id, p_reg, server_key).unwrap();
    assert!(
        matches!(&disabled, Err(message) if message.contains("not authorized")),
        "redemption with MCP disabled must be rejected with the generic error: {disabled:?}"
    );

    Ok(())
}

/// The grant TTL is resolved (defaulted) and clamped to [10 min, 30 days] at
/// `prepare` and *stored*, so a below-minimum request mints a grant that runs
/// exactly the clamp minimum — the redeemer passes no TTL and cannot influence
/// it.
#[test]
fn mcp_registration_ttl_is_clamped_at_prepare() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // The user "consents" (via a direct canister call — the frontend clamps
    // client-side) to a 1-second grant, below the 10-minute minimum. `prepare`
    // resolves and clamps the TTL and stores the effective value.
    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key,
        Some(true),
        Some(1),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);

    // Redemption takes no TTL argument; the grant runs exactly the stored
    // (clamped) lifetime — the clamp minimum, never the 1-second request.
    let server_key = ByteBuf::from("mcp server session key S");
    let registration = mcp_register_v2(&env, canister_id, p_reg, server_key)
        .unwrap()
        .unwrap();
    assert_eq!(registration.expiration, time(&env) + GRANT_MIN_TTL_NS);

    Ok(())
}

/// The entry is retained after redemption (no single-use marker), so within its
/// ~5-minute lifetime the delegation redeems repeatedly. A retry with the same
/// session key re-binds it (idempotent for boundary retries), and a redemption
/// with a different key replaces the anchor's single session — the previous
/// session key stops being authorized, so multi-use never yields concurrent
/// sessions.
#[test]
fn mcp_register_v2_is_multi_use_but_sessions_replace() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key,
        Some(false), // full access
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);

    // First redemption succeeds (full access).
    let first_key = ByteBuf::from("mcp server session key S1");
    let first = mcp_register_v2(&env, canister_id, p_reg, first_key.clone())
        .unwrap()
        .unwrap();
    assert_eq!(first.permissions, Permissions::All);

    // A boundary retry with the SAME key re-binds it — idempotent in effect.
    let retry = mcp_register_v2(&env, canister_id, p_reg, first_key.clone())
        .unwrap()
        .unwrap();
    assert_eq!(retry.permissions, first.permissions);

    // A second redemption with a DIFFERENT key succeeds — and replaces the
    // anchor's single session rather than adding one.
    let second_key = ByteBuf::from("mcp server session key S2");
    mcp_register_v2(&env, canister_id, p_reg, second_key.clone())
        .unwrap()
        .unwrap();
    let replaced = mcp_get_accounts(
        &env,
        canister_id,
        Principal::self_authenticating(&first_key),
        MCP_ORIGIN.to_string(),
    )
    .unwrap();
    assert!(
        matches!(&replaced, Err(AccountDelegationError::Unauthorized(_))),
        "the replaced session key must lose authorization: {replaced:?}"
    );
    let current = mcp_get_accounts(
        &env,
        canister_id,
        Principal::self_authenticating(&second_key),
        MCP_ORIGIN.to_string(),
    )
    .unwrap();
    assert!(
        current.is_ok(),
        "the latest registered session should be authorized: {current:?}"
    );

    Ok(())
}

/// The registration delegation expires after ~5 minutes; past that, the seed's
/// signature is gone from the certified map (so `get` stops returning it) and
/// the index entry authorizes nothing (so `mcp_register_v2` rejects an expired
/// entry). (PocketIC validates ingress delegation expiry the same way the IC
/// does, so an expired chain never reaches the canister in practice; the direct
/// `register_v2` call here exercises the entry's own expiry check.)
#[test]
fn mcp_registration_delegation_expires() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    let registration_key = ByteBuf::from("browser registration key Y");
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key.clone(),
        Some(true),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);

    // Move past the 5-minute registration-delegation lifetime.
    env.advance_time(Duration::from_secs(6 * 60));

    // The index entry has expired: redeeming as P_reg is rejected (the entry is
    // pruned on the expired lookup).
    let redeemed = mcp_register_v2(
        &env,
        canister_id,
        p_reg,
        ByteBuf::from("mcp server session key S"),
    )
    .unwrap();
    assert!(
        matches!(&redeemed, Err(message) if message.contains("not authorized")),
        "redeeming an expired registration entry must be rejected: {redeemed:?}"
    );

    // The certified signature is gone too: minting a fresh delegation prunes
    // the expired one from the signature map, so `get` no longer returns it.
    prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        ByteBuf::from("a later registration key"),
        Some(true),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let expired = get_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        registration_key,
        prepared.user_key.clone(),
        prepared.expiration,
    )
    .unwrap();
    assert!(
        matches!(&expired, Err(message) if message.contains("no such delegation")),
        "an expired registration delegation must be gone: {expired:?}"
    );

    Ok(())
}

/// `prepare` requires a live trusted-server config (enabled *and* a URL set):
/// it records the trusted URL on the entry, and there is nothing to connect
/// without one, so no registration delegation can be minted for an identity
/// that trusts no server. It is also authenticated as the identity, so an
/// unrelated caller cannot mint one for someone else's anchor. (This coupling
/// to the config is what keeps every session config-revocable.)
#[test]
fn mcp_prepare_registration_delegation_requires_trusted_server() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    let prepare = |sender: Principal| {
        prepare_mcp_registration_delegation(
            &env,
            canister_id,
            sender,
            anchor,
            ByteBuf::from("browser registration key Y"),
            Some(true),
            Some(GRANT_TTL_NS),
        )
        .unwrap()
    };

    // No config at all: the disabled, no-server default.
    let none = prepare(principal_1());
    assert!(
        matches!(&none, Err(message) if message.contains("no trusted MCP server")),
        "prepare with no config must be rejected: {none:?}"
    );

    // A disabled config can't even keep a URL — the write itself is rejected.
    assert!(mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: Some(format!("{MCP_ORIGIN}/mcp")),
        },
    )
    .unwrap()
    .is_err());

    // MCP switched off.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    let disabled = prepare(principal_1());
    assert!(
        matches!(&disabled, Err(message) if message.contains("no trusted MCP server")),
        "prepare with MCP disabled must be rejected: {disabled:?}"
    );

    // Enabled, but no trusted URL set.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: true,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    let no_url = prepare(principal_1());
    assert!(
        matches!(&no_url, Err(message) if message.contains("no trusted MCP server")),
        "prepare with no trusted URL must be rejected: {no_url:?}"
    );

    // With a live trusted server, an unrelated caller still cannot prepare for
    // the anchor: prepare is authenticated as the identity.
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    assert!(
        prepare(principal_2()).is_err(),
        "an unrelated caller must not mint a registration delegation for the anchor"
    );

    Ok(())
}

/// An empty registration key is rejected at `prepare`: delegating to an empty
/// `Y` would make the signed message degenerate/predictable (mirrors
/// `mcp::register`'s empty-session-key check).
#[test]
fn mcp_prepare_registration_delegation_rejects_empty_key() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    let result = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        ByteBuf::new(), // empty Y
        Some(true),
        Some(GRANT_TTL_NS),
    )
    .unwrap();
    assert!(
        matches!(&result, Err(message) if message.contains("empty registration key")),
        "an empty registration key must be rejected: {result:?}"
    );

    Ok(())
}

/// A new `prepare` supersedes the anchor's prior in-flight registration, so the
/// registration index holds at most one entry per anchor: the previous `P_reg`
/// entry is evicted and can no longer be redeemed, while the latest one can.
/// This bounds how much a single actor can write to the index (which shares the
/// canister's stable memory with all other data) — an anchor trusts one server
/// and holds one session, so an earlier pending registration is a superseded
/// attempt at the same connection.
#[test]
fn mcp_prepare_registration_delegation_supersedes_previous() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    // Mint three registration delegations for the same anchor in a row. Each
    // gets a distinct `P_reg` (the seed comes from a fresh random nonce), and
    // each `prepare` evicts the previous anchor's entry.
    let mut p_regs = Vec::new();
    for i in 0..3 {
        let prepared = prepare_mcp_registration_delegation(
            &env,
            canister_id,
            principal_1(),
            anchor,
            ByteBuf::from(format!("browser registration key Y {i}")),
            Some(false),
            Some(GRANT_TTL_NS),
        )
        .unwrap()
        .expect("each prepare must succeed (there is no cap/reject path)");
        p_regs.push(Principal::self_authenticating(&prepared.user_key));
    }

    // Only the latest registration is redeemable; the two it superseded were
    // evicted, so redeeming them is rejected (their entry is gone).
    for superseded in &p_regs[..2] {
        let redeemed = mcp_register_v2(
            &env,
            canister_id,
            *superseded,
            ByteBuf::from("mcp server session key S"),
        )
        .unwrap();
        assert!(
            matches!(&redeemed, Err(message) if message.contains("not authorized")),
            "a superseded registration must no longer be redeemable: {redeemed:?}"
        );
    }
    let latest = mcp_register_v2(
        &env,
        canister_id,
        p_regs[2],
        ByteBuf::from("mcp server session key S"),
    )
    .unwrap();
    assert!(
        latest.is_ok(),
        "the latest registration must still be redeemable: {latest:?}"
    );

    Ok(())
}

/// `mcp_set_config` rejects a trusted URL past the length cap. Nothing
/// legitimate needs a multi-KiB URL, and the bound keeps the stored config
/// entry small — the registration index stores only a *hash* of the URL, so
/// this is the only place URL length affects stored size. A normal URL is
/// unaffected.
#[test]
fn mcp_set_config_rejects_overlong_trusted_url() -> Result<(), RejectResponse> {
    // Mirrors `MCP_TRUSTED_URL_MAX_BYTES` in `mcp.rs`.
    const MAX_URL_BYTES: usize = 2048;

    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);

    let overlong = format!("https://mcp.example.com/{}", "a".repeat(MAX_URL_BYTES));
    let rejected = mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: true,
            url: Some(overlong),
        },
    )
    .unwrap();
    assert!(
        matches!(&rejected, Err(message) if message.contains("at most")),
        "an over-long trusted URL must be rejected: {rejected:?}"
    );

    // A normal-length URL is accepted (and the end-to-end connect keeps working:
    // `mcp_register_v2` re-derives and compares the URL hash — see the happy-path
    // test — so hashing the stored URL is transparent to redemption).
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    Ok(())
}

/// The metrics endpoint exposes the number of live (non-expired) MCP session
/// grants. Registering sessions raises the live count; letting the grants
/// expire drops it back to zero — the metric filters by expiry at scrape time,
/// so no pruning call is needed — while the total entry count still reflects
/// the not-yet-removed expired residue.
#[test]
fn mcp_live_session_count_metric() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor_1 = flows::register_anchor(&env, canister_id);
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    trust_mcp_server(&env, canister_id, principal_1(), anchor_1);
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);

    // No sessions registered yet.
    let metrics = get_metrics(&env, canister_id);
    assert_metric(&metrics, "internet_identity_mcp_live_session_count", 0f64);
    assert_metric(&metrics, "internet_identity_mcp_session_count", 0f64);

    // One anchor registers a session -> one live session.
    register_session(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        &ByteBuf::from("session key anchor 1"),
        GRANT_TTL_NS,
    );
    let metrics = get_metrics(&env, canister_id);
    assert_metric(&metrics, "internet_identity_mcp_live_session_count", 1f64);
    assert_metric(&metrics, "internet_identity_mcp_session_count", 1f64);

    // A second anchor registers -> two live sessions.
    register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &ByteBuf::from("session key anchor 2"),
        GRANT_TTL_NS,
    );
    let metrics = get_metrics(&env, canister_id);
    assert_metric(&metrics, "internet_identity_mcp_live_session_count", 2f64);
    assert_metric(&metrics, "internet_identity_mcp_session_count", 2f64);

    // Let both grants expire (GRANT_TTL_NS is one day). The live count filters
    // by expiry at scrape time, so it drops to zero on the next query without
    // any pruning; the total still counts the two expired entries (the grant
    // map has no periodic GC).
    env.advance_time(Duration::from_nanos(GRANT_TTL_NS) + Duration::from_secs(1));
    env.tick();
    let metrics = get_metrics(&env, canister_id);
    assert_metric(&metrics, "internet_identity_mcp_live_session_count", 0f64);
    assert_metric(&metrics, "internet_identity_mcp_session_count", 2f64);

    Ok(())
}

/// `prepare_mcp_registration_delegation` returns the identity's resolved
/// trusted server URL. This lets the connect frontend gate delivery on a
/// *certified* value (prepare is an update call) rather than on an uncertified
/// `mcp_get_config` query a malicious node could forge to redirect the connect
/// to an attacker's origin (II01).
#[test]
fn mcp_prepare_returns_resolved_trusted_url() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);

    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        ByteBuf::from("browser registration key Y (trusted_url test)"),
        Some(false),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();

    assert_eq!(prepared.trusted_url, format!("{MCP_ORIGIN}/mcp"));
    Ok(())
}

/// Security regression (II03): a revoking config write — disabling, or changing
/// the trusted server — must *invalidate* any in-flight registration
/// delegation, not merely suspend it. Disabling and then re-enabling the same
/// trusted server (or changing the trusted URL and changing it back) within the
/// delegation's short TTL must NOT let a server redeem it afterwards. Before the
/// fix, `register_v2` still found the entry and its URL-hash check passed again
/// once the same server was trusted again, so an accidental grant the user
/// "revoked" by toggling the feature came back to life.
#[test]
fn mcp_revoking_config_invalidates_inflight_registration() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let trusted = McpConfig {
        enabled: true,
        url: Some(format!("{MCP_ORIGIN}/mcp")),
    };

    // Mint an in-flight registration delegation (as the connect flow's `prepare`
    // does) and return its `P_reg` — the principal a server would redeem as.
    let prepare = |browser_key: &str| -> Principal {
        let prepared = prepare_mcp_registration_delegation(
            &env,
            canister_id,
            principal_1(),
            anchor,
            ByteBuf::from(browser_key),
            Some(false),
            Some(GRANT_TTL_NS),
        )
        .unwrap()
        .unwrap();
        Principal::self_authenticating(&prepared.user_key)
    };

    // Variant 1: disable, then re-enable the same trusted server.
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let p_reg_toggle = prepare("browser key (disable/re-enable)");
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    mcp_set_config(&env, canister_id, principal_1(), anchor, trusted.clone())
        .unwrap()
        .unwrap();
    let err = mcp_register_v2(
        &env,
        canister_id,
        p_reg_toggle,
        ByteBuf::from("session key after disable/re-enable"),
    )
    .unwrap()
    .unwrap_err();
    assert!(
        err.contains("not authorized"),
        "an in-flight registration must not survive disable/re-enable: {err}"
    );

    // Variant 2: change the trusted URL, then change it back.
    let p_reg_urlswap = prepare("browser key (url change/back)");
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor,
        McpConfig {
            enabled: true,
            url: Some("https://other.example.com/mcp".to_string()),
        },
    )
    .unwrap()
    .unwrap();
    mcp_set_config(&env, canister_id, principal_1(), anchor, trusted.clone())
        .unwrap()
        .unwrap();
    let err = mcp_register_v2(
        &env,
        canister_id,
        p_reg_urlswap,
        ByteBuf::from("session key after url change/back"),
    )
    .unwrap()
    .unwrap_err();
    assert!(
        err.contains("not authorized"),
        "an in-flight registration must not survive a trusted-URL change and change-back: {err}"
    );

    Ok(())
}

/// The invalidation is surgical: a *non-revoking* config write (rewriting the
/// identical, still-enabled config for the same trusted server) leaves an
/// in-flight registration delegation redeemable, so a concurrent connect to the
/// same server is unaffected.
#[test]
fn mcp_nonrevoking_config_write_keeps_inflight_registration() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    let trusted = McpConfig {
        enabled: true,
        url: Some(format!("{MCP_ORIGIN}/mcp")),
    };

    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let prepared = prepare_mcp_registration_delegation(
        &env,
        canister_id,
        principal_1(),
        anchor,
        ByteBuf::from("browser key (non-revoking rewrite)"),
        Some(false),
        Some(GRANT_TTL_NS),
    )
    .unwrap()
    .unwrap();
    let p_reg = Principal::self_authenticating(&prepared.user_key);

    // Rewrite the identical config: same trusted server, still enabled -> not a
    // revoke, so the in-flight registration is carried over and stays redeemable.
    mcp_set_config(&env, canister_id, principal_1(), anchor, trusted)
        .unwrap()
        .unwrap();

    mcp_register_v2(
        &env,
        canister_id,
        p_reg,
        ByteBuf::from("session key (non-revoking rewrite)"),
    )
    .unwrap()
    .expect("a non-revoking config rewrite must keep the in-flight registration redeemable");

    Ok(())
}

/// Look up `session_principals` with `mcp_filter_live_sessions` as `sender`,
/// expecting the call to succeed.
fn filter_live_sessions(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    session_principals: Vec<Principal>,
) -> Vec<McpLiveSession> {
    mcp_filter_live_sessions(
        env,
        canister_id,
        sender,
        McpFilterLiveSessionsRequest { session_principals },
    )
    .unwrap()
    .unwrap()
    .live_sessions
}

/// A live session is reported with its grant's expiration, both for an identity
/// on the deployment's official connector (its default config, which names no
/// server URL) and for one trusting a server of its own. A principal holding no
/// session is left out, the answer follows the request order, and a repeated
/// principal is reported once.
#[test]
fn mcp_filter_live_sessions_reports_live_sessions_with_their_grant_expiry(
) -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_official_mcp(&env);
    // Anchor 1 keeps the official connector it was registered with.
    let anchor_1 = flows::register_anchor(&env, canister_id);
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);
    assert_eq!(
        mcp_get_config(&env, canister_id, principal_1(), anchor_1).unwrap(),
        Some(McpConfig {
            enabled: true,
            url: None,
        })
    );
    let (session_1, expiration_1) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        &ByteBuf::from("session key of anchor 1"),
        GRANT_TTL_NS,
    );
    let (session_2, expiration_2) = register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &ByteBuf::from("session key of anchor 2"),
        GRANT_MIN_TTL_NS,
    );
    let never_registered = Principal::self_authenticating(b"never registered session key");

    let live_sessions = filter_live_sessions(
        &env,
        canister_id,
        Principal::anonymous(),
        vec![session_2, never_registered, session_1, session_2],
    );

    assert_eq!(
        live_sessions,
        vec![
            McpLiveSession {
                session_principal: session_2,
                expiration: expiration_2,
            },
            McpLiveSession {
                session_principal: session_1,
                expiration: expiration_1,
            },
        ]
    );
    Ok(())
}

/// A session stops being live the moment it can no longer call the
/// server-facing methods: when the identity registers a new session in its
/// place, when its grant expires, when the identity disables MCP, and when it
/// switches to another trusted server.
#[test]
fn mcp_filter_live_sessions_leaves_out_ended_sessions() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor_1 = flows::register_anchor(&env, canister_id);
    let anchor_2 = flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    trust_mcp_server(&env, canister_id, principal_1(), anchor_1);
    trust_mcp_server(&env, canister_id, principal_2(), anchor_2);
    let (replaced, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        &ByteBuf::from("replaced session key"),
        GRANT_TTL_NS,
    );
    let (expiring, _) = register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &ByteBuf::from("expiring session key"),
        GRANT_MIN_TTL_NS,
    );
    assert_eq!(
        filter_live_sessions(
            &env,
            canister_id,
            Principal::anonymous(),
            vec![replaced, expiring]
        )
        .len(),
        2
    );

    // Anchor 1 replaces its session; anchor 2's 10-minute grant runs out.
    let (replacement, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        &ByteBuf::from("replacement session key"),
        GRANT_TTL_NS,
    );
    env.advance_time(Duration::from_secs(11 * 60));
    // Queries read the certified time of the last executed round, so tick once
    // for the query below to see the advanced clock.
    env.tick();
    let live_sessions = filter_live_sessions(
        &env,
        canister_id,
        Principal::anonymous(),
        vec![replaced, expiring, replacement],
    );
    assert_eq!(
        live_sessions
            .iter()
            .map(|live_session| live_session.session_principal)
            .collect::<Vec<Principal>>(),
        vec![replacement]
    );

    // Disabling MCP ends anchor 1's session.
    mcp_set_config(
        &env,
        canister_id,
        principal_1(),
        anchor_1,
        McpConfig {
            enabled: false,
            url: None,
        },
    )
    .unwrap()
    .unwrap();
    assert_eq!(
        filter_live_sessions(&env, canister_id, Principal::anonymous(), vec![replacement]),
        vec![]
    );

    // Switching to another trusted server ends anchor 2's fresh session.
    let (switched_away, _) = register_session(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        &ByteBuf::from("session key before the server switch"),
        GRANT_TTL_NS,
    );
    mcp_set_config(
        &env,
        canister_id,
        principal_2(),
        anchor_2,
        McpConfig {
            enabled: true,
            url: Some("https://other-mcp.example.com/mcp".to_string()),
        },
    )
    .unwrap()
    .unwrap();
    assert_eq!(
        filter_live_sessions(
            &env,
            canister_id,
            Principal::anonymous(),
            vec![switched_away]
        ),
        vec![]
    );
    Ok(())
}

/// The method is public: the anonymous principal, the identity itself, a
/// session principal and any other caller all get the same answer, and an
/// update call (the subnet's agreed state) answers the same as the query.
#[test]
fn mcp_filter_live_sessions_answers_every_caller_alike() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (replaced, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("replaced session key"),
        GRANT_TTL_NS,
    );
    let (live, expiration) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("live session key"),
        GRANT_TTL_NS,
    );
    let request = McpFilterLiveSessionsRequest {
        session_principals: vec![replaced, live],
    };
    let expected = Ok(McpFilterLiveSessionsResponse {
        live_sessions: vec![McpLiveSession {
            session_principal: live,
            expiration,
        }],
    });

    for sender in [Principal::anonymous(), principal_1(), live, principal_2()] {
        assert_eq!(
            mcp_filter_live_sessions(&env, canister_id, sender, request.clone())?,
            expected,
            "query as {sender}"
        );
        assert_eq!(
            mcp_filter_live_sessions_replicated(&env, canister_id, sender, request.clone())?,
            expected,
            "update call as {sender}"
        );
    }
    Ok(())
}

/// One call looks up at most 1000 session principals; a longer request is
/// refused as a whole, naming the limit.
#[test]
fn mcp_filter_live_sessions_looks_up_at_most_1000_principals() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_with_mcp(&env);
    let anchor = flows::register_anchor(&env, canister_id);
    trust_mcp_server(&env, canister_id, principal_1(), anchor);
    let (live, _) = register_session(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &ByteBuf::from("live session key"),
        GRANT_TTL_NS,
    );
    let session_principals = |count: u64| -> Vec<Principal> {
        let mut principals: Vec<Principal> = (1..count)
            .map(|index| Principal::self_authenticating(index.to_be_bytes()))
            .collect();
        principals.push(live);
        principals
    };

    let at_limit = filter_live_sessions(
        &env,
        canister_id,
        Principal::anonymous(),
        session_principals(1000),
    );
    assert_eq!(
        at_limit
            .iter()
            .map(|live_session| live_session.session_principal)
            .collect::<Vec<Principal>>(),
        vec![live]
    );

    let over_limit = mcp_filter_live_sessions(
        &env,
        canister_id,
        Principal::anonymous(),
        McpFilterLiveSessionsRequest {
            session_principals: session_principals(1001),
        },
    )?;
    assert_eq!(
        over_limit,
        Err(McpFilterLiveSessionsError::TooManySessions { limit: 1000 })
    );
    Ok(())
}
