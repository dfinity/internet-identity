use crate::v2_api::authn_method_test_helpers::{
    assert_eq_ignoring_timestamps, create_identity_with_authn_method, sample_recovery_authn_method,
    sample_webauthn_authn_method,
};
use candid::Principal;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{
    env, expect_user_error_with_message, install_ii_with_archive, time,
};
use internet_identity_interface::internet_identity::types::{AuthnMethodData, MetadataEntryV2};
use pocket_ic::ErrorCode::CanisterCalledTrap;
use pocket_ic::RejectResponse;
use regex::Regex;
use serde_bytes::ByteBuf;
use std::time::Duration;

#[test]
fn should_add_authn_method() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method_1 = sample_webauthn_authn_method(1);
    let principal = authn_method_1.principal();
    let authn_method_2 = sample_webauthn_authn_method(2);

    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method_1);

    api_v2::authn_method_add(
        &env,
        canister_id,
        principal,
        identity_number,
        &authn_method_2,
    )?
    .expect("authn method add failed");

    let identity_info = api_v2::identity_info(&env, canister_id, principal, identity_number)?
        .expect("identity info failed");

    assert_eq_ignoring_timestamps(&identity_info.authn_methods[1], &authn_method_2);
    Ok(())
}

#[test]
fn should_require_authentication_to_add_authn_method() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);

    let result = api_v2::authn_method_add(
        &env,
        canister_id,
        Principal::anonymous(),
        identity_number,
        &authn_method,
    );

    expect_user_error_with_message(
        result,
        CanisterCalledTrap,
        Regex::new("[a-z\\d-]+ could not be authenticated.").unwrap(),
    );
    Ok(())
}

#[test]
fn should_report_error_on_failed_conversion() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method_1 = sample_webauthn_authn_method(1);
    let principal = authn_method_1.principal();
    let mut authn_method_2 = sample_webauthn_authn_method(2);
    authn_method_2.metadata.insert(
        "usage".to_string(),
        MetadataEntryV2::Bytes(ByteBuf::from("invalid")),
    );

    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method_1);

    let error = api_v2::authn_method_add(
        &env,
        canister_id,
        principal,
        identity_number,
        &authn_method_2,
    )
    .unwrap_err();
    assert!(error
        .to_string()
        .contains("failed to add device: Metadata key 'usage' is reserved and cannot be used."));
    Ok(())
}

#[test]
fn should_record_when_a_passkey_was_added() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method_1 = sample_webauthn_authn_method(1);
    let principal = authn_method_1.principal();
    let registration_started_at_ns = time(&env);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method_1);
    let registration_finished_at_ns = time(&env);
    let registered_at_ns = api_v2::identity_info(&env, canister_id, principal, identity_number)?
        .expect("identity info failed")
        .authn_methods[0]
        .created_at
        .expect("registered passkey has no created_at");
    assert!((registration_started_at_ns..=registration_finished_at_ns).contains(&registered_at_ns));

    env.advance_time(Duration::from_secs(3600));
    let added_at_ns = time(&env);
    api_v2::authn_method_add(
        &env,
        canister_id,
        principal,
        identity_number,
        &sample_webauthn_authn_method(2),
    )?
    .expect("authn method add failed");

    let identity_info = api_v2::identity_info(&env, canister_id, principal, identity_number)?
        .expect("identity info failed");
    assert_eq!(
        identity_info.authn_methods[0].created_at,
        Some(registered_at_ns)
    );
    assert_eq!(identity_info.authn_methods[1].created_at, Some(added_at_ns));
    Ok(())
}

#[test]
fn should_record_when_a_recovery_phrase_was_added() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(1);
    let principal = authn_method.principal();
    let recovery_phrase = sample_recovery_authn_method(2);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);

    env.advance_time(Duration::from_secs(3600));
    let added_at_ns = time(&env);
    api_v2::authn_method_add(
        &env,
        canister_id,
        principal,
        identity_number,
        &recovery_phrase,
    )?
    .expect("authn method add failed");

    let identity_info = api_v2::identity_info(&env, canister_id, principal, identity_number)?
        .expect("identity info failed");
    let stored_recovery_phrase = identity_info
        .authn_methods
        .iter()
        .find(|method| method.public_key() == recovery_phrase.public_key())
        .expect("recovery phrase not found");
    assert_eq!(stored_recovery_phrase.created_at, Some(added_at_ns));
    Ok(())
}

#[test]
fn should_ignore_a_caller_sent_created_at() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method_1 = sample_webauthn_authn_method(1);
    let principal = authn_method_1.principal();
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method_1);
    let caller_sent_created_at_ns = 1;
    let authn_method_2 = AuthnMethodData {
        created_at: Some(caller_sent_created_at_ns),
        ..sample_webauthn_authn_method(2)
    };

    env.advance_time(Duration::from_secs(3600));
    let added_at_ns = time(&env);
    api_v2::authn_method_add(
        &env,
        canister_id,
        principal,
        identity_number,
        &authn_method_2,
    )?
    .expect("authn method add failed");

    let identity_info = api_v2::identity_info(&env, canister_id, principal, identity_number)?
        .expect("identity info failed");
    assert_eq!(identity_info.authn_methods[1].created_at, Some(added_at_ns));
    Ok(())
}
