//! Tests that `get_identity_info` returns the correct information.

use crate::v2_api::authn_method_test_helpers::{
    assert_eq_ignoring_last_authentication_multiple, create_identity_with_authn_method,
    create_identity_with_authn_methods, sample_authn_methods,
};
use candid::Principal;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{env, install_ii_with_archive, time};
use internet_identity_interface::internet_identity::types::{
    AuthnMethodData, DeviceData, DeviceWithUsage, IdentityInfoError, MetadataEntry,
};
use pocket_ic::RejectResponse;
use serde_bytes::ByteBuf;
use std::collections::HashMap;
use std::time::Duration;

#[test]
fn should_get_identity_info() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_methods = sample_authn_methods();
    let identity_number = create_identity_with_authn_methods(&env, canister_id, &authn_methods);

    let identity_info = api_v2::identity_info(
        &env,
        canister_id,
        authn_methods[0].principal(),
        identity_number,
    )?
    .expect("identity info failed");

    assert_eq_ignoring_last_authentication_multiple(&identity_info.authn_methods, &authn_methods);
    assert_eq!(identity_info.authn_method_registration, None);

    // check that the last authentication timestamp is set correctly
    assert_eq!(
        identity_info.authn_methods[0].last_authentication,
        Some(time(&env))
    );
    assert_eq!(identity_info.authn_methods[1].last_authentication, None);

    // Millis match. Nanos is too much precision for the test.
    assert_eq!(
        identity_info.created_at.map(|t| t / 1_000_000),
        Some(env.get_time().as_nanos_since_unix_epoch() / 1_000_000)
    );

    Ok(())
}

#[test]
fn should_require_authentication_for_identity_info() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_methods = sample_authn_methods();
    let identity_number = create_identity_with_authn_methods(&env, canister_id, &authn_methods);

    let result = api_v2::identity_info(&env, canister_id, Principal::anonymous(), identity_number)?;
    assert!(matches!(result, Err(IdentityInfoError::Unauthorized(_))));
    Ok(())
}

#[test]
fn should_provide_authn_registration() -> Result<(), RejectResponse> {
    const AUTHN_METHOD_REGISTRATION_TIMEOUT: u64 = Duration::from_secs(900).as_nanos() as u64; // 15 minutes
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method1 = sample_authn_methods().remove(0);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method1);
    let device2 = DeviceData {
        pubkey: ByteBuf::from([55; 32]),
        metadata: Some(HashMap::from([(
            "recovery_metadata_1".to_string(),
            MetadataEntry::String("recovery data 1".to_string()),
        )])),
        ..DeviceData::from(DeviceWithUsage::try_from(authn_method1.clone()).unwrap())
    };

    let registration_mode_id = "0fZr4".to_string();
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");
    api_v2::authn_method_register(
        &env,
        canister_id,
        identity_number,
        &AuthnMethodData::from(device2.clone()),
        Some(registration_mode_id),
    )?
    .expect("authn_method_register failed");

    let identity_info = api_v2::identity_info(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number,
    )?
    .expect("identity info failed");

    let authn_method_registration = identity_info
        .authn_method_registration
        .expect("no authn method registration");
    assert_eq!(
        authn_method_registration.authn_method,
        Some(AuthnMethodData::from(device2))
    );
    assert!(
        authn_method_registration
            .expiration
            .abs_diff(time(&env) + AUTHN_METHOD_REGISTRATION_TIMEOUT)
            < Duration::from_secs(1).as_nanos() as u64,
        "Expiration deviates from expected timestamp by more than one second"
    );
    Ok(())
}
