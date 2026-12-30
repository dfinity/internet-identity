//! Tests related to the last_usage_timestamp.

use canister_tests::api::internet_identity as api;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::flows;
use canister_tests::framework::*;
use internet_identity_interface::internet_identity::types::*;
use pocket_ic::RejectResponse;
use serde_bytes::ByteBuf;
use std::time::Duration;

/// Tests that get_anchor_info updates the last usage on the added device.
#[test]
fn should_set_last_usage_on_get_anchor_info() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    env.advance_time(Duration::from_secs(1));

    let anchor_info = api::get_anchor_info(&env, canister_id, principal_1(), user_number)?;
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, time(&env));
    Ok(())
}

/// Tests that add only updates last usage on the device used to authenticate the call (not the newly added one).
#[test]
fn should_set_last_usage_on_add() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &recovery_device_data_1(),
    )?;

    env.advance_time(Duration::from_secs(1));

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    let expected_timestamp = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the recovery device to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_recovery_1(), user_number)?;

    assert!(anchor_info
        .devices
        .contains(&DeviceWithUsage::from(device_data_2()))); // without last usage timestamp

    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}

/// Tests that remove updates last usage on the device used to authenticate the call.
#[test]
fn should_set_last_usage_on_remove() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &recovery_device_data_1(),
    )?;
    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    env.advance_time(Duration::from_secs(1));

    api::remove(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2().pubkey,
    )?;

    let expected_timestamp = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the recovery device to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_recovery_1(), user_number)?;

    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}

/// Tests that update only updates last usage on the device used to authenticate the call (not the updated one).
#[test]
fn should_set_last_usage_on_update() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &recovery_device_data_1(),
    )?;
    let mut device_to_be_updated = device_data_2();
    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_to_be_updated,
    )?;

    env.advance_time(Duration::from_secs(1));

    // use the device_to_be_updated to create a last usage timestamp
    api::get_anchor_info(&env, canister_id, principal_2(), user_number)?;

    let expected_timestamp_1 = time(&env);
    env.advance_time(Duration::from_secs(1));

    device_to_be_updated.alias = "changed value".to_string();

    // this update is should keep the last usage timestamp of device_to_be_updated and update
    // the last usage of device_1
    api::update(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_to_be_updated.pubkey,
        &device_to_be_updated,
    )?;

    let expected_timestamp_2 = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the recovery device to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_recovery_1(), user_number)?;

    assert!(anchor_info
        .devices
        .clone()
        .into_iter()
        .map(DeviceData::from)
        .any(|d| d == device_to_be_updated));

    assert_device_last_used(&anchor_info, &device_data_2().pubkey, expected_timestamp_1);
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp_2);

    Ok(())
}

/// Tests that replace only updates last usage on the device used to authenticate the call (not the replacement device).
#[test]
fn should_set_last_usage_on_replace() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &recovery_device_data_1(),
    )?;
    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    env.advance_time(Duration::from_secs(1));

    api::replace(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2().pubkey,
        &large_size_device(),
    )?;

    let expected_timestamp = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the recovery device to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_recovery_1(), user_number)?;

    assert!(anchor_info
        .devices
        .contains(&DeviceWithUsage::from(large_size_device()))); // without last usage timestamp

    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}

/// Tests that prepare_delegation updates the last usage timestamp.
#[test]
fn should_set_last_usage_on_prepare_delegation() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    // initialize the salt otherwise prepare_delegation will take two execution rounds
    // throwing off the expected timestamp
    let user_number = flows::register_anchor(&env, canister_id);
    let pub_session_key = ByteBuf::from("session public key");

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    env.advance_time(Duration::from_secs(1));

    api::prepare_delegation(
        &env,
        canister_id,
        principal_1(),
        user_number,
        "https://some-dapp.com",
        &pub_session_key,
        None,
    )?;

    let expected_timestamp = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the device2 to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_2(), user_number)?;
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}

/// Tests that calls related to tentative device registration update the last usage timestamp.
#[test]
fn should_update_last_usage_on_tentative_device_registration() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    env.advance_time(Duration::from_secs(1));

    let registration_mode_id = "0fZr4".to_string();
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        principal_1(),
        user_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");

    let expected_timestamp = time(&env);
    env.advance_time(Duration::from_secs(1));

    // use the device2 to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_2(), user_number)?;
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    let AuthnMethodConfirmationCode {
        confirmation_code, ..
    } = api_v2::authn_method_register(
        &env,
        canister_id,
        user_number,
        &AuthnMethodData::from(recovery_device_data_1()),
        Some(registration_mode_id),
    )?
    .expect("authn_method_register failed");

    env.advance_time(Duration::from_secs(1));

    api_v2::authn_method_confirm(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &confirmation_code,
    )?
    .expect("authn_method_confirm failed");
    let expected_timestamp = time(&env);

    // use the device2 to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_2(), user_number)?;
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}

/// Tests that authn_method_registration_mode_exit updates the last usage timestamp.
#[test]
fn should_update_last_usage_on_authn_method_registration_mode_exit() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let user_number = flows::register_anchor(&env, canister_id);

    api::add(
        &env,
        canister_id,
        principal_1(),
        user_number,
        &device_data_2(),
    )?;

    env.advance_time(Duration::from_secs(1));

    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        principal_1(),
        user_number,
        None,
    )?
    .expect("authn_method_registration_mode_exit failed");

    let expected_timestamp = time(&env);
    // use the device2 to get the info, otherwise getting the info will update the timestamp we want to verify
    let anchor_info = api::get_anchor_info(&env, canister_id, principal_2(), user_number)?;
    assert_device_last_used(&anchor_info, &device_data_1().pubkey, expected_timestamp);

    Ok(())
}
