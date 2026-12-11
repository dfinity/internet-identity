use crate::v2_api::authn_method_test_helpers::{
    create_identity_with_authn_method, create_identity_with_authn_methods,
    sample_webauthn_authn_method,
};
use candid::Principal;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{env, install_ii_with_archive};
use ic_cdk::api::management_canister::main::CanisterId;
use internet_identity_interface::internet_identity::types::{
    AuthnMethodConfirmationError, AuthnMethodData, AuthnMethodRegisterError,
    AuthnMethodRegistration, AuthnMethodRegistrationModeExitError, IdentityNumber,
};
use pocket_ic::PocketIc;
use pocket_ic::RejectResponse;
use std::array;
use std::time::Duration;

#[test]
fn should_register_authn_method_through_session() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let existing_authn_method = sample_webauthn_authn_method(0);
    let new_authn_method = sample_webauthn_authn_method(1);
    let session = sample_webauthn_authn_method(2);
    let identity_number =
        create_identity_with_authn_method(&env, canister_id, &existing_authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Enter registration mode
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        existing_authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");

    // Register session
    let add_response = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_session_register failed");

    // Assert that correct session has been tentatively registered
    let registered_identity_info = api_v2::identity_info(
        &env,
        canister_id,
        existing_authn_method.principal(),
        identity_number,
    )?
    .expect("identity_info failed");
    assert_eq!(
        registered_identity_info.authn_method_registration,
        Some(AuthnMethodRegistration {
            expiration: add_response.expiration,
            session: Some(session.principal()),
            authn_method: None,
        })
    );

    // Confirm session
    api_v2::authn_method_confirm(
        &env,
        canister_id,
        existing_authn_method.principal(),
        identity_number,
        &add_response.confirmation_code,
    )?
    .expect("authn_method_confirm failed");

    // Assert that correct session has been tentatively confirmed
    let confirmed_identity_info = api_v2::identity_info(
        &env,
        canister_id,
        existing_authn_method.principal(),
        identity_number,
    )?
    .expect("identity_info failed");
    assert_eq!(
        confirmed_identity_info.authn_method_registration,
        Some(AuthnMethodRegistration {
            expiration: add_response.expiration,
            session: Some(session.principal()),
            authn_method: None,
        })
    );

    // Exit registration mode with authn method
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(new_authn_method.clone()),
    )?
    .expect("authn_method_registration_mode_exit failed");

    // Assert that we can authenticate with new authn method
    let updated_identity_info = api_v2::identity_info(
        &env,
        canister_id,
        new_authn_method.principal(),
        identity_number,
    )?
    .expect("Unable to authenticate with new authn method");

    // Assert new authn method is listed
    assert!(updated_identity_info
        .authn_methods
        .into_iter()
        .map(|data| data.authn_method)
        .collect::<Vec<_>>()
        .contains(&new_authn_method.authn_method));

    // Assert registration mode is closed
    assert_eq!(updated_identity_info.authn_method_registration, None);

    Ok(())
}

#[test]
fn should_confirm_session_after_failed_attempt() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Enter registration mode
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");

    // Register session
    let add_response = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_session_register failed");

    // Confirm session with wrong code
    let result = api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        "wrong code",
    )?;
    assert!(matches!(
        result,
        Err(AuthnMethodConfirmationError::WrongCode { retries_left: 2 })
    ));

    // Assert we can confirm session with correct code afterward
    api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        &add_response.confirmation_code,
    )?
    .expect("authn_method_confirm failed");

    Ok(())
}

#[test]
fn should_reject_session_if_not_in_registration_mode() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Assert registration mode is off initially and thus registrations are rejected
    let result = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?;
    assert!(matches!(
        result,
        Err(AuthnMethodRegisterError::RegistrationModeOff)
    ));

    // Enter and exit registration mode
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        None,
    )?
    .expect("authn_method_registration_mode_exit failed");

    // Assert registrations are rejected after exiting registration mode
    let result = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?;
    assert!(matches!(
        result,
        Err(AuthnMethodRegisterError::RegistrationModeOff)
    ));

    Ok(())
}

#[test]
fn should_reject_session_if_registration_mode_is_expired() -> Result<(), RejectResponse> {
    const REGISTRATION_MODE_EXPIRATION: Duration = Duration::from_secs(900);
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Enter registration mode and let it expire
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");
    env.advance_time(REGISTRATION_MODE_EXPIRATION + Duration::from_secs(1));

    // Assert registrations are rejected after registration mode has expired
    let result = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?;
    assert!(matches!(
        result,
        Err(AuthnMethodRegisterError::RegistrationModeOff)
    ));

    Ok(())
}

#[test]
fn should_reject_confirmation_with_wrong_code() -> Result<(), RejectResponse> {
    const MAX_RETRIES: u8 = 3;
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Enter registration mode and register session
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");
    api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_session_register failed");

    // Assert multiple wrong code attempts are all rejected
    for expected_retries in (0..MAX_RETRIES).rev() {
        assert!(matches!(
            api_v2::authn_method_confirm(
                &env,
                canister_id,
                authn_method.principal(),
                identity_number,
                "invalid code"
            )?,
            Err(AuthnMethodConfirmationError::WrongCode {
                retries_left
            }) if retries_left == expected_retries
        ));
    }

    // Assert that registration mode is off after too many attempts
    assert!(matches!(
        api_v2::authn_method_confirm(
            &env,
            canister_id,
            authn_method.principal(),
            identity_number,
            "invalid code"
        )?,
        Err(AuthnMethodConfirmationError::RegistrationModeOff)
    ));

    Ok(())
}

#[test]
fn should_return_no_registrations_after_registration_mode_exit() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    // Enter registration mode
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");

    // Register a tentative session
    api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_session_register failed");

    // Exit registration mode without confirming
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        None,
    )?
    .expect("authn_method_registration_mode_exit failed");

    // Assert registration mode is off
    let identity_info =
        api_v2::identity_info(&env, canister_id, authn_method.principal(), identity_number)?
            .expect("identity_info failed");
    assert_eq!(identity_info.authn_method_registration, None);

    Ok(())
}

#[test]
fn should_register_authn_methods_in_parallel() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [authn_method1, authn_method2, session1, session2, new_authn_method1, new_authn_method2] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number1 = create_identity_with_authn_method(&env, canister_id, &authn_method1);
    let identity_number2 = create_identity_with_authn_method(&env, canister_id, &authn_method2);
    let [registration_mode_id1, registration_mode_id2] = ["abc12".to_string(), "def34".to_string()];

    // Enter registration mode for both identities
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 1");
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 2");

    // Register and then confirm tentative session for identity 1
    let add_response1 = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_session_register failed for identity 1");
    api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        &add_response1.confirmation_code,
    )?
    .expect("authn_method_confirm failed for identity 1");

    // Register and then confirm tentative session for identity 2
    let add_response2 = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_session_register failed for identity 2");
    api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        &add_response2.confirmation_code,
    )?
    .expect("authn_method_confirm failed for identity 2");

    // Exit registration mode with authn method for identity 1 and then identity 2
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        session1.principal(),
        identity_number1,
        Some(new_authn_method1.clone()),
    )?
    .expect("authn_method_registration_mode_exit failed for identity 1");
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        session2.principal(),
        identity_number2,
        Some(new_authn_method2.clone()),
    )?
    .expect("authn_method_registration_mode_exit failed for identity 2");

    // Assert that we can authenticate with new authn methods
    let updated_identity_info1 = api_v2::identity_info(
        &env,
        canister_id,
        new_authn_method1.principal(),
        identity_number1,
    )?
    .expect("Unable to authenticate with new authn method on identity 1");
    let updated_identity_info2 = api_v2::identity_info(
        &env,
        canister_id,
        new_authn_method2.principal(),
        identity_number2,
    )?
    .expect("Unable to authenticate with new authn method on identity 2");

    // Assert new authn methods are listed
    assert!(updated_identity_info1
        .authn_methods
        .into_iter()
        .map(|data| data.authn_method)
        .collect::<Vec<_>>()
        .contains(&new_authn_method1.authn_method));
    assert!(updated_identity_info2
        .authn_methods
        .into_iter()
        .map(|data| data.authn_method)
        .collect::<Vec<_>>()
        .contains(&new_authn_method2.authn_method));

    assert_eq!(updated_identity_info1.authn_method_registration, None);
    assert_eq!(updated_identity_info2.authn_method_registration, None);

    Ok(())
}

#[test]
fn should_reject_code_from_another_registration() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [authn_method1, authn_method2, session1, session2] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number1 = create_identity_with_authn_method(&env, canister_id, &authn_method1);
    let identity_number2 = create_identity_with_authn_method(&env, canister_id, &authn_method2);
    let [registration_mode_id1, registration_mode_id2] = ["abc12".to_string(), "def34".to_string()];

    // Enter registration mode for both identities
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 1");
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 2");

    // Register tentative sessions for identity 1 and 2
    let add_response1 = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_session_register failed for identity 1");
    let add_response2 = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_session_register failed for identity 2");

    // Confirmation code from identity 1 with identity 2 and vice versa should be rejected
    let result1 = api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        &add_response2.confirmation_code,
    )?;
    let result2 = api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        &add_response1.confirmation_code,
    )?;
    assert_eq!(
        result1,
        Err(AuthnMethodConfirmationError::WrongCode { retries_left: 2 })
    );
    assert_eq!(
        result2,
        Err(AuthnMethodConfirmationError::WrongCode { retries_left: 2 })
    );

    Ok(())
}

#[test]
fn should_exit_registrations_separately() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [authn_method1, authn_method2, session1, session2] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number1 = create_identity_with_authn_method(&env, canister_id, &authn_method1);
    let identity_number2 = create_identity_with_authn_method(&env, canister_id, &authn_method2);
    let [registration_mode_id1, registration_mode_id2] = ["abc12".to_string(), "def34".to_string()];

    // Enter registration mode for both identities
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 1");
    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed for identity 2");

    // Register tentative sessions for identity 1 and 2
    let add_response1 = api_v2::authn_method_session_register(
        &env,
        canister_id,
        session1.principal(),
        identity_number1,
        Some(registration_mode_id1.clone()),
    )?
    .expect("authn_method_session_register failed for identity 1");
    api_v2::authn_method_session_register(
        &env,
        canister_id,
        session2.principal(),
        identity_number2,
        Some(registration_mode_id2.clone()),
    )?
    .expect("authn_method_session_register failed for identity 2");

    // Exit registration mode on identity 2 and verify we can still confirm session on identity 1
    api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
        None,
    )?
    .expect("authn_method_registration_mode_exit failed for identity 2");
    api_v2::authn_method_confirm(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
        &add_response1.confirmation_code,
    )?
    .expect("authn_method_confirm failed for identity 1");

    // Assert that registration mode is still open for identity 1 and closed for identity 2
    let updated_identity_info1 = api_v2::identity_info(
        &env,
        canister_id,
        authn_method1.principal(),
        identity_number1,
    )?
    .expect("identity_info failed for identity 1");
    let updated_identity_info2 = api_v2::identity_info(
        &env,
        canister_id,
        authn_method2.principal(),
        identity_number2,
    )?
    .expect("identity_info failed for identity 2");
    assert_eq!(
        updated_identity_info1.authn_method_registration,
        Some(AuthnMethodRegistration {
            expiration: add_response1.expiration,
            session: Some(session1.principal()),
            authn_method: None,
        })
    );
    assert_eq!(updated_identity_info2.authn_method_registration, None);

    Ok(())
}

#[test]
fn should_require_the_registration_id_to_register_a_session() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let authn_method = sample_webauthn_authn_method(0);
    let session = sample_webauthn_authn_method(1);
    let identity_number = create_identity_with_authn_method(&env, canister_id, &authn_method);
    let registration_mode_id = "0fZr4".to_string();

    api_v2::authn_method_registration_mode_enter(
        &env,
        canister_id,
        authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");

    for other_registration_id in [None, Some("abc12".to_string()), Some("bad".to_string())] {
        let result = api_v2::authn_method_session_register(
            &env,
            canister_id,
            session.principal(),
            identity_number,
            other_registration_id,
        )?;
        assert_eq!(result, Err(AuthnMethodRegisterError::RegistrationModeOff));
    }

    // The registration is still waiting for a session
    let identity_info =
        api_v2::identity_info(&env, canister_id, authn_method.principal(), identity_number)?
            .expect("identity_info failed");
    assert!(matches!(
        identity_info.authn_method_registration,
        Some(AuthnMethodRegistration {
            session: None,
            authn_method: None,
            ..
        })
    ));

    api_v2::authn_method_session_register(
        &env,
        canister_id,
        session.principal(),
        identity_number,
        Some(registration_mode_id),
    )?
    .expect("authn_method_session_register failed");

    Ok(())
}

/// Enters registration mode as `confirming_authn_method`, registers `session` with the
/// registration id and confirms it, so `session` may add an authn method on exit.
fn confirm_session(
    env: &PocketIc,
    canister_id: CanisterId,
    identity_number: IdentityNumber,
    confirming_authn_method: &AuthnMethodData,
    session: Principal,
) -> Result<(), RejectResponse> {
    let registration_mode_id = "0fZr4".to_string();
    api_v2::authn_method_registration_mode_enter(
        env,
        canister_id,
        confirming_authn_method.principal(),
        identity_number,
        Some(registration_mode_id.clone()),
    )?
    .expect("authn_method_registration_mode_enter failed");
    let add_response = api_v2::authn_method_session_register(
        env,
        canister_id,
        session,
        identity_number,
        Some(registration_mode_id),
    )?
    .expect("authn_method_session_register failed");
    api_v2::authn_method_confirm(
        env,
        canister_id,
        confirming_authn_method.principal(),
        identity_number,
        &add_response.confirmation_code,
    )?
    .expect("authn_method_confirm failed");
    Ok(())
}

/// Asserts that `session` can no longer add `new_authn_method` to `identity_number`, that the
/// identity has no registration and no `new_authn_method`, and that `remaining_authn_method` can
/// enter registration mode again with the registration id `confirm_session` used.
fn assert_session_cannot_add_authn_method(
    env: &PocketIc,
    canister_id: CanisterId,
    identity_number: IdentityNumber,
    remaining_authn_method: &AuthnMethodData,
    session: Principal,
    new_authn_method: &AuthnMethodData,
) -> Result<(), RejectResponse> {
    let result = api_v2::authn_method_registration_mode_exit(
        env,
        canister_id,
        session,
        identity_number,
        Some(new_authn_method.clone()),
    )?;
    assert_eq!(
        result,
        Err(AuthnMethodRegistrationModeExitError::Unauthorized(session))
    );

    let identity_info = api_v2::identity_info(
        env,
        canister_id,
        remaining_authn_method.principal(),
        identity_number,
    )?
    .expect("identity_info failed");
    assert_eq!(identity_info.authn_method_registration, None);
    assert!(!identity_info
        .authn_methods
        .into_iter()
        .any(|data| data.authn_method == new_authn_method.authn_method));

    api_v2::authn_method_registration_mode_enter(
        env,
        canister_id,
        remaining_authn_method.principal(),
        identity_number,
        Some("0fZr4".to_string()),
    )?
    .expect("the registration id should be free again");
    Ok(())
}

#[test]
fn should_end_registration_mode_when_an_authn_method_is_removed() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [confirming_authn_method, remaining_authn_method, session, new_authn_method] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number = create_identity_with_authn_methods(
        &env,
        canister_id,
        &[
            confirming_authn_method.clone(),
            remaining_authn_method.clone(),
        ],
    );
    confirm_session(
        &env,
        canister_id,
        identity_number,
        &confirming_authn_method,
        session.principal(),
    )?;

    api_v2::authn_method_remove(
        &env,
        canister_id,
        remaining_authn_method.principal(),
        identity_number,
        &confirming_authn_method.public_key(),
    )?
    .expect("authn_method_remove failed");

    assert_session_cannot_add_authn_method(
        &env,
        canister_id,
        identity_number,
        &remaining_authn_method,
        session.principal(),
        &new_authn_method,
    )
}

#[test]
fn should_end_registration_mode_when_an_authn_method_is_replaced() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [confirming_authn_method, remaining_authn_method, session, new_authn_method, replacement_authn_method] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number = create_identity_with_authn_methods(
        &env,
        canister_id,
        &[
            confirming_authn_method.clone(),
            remaining_authn_method.clone(),
        ],
    );
    confirm_session(
        &env,
        canister_id,
        identity_number,
        &confirming_authn_method,
        session.principal(),
    )?;

    api_v2::authn_method_replace(
        &env,
        canister_id,
        remaining_authn_method.principal(),
        identity_number,
        &confirming_authn_method.public_key(),
        &replacement_authn_method,
    )?
    .expect("authn_method_replace failed");

    assert_session_cannot_add_authn_method(
        &env,
        canister_id,
        identity_number,
        &remaining_authn_method,
        session.principal(),
        &new_authn_method,
    )
}

#[test]
fn should_refuse_an_authn_method_from_an_authorized_session_after_registration_mode_ended(
) -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let [confirming_authn_method, remaining_authn_method, new_authn_method] =
        array::from_fn(|i| sample_webauthn_authn_method(i.try_into().unwrap()));
    let identity_number = create_identity_with_authn_methods(
        &env,
        canister_id,
        &[
            confirming_authn_method.clone(),
            remaining_authn_method.clone(),
        ],
    );
    // The session is also an authn method of the identity, so it stays authorized on its own.
    let session = remaining_authn_method.principal();
    confirm_session(
        &env,
        canister_id,
        identity_number,
        &confirming_authn_method,
        session,
    )?;

    api_v2::authn_method_remove(
        &env,
        canister_id,
        remaining_authn_method.principal(),
        identity_number,
        &confirming_authn_method.public_key(),
    )?
    .expect("authn_method_remove failed");

    let result = api_v2::authn_method_registration_mode_exit(
        &env,
        canister_id,
        session,
        identity_number,
        Some(new_authn_method.clone()),
    )?;
    assert_eq!(
        result,
        Err(AuthnMethodRegistrationModeExitError::RegistrationModeOff)
    );

    let identity_info = api_v2::identity_info(&env, canister_id, session, identity_number)?
        .expect("identity_info failed");
    assert!(!identity_info
        .authn_methods
        .into_iter()
        .any(|data| data.authn_method == new_authn_method.authn_method));
    Ok(())
}
