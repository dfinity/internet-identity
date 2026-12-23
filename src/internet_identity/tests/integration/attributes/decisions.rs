//! Tests that II remembers what the user shared and declined per account at an app, and
//! reports it as `AttributeMetadata` when listing attributes.

use super::{setup_icrc3_test_env, setup_icrc3_test_env_with_fake_openid, GOOGLE_EMAIL_VALUE};
use crate::email_recovery::TEST_DOMAIN;
use crate::verified_emails::run_verified_doh_flow;
use candid::Principal;
use canister_tests::api::internet_identity as api;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{principal_2, upgrade_ii_canister_with_arg, II_WASM};
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeMetadata, AttributeSpec, ListAvailableAttributesError, ListAvailableAttributesRequest,
    PrepareIcrc3AttributeError, PrepareIcrc3AttributeRequest, PreviousAttributeChoice,
};
use internet_identity_interface::internet_identity::types::email_challenge::EmailChallengeStatus;
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, DohConfig, InternetIdentityInit,
};
use pocket_ic::PocketIc;
use pretty_assertions::assert_eq;
use std::time::Duration;

const ORIGIN: &str = "https://some-dapp.com";
const OTHER_ORIGIN: &str = "https://other-dapp.com";
const GOOGLE_EMAIL: &str = "openid:https://accounts.google.com:email";
const GOOGLE_NAME: &str = "openid:https://accounts.google.com:name";
/// An address on the domain whose DNS records the verification flow mocks.
const WORK_EMAIL: &str = "bob.work@test.example.com";

/// The Google email row's metadata once `email` was shared with its value.
fn shared_unscoped() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previous_choice: None,
        previous_choice_unscoped: Some(PreviousAttributeChoice::Shared),
    })
}

/// The Google name row's metadata once its key was declined.
fn declined() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previous_choice: Some(PreviousAttributeChoice::Declined),
        previous_choice_unscoped: None,
    })
}

/// Shares the Google email unscoped, as an app asking for `email` gets it, and declines
/// the keys in `declined_attributes`, for the account numbered `account_number` at
/// `ORIGIN`.
fn share_email(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    identity_number: AnchorNumber,
    account_number: Option<AccountNumber>,
    declined_attributes: Vec<&str>,
) -> Result<(), PrepareIcrc3AttributeError> {
    let request = PrepareIcrc3AttributeRequest {
        identity_number,
        origin: ORIGIN.to_string(),
        unmapped_origin: None,
        account_number,
        attributes: vec![AttributeSpec {
            key: GOOGLE_EMAIL.to_string(),
            value: Some(GOOGLE_EMAIL_VALUE.as_bytes().to_vec()),
            omit_scope: true,
        }],
        nonce: vec![0u8; 32],
        declined_attributes: Some(declined_attributes.into_iter().map(String::from).collect()),
        include_private_relay_emails: None,
    };
    api::prepare_icrc3_attributes(env, canister_id, sender, request)
        .expect("prepare_icrc3_attributes call failed")
        .map(|_| ())
}

/// The metadata of the Google email and name rows, listed by `sender` for the account
/// numbered `account_number` at `origin`.
fn email_and_name_metadata(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    identity_number: AnchorNumber,
    origin: Option<&str>,
    account_number: Option<AccountNumber>,
) -> Result<(Option<AttributeMetadata>, Option<AttributeMetadata>), ListAvailableAttributesError> {
    let request = ListAvailableAttributesRequest {
        identity_number,
        attributes: None,
        include_private_relay_emails: None,
        origin: origin.map(String::from),
        account_number,
    };
    let rows = api::list_available_attributes(env, canister_id, sender, request)
        .expect("list_available_attributes call failed")?;
    let metadata_of = |key: &str| {
        rows.iter()
            .find(|(row_key, _, _)| row_key == key)
            .unwrap_or_else(|| panic!("no {key} row"))
            .2
            .clone()
    };
    Ok((metadata_of(GOOGLE_EMAIL), metadata_of(GOOGLE_NAME)))
}

/// Turns verified emails on and verifies [`WORK_EMAIL`] for `identity_number`.
fn verify_work_email(
    env: &PocketIc,
    canister_id: Principal,
    sender: Principal,
    identity_number: AnchorNumber,
) {
    upgrade_ii_canister_with_arg(
        env,
        canister_id,
        II_WASM.clone(),
        Some(InternetIdentityInit {
            doh_config: Some(Some(DohConfig {
                reserved_domains: Some(vec![TEST_DOMAIN.into()]),
                max_cache_age_secs: Some(3600),
            })),
            related_origins: Some(vec!["https://id.ai".into()]),
            ..Default::default()
        }),
    )
    .expect("upgrade enabling verified emails failed");
    assert_eq!(
        run_verified_doh_flow(env, canister_id, sender, identity_number, WORK_EMAIL),
        EmailChallengeStatus::RegistrationSucceeded
    );
}

#[test]
fn should_report_what_the_account_shared_and_declined() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    let metadata = |origin| {
        email_and_name_metadata(&env, canister_id, principal, identity_number, origin, None)
    };
    assert_eq!(metadata(Some(ORIGIN)), Ok((None, None)));

    share_email(
        &env,
        canister_id,
        principal,
        identity_number,
        None,
        vec![GOOGLE_NAME],
    )
    .expect("sharing refused");

    assert_eq!(metadata(Some(ORIGIN)), Ok((shared_unscoped(), declined())));
    assert_eq!(metadata(Some(OTHER_ORIGIN)), Ok((None, None)));
    assert_eq!(metadata(None), Ok((None, None)));
}

#[test]
fn should_keep_a_shared_key_that_is_also_declined() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();

    share_email(
        &env,
        canister_id,
        principal,
        identity_number,
        None,
        vec!["email"],
    )
    .expect("sharing refused");

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((shared_unscoped(), None))
    );
}

#[test]
fn should_report_nothing_for_another_account_at_the_same_app() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    share_email(&env, canister_id, principal, identity_number, None, vec![])
        .expect("sharing refused");

    let work_account = api_v2::create_account(
        &env,
        canister_id,
        principal,
        identity_number,
        ORIGIN.to_string(),
        "Work".to_string(),
    )
    .expect("create_account call failed")
    .expect("account creation refused");

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            work_account.account_number,
        ),
        Ok((None, None))
    );
    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None,
        ),
        Ok((shared_unscoped(), None))
    );
}

#[test]
fn should_refuse_other_callers_choices_and_listings() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();

    for sender in [principal_2(), Principal::anonymous()] {
        assert_eq!(
            share_email(
                &env,
                canister_id,
                sender,
                identity_number,
                None,
                vec![GOOGLE_NAME]
            ),
            Err(PrepareIcrc3AttributeError::AuthorizationError(sender))
        );
        assert_eq!(
            email_and_name_metadata(
                &env,
                canister_id,
                sender,
                identity_number,
                Some(ORIGIN),
                None
            ),
            Err(ListAvailableAttributesError::AuthorizationError(sender))
        );
    }

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((None, None))
    );
}

#[test]
fn should_refuse_declined_keys_the_identity_cannot_hold() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();

    for declined_key in ["openid:https://evil.example:name", "favorite_color"] {
        let result = share_email(
            &env,
            canister_id,
            principal,
            identity_number,
            None,
            vec![declined_key],
        );
        assert!(
            matches!(
                result,
                Err(PrepareIcrc3AttributeError::ValidationError { .. })
            ),
            "{declined_key} was accepted: {result:?}"
        );
    }

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((None, None))
    );
}

#[test]
fn should_refuse_an_account_number_without_an_origin() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();

    let result =
        email_and_name_metadata(&env, canister_id, principal, identity_number, None, Some(1));

    assert!(
        matches!(
            result,
            Err(ListAvailableAttributesError::ValidationError { .. })
        ),
        "accepted: {result:?}"
    );
}

#[test]
fn should_report_choices_made_more_than_a_year_ago() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    share_email(
        &env,
        canister_id,
        principal,
        identity_number,
        None,
        vec![GOOGLE_NAME],
    )
    .expect("sharing refused");

    env.advance_time(Duration::from_secs(400 * 24 * 60 * 60));
    share_email(&env, canister_id, principal, identity_number, None, vec![])
        .expect("sharing refused");
    env.advance_time(Duration::from_secs(400 * 24 * 60 * 60));
    env.tick();

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((shared_unscoped(), declined()))
    );
}

#[test]
fn should_clear_choices_when_the_app_is_forgotten() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    share_email(
        &env,
        canister_id,
        principal,
        identity_number,
        None,
        vec![GOOGLE_NAME],
    )
    .expect("sharing refused");

    api_v2::forget_applications(
        &env,
        canister_id,
        principal,
        identity_number,
        vec![ORIGIN.to_string()],
    )
    .expect("forget_applications call failed")
    .expect("forgetting refused");

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((None, None))
    );
}

#[test]
fn should_keep_scoped_and_unscoped_choices_apart() {
    let (env, canister_id, principal, identity_number, personal_email, _) =
        setup_icrc3_test_env_with_fake_openid();
    verify_work_email(&env, canister_id, principal, identity_number);

    let request = PrepareIcrc3AttributeRequest {
        identity_number,
        origin: ORIGIN.to_string(),
        unmapped_origin: None,
        account_number: None,
        attributes: vec![
            AttributeSpec {
                key: GOOGLE_EMAIL.to_string(),
                value: Some(personal_email.as_bytes().to_vec()),
                omit_scope: false,
            },
            AttributeSpec {
                key: "email".to_string(),
                value: Some(WORK_EMAIL.as_bytes().to_vec()),
                omit_scope: true,
            },
        ],
        nonce: vec![0u8; 32],
        declined_attributes: None,
        include_private_relay_emails: None,
    };
    api::prepare_icrc3_attributes(&env, canister_id, principal, request)
        .expect("prepare_icrc3_attributes call failed")
        .expect("sharing refused");

    let request = ListAvailableAttributesRequest {
        identity_number,
        attributes: None,
        include_private_relay_emails: None,
        origin: Some(ORIGIN.to_string()),
        account_number: None,
    };
    let email_rows: Vec<(String, String, Option<AttributeMetadata>)> =
        api::list_available_attributes(&env, canister_id, principal, request)
            .expect("list_available_attributes call failed")
            .expect("listing refused")
            .into_iter()
            .filter(|(key, _, _)| key.ends_with("email"))
            .map(|(key, value, metadata)| {
                let value = String::from_utf8(value).expect("email is not UTF-8");
                (key, value, metadata)
            })
            .collect();

    // A bare key is its own unscoped attribute name, so both fields read the same choice.
    assert_eq!(
        email_rows,
        vec![
            (
                GOOGLE_EMAIL.to_string(),
                personal_email,
                Some(AttributeMetadata {
                    previous_choice: Some(PreviousAttributeChoice::Shared),
                    previous_choice_unscoped: None,
                }),
            ),
            (
                "email".to_string(),
                WORK_EMAIL.to_string(),
                Some(AttributeMetadata {
                    previous_choice: Some(PreviousAttributeChoice::Shared),
                    previous_choice_unscoped: Some(PreviousAttributeChoice::Shared),
                }),
            ),
            ("verified_email".to_string(), WORK_EMAIL.to_string(), None),
        ]
    );
}

#[test]
fn should_report_no_choice_for_other_values_once_the_shared_one_is_removed() {
    let (env, canister_id, principal, identity_number, _, _) =
        setup_icrc3_test_env_with_fake_openid();
    verify_work_email(&env, canister_id, principal, identity_number);
    let request = PrepareIcrc3AttributeRequest {
        identity_number,
        origin: ORIGIN.to_string(),
        unmapped_origin: None,
        account_number: None,
        attributes: vec![AttributeSpec {
            key: "email".to_string(),
            value: Some(WORK_EMAIL.as_bytes().to_vec()),
            omit_scope: true,
        }],
        nonce: vec![0u8; 32],
        declined_attributes: None,
        include_private_relay_emails: None,
    };
    api::prepare_icrc3_attributes(&env, canister_id, principal, request)
        .expect("prepare_icrc3_attributes call failed")
        .expect("sharing refused");
    let list_email_metadata = || -> Vec<(String, Option<AttributeMetadata>)> {
        let request = ListAvailableAttributesRequest {
            identity_number,
            attributes: None,
            include_private_relay_emails: None,
            origin: Some(ORIGIN.to_string()),
            account_number: None,
        };
        api::list_available_attributes(&env, canister_id, principal, request)
            .expect("list_available_attributes call failed")
            .expect("listing refused")
            .into_iter()
            .filter(|(key, _, _)| key == GOOGLE_EMAIL || key == "email")
            .map(|(key, _, metadata)| (key, metadata))
            .collect()
    };
    let shared_metadata = AttributeMetadata {
        previous_choice: Some(PreviousAttributeChoice::Shared),
        previous_choice_unscoped: Some(PreviousAttributeChoice::Shared),
    };
    assert_eq!(
        list_email_metadata(),
        vec![
            (GOOGLE_EMAIL.to_string(), None),
            ("email".to_string(), Some(shared_metadata)),
        ]
    );

    api::verified_email_remove(&env, canister_id, principal, identity_number, WORK_EMAIL)
        .expect("verified_email_remove call failed")
        .expect("removal refused");

    assert_eq!(
        list_email_metadata(),
        vec![(GOOGLE_EMAIL.to_string(), None)]
    );
}
