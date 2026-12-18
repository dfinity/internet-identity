//! Tests that II remembers what the user shared and declined per account at an app, and
//! reports it as `AttributeMetadata` when listing attributes.

use super::setup_icrc3_test_env;
use candid::Principal;
use canister_tests::api::internet_identity as api;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{principal_2, upgrade_ii_canister, II_WASM};
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeMetadata, AttributeSpec, ListAvailableAttributesError, ListAvailableAttributesRequest,
    PrepareIcrc3AttributeError, PrepareIcrc3AttributeRequest,
};
use internet_identity_interface::internet_identity::types::{AccountNumber, AnchorNumber};
use pocket_ic::PocketIc;
use pretty_assertions::assert_eq;
use std::time::Duration;

const ORIGIN: &str = "https://some-dapp.com";
const OTHER_ORIGIN: &str = "https://other-dapp.com";
const GOOGLE_EMAIL: &str = "openid:https://accounts.google.com:email";
const GOOGLE_NAME: &str = "openid:https://accounts.google.com:name";

fn shared() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previously_shared: Some(true),
    })
}

fn not_shared() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previously_shared: Some(false),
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
            value: None,
            omit_scope: true,
        }],
        nonce: vec![0u8; 32],
        declined_attributes: Some(declined_attributes.into_iter().map(String::from).collect()),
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

    assert_eq!(metadata(Some(ORIGIN)), Ok((shared(), not_shared())));
    assert_eq!(metadata(Some(OTHER_ORIGIN)), Ok((None, None)));
    assert_eq!(metadata(None), Ok((None, None)));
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
        Ok((shared(), None))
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
fn should_forget_choices_older_than_30_days() {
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

    env.advance_time(Duration::from_secs(29 * 24 * 60 * 60));
    share_email(&env, canister_id, principal, identity_number, None, vec![])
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
        Ok((shared(), not_shared()))
    );

    env.advance_time(Duration::from_secs(2 * 24 * 60 * 60));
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
        Ok((shared(), None))
    );

    share_email(&env, canister_id, principal, identity_number, None, vec![])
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
        Ok((shared(), None))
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
fn should_keep_choices_across_upgrades() {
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

    upgrade_ii_canister(&env, canister_id, II_WASM.clone());

    assert_eq!(
        email_and_name_metadata(
            &env,
            canister_id,
            principal,
            identity_number,
            Some(ORIGIN),
            None
        ),
        Ok((shared(), not_shared()))
    );
}
