//! Tests that II remembers what the user shared and declined per account at an app, and
//! reports it as `AttributeMetadata` when listing attributes.

use super::{
    build_fake_google_jwt_and_jwks, setup_icrc3_test_env, setup_icrc3_test_env_with_fake_openid,
    FakeJwtInput,
};
use candid::Principal;
use canister_tests::api::internet_identity as api;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{principal_2, time};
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
const GOOGLE_ISSUER: &str = "https://accounts.google.com";
const GOOGLE_EMAIL: &str = "openid:https://accounts.google.com:email";
const GOOGLE_NAME: &str = "openid:https://accounts.google.com:name";

/// The Google email row's metadata once `email` was shared with its value.
fn shared_unscoped() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previously_shared: None,
        previously_shared_unscoped: Some(true),
    })
}

/// The Google name row's metadata once its key was declined.
fn declined() -> Option<AttributeMetadata> {
    Some(AttributeMetadata {
        previously_shared: Some(false),
        previously_shared_unscoped: None,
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

    assert_eq!(metadata(Some(ORIGIN)), Ok((shared_unscoped(), declined())));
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
        Ok((shared_unscoped(), declined()))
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
        Ok((shared_unscoped(), None))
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
        Ok((shared_unscoped(), None))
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
    let (env, canister_id, principal, identity_number, personal_email, personal_name) =
        setup_icrc3_test_env_with_fake_openid();
    let personal_sub = "1000000000000000001";
    let work_email = "bob.work@icrc3-test.invalid";
    let work_sub = "1000000000000000002";
    let google_client_id =
        "360587991668-63bpc1gngp1s5gbo1aldal4a50c1j0bb.apps.googleusercontent.com";
    let salt = [42u8; 32];
    let link_google_account = |sub: &str, email: &str, name: &str| {
        let now_secs = time(&env) / 1_000_000_000;
        let (jwt, _) = build_fake_google_jwt_and_jwks(FakeJwtInput {
            salt: &salt,
            principal: &principal,
            issuer: GOOGLE_ISSUER,
            aud: google_client_id,
            sub,
            email,
            name,
            email_verified: true,
            iat_secs: now_secs - 60,
            exp_secs: now_secs + 3_600,
            extra_claims: &[],
        });
        api::openid_credential_add(&env, canister_id, principal, identity_number, &jwt, &salt)
            .expect("openid_credential_add call failed")
            .expect("linking the Google account refused");
    };
    let share_google_email = |value: &str, omit_scope: bool| {
        let request = PrepareIcrc3AttributeRequest {
            identity_number,
            origin: ORIGIN.to_string(),
            unmapped_origin: None,
            account_number: None,
            attributes: vec![AttributeSpec {
                key: GOOGLE_EMAIL.to_string(),
                value: Some(value.as_bytes().to_vec()),
                omit_scope,
            }],
            nonce: vec![0u8; 32],
            declined_attributes: None,
        };
        api::prepare_icrc3_attributes(&env, canister_id, principal, request)
            .expect("prepare_icrc3_attributes call failed")
            .expect("sharing refused");
    };

    share_google_email(&personal_email, false);

    // A Google key certifies the identity's first Google account, so the work account
    // goes first: link it, then unlink and relink the personal one behind it.
    link_google_account(work_sub, work_email, "Bob Work");
    api::openid_credential_remove(
        &env,
        canister_id,
        principal,
        identity_number,
        &(
            GOOGLE_ISSUER.to_string(),
            personal_sub.to_string(),
            google_client_id.to_string(),
        ),
    )
    .expect("openid_credential_remove call failed")
    .expect("unlinking the personal account refused");
    link_google_account(personal_sub, &personal_email, &personal_name);
    share_google_email(work_email, true);

    // A listing reports the identity's first Google account as the Google email row.
    let google_email_row = || {
        let request = ListAvailableAttributesRequest {
            identity_number,
            attributes: None,
            include_private_relay_emails: None,
            origin: Some(ORIGIN.to_string()),
            account_number: None,
        };
        let rows = api::list_available_attributes(&env, canister_id, principal, request)
            .expect("list_available_attributes call failed")
            .expect("listing refused");
        let (_, value, metadata) = rows
            .into_iter()
            .find(|(key, _, _)| key == GOOGLE_EMAIL)
            .expect("no Google email row");
        (
            String::from_utf8(value).expect("email is not UTF-8"),
            metadata,
        )
    };

    assert_eq!(
        google_email_row(),
        (
            work_email.to_string(),
            Some(AttributeMetadata {
                previously_shared: Some(false),
                previously_shared_unscoped: Some(true),
            }),
        )
    );

    api::openid_credential_remove(
        &env,
        canister_id,
        principal,
        identity_number,
        &(
            GOOGLE_ISSUER.to_string(),
            work_sub.to_string(),
            google_client_id.to_string(),
        ),
    )
    .expect("openid_credential_remove call failed")
    .expect("unlinking the work account refused");
    assert_eq!(
        google_email_row(),
        (
            personal_email,
            Some(AttributeMetadata {
                previously_shared: Some(true),
                previously_shared_unscoped: Some(false),
            }),
        )
    );
}
