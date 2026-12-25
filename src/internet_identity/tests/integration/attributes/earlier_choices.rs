//! Tests that an attribute asked for without a value is answered from what the account
//! chose earlier, and that the call fails with `ConsentRequired` when the user has to be
//! asked again.

use super::{
    build_fake_google_jwt_and_jwks, setup_icrc3_test_env, FakeJwtInput, GOOGLE_EMAIL_VALUE,
    GOOGLE_NAME_VALUE,
};
use crate::email_recovery::{fresh_identity, setup_canister};
use crate::openid::mock_certs_response;
use crate::v2_api::authn_method_test_helpers::{
    create_identity_with_authn_method, sample_webauthn_authn_method, test_authn_method,
};
use crate::verified_emails::run_verified_doh_flow;
use candid::{Decode, Principal};
use canister_tests::api::internet_identity as api;
use canister_tests::api::internet_identity::api_v2;
use canister_tests::framework::{
    arg_with_wasm_hash, deploy_archive_via_ii, install_ii_canister_with_arg_and_cycles,
    principal_2, time, ARCHIVE_WASM, II_WASM,
};
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeMetadata, AttributeSpec, ListAvailableAttributesRequest, PrepareIcrc3AttributeError,
    PrepareIcrc3AttributeRequest, PreviousAttributeChoice,
};
use internet_identity_interface::internet_identity::types::email_challenge::EmailChallengeStatus;
use internet_identity_interface::internet_identity::types::icrc3::Icrc3Value;
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, OpenIdConfig,
};
use pocket_ic::PocketIc;
use pretty_assertions::assert_eq;
use std::collections::BTreeMap;
use std::time::Duration;

const ORIGIN: &str = "https://some-dapp.com";
const GOOGLE_EMAIL: &str = "openid:https://accounts.google.com:email";
const GOOGLE_NAME: &str = "openid:https://accounts.google.com:name";
const APPLE_EMAIL: &str = "openid:https://appleid.apple.com:email";
const APPLE_NAME: &str = "openid:https://appleid.apple.com:name";
const APPLE_NAME_VALUE: &str = "Apple User";
/// An address at Apple's private relay domain, which II marks as a private relay address.
const RELAY_ADDRESS: &str = "ep9ks2tnph@privaterelay.appleid.com";
const FIRST_ADDRESS: &str = "first@test.example.com";
const SECOND_ADDRESS: &str = "second@test.example.com";
const DAY: Duration = Duration::from_secs(24 * 60 * 60);
/// Past the hour II caches a DKIM key for, plus the half hour it serves it stale, so the
/// next email verification fetches the key of its own signer.
const DKIM_KEY_CACHE_EXPIRY: Duration = Duration::from_secs(2 * 60 * 60);

/// One identity at `ORIGIN`, called by `principal`.
struct Caller<'a> {
    env: &'a PocketIc,
    canister_id: Principal,
    principal: Principal,
    identity_number: AnchorNumber,
}

impl Caller<'_> {
    /// The attributes `prepare_icrc3_attributes` certifies for `attributes` at the
    /// account numbered `account_number`, declining `declined_attributes`, without the
    /// `implicit:` entries.
    fn prepare(
        &self,
        account_number: Option<AccountNumber>,
        attributes: Vec<AttributeSpec>,
        declined_attributes: Vec<&str>,
    ) -> Result<BTreeMap<String, String>, PrepareIcrc3AttributeError> {
        let request = PrepareIcrc3AttributeRequest {
            identity_number: self.identity_number,
            origin: ORIGIN.to_string(),
            unmapped_origin: None,
            account_number,
            attributes,
            nonce: vec![0u8; 32],
            declined_attributes: Some(declined_attributes.into_iter().map(String::from).collect()),
            include_private_relay_emails: None,
        };
        let response =
            api::prepare_icrc3_attributes(self.env, self.canister_id, self.principal, request)
                .expect("prepare_icrc3_attributes call failed")?;
        let Icrc3Value::Map(entries) =
            Decode!(&response.message, Icrc3Value).expect("failed to decode the ICRC-3 value")
        else {
            panic!("expected an ICRC-3 map");
        };
        Ok(entries
            .into_iter()
            .filter(|(key, _)| !key.starts_with("implicit:"))
            .map(|(key, value)| match value {
                Icrc3Value::Text(text) => (key, text),
                other => panic!("expected text for {key}, got {other:?}"),
            })
            .collect())
    }

    /// Verifies `address` as an email of this identity.
    fn verify_email(&self, address: &str) {
        let status = run_verified_doh_flow(
            self.env,
            self.canister_id,
            self.principal,
            self.identity_number,
            address,
        );
        assert!(
            matches!(status, EmailChallengeStatus::RegistrationSucceeded),
            "verifying {address} failed: {status:?}"
        );
    }
}

fn spec(key: &str, value: Option<&str>, omit_scope: bool) -> AttributeSpec {
    AttributeSpec {
        key: key.to_string(),
        value: value.map(|value| value.as_bytes().to_vec()),
        omit_scope,
    }
}

/// An app's request for `email`, as II's frontend sends it to reuse the earlier choice.
fn email_as_before() -> Vec<AttributeSpec> {
    vec![spec("email", None, true)]
}

fn certified(entries: &[(&str, &str)]) -> BTreeMap<String, String> {
    entries
        .iter()
        .map(|(key, value)| (key.to_string(), value.to_string()))
        .collect()
}

/// A fresh identity holding the verified email `FIRST_ADDRESS`, which it shared as `email`
/// with its default account at `ORIGIN`.
fn identity_that_shared_first_address(env: &PocketIc) -> Caller<'_> {
    let canister_id = setup_canister(env);
    let (identity_number, principal) = fresh_identity(env, canister_id);
    let caller = Caller {
        env,
        canister_id,
        principal,
        identity_number,
    };
    caller.verify_email(FIRST_ADDRESS);
    caller
        .prepare(None, vec![spec("email", Some(FIRST_ADDRESS), true)], vec![])
        .expect("sharing refused");
    caller
}

#[test]
fn should_certify_the_value_shared_before() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );
}

#[test]
fn should_require_consent_without_an_earlier_choice() {
    let env = canister_tests::framework::env();
    let canister_id = setup_canister(&env);
    let (identity_number, principal) = fresh_identity(&env, canister_id);
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller.verify_email(FIRST_ADDRESS);

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_require_consent_after_30_days_and_still_report_the_choice() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);

    env.advance_time(30 * DAY);
    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );

    env.advance_time(30 * DAY + Duration::from_secs(1));
    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );

    let request = ListAvailableAttributesRequest {
        identity_number: caller.identity_number,
        attributes: Some(vec!["email".to_string()]),
        include_private_relay_emails: None,
        origin: Some(ORIGIN.to_string()),
        account_number: None,
    };
    let shared = Some(PreviousAttributeChoice::Shared);
    assert_eq!(
        api::list_available_attributes(&env, caller.canister_id, caller.principal, request)
            .expect("list_available_attributes call failed"),
        Ok(vec![(
            "email".to_string(),
            FIRST_ADDRESS.as_bytes().to_vec(),
            Some(AttributeMetadata {
                previous_choice: shared,
                previous_choice_unscoped: shared,
            }),
        )])
    );
}

#[test]
fn should_renew_the_choice_on_every_reuse() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);

    for _ in 0..3 {
        env.advance_time(20 * DAY);
        assert_eq!(
            caller.prepare(None, email_as_before(), vec![]),
            Ok(certified(&[("email", FIRST_ADDRESS)]))
        );
    }
}

#[test]
fn should_require_consent_after_a_new_email_is_verified() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);
    env.advance_time(DKIM_KEY_CACHE_EXPIRY);

    caller.verify_email(SECOND_ADDRESS);

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
    assert_eq!(
        caller.prepare(None, vec![spec("email", Some(FIRST_ADDRESS), true)], vec![]),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );
}

#[test]
fn should_require_consent_when_the_shared_value_is_gone() {
    let env = canister_tests::framework::env();
    let canister_id = setup_canister(&env);
    let (identity_number, principal) = fresh_identity(&env, canister_id);
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller.verify_email(FIRST_ADDRESS);
    env.advance_time(DKIM_KEY_CACHE_EXPIRY);
    caller.verify_email(SECOND_ADDRESS);
    env.advance_time(Duration::from_secs(60));
    caller
        .prepare(None, vec![spec("email", Some(FIRST_ADDRESS), true)], vec![])
        .expect("sharing refused");

    api::verified_email_remove(
        &env,
        caller.canister_id,
        caller.principal,
        caller.identity_number,
        FIRST_ADDRESS,
    )
    .expect("verified_email_remove call failed")
    .expect("removing the email refused");

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_keep_choices_to_the_account_and_identity_that_made_them() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);
    let work_account = api_v2::create_account(
        &env,
        caller.canister_id,
        caller.principal,
        caller.identity_number,
        ORIGIN.to_string(),
        "Work".to_string(),
    )
    .expect("create_account call failed")
    .expect("account creation refused");

    assert_eq!(
        caller.prepare(work_account.account_number, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );

    let other_authn_method = sample_webauthn_authn_method(1);
    let other_identity_number =
        create_identity_with_authn_method(&env, caller.canister_id, &other_authn_method);
    let other_principal = other_authn_method.principal();
    let other_caller = Caller {
        env: &env,
        canister_id: caller.canister_id,
        principal: other_principal,
        identity_number: other_identity_number,
    };
    env.advance_time(DKIM_KEY_CACHE_EXPIRY);
    other_caller.verify_email(FIRST_ADDRESS);
    env.advance_time(Duration::from_secs(60));
    caller
        .prepare(None, vec![spec("email", Some(FIRST_ADDRESS), true)], vec![])
        .expect("sharing refused");
    assert_eq!(
        other_caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );

    for sender in [principal_2(), Principal::anonymous()] {
        let intruder = Caller {
            env: &env,
            canister_id: caller.canister_id,
            principal: sender,
            identity_number: caller.identity_number,
        };
        assert_eq!(
            intruder.prepare(None, email_as_before(), vec![]),
            Err(PrepareIcrc3AttributeError::AuthorizationError(sender))
        );
    }

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );
}

#[test]
fn should_leave_out_a_declined_key() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller
        .prepare(
            None,
            vec![spec(GOOGLE_EMAIL, Some(GOOGLE_EMAIL_VALUE), true)],
            vec![GOOGLE_NAME],
        )
        .expect("sharing refused");

    assert_eq!(
        caller.prepare(
            None,
            vec![spec("email", None, true), spec(GOOGLE_NAME, None, false)],
            vec![]
        ),
        Ok(certified(&[("email", GOOGLE_EMAIL_VALUE)]))
    );
}

#[test]
fn should_keep_scoped_and_unscoped_keys_apart() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller
        .prepare(
            None,
            vec![spec(GOOGLE_EMAIL, Some(GOOGLE_EMAIL_VALUE), false)],
            vec![],
        )
        .expect("sharing refused");

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
    assert_eq!(
        caller.prepare(None, vec![spec(GOOGLE_EMAIL, None, false)], vec![]),
        Ok(certified(&[(GOOGLE_EMAIL, GOOGLE_EMAIL_VALUE)]))
    );
}

#[test]
fn should_require_consent_for_a_scoped_key_without_an_earlier_choice() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };

    assert_eq!(
        caller.prepare(None, vec![spec(GOOGLE_EMAIL, None, false)], vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_certify_explicit_values_regardless_of_earlier_choices() {
    let (env, canister_id, principal, identity_number) = setup_icrc3_test_env();
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller
        .prepare(None, vec![], vec![GOOGLE_NAME])
        .expect("declining refused");

    assert_eq!(
        caller.prepare(
            None,
            vec![spec(GOOGLE_NAME, Some(GOOGLE_NAME_VALUE), false)],
            vec![]
        ),
        Ok(certified(&[(GOOGLE_NAME, GOOGLE_NAME_VALUE)]))
    );
    assert!(matches!(
        caller.prepare(
            None,
            vec![spec(GOOGLE_NAME, Some("Someone Else"), false)],
            vec![]
        ),
        Err(PrepareIcrc3AttributeError::AttributeMismatch { .. })
    ));
}

#[test]
fn should_leave_out_keys_the_identity_holds_no_value_for() {
    let env = canister_tests::framework::env();
    let caller = identity_that_shared_first_address(&env);

    assert_eq!(
        caller.prepare(
            None,
            vec![spec("email", None, true), spec("name", None, true)],
            vec![]
        ),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );
}

#[test]
fn should_answer_a_request_for_values_the_identity_lacks_with_nothing() {
    let env = canister_tests::framework::env();
    let canister_id = setup_canister(&env);
    let (identity_number, principal) = fresh_identity(&env, canister_id);
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };

    assert_eq!(
        caller.prepare(None, vec![spec("name", None, true)], vec![]),
        Ok(certified(&[]))
    );
}

#[test]
fn should_require_consent_for_email_when_the_identity_holds_none() {
    let env = canister_tests::framework::env();
    let canister_id = setup_canister(&env);
    let (identity_number, principal) = fresh_identity(&env, canister_id);
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };

    assert_eq!(
        caller.prepare(
            None,
            vec![spec("email", None, true), spec("name", None, true)],
            vec![]
        ),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_leave_out_a_declined_email_until_one_is_verified() {
    let env = canister_tests::framework::env();
    let canister_id = setup_canister(&env);
    let (identity_number, principal) = fresh_identity(&env, canister_id);
    let caller = Caller {
        env: &env,
        canister_id,
        principal,
        identity_number,
    };
    caller
        .prepare(None, vec![], vec!["email"])
        .expect("declining refused");

    assert_eq!(
        caller.prepare(
            None,
            vec![spec("email", None, true), spec("name", None, true)],
            vec![]
        ),
        Ok(certified(&[]))
    );

    env.advance_time(Duration::from_secs(60));
    caller.verify_email(FIRST_ADDRESS);
    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_require_consent_for_email_after_sharing_only_a_name() {
    let env = canister_tests::framework::env();
    let caller = identity_with_linked_account(&env, &FAKE_GOOGLE, "Alice Example", "");
    let google_name = format!("openid:{}:name", FAKE_GOOGLE.issuer);
    caller
        .prepare(
            None,
            vec![spec(&google_name, Some("Alice Example"), true)],
            vec![],
        )
        .expect("sharing refused");
    assert_eq!(
        caller.prepare(None, vec![spec("name", None, true)], vec![]),
        Ok(certified(&[("name", "Alice Example")]))
    );

    assert_eq!(
        caller.prepare(
            None,
            vec![spec("email", None, true), spec("name", None, true)],
            vec![]
        ),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

/// An OpenID provider the tests link accounts from, with JWTs signed by the key
/// `build_fake_google_jwt_and_jwks` derives from its fixed seed.
struct FakeProvider {
    issuer: &'static str,
    client_id: &'static str,
    jwks_uri: &'static str,
}

const FAKE_GOOGLE: FakeProvider = FakeProvider {
    issuer: "https://accounts.google.com",
    client_id: "360587991668-63bpc1gngp1s5gbo1aldal4a50c1j0bb.apps.googleusercontent.com",
    jwks_uri: "https://www.googleapis.com/oauth2/v3/certs",
};

const FAKE_APPLE: FakeProvider = FakeProvider {
    issuer: "https://appleid.apple.com",
    client_id: "ai.id.auth",
    jwks_uri: "https://appleid.apple.com/auth/keys",
};

/// When the first account is linked, in seconds since the Unix epoch: a time the fake
/// JWTs can be issued at.
const LINK_TIME_SECS: u64 = 1_800_000_000;

/// The salt every fake JWT is bound to.
const FAKE_JWT_SALT: [u8; 32] = [7u8; 32];

impl FakeProvider {
    fn config(&self) -> OpenIdConfig {
        OpenIdConfig {
            name: self.issuer.into(),
            logo: "logo".into(),
            issuer: self.issuer.into(),
            client_id: self.client_id.into(),
            jwks_uri: self.jwks_uri.into(),
            auth_uri: format!("{}/authorize", self.issuer),
            auth_scope: vec!["openid".into(), "email".into()],
            fedcm_uri: None,
            email_verification: None,
            seed_jwks: None,
        }
    }

    /// Links this provider's account `sub`, with the name `name` and the email `email`
    /// (none where empty), to the identity of `caller`, with a JWT issued now.
    fn link_account(&self, caller: &Caller, sub: &str, name: &str, email: &str) {
        let now_secs = time(caller.env) / 1_000_000_000;
        let (jwt, _) = build_fake_google_jwt_and_jwks(FakeJwtInput {
            salt: &FAKE_JWT_SALT,
            principal: &caller.principal,
            issuer: self.issuer,
            aud: self.client_id,
            sub,
            email,
            name,
            email_verified: true,
            iat_secs: now_secs - 60,
            exp_secs: now_secs + 3_600,
            extra_claims: &[],
        });
        api::openid_credential_add(
            caller.env,
            caller.canister_id,
            caller.principal,
            caller.identity_number,
            &jwt,
            &FAKE_JWT_SALT,
        )
        .expect("openid_credential_add call failed")
        .expect("linking the account refused");
    }
}

/// A fresh identity, on a canister that knows `FAKE_GOOGLE` and `FAKE_APPLE`, with an
/// account of `provider` named `name` with the email `email` (none where empty) linked at
/// `LINK_TIME_SECS`.
fn identity_with_linked_account<'a>(
    env: &'a PocketIc,
    provider: &FakeProvider,
    name: &str,
    email: &str,
) -> Caller<'a> {
    let mut init_args = arg_with_wasm_hash(ARCHIVE_WASM.clone()).expect("init args");
    init_args.openid_configs = Some(vec![FAKE_GOOGLE.config(), FAKE_APPLE.config()]);
    let canister_id = install_ii_canister_with_arg_and_cycles(
        env,
        II_WASM.clone(),
        Some(init_args),
        1_000_000_000_000_000,
    );
    let (_, jwks_json) = build_fake_google_jwt_and_jwks(FakeJwtInput {
        salt: &FAKE_JWT_SALT,
        principal: &Principal::anonymous(),
        issuer: "",
        aud: "",
        sub: "",
        email: "",
        name: "",
        email_verified: true,
        iat_secs: 0,
        exp_secs: 0,
        extra_claims: &[],
    });
    mock_certs_response(env, FAKE_GOOGLE.jwks_uri, &jwks_json);
    mock_certs_response(env, FAKE_APPLE.jwks_uri, &jwks_json);
    deploy_archive_via_ii(env, canister_id);

    let authn_method = test_authn_method();
    let identity_number = create_identity_with_authn_method(env, canister_id, &authn_method);
    env.advance_time(Duration::from_secs(LINK_TIME_SECS) - Duration::from_nanos(time(env)));
    let caller = Caller {
        env,
        canister_id,
        principal: authn_method.principal(),
        identity_number,
    };
    provider.link_account(&caller, "first-user", name, email);
    env.advance_time(Duration::from_secs(15));
    caller
}

#[test]
fn should_require_consent_after_a_new_account_is_linked() {
    let env = canister_tests::framework::env();
    let caller = identity_with_linked_account(&env, &FAKE_GOOGLE, "", FIRST_ADDRESS);
    caller
        .prepare(
            None,
            vec![spec(GOOGLE_EMAIL, Some(FIRST_ADDRESS), true)],
            vec![],
        )
        .expect("sharing refused");
    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Ok(certified(&[("email", FIRST_ADDRESS)]))
    );
    env.advance_time(Duration::from_secs(60));

    FAKE_APPLE.link_account(&caller, "second-user", "", SECOND_ADDRESS);

    assert_eq!(
        caller.prepare(None, email_as_before(), vec![]),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}

#[test]
fn should_count_a_private_relay_email_only_where_it_is_included() {
    let env = canister_tests::framework::env();
    let caller = identity_with_linked_account(&env, &FAKE_APPLE, APPLE_NAME_VALUE, RELAY_ADDRESS);
    caller
        .prepare(
            None,
            vec![spec(APPLE_NAME, Some(APPLE_NAME_VALUE), false)],
            vec![],
        )
        .expect("sharing refused");
    let attributes_as_before = vec![
        spec(APPLE_EMAIL, None, false),
        spec(APPLE_NAME, None, false),
    ];

    assert_eq!(
        caller.prepare(None, attributes_as_before.clone(), vec![]),
        Ok(certified(&[(APPLE_NAME, APPLE_NAME_VALUE)]))
    );

    let request = PrepareIcrc3AttributeRequest {
        identity_number: caller.identity_number,
        origin: ORIGIN.to_string(),
        unmapped_origin: None,
        account_number: None,
        attributes: attributes_as_before,
        nonce: vec![0u8; 32],
        declined_attributes: None,
        include_private_relay_emails: Some(true),
    };
    assert_eq!(
        api::prepare_icrc3_attributes(&env, caller.canister_id, caller.principal, request)
            .expect("prepare_icrc3_attributes call failed"),
        Err(PrepareIcrc3AttributeError::ConsentRequired)
    );
}
