//! Tests related to prepare_id_alias and get_id_alias canister calls.
use base64::prelude::BASE64_URL_SAFE_NO_PAD;
use base64::Engine;
use candid::Principal;
use canister_tests::api::internet_identity as api;
use canister_tests::flows;
use canister_tests::framework::*;
use ic_canister_sig_creation::{extract_raw_root_pk_from_der, CanisterSigPublicKey};
use ic_signature_verification::verify_canister_sig;
use internet_identity_interface::internet_identity::types::vc_mvp::{
    GetIdAliasError, GetIdAliasRequest, PrepareIdAliasError, PrepareIdAliasRequest,
};
use internet_identity_interface::internet_identity::types::FrontendHostname;
use pocket_ic::RejectResponse;
use serde_json::{json, Value};

fn verify_canister_sig_pk(credential_jws: &str, canister_sig_pk_der: &[u8]) {
    let header: Value = serde_json::from_slice(&decode_jws(credential_jws).header).unwrap();
    assert_eq!(
        header["jwk"],
        json!({
            "kty": "oct",
            "alg": "IcCs",
            "k": BASE64_URL_SAFE_NO_PAD.encode(canister_sig_pk_der),
        })
    );
}

/// Verifies the credential the way its receiver does, from the credential itself.
fn verify_credential_jws_with_canister_id(
    credential_jws: &str,
    canister_id: &Principal,
    root_pk_raw: &[u8],
    time_ns: u64,
) -> Result<(), String> {
    let jws = decode_jws(credential_jws);
    let header: Value = serde_json::from_slice(&jws.header).unwrap();
    let canister_sig_pk_der = BASE64_URL_SAFE_NO_PAD
        .decode(header["jwk"]["k"].as_str().unwrap())
        .unwrap();
    let canister_sig_pk = CanisterSigPublicKey::try_from(canister_sig_pk_der.as_slice())?;
    if canister_sig_pk.canister_id != *canister_id {
        return Err("signed by another canister".to_string());
    }
    verify_canister_sig(
        &credential_signature_message(&jws),
        &jws.signature,
        &canister_sig_pk_der,
        root_pk_raw,
    )?;
    let claims: Value = serde_json::from_slice(&jws.claims).unwrap();
    if claims["exp"].as_u64().unwrap() <= time_ns / 1_000_000_000 {
        return Err("credential expired".to_string());
    }
    Ok(())
}

// Verifies that a valid id_alias is created.
#[test]
fn should_get_valid_id_alias() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");
    let prepare_id_alias_req = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };

    let prepared_id_alias =
        api::vc_mvp::prepare_id_alias(&env, canister_id, principal_1(), prepare_id_alias_req)?
            .expect("prepare id_alias failed");

    let get_id_alias_req = GetIdAliasRequest {
        identity_number,
        relying_party,
        issuer,
        rp_id_alias_jwt: prepared_id_alias.rp_id_alias_jwt,
        issuer_id_alias_jwt: prepared_id_alias.issuer_id_alias_jwt,
    };
    let id_alias_credentials =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req)?
            .expect("failed to get id_alias credentials");

    assert_eq!(
        id_alias_credentials.rp_id_alias_credential.id_alias,
        id_alias_credentials.issuer_id_alias_credential.id_alias
    );

    // Verify that JWS-credentials contain correct canister signing PK.
    verify_canister_sig_pk(
        &id_alias_credentials.rp_id_alias_credential.credential_jws,
        prepared_id_alias.canister_sig_pk_der.as_ref(),
    );
    verify_canister_sig_pk(
        &id_alias_credentials
            .issuer_id_alias_credential
            .credential_jws,
        prepared_id_alias.canister_sig_pk_der.as_ref(),
    );

    // Verify the credentials in two ways: via env and via external function.
    let canister_sig_pk =
        CanisterSigPublicKey::try_from(prepared_id_alias.canister_sig_pk_der.as_ref())
            .expect("failed parsing canister sig pk");
    let root_key = env.root_key().unwrap();
    let root_pk_raw =
        extract_raw_root_pk_from_der(&root_key).expect("Failed decoding IC root key.");
    verify_id_alias_credential_via_env(
        &env,
        prepared_id_alias.canister_sig_pk_der.clone(),
        &id_alias_credentials.rp_id_alias_credential,
        &root_key,
    );
    verify_credential_jws_with_canister_id(
        &id_alias_credentials.rp_id_alias_credential.credential_jws,
        &canister_sig_pk.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_id_alias_credential_via_env(
        &env,
        prepared_id_alias.canister_sig_pk_der.clone(),
        &id_alias_credentials.issuer_id_alias_credential,
        &root_key,
    );
    verify_credential_jws_with_canister_id(
        &id_alias_credentials
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    Ok(())
}

#[test]
fn should_get_different_id_alias_for_different_users() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number_1 = flows::register_anchor(&env, canister_id);
    let identity_number_2 =
        flows::register_anchor_with(&env, canister_id, principal_2(), &device_data_2());
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");
    let prepare_id_alias_req_1 = PrepareIdAliasRequest {
        identity_number: identity_number_1,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };
    let prepare_id_alias_req_2 = PrepareIdAliasRequest {
        identity_number: identity_number_2,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };

    let (get_id_alias_req_1, canister_sig_pk_1) = {
        let prepared_id_alias_1 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req_1,
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number: identity_number_1,
                relying_party: relying_party.clone(),
                issuer: issuer.clone(),
                rp_id_alias_jwt: prepared_id_alias_1.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_1.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_1.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let (get_id_alias_req_2, canister_sig_pk_2) = {
        let prepared_id_alias_2 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_2(),
            prepare_id_alias_req_2,
        )?
        .expect("prepare id_alias failed");
        (
            GetIdAliasRequest {
                identity_number: identity_number_2,
                relying_party,
                issuer,
                rp_id_alias_jwt: prepared_id_alias_2.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_2.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_2.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let id_alias_credentials_1 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_1)?
            .expect("failed to get id_alias credentials");

    let id_alias_credentials_2 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_2(), get_id_alias_req_2)?
            .expect("failed to get id_alias credentials");

    assert_eq!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_1.issuer_id_alias_credential.id_alias
    );
    assert_eq!(
        id_alias_credentials_2.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );
    assert_ne!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.rp_id_alias_credential.id_alias
    );
    assert_ne!(
        id_alias_credentials_1.issuer_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    let root_pk_raw = extract_raw_root_pk_from_der(&env.root_key().unwrap())
        .expect("Failed decoding IC root key.");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    Ok(())
}

#[test]
fn should_get_different_id_alias_for_different_relying_parties() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party_1 = FrontendHostname::from("https://some-dapp-1.com");
    let relying_party_2 = FrontendHostname::from("https://some-dapp-2.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");
    let prepare_id_alias_req_1 = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party_1.clone(),
        issuer: issuer.clone(),
    };
    let prepare_id_alias_req_2 = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party_2.clone(),
        issuer: issuer.clone(),
    };

    let (get_id_alias_req_1, canister_sig_pk_1) = {
        let prepared_id_alias_1 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req_1,
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party: relying_party_1,
                issuer: issuer.clone(),
                rp_id_alias_jwt: prepared_id_alias_1.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_1.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_1.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let (get_id_alias_req_2, canister_sig_pk_2) = {
        let prepared_id_alias_2 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req_2,
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party: relying_party_2,
                issuer,
                rp_id_alias_jwt: prepared_id_alias_2.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_2.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_2.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let id_alias_credentials_1 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_1)?
            .expect("failed to get id_alias credentials");

    let id_alias_credentials_2 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_2)?
            .expect("failed to get id_alias credentials");

    assert_eq!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_1.issuer_id_alias_credential.id_alias
    );

    assert_eq!(
        id_alias_credentials_2.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.rp_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.issuer_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    let root_pk_raw = extract_raw_root_pk_from_der(&env.root_key().unwrap())
        .expect("Failed decoding IC root key.");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");

    Ok(())
}

#[test]
fn should_get_different_id_alias_for_different_issuers() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer_1 = FrontendHostname::from("https://some-issuer-1.com");
    let issuer_2 = FrontendHostname::from("https://some-issuer-2.com");
    let prepare_id_alias_req_1 = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer_1.clone(),
    };
    let prepare_id_alias_req_2 = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer_2.clone(),
    };

    let (get_id_alias_req_1, canister_sig_pk_1) = {
        let prepared_id_alias_1 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req_1,
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party: relying_party.clone(),
                issuer: issuer_1,
                rp_id_alias_jwt: prepared_id_alias_1.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_1.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_1.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let (get_id_alias_req_2, canister_sig_pk_2) = {
        let prepared_id_alias_2 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req_2,
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party,
                issuer: issuer_2,
                rp_id_alias_jwt: prepared_id_alias_2.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_2.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_2.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let id_alias_credentials_1 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_1)?
            .expect("failed to get id_alias credentials");

    let id_alias_credentials_2 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_2)?
            .expect("failed to get id_alias credentials");

    assert_eq!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_1.issuer_id_alias_credential.id_alias
    );

    assert_eq!(
        id_alias_credentials_2.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.rp_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.issuer_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    let root_pk_raw = extract_raw_root_pk_from_der(&env.root_key().unwrap())
        .expect("Failed decoding IC root key.");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");

    Ok(())
}

#[test]
fn should_get_different_id_alias_for_different_flows() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer-1.com");
    let prepare_id_alias_req = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };

    let (get_id_alias_req_1, canister_sig_pk_1) = {
        let prepared_id_alias_1 = api::vc_mvp::prepare_id_alias(
            &env,
            canister_id,
            principal_1(),
            prepare_id_alias_req.clone(),
        )?
        .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party: relying_party.clone(),
                issuer: issuer.clone(),
                rp_id_alias_jwt: prepared_id_alias_1.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_1.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_1.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let (get_id_alias_req_2, canister_sig_pk_2) = {
        let prepared_id_alias_2 =
            api::vc_mvp::prepare_id_alias(&env, canister_id, principal_1(), prepare_id_alias_req)?
                .expect("Got 'None' from prepare_id_alias");
        (
            GetIdAliasRequest {
                identity_number,
                relying_party,
                issuer,
                rp_id_alias_jwt: prepared_id_alias_2.rp_id_alias_jwt,
                issuer_id_alias_jwt: prepared_id_alias_2.issuer_id_alias_jwt,
            },
            CanisterSigPublicKey::try_from(prepared_id_alias_2.canister_sig_pk_der.as_ref())
                .expect("failed parsing canister sig pk"),
        )
    };

    let id_alias_credentials_1 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_1)?
            .expect("failed to get id_alias credentials");

    let id_alias_credentials_2 =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req_2)?
            .expect("failed to get id_alias credentials");

    assert_eq!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_1.issuer_id_alias_credential.id_alias
    );

    assert_eq!(
        id_alias_credentials_2.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.rp_id_alias_credential.id_alias,
        id_alias_credentials_2.rp_id_alias_credential.id_alias
    );

    assert_ne!(
        id_alias_credentials_1.issuer_id_alias_credential.id_alias,
        id_alias_credentials_2.issuer_id_alias_credential.id_alias
    );

    let root_pk_raw = extract_raw_root_pk_from_der(&env.root_key().unwrap())
        .expect("Failed decoding IC root key.");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_1
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_1.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2.rp_id_alias_credential.credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");
    verify_credential_jws_with_canister_id(
        &id_alias_credentials_2
            .issuer_id_alias_credential
            .credential_jws,
        &canister_sig_pk_2.canister_id,
        &root_pk_raw,
        time(&env),
    )
    .expect("external verification failed");

    Ok(())
}

#[test]
fn should_not_prepare_id_alias_for_different_user() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");

    let result = api::vc_mvp::prepare_id_alias(
        &env,
        canister_id,
        principal_2(),
        PrepareIdAliasRequest {
            identity_number, // belongs to principal_1
            relying_party,
            issuer,
        },
    )?;
    assert!(matches!(result, Err(PrepareIdAliasError::Unauthorized(_))));
    Ok(())
}

#[test]
fn should_not_get_id_alias_for_different_user() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");

    api::vc_mvp::prepare_id_alias(
        &env,
        canister_id,
        principal_1(),
        PrepareIdAliasRequest {
            identity_number,
            relying_party: relying_party.clone(),
            issuer: issuer.clone(),
        },
    )?
    .expect("prepare id_alias failed");

    let response = api::vc_mvp::get_id_alias(
        &env,
        canister_id,
        principal_2(),
        GetIdAliasRequest {
            identity_number, // belongs to principal_1
            relying_party,
            issuer,
            rp_id_alias_jwt: "dummy_jwt".to_string(),
            issuer_id_alias_jwt: "another_dummy_jwt".to_string(),
        },
    )?;

    assert!(matches!(response, Err(GetIdAliasError::Unauthorized(_))));
    Ok(())
}

#[test]
fn should_not_get_id_alias_if_not_prepared() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");

    let response = api::vc_mvp::get_id_alias(
        &env,
        canister_id,
        principal_1(),
        GetIdAliasRequest {
            identity_number,
            relying_party,
            issuer,
            rp_id_alias_jwt: "dummy jwt".to_string(),
            issuer_id_alias_jwt: "another dummy jwt".to_string(),
        },
    )?;

    assert!(matches!(
        response,
        Err(GetIdAliasError::NoSuchCredentials(_))
    ));
    Ok(())
}

/// Verifies that there is a graceful failure if II gets upgraded between prepare_id_alias
/// and get_id_alias.
#[test]
fn should_not_get_prepared_id_alias_after_ii_upgrade() -> Result<(), RejectResponse> {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");
    let prepare_id_alias_req = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };

    let prepared_id_alias = api::vc_mvp::prepare_id_alias(
        &env,
        canister_id,
        principal_1(),
        prepare_id_alias_req.clone(),
    )?
    .expect("prepare id_alias failed");

    // upgrade, even with the same WASM clears non-stable memory
    upgrade_ii_canister(&env, canister_id, II_WASM.clone());

    let get_id_alias_req = GetIdAliasRequest {
        identity_number,
        relying_party,
        issuer,
        rp_id_alias_jwt: prepared_id_alias.rp_id_alias_jwt,
        issuer_id_alias_jwt: prepared_id_alias.issuer_id_alias_jwt,
    };
    let response = api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req)?;
    assert!(matches!(
        response,
        Err(GetIdAliasError::NoSuchCredentials(_))
    ));
    Ok(())
}

#[test]
#[should_panic(expected = "id_alias signature invalid")]
fn should_not_validate_id_alias_with_wrong_canister_key() {
    let env = env();
    let canister_id = install_ii_with_archive(&env, None, None);
    let identity_number = flows::register_anchor(&env, canister_id);
    let relying_party = FrontendHostname::from("https://some-dapp.com");
    let issuer = FrontendHostname::from("https://some-issuer.com");
    let prepare_id_alias_req = PrepareIdAliasRequest {
        identity_number,
        relying_party: relying_party.clone(),
        issuer: issuer.clone(),
    };

    let prepared_id_alias = api::vc_mvp::prepare_id_alias(
        &env,
        canister_id,
        principal_1(),
        prepare_id_alias_req.clone(),
    )
    .expect("Result of prepare_id_alias is not Ok")
    .expect("prepare_id_alias failed");

    let get_id_alias_req = GetIdAliasRequest {
        identity_number,
        relying_party,
        issuer,
        rp_id_alias_jwt: prepared_id_alias.rp_id_alias_jwt,
        issuer_id_alias_jwt: prepared_id_alias.issuer_id_alias_jwt,
    };

    let id_alias_credentials =
        api::vc_mvp::get_id_alias(&env, canister_id, principal_1(), get_id_alias_req)
            .expect("Result of get_id_alias is not Ok")
            .expect("get_id_alias failed");

    assert_eq!(
        id_alias_credentials.rp_id_alias_credential.id_alias,
        id_alias_credentials.issuer_id_alias_credential.id_alias
    );

    let root_key = env.root_key().unwrap();
    verify_id_alias_credential_via_env(
        &env,
        prepared_id_alias.canister_sig_pk_der.clone(),
        &id_alias_credentials.rp_id_alias_credential,
        &root_key,
    );
    verify_id_alias_credential_via_env(
        &env,
        prepared_id_alias.canister_sig_pk_der.clone(),
        &id_alias_credentials.issuer_id_alias_credential,
        &root_key,
    );

    let mut bad_canister_sig_key = prepared_id_alias.canister_sig_pk_der.clone();
    let index = prepared_id_alias.canister_sig_pk_der.as_ref().len() - 1;
    let last_byte = bad_canister_sig_key.as_ref()[index];
    bad_canister_sig_key.as_mut()[index] = last_byte + 1;
    assert_ne!(prepared_id_alias.canister_sig_pk_der, bad_canister_sig_key);

    verify_id_alias_credential_via_env(
        &env,
        bad_canister_sig_key,
        &id_alias_credentials.rp_id_alias_credential,
        &root_key,
    );
}
