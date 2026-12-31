use crate::delegation::check_frontend_length;
use crate::{delegation, random_salt, state, update_root_hash, MINUTE_NS};
use candid::Principal;
use ic_canister_sig_creation::signature_map::CanisterSigInputs;
use ic_canister_sig_creation::CanisterSigPublicKey;
use ic_cdk::api::time;
use ic_certification::Hash;
use internet_identity_interface::internet_identity::types::vc_mvp::{
    GetIdAliasError, IdAliasCredentials, PreparedIdAlias, SignedIdAlias,
};
use internet_identity_interface::internet_identity::types::{FrontendHostname, IdentityNumber};
use serde_bytes::ByteBuf;
use sha2::{Digest, Sha256};

mod credential;

use credential::{IdAliasClaims, CREDENTIAL_URL_PREFIX, SIGNING_INPUT_DOMAIN};

pub struct AliasTuple {
    /// A temporary identity, used in attribute sharing flow.
    pub id_alias: Principal,
    /// An identity under which a user is known to a dapp.
    pub id_dapp: Principal,
    /// The derivation origin of the id_dapp
    pub derivation_origin: String,
}

// The expiration of id_alias verifiable credentials.
const ID_ALIAS_VC_EXPIRATION_PERIOD_NS: u64 = 15 * MINUTE_NS;

pub struct InvolvedDapps {
    pub(crate) relying_party: FrontendHostname,
    pub(crate) issuer: FrontendHostname,
}

pub async fn prepare_id_alias(
    identity_number: IdentityNumber,
    dapps: InvolvedDapps,
) -> PreparedIdAlias {
    check_frontend_length(&dapps.relying_party);
    check_frontend_length(&dapps.issuer);

    let seed = random_salt().await;
    let canister_sig_pk = CanisterSigPublicKey::new(ic_cdk::id(), seed.to_vec());
    let id_alias_principal = Principal::self_authenticating(canister_sig_pk.to_der());

    let rp_tuple = AliasTuple {
        id_alias: id_alias_principal,
        id_dapp: delegation::get_principal(identity_number, dapps.relying_party.clone()),
        derivation_origin: dapps.relying_party.clone(),
    };
    let issuer_tuple = AliasTuple {
        id_alias: id_alias_principal,
        id_dapp: delegation::get_principal(identity_number, dapps.issuer.clone()),
        derivation_origin: dapps.issuer.clone(),
    };

    // rp_signing_input is sent to the relying party.
    // The relying party needs to have the derivation origin to confirm where the principal is derived from.
    let rp_signing_input = id_alias_signing_input(&rp_tuple, &canister_sig_pk);
    // issuer_signing_input is sent to the relying party.
    // The issuer needs to have the derivation origin to confirm where the principal is derived from.
    let issuer_signing_input = id_alias_signing_input(&issuer_tuple, &canister_sig_pk);
    state::signature_map_mut(|sigs| {
        sigs.add_signature(&CanisterSigInputs {
            domain: SIGNING_INPUT_DOMAIN,
            seed: &seed,
            message: rp_signing_input.as_bytes(),
        });
        sigs.add_signature(&CanisterSigInputs {
            domain: SIGNING_INPUT_DOMAIN,
            seed: &seed,
            message: issuer_signing_input.as_bytes(),
        });
    });
    update_root_hash();

    state::usage_metrics_mut(|metrics| {
        metrics.prepare_id_alias_counter += 1;
    });

    PreparedIdAlias {
        canister_sig_pk_der: ByteBuf::from(canister_sig_pk.to_der()),
        rp_id_alias_jwt: rp_signing_input,
        issuer_id_alias_jwt: issuer_signing_input,
    }
}

pub fn get_id_alias(
    identity_number: IdentityNumber,
    dapps: InvolvedDapps,
    rp_id_alias_jwt: &str,
    issuer_id_alias_jwt: &str,
) -> Result<IdAliasCredentials, GetIdAliasError> {
    check_frontend_length(&dapps.relying_party);
    check_frontend_length(&dapps.issuer);

    state::assets_and_signatures(|cert_assets, sigs| {
        let canister_sig_pk = credential::canister_sig_pk(rp_id_alias_jwt)
            .map_err(GetIdAliasError::NoSuchCredentials)?;
        let seed = canister_sig_pk.seed.as_slice();

        let id_alias_principal = Principal::self_authenticating(canister_sig_pk.to_der());
        let id_rp = delegation::get_principal(identity_number, dapps.relying_party.clone());
        let id_issuer = delegation::get_principal(identity_number, dapps.issuer.clone());

        let rp_sig_inputs = CanisterSigInputs {
            domain: SIGNING_INPUT_DOMAIN,
            seed,
            message: rp_id_alias_jwt.as_bytes(),
        };
        let rp_sig = sigs
            .get_signature_as_cbor(&rp_sig_inputs, Some(cert_assets.root_hash()))
            .map_err(|err| {
                GetIdAliasError::NoSuchCredentials(format!("rp_sig not found: {err}"))
            })?;
        let rp_jws = credential::jws(rp_id_alias_jwt, &rp_sig);

        let issuer_sig_inputs = CanisterSigInputs {
            domain: SIGNING_INPUT_DOMAIN,
            seed,
            message: issuer_id_alias_jwt.as_bytes(),
        };
        let issuer_sig = sigs
            .get_signature_as_cbor(&issuer_sig_inputs, Some(cert_assets.root_hash()))
            .map_err(|err| {
                GetIdAliasError::NoSuchCredentials(format!("issuer_sig not found: {err}"))
            })?;
        let issuer_jws = credential::jws(issuer_id_alias_jwt, &issuer_sig);

        Ok(IdAliasCredentials {
            rp_id_alias_credential: SignedIdAlias {
                id_alias: id_alias_principal,
                id_dapp: id_rp,
                credential_jws: rp_jws,
            },
            issuer_id_alias_credential: SignedIdAlias {
                id_alias: id_alias_principal,
                id_dapp: id_issuer,
                credential_jws: issuer_jws,
            },
        })
    })
}

fn id_alias_signing_input(
    alias_tuple: &AliasTuple,
    canister_sig_pk: &CanisterSigPublicKey,
) -> String {
    let now_ns = time();
    credential::signing_input(
        &IdAliasClaims {
            id_alias: alias_tuple.id_alias,
            id_dapp: alias_tuple.id_dapp,
            derivation_origin: &alias_tuple.derivation_origin,
            credential_id: &prepare_credential_id_new(alias_tuple),
            issued_at_secs: now_ns / 1_000_000_000,
            expires_at_secs: (now_ns + ID_ALIAS_VC_EXPIRATION_PERIOD_NS) / 1_000_000_000,
        },
        canister_sig_pk,
    )
    .expect("failed encoding the credential")
}

// Prepares a unique id for the given alias_tuple.
// The returned URL has the format: "data:text/plain;charset=UTF-8,timestamp_sec:...,alias_hash:..."
fn prepare_credential_id_new(alias_tuple: &AliasTuple) -> String {
    let timestamp = format!("timestamp_ns:{}", time());
    let mut hasher = Sha256::new();
    hasher.update("id_dapp=");
    hasher.update(alias_tuple.id_dapp.to_text());
    hasher.update(",id_alias=");
    hasher.update(alias_tuple.id_alias.to_text());
    let hash: Hash = hasher.finalize().into();
    let alias_hash = format!("alias_hash:{}", hex::encode(hash));
    format!("{CREDENTIAL_URL_PREFIX}{timestamp},{alias_hash}")
}
