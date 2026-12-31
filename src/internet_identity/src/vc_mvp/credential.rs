//! The JWTs II signs for the verifiable credentials flow, with a canister
//! signature (`IcCs`) in place of an ordinary JWS signature. See
//! `docs/vc-spec.md`.

use base64::prelude::BASE64_URL_SAFE_NO_PAD;
use base64::Engine;
use candid::Principal;
use ic_canister_sig_creation::{CanisterSigPublicKey, CANISTER_SIG_PK_DER_PREFIX_LENGTH};
use serde::{Deserialize, Serialize};

pub const CREDENTIAL_URL_PREFIX: &str = "data:text/plain;charset=UTF-8,";
pub const SIGNING_INPUT_DOMAIN: &[u8] = b"iccs_verifiable_credential";

const ISSUER_URL: &str = "https://identity.ic0.app/";
const CANISTER_SIG_ALG: &str = "IcCs";

/// The claims of an `InternetIdentityIdAlias` credential.
pub struct IdAliasClaims<'a> {
    pub id_alias: Principal,
    pub id_dapp: Principal,
    pub derivation_origin: &'a str,
    pub credential_id: &'a str,
    pub issued_at_secs: u64,
    pub expires_at_secs: u64,
}

#[derive(Serialize)]
struct Claims<'a> {
    exp: u64,
    iss: &'static str,
    nbf: u64,
    jti: &'a str,
    sub: String,
    vc: Credential<'a>,
}

#[derive(Serialize)]
struct Credential<'a> {
    #[serde(rename = "@context")]
    context: &'static str,
    #[serde(rename = "type")]
    types: [&'static str; 2],
    #[serde(rename = "credentialSubject")]
    subject: Subject<'a>,
}

#[derive(Serialize)]
struct Subject<'a> {
    #[serde(rename = "InternetIdentityIdAlias")]
    id_alias: IdAlias<'a>,
}

#[derive(Serialize)]
struct IdAlias<'a> {
    #[serde(rename = "derivationOrigin")]
    derivation_origin: &'a str,
    #[serde(rename = "hasIdAlias")]
    has_id_alias: String,
}

#[derive(Serialize)]
struct Header<'a> {
    jwk: CanisterSigJwk,
    kid: String,
    alg: &'a str,
}

#[derive(Serialize, Deserialize)]
struct CanisterSigJwk {
    kty: String,
    alg: String,
    k: String,
}

#[derive(Deserialize)]
struct KeyHeader {
    jwk: CanisterSigJwk,
}

/// The bytes that II signs for the credential: its encoded header and claims.
pub fn signing_input(
    claims: &IdAliasClaims,
    canister_sig_pk: &CanisterSigPublicKey,
) -> Result<String, String> {
    let header = Header {
        jwk: CanisterSigJwk {
            kty: "oct".to_string(),
            alg: CANISTER_SIG_ALG.to_string(),
            k: BASE64_URL_SAFE_NO_PAD.encode(canister_sig_pk.to_der()),
        },
        kid: did_for_principal(canister_sig_pk.canister_id),
        alg: CANISTER_SIG_ALG,
    };
    let claims = Claims {
        exp: claims.expires_at_secs,
        iss: ISSUER_URL,
        nbf: claims.issued_at_secs,
        jti: claims.credential_id,
        sub: did_for_principal(claims.id_dapp),
        vc: Credential {
            context: "https://www.w3.org/2018/credentials/v1",
            types: ["VerifiableCredential", "InternetIdentityIdAlias"],
            subject: Subject {
                id_alias: IdAlias {
                    derivation_origin: claims.derivation_origin,
                    has_id_alias: claims.id_alias.to_text(),
                },
            },
        },
    };
    Ok(format!(
        "{}.{}",
        encode_json(&header)?,
        encode_json(&claims)?
    ))
}

/// The complete JWS for a [`signing_input`] and the signature over it.
pub fn jws(signing_input: &str, signature: &[u8]) -> String {
    format!(
        "{signing_input}.{}",
        BASE64_URL_SAFE_NO_PAD.encode(signature)
    )
}

/// The canister signature public key in the header of a [`signing_input`],
/// which comes back to II from the caller.
pub fn canister_sig_pk(signing_input: &str) -> Result<CanisterSigPublicKey, String> {
    let (header, _) = signing_input
        .split_once('.')
        .ok_or("signing input has no claims")?;
    let header = BASE64_URL_SAFE_NO_PAD
        .decode(header)
        .map_err(|e| format!("invalid header encoding: {e}"))?;
    let KeyHeader { jwk } =
        serde_json::from_slice(&header).map_err(|e| format!("invalid header: {e}"))?;
    if jwk.kty != "oct" || jwk.alg != CANISTER_SIG_ALG {
        return Err("header has no canister signature key".to_string());
    }
    let der = BASE64_URL_SAFE_NO_PAD
        .decode(&jwk.k)
        .map_err(|e| format!("invalid key encoding: {e}"))?;
    // `CanisterSigPublicKey` panics on a key shorter than its DER prefix.
    if der.len() <= CANISTER_SIG_PK_DER_PREFIX_LENGTH {
        return Err("canister signature key is too short".to_string());
    }
    CanisterSigPublicKey::try_from(der.as_slice())
}

fn did_for_principal(principal: Principal) -> String {
    format!("did:icp:{principal}")
}

fn encode_json(value: &impl Serialize) -> Result<String, String> {
    serde_json::to_vec(value)
        .map(|json| BASE64_URL_SAFE_NO_PAD.encode(json))
        .map_err(|e| format!("failed to encode: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn key() -> CanisterSigPublicKey {
        CanisterSigPublicKey::new(Principal::from_slice(&[1; 10]), vec![2; 32])
    }

    fn decode(part: &str) -> String {
        String::from_utf8(BASE64_URL_SAFE_NO_PAD.decode(part).unwrap()).unwrap()
    }

    fn signing_input_with_key(kty: &str, alg: &str, der: &[u8]) -> String {
        let k = BASE64_URL_SAFE_NO_PAD.encode(der);
        let header = format!(r#"{{"jwk":{{"kty":"{kty}","alg":"{alg}","k":"{k}"}}}}"#);
        format!("{}.e30", BASE64_URL_SAFE_NO_PAD.encode(header))
    }

    #[test]
    fn encodes_the_header_and_claims_of_an_id_alias() {
        let claims = IdAliasClaims {
            id_alias: Principal::from_slice(&[3; 29]),
            id_dapp: Principal::from_slice(&[4; 29]),
            derivation_origin: "https://some-dapp.com",
            credential_id: "data:text/plain;charset=UTF-8,timestamp_ns:1",
            issued_at_secs: 100,
            expires_at_secs: 1000,
        };
        let signing_input = signing_input(&claims, &key()).unwrap();
        let (header, payload) = signing_input.split_once('.').unwrap();

        assert_eq!(
            decode(header),
            format!(
                r#"{{"jwk":{{"kty":"oct","alg":"IcCs","k":"{}"}},"kid":"did:icp:{}","alg":"IcCs"}}"#,
                BASE64_URL_SAFE_NO_PAD.encode(key().to_der()),
                key().canister_id
            )
        );
        assert_eq!(
            decode(payload),
            format!(
                concat!(
                    r#"{{"exp":1000,"iss":"https://identity.ic0.app/","nbf":100,"#,
                    r#""jti":"data:text/plain;charset=UTF-8,timestamp_ns:1","#,
                    r#""sub":"did:icp:{}","#,
                    r#""vc":{{"@context":"https://www.w3.org/2018/credentials/v1","#,
                    r#""type":["VerifiableCredential","InternetIdentityIdAlias"],"#,
                    r#""credentialSubject":{{"InternetIdentityIdAlias":{{"#,
                    r#""derivationOrigin":"https://some-dapp.com","hasIdAlias":"{}"}}}}}}}}"#
                ),
                claims.id_dapp, claims.id_alias
            )
        );
        assert_eq!(canister_sig_pk(&signing_input), Ok(key()));
        assert_eq!(jws(&signing_input, b"sig"), format!("{signing_input}.c2ln"));
    }

    #[test]
    fn refuses_a_header_without_a_canister_signature_key() {
        let der = key().to_der();
        for signing_input in [
            String::new(),
            "e30".to_string(),
            "e30.e30".to_string(),
            "e30=.e30".to_string(),
            signing_input_with_key("RSA", "IcCs", &der),
            signing_input_with_key("oct", "HS256", &der),
            signing_input_with_key("oct", "IcCs", &[]),
            signing_input_with_key("oct", "IcCs", &der[..1]),
            signing_input_with_key("oct", "IcCs", &der[..19]),
            signing_input_with_key("oct", "IcCs", &der[..25]),
        ] {
            assert!(canister_sig_pk(&signing_input).is_err(), "{signing_input}");
        }
    }
}
