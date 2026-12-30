//! The parts of JOSE that OpenID sign-in needs: the keys that verify an RS256
//! JWT (RFC 7517) and the compact JWS form a JWT comes in (RFC 7515).

use base64::prelude::BASE64_URL_SAFE_NO_PAD;
use base64::Engine;
use serde::de::IgnoredAny;
use serde::{Deserialize, Serialize};

/// The only signature algorithm a JWT is accepted with.
pub const RS256: &str = "RS256";

/// The `use` value of a key that verifies signatures.
pub const SIGNATURE_USE: &str = "sig";

/// A JSON Web Key, reduced to the fields that verifying a JWT reads. Every
/// other field is dropped when it is parsed. A key of any type parses, so that
/// one II can't use doesn't fail its whole key set.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct Jwk {
    kty: String,
    #[serde(rename = "use", skip_serializing_if = "Option::is_none")]
    use_: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    alg: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    kid: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    n: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    e: Option<String>,
}

/// The base64url encoded modulus and public exponent of an RSA key.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RsaParams<'a> {
    pub n: &'a str,
    pub e: &'a str,
}

impl Jwk {
    pub fn kid(&self) -> Option<&str> {
        self.kid.as_deref()
    }

    pub fn alg(&self) -> Option<&str> {
        self.alg.as_deref()
    }

    pub fn use_(&self) -> Option<&str> {
        self.use_.as_deref()
    }

    /// The parameters of an RSA key, or `None` for a key of another type and
    /// for an incomplete one.
    pub fn rsa_params(&self) -> Option<RsaParams<'_>> {
        if self.kty != "RSA" {
            return None;
        }
        Some(RsaParams {
            n: self.n.as_deref()?,
            e: self.e.as_deref()?,
        })
    }

    /// The same key without its `use`.
    pub fn without_use(&self) -> Self {
        Self {
            use_: None,
            ..self.clone()
        }
    }
}

/// The header of a [`CompactJws`]. `crit` and `b64` are only read to refuse
/// them: they change how a JWS must be processed.
#[derive(Deserialize)]
struct JwsHeader {
    alg: Option<String>,
    kid: Option<String>,
    crit: Option<IgnoredAny>,
    b64: Option<IgnoredAny>,
}

/// A decoded compact JWS. Decoding does not verify the signature.
pub struct CompactJws<'a> {
    header: JwsHeader,
    pub signing_input: &'a [u8],
    pub claims: Vec<u8>,
    pub signature: Vec<u8>,
}

impl<'a> CompactJws<'a> {
    pub fn decode(jws: &'a str) -> Result<Self, &'static str> {
        let (signing_input, signature) = jws.rsplit_once('.').ok_or("missing signature")?;
        let (header, claims) = signing_input.split_once('.').ok_or("missing claims")?;
        if claims.is_empty() {
            return Err("missing claims");
        }
        let header: JwsHeader = serde_json::from_slice(&decode_base64url(header)?)
            .map_err(|_| "header is not valid JSON")?;
        if header.crit.is_some() || header.b64.is_some() {
            return Err("unsupported header parameter");
        }
        Ok(Self {
            header,
            signing_input: signing_input.as_bytes(),
            claims: decode_base64url(claims)?,
            signature: decode_base64url(signature)?,
        })
    }

    pub fn kid(&self) -> Option<&str> {
        self.header.kid.as_deref()
    }

    pub fn alg(&self) -> Option<&str> {
        self.header.alg.as_deref()
    }
}

fn decode_base64url(value: &str) -> Result<Vec<u8>, &'static str> {
    BASE64_URL_SAFE_NO_PAD
        .decode(value)
        .map_err(|_| "invalid base64url")
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn encode(value: &str) -> String {
        BASE64_URL_SAFE_NO_PAD.encode(value)
    }

    fn jws_with_header(header: &str) -> String {
        format!("{}.{}.{}", encode(header), encode("{}"), encode("sig"))
    }

    #[test]
    fn decodes_the_parts_of_a_jws() {
        let jws = jws_with_header(r#"{"alg":"RS256","kid":"key","typ":"JWT"}"#);
        let decoded = CompactJws::decode(&jws).unwrap();
        assert_eq!(decoded.alg(), Some(RS256));
        assert_eq!(decoded.kid(), Some("key"));
        assert_eq!(decoded.claims, b"{}");
        assert_eq!(decoded.signature, b"sig");
        assert_eq!(
            decoded.signing_input,
            &jws.as_bytes()[..jws.rfind('.').unwrap()]
        );
    }

    #[test]
    fn refuses_malformed_jws() {
        let valid = jws_with_header(r#"{"alg":"RS256"}"#);
        let header = encode(r#"{"alg":"RS256"}"#);
        for jws in [
            String::new(),
            header.clone(),
            format!("{header}.{}", encode("{}")),
            format!("{header}..{}", encode("sig")),
            format!("{valid}.{}", encode("sig")),
            format!("{valid}="),
            format!("{valid}+"),
            jws_with_header("not json"),
            jws_with_header(r#"{"alg":"RS256","alg":"none"}"#),
        ] {
            assert!(CompactJws::decode(&jws).is_err(), "{jws}");
        }
    }

    #[test]
    fn refuses_headers_that_change_the_processing() {
        for header in [
            r#"{"alg":"RS256","crit":["exp"],"exp":1}"#,
            r#"{"alg":"RS256","crit":[]}"#,
            r#"{"alg":"RS256","b64":false,"crit":["b64"]}"#,
            r#"{"alg":"RS256","b64":true}"#,
        ] {
            assert!(
                CompactJws::decode(&jws_with_header(header)).is_err(),
                "{header}"
            );
        }
    }

    #[test]
    fn keeps_only_the_fields_that_verification_reads() {
        let jwk: Jwk = serde_json::from_value(json!({
            "kty": "RSA", "use": "sig", "alg": "RS256", "kid": "key", "n": "n", "e": "AQAB",
            "x5t": "thumbprint", "x5c": ["certificate"], "d": "private",
        }))
        .unwrap();
        assert_eq!(
            serde_json::to_value(&jwk).unwrap(),
            json!({
                "kty": "RSA", "use": "sig", "alg": "RS256", "kid": "key", "n": "n", "e": "AQAB",
            })
        );
    }

    #[test]
    fn a_key_that_is_not_a_complete_rsa_key_has_no_rsa_params() {
        for key in [
            json!({ "kty": "EC", "kid": "key", "crv": "P-256", "x": "x", "y": "y" }),
            json!({ "kty": "AKP", "kid": "key", "pub": "pub" }),
            json!({ "kty": "oct", "kid": "key", "n": "n", "e": "AQAB" }),
            json!({ "kty": "RSA", "kid": "key", "n": "n" }),
            json!({ "kty": "RSA", "kid": "key", "e": "AQAB" }),
        ] {
            let jwk: Jwk = serde_json::from_value(key).unwrap();
            assert_eq!(jwk.kid(), Some("key"));
            assert_eq!(jwk.rsa_params(), None);
        }
    }

    #[test]
    fn refuses_a_key_without_a_type() {
        let key = json!({ "kid": "key", "n": "n", "e": "AQAB" });
        assert!(serde_json::from_value::<Jwk>(key).is_err());
    }
}
