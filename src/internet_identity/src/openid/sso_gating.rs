//! Per-app SSO gating. An org registers Internet Identity as one OIDC client
//! (the *II client*) — the one a user's anchor is keyed on — plus optional
//! *per-app* clients, one per gated dapp.
//!
//! The problem: a gated dapp signs in against its own per-app client, so the
//! token's identity (`aud`, and for pairwise orgs like Entra the `sub`) is
//! scoped to that client, not the II client the anchor is keyed on. A gated
//! login therefore can't be matched to the anchor directly.
//!
//! This file bridges the two: (a) it verifies the SSO JWT against the client the
//! origin resolves to (the gate), then (b) maps the login to the II-client
//! identity via the storage-maintained SSO stable-id index — keyed on the
//! II-client credential's cross-client-stable `stable_id`, which the anchor
//! `write()` reconciles into the index.
//!
//! The gate only proves the token is genuine for its client; the mapping picks
//! which anchor the login controls, so it is the security-critical step. It
//! relabels `aud` to the II client, scoped to `sso_domain`: a gated login
//! resolves only to an identity established (via a non-gated login) through the
//! same domain. Without that scope an issuer with a cross-client-stable `sub`
//! (e.g. Google) would let an attacker's domain relabel a victim's sign-in onto
//! the victim's anchor. A foreign domain matches nothing and fails safe.

use super::{sso, verify, Cached, Domain, OpenIDJWTVerificationError, OpenIdCredential};
use crate::origin::ApplicationOrigin;
use crate::state;
use internet_identity_interface::internet_identity::types::openid::OpenIdDelegationError;
use internet_identity_interface::internet_identity::types::{AnchorNumber, IdRegFinishError};

/// A verified SSO login. `credential.aud` is the resolved (per-app or II)
/// client; `ii_client_id` is always the II client, on which identity is keyed.
#[derive(Debug)]
pub struct VerifiedSsoLogin {
    pub credential: OpenIdCredential,
    pub ii_client_id: String,
    pub stable_identifier_claim: String,
    /// The cross-client-stable identifier; `None` when the claim is `sub`.
    pub stable_id: Option<String>,
    /// The org's session length in nanoseconds, captured here while the
    /// discovery cache is warm so later paths never have to re-read it.
    pub session_max_age_ns: u64,
}

impl VerifiedSsoLogin {
    /// The login used a per-app client (its `sub` is scoped to that client and
    /// must be bridged via the stable-id index), not the org's II client.
    fn is_gated(&self) -> bool {
        self.credential.aud != self.ii_client_id
    }
}

/// Verify an SSO JWT and enforce the gate: the JWT's `aud` must match the client
/// the origin resolves to, so no delegation is minted for a token issued for a
/// different app. `Ok(Cached::Pending)` means discovery/JWKS isn't cached yet —
/// drive it via [`super::prefetch_sso`], then retry.
pub fn verify_sso_jwt(
    jwt: &str,
    salt: &[u8; 32],
    discovery_domain: &Domain,
    origin: &ApplicationOrigin,
) -> Result<Cached<VerifiedSsoLogin>, OpenIDJWTVerificationError> {
    let discovery_config = match sso::peek_discovery(discovery_domain) {
        Cached::Pending => return Ok(Cached::Pending),
        Cached::Ready(discovery_config) => discovery_config,
    };

    let expected_client = discovery_config
        .resolve_client_for_origin(origin)
        .map_err(|forbidden| denied_origin_error(&forbidden, origin, discovery_domain))?;

    let keys = match sso::read_jwks(&discovery_config.jwks_uri) {
        Cached::Pending => return Ok(Cached::Pending),
        Cached::Ready(keys) => keys,
    };

    let descriptor = verify::Descriptor {
        issuer: discovery_config.issuer.clone(),
        client_id: expected_client.clone(),
        sso: Some(verify::SsoProvider {
            domain: discovery_domain.clone(),
            name: discovery_config.name.clone(),
            stable_identifier_claim: sso::non_default_stable_claim(
                &discovery_config.stable_identifier_claim,
            ),
        }),
    };
    // `verify_and_build` extracts the stable id (and enforces its length cap)
    // from the claim above, so the credential already carries it.
    let credential = verify::verify_and_build(jwt, &descriptor, &keys, salt)?;

    Ok(Cached::Ready(VerifiedSsoLogin {
        stable_id: credential.stable_id.clone(),
        credential,
        ii_client_id: discovery_config.client_id,
        stable_identifier_claim: discovery_config.stable_identifier_claim,
        session_max_age_ns: discovery_config.session_max_age_ns,
    }))
}

fn denied_origin_error(
    forbidden: &sso::Forbidden,
    origin: &ApplicationOrigin,
    discovery_domain: &Domain,
) -> OpenIDJWTVerificationError {
    use sso::Forbidden::*;
    let reason = match forbidden {
        Unlisted => "it is not listed in app_clients and gate_all_apps is set",
        ConflictingClients => "app_clients lists it under different client ids",
    };
    OpenIDJWTVerificationError::GenericError(format!(
        "origin '{origin}' is denied for domain '{discovery_domain}': {reason}"
    ))
}

pub struct SsoResolvedIdentity {
    /// II-client-keyed credential to store: `aud` is the II client. For a
    /// non-`sub` org it carries `stable_id = Some(oid)` so the anchor `write()`
    /// (re)establishes the SSO stable-id index entry; the gated resolve below
    /// sets the same value so re-writing the II-client credential leaves the
    /// index unchanged.
    pub credential: OpenIdCredential,
}

/// Resolve a verified SSO login to the II-client identity the anchor is keyed
/// on. Read-only. A *gated* login (per-app `aud`) is relabeled to the II client
/// via [`resolve_gated_ii_client_sub`], which succeeds only if that identity was
/// established through the same discovery domain — else `Err(NoSuchAnchor)`, so
/// it can't be relabeled onto an unrelated anchor. A non-gated login resolves to
/// its own `sub`. The caller persists `credential` via anchor `write()`, which
/// reconciles the stable-id index.
pub fn resolve_ii_client_identity(
    verification: &VerifiedSsoLogin,
) -> Result<SsoResolvedIdentity, OpenIdDelegationError> {
    let is_sub = verification.stable_identifier_claim == sso::DEFAULT_STABLE_IDENTIFIER_CLAIM;
    // Non-`sub` orgs carry a cross-client-stable id on the II-client credential;
    // `sub` orgs key on the token `sub` directly and carry none.
    let stable_id = if is_sub {
        None
    } else {
        Some(
            verification
                .stable_id
                .clone()
                .ok_or(OpenIdDelegationError::JwtVerificationFailed)?,
        )
    };

    let ii_client_sub = if verification.is_gated() {
        resolve_gated_ii_client_sub(verification, stable_id.as_deref())
            .ok_or(OpenIdDelegationError::NoSuchAnchor)?
    } else {
        verification.credential.sub.clone()
    };

    let credential = OpenIdCredential {
        aud: verification.ii_client_id.clone(),
        sub: ii_client_sub,
        stable_id,
        ..verification.credential.clone()
    };
    Ok(SsoResolvedIdentity { credential })
}

/// Resolve the II-client `sub` for a *gated* login, scoped to its discovery
/// domain — the check that blocks the cross-domain relabel. Returns `Some` only
/// if an II-client identity for `(iss, ii_client_id)` was established through
/// `sso_domain`:
///   - non-`sub` orgs bridge via the domain-scoped stable-id index
///     ([`ii_client_sub_on_anchor`]); the per-app `sub` differs from the II one.
///   - `sub` orgs share one `sub` across clients, so the domain check in
///     [`anchor_established_through_domain`] is the only thing making it safe.
///
/// `None` (→ `NoSuchAnchor`) when none exists: sign in normally first.
fn resolve_gated_ii_client_sub(
    verification: &VerifiedSsoLogin,
    stable_id: Option<&str>,
) -> Option<String> {
    let sso_domain = verification.credential.sso_domain.as_ref()?.as_str();
    let iss = &verification.credential.iss;
    let ii_client_id = &verification.ii_client_id;
    match stable_id {
        Some(stable_id) => {
            let anchor = state::storage_borrow(|storage| {
                storage.lookup_anchor_by_sso_stable_id(sso_domain, iss, ii_client_id, stable_id)
            })?;
            ii_client_sub_on_anchor(anchor, sso_domain, iss, ii_client_id, stable_id)
        }
        None => {
            let sub = &verification.credential.sub;
            if anchor_established_through_domain(sso_domain, iss, ii_client_id, sub) {
                Some(sub.clone())
            } else {
                None
            }
        }
    }
}

/// Non-`sub` counterpart to [`anchor_established_through_domain`]: return the
/// `sub` of the II-client credential matching the full index key
/// `(sso_domain, iss, ii_client_id, stable_id)`. `sso_domain` scopes resolution
/// to the establishing domain; `stable_id` disambiguates when one anchor linked
/// several accounts under the same `(sso_domain, iss, ii_client_id)` (the seed is
/// keyed on `sub`, so the wrong one mints the wrong principal). `None` if the
/// credential is gone → fail safe.
fn ii_client_sub_on_anchor(
    anchor_number: AnchorNumber,
    sso_domain: &str,
    iss: &str,
    ii_client_id: &str,
    stable_id: &str,
) -> Option<String> {
    state::storage_borrow(|storage| {
        let anchor = storage.read(anchor_number).ok()?;
        anchor
            .openid_credentials()
            .iter()
            .find(|cred| {
                cred.iss == iss
                    && cred.aud == ii_client_id
                    && cred.sso_domain.as_ref().map(Domain::as_str) == Some(sso_domain)
                    && cred.stable_id.as_deref() == Some(stable_id)
            })
            .map(|cred| cred.sub.clone())
    })
}

/// The `sub`-org lookup: is there an anchor with an II-client credential
/// `(iss, sub, ii_client_id)` established through this `sso_domain`? For a `sub`
/// org the per-app token's `sub` already equals the II-client `sub` (one `sub`
/// across clients, e.g. Google), so the token carries everything the lookup needs.
fn anchor_established_through_domain(
    sso_domain: &str,
    iss: &str,
    ii_client_id: &str,
    sub: &str,
) -> bool {
    let key = (iss.to_string(), sub.to_string(), ii_client_id.to_string());
    state::storage_borrow(|storage| {
        storage
            .lookup_anchor_with_openid_credential(&key, Some(sso_domain))
            .is_some()
    })
}

/// Verify an SSO JWT for registration, returning the II-client-keyed credential to
/// store — a first gated login registers under the II client, never a
/// per-app one. Fails safe: a non-`sub` per-app token with no bridge yet returns
/// an error and stores nothing.
pub fn verify_sso_for_registration(
    jwt: &str,
    salt: &[u8; 32],
    discovery_domain: &Domain,
    origin: &ApplicationOrigin,
) -> Result<Cached<OpenIdCredential>, IdRegFinishError> {
    let verification_outcome = match verify_sso_jwt(jwt, salt, discovery_domain, origin) {
        Ok(Cached::Pending) => return Ok(Cached::Pending),
        Ok(Cached::Ready(verification)) => verification,
        Err(err) => return Err(err.into()),
    };
    match resolve_ii_client_identity(&verification_outcome) {
        // The resolved credential carries `stable_id` for a non-`sub` II-client
        // login; the registration `write()` reconciles the stable-id index.
        Ok(identity) => Ok(Cached::Ready(identity.credential)),
        Err(OpenIdDelegationError::NoSuchAnchor) => Err(IdRegFinishError::SsoNormalLoginRequired),
        Err(_) => Err(IdRegFinishError::InvalidAuthnMethod(
            "SSO identity could not be resolved".to_string(),
        )),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::openid::tests::{test_certs, test_salt, TEST_AUD, VALID_JWT};
    use std::collections::HashMap;

    const SSO_DOMAIN: &str = "example.org";
    const PER_APP_CLIENT: &str = "0oaPAYROLL";
    const GATED_ORIGIN: &str = "https://payroll.com";

    fn application_origin(origin: &str) -> ApplicationOrigin {
        ApplicationOrigin::try_from(origin).expect("a bare origin")
    }

    /// Discovery config whose II client is `TEST_AUD`, matching `VALID_JWT`'s `aud`.
    fn sso_gate_config(
        app_clients: Vec<sso::AppClient>,
        gate_all_apps: bool,
    ) -> sso::DiscoveredConfig {
        sso::DiscoveredConfig {
            issuer: "https://accounts.google.com".to_string(),
            client_id: TEST_AUD.to_string(),
            jwks_uri: "https://accounts.google.com/jwks".to_string(),
            authorization_endpoint: "https://accounts.google.com/authorize".to_string(),
            scopes: vec!["openid".to_string()],
            name: Some("Example".to_string()),
            app_clients,
            gate_all_apps,
            stable_identifier_claim: "sub".to_string(),
            session_max_age_ns: sso::DEFAULT_SESSION_MAX_AGE_NS,
        }
    }

    #[test]
    fn sso_gate_ungated_login_mints() {
        sso::test_setup_discovery(SSO_DOMAIN, sso_gate_config(vec![], false), test_certs());
        match verify_sso_jwt(
            VALID_JWT,
            &test_salt(),
            &Domain::try_from(SSO_DOMAIN).unwrap(),
            &application_origin("https://public.app"),
        ) {
            Ok(Cached::Ready(v)) => {
                assert_eq!(v.credential.aud, TEST_AUD);
                assert_eq!(
                    v.credential.sso_domain,
                    Some(Domain::try_from(SSO_DOMAIN).unwrap())
                );
                assert!(!v.is_gated());
            }
            other => panic!("expected Ready verification, got {other:?}"),
        }
    }

    #[test]
    fn sso_gate_refuses_token_minted_for_another_app() {
        let app_clients = vec![sso::AppClient {
            key: sso::AppClientKey::Cleartext(application_origin(GATED_ORIGIN)),
            client_id: PER_APP_CLIENT.to_string(),
        }];
        sso::test_setup_discovery(
            SSO_DOMAIN,
            sso_gate_config(app_clients, false),
            test_certs(),
        );
        assert!(verify_sso_jwt(
            VALID_JWT,
            &test_salt(),
            &Domain::try_from(SSO_DOMAIN).unwrap(),
            &application_origin(GATED_ORIGIN)
        )
        .is_err());
    }

    #[test]
    fn sso_gate_all_apps_denies_unlisted_origin() {
        sso::test_setup_discovery(SSO_DOMAIN, sso_gate_config(vec![], true), test_certs());
        assert!(verify_sso_jwt(
            VALID_JWT,
            &test_salt(),
            &Domain::try_from(SSO_DOMAIN).unwrap(),
            &application_origin("https://unlisted.app")
        )
        .is_err());
    }

    fn sso_verification(
        gated: bool,
        claim: &str,
        sub: &str,
        stable_id: Option<&str>,
    ) -> VerifiedSsoLogin {
        sso_verification_with_client(gated, claim, sub, stable_id, "ii-client")
    }

    fn sso_verification_with_client(
        gated: bool,
        claim: &str,
        sub: &str,
        stable_id: Option<&str>,
        ii_client_id: &str,
    ) -> VerifiedSsoLogin {
        VerifiedSsoLogin {
            credential: OpenIdCredential {
                iss: "https://idp".to_string(),
                sub: sub.to_string(),
                aud: if gated {
                    "per-app".to_string()
                } else {
                    ii_client_id.to_string()
                },
                last_usage_timestamp: None,
                created_at_ns: None,
                metadata: HashMap::new(),
                sso_domain: Some(Domain::try_from(SSO_DOMAIN).unwrap()),
                sso_name: None,
                stable_id: None,
            },
            ii_client_id: ii_client_id.to_string(),
            stable_identifier_claim: claim.to_string(),
            stable_id: stable_id.map(str::to_string),
            session_max_age_ns: sso::DEFAULT_SESSION_MAX_AGE_NS,
        }
    }

    fn init_test_storage() {
        crate::state::storage_replace(crate::storage::Storage::new(
            (0, 10_000),
            ic_stable_structures::VectorMemory::default(),
        ));
    }

    /// Persist a resolved II-client-keyed credential on a fresh anchor exactly as
    /// the production write path does (allocate → add → `write()`), so the
    /// anchor `write()` reconciles the SSO stable-id index. Returns the anchor.
    fn store_ii_client_credential(credential: OpenIdCredential) -> AnchorNumber {
        crate::state::storage_borrow_mut(|storage| {
            let mut anchor = storage.allocate_anchor(0).unwrap();
            anchor.add_openid_credential(credential).unwrap();
            let anchor_number = anchor.anchor_number();
            storage.write(anchor).unwrap();
            anchor_number
        })
    }

    /// Remove the given credential from `anchor_number` and `write()`, so the
    /// index self-cleans.
    fn remove_credential(anchor_number: AnchorNumber, key: &crate::openid::OpenIdCredentialKey) {
        crate::state::storage_borrow_mut(|storage| {
            let mut anchor = storage.read(anchor_number).unwrap();
            anchor.remove_openid_credential(key).unwrap();
            storage.write(anchor).unwrap();
        });
    }

    #[test]
    fn sub_normal_login_uses_token_sub() {
        init_test_storage();
        // A non-gated `sub` login carries a token genuinely issued for the II
        // client, so it resolves directly to the token `sub` — the normal /
        // registration path, no established-identity check needed.
        let v = sso_verification(false, "sub", "sub-123", None);
        let identity = resolve_ii_client_identity(&v).expect("non-gated sub resolves directly");
        assert_eq!(identity.credential.sub, "sub-123");
        assert_eq!(identity.credential.aud, "ii-client");
        // `sub` orgs never bridge, so the II-client credential carries no stable id.
        assert_eq!(identity.credential.stable_id, None);
    }

    #[test]
    fn sub_gated_login_requires_same_domain_identity() {
        init_test_storage();
        // A gated `sub` login must not resolve until an II-client identity has
        // been established through this same discovery domain — mirroring the
        // non-`sub` branch, which is domain-scoped through its index.
        let gated = sso_verification(true, "sub", "sub-123", None);
        assert!(matches!(
            resolve_ii_client_identity(&gated),
            Err(OpenIdDelegationError::NoSuchAnchor)
        ));

        // Establish the II-client credential via a normal (non-gated) login
        // through the same domain and persist it as the write path does.
        let normal = sso_verification(false, "sub", "sub-123", None);
        store_ii_client_credential(resolve_ii_client_identity(&normal).unwrap().credential);

        // Now the gated login resolves to the same token sub.
        let identity = resolve_ii_client_identity(&gated).expect("gated resolves once established");
        assert_eq!(identity.credential.sub, "sub-123");
        assert_eq!(identity.credential.aud, "ii-client");
    }

    #[test]
    fn non_sub_gated_login_requires_same_domain_bridge() {
        init_test_storage();
        let gated = sso_verification(true, "oid", "per-app-sub", Some("oid-1"));
        // No II-client credential stored yet: the index has no entry, fail safe.
        assert!(matches!(
            resolve_ii_client_identity(&gated),
            Err(OpenIdDelegationError::NoSuchAnchor)
        ));

        // A normal (non-gated) II-client login resolves to a credential stamped
        // with the stable id; persisting it populates the index.
        let ii_client_login = sso_verification(false, "oid", "ii-client-sub", Some("oid-1"));
        let identity =
            resolve_ii_client_identity(&ii_client_login).expect("II-client login resolves");
        assert_eq!(identity.credential.sub, "ii-client-sub");
        assert_eq!(identity.credential.aud, "ii-client");
        assert_eq!(identity.credential.stable_id, Some("oid-1".to_string()));
        let key = identity.credential.key();
        let anchor_number = store_ii_client_credential(identity.credential);

        // Now the gated login resolves to the II-client sub via the index.
        let identity =
            resolve_ii_client_identity(&gated).expect("gated resolves after index populated");
        assert_eq!(identity.credential.sub, "ii-client-sub");
        assert_eq!(identity.credential.aud, "ii-client");
        // The gated resolve keeps the stable id so re-writing the II-client
        // credential leaves the index entry in place.
        assert_eq!(identity.credential.stable_id, Some("oid-1".to_string()));

        // Removing the II-client credential self-cleans the index: the gated
        // login fails safe again. This is the cleanup this redesign delivers.
        remove_credential(anchor_number, &key);
        assert!(matches!(
            resolve_ii_client_identity(&gated),
            Err(OpenIdDelegationError::NoSuchAnchor)
        ));
    }

    #[test]
    fn sso_stable_id_index_is_scoped_per_ii_client() {
        init_test_storage();
        // Same stable id (oid-9) under two distinct II clients.
        let ii_client_login_a = sso_verification_with_client(
            false,
            "oid",
            "ii-client-sub-a",
            Some("oid-9"),
            "client-a",
        );
        let ii_client_login_b = sso_verification_with_client(
            false,
            "oid",
            "ii-client-sub-b",
            Some("oid-9"),
            "client-b",
        );
        store_ii_client_credential(
            resolve_ii_client_identity(&ii_client_login_a)
                .unwrap()
                .credential,
        );
        store_ii_client_credential(
            resolve_ii_client_identity(&ii_client_login_b)
                .unwrap()
                .credential,
        );

        let gated_a =
            sso_verification_with_client(true, "oid", "pairwise-a", Some("oid-9"), "client-a");
        let gated_b =
            sso_verification_with_client(true, "oid", "pairwise-b", Some("oid-9"), "client-b");
        assert_eq!(
            resolve_ii_client_identity(&gated_a).unwrap().credential.sub,
            "ii-client-sub-a",
            "client-a gated login must resolve to client-a's II-client sub"
        );
        assert_eq!(
            resolve_ii_client_identity(&gated_b).unwrap().credential.sub,
            "ii-client-sub-b",
            "client-b gated login must resolve to client-b's II-client sub (no clobber)"
        );
    }

    #[test]
    fn gated_login_resolves_only_within_same_discovery_domain() {
        init_test_storage();
        // An II-client identity established through the org's real domain.
        let ii_client_login = sso_verification(false, "oid", "ii-client-sub", Some("oid-9"));
        store_ii_client_credential(
            resolve_ii_client_identity(&ii_client_login)
                .unwrap()
                .credential,
        );

        // A gated login carrying the same (iss, ii_client_id, stable_id) but
        // discovered through a *different* domain must not resolve to that
        // identity: the domain is part of the lookup key, so a login through a
        // foreign domain fails safe rather than resolving onto it.
        let mut gated_other_domain = sso_verification(true, "oid", "pairwise", Some("oid-9"));
        gated_other_domain.credential.sso_domain =
            Some(Domain::try_from("attacker.example").unwrap());
        assert!(matches!(
            resolve_ii_client_identity(&gated_other_domain),
            Err(OpenIdDelegationError::NoSuchAnchor)
        ));

        // The same login through the correct domain still resolves.
        let gated_same_domain = sso_verification(true, "oid", "pairwise", Some("oid-9"));
        assert_eq!(
            resolve_ii_client_identity(&gated_same_domain)
                .unwrap()
                .credential
                .sub,
            "ii-client-sub"
        );
    }

    #[test]
    fn gated_read_selects_by_stable_id_when_anchor_has_several() {
        init_test_storage();
        // An anchor holding two OIDC accounts from the same provider+client
        // through the same domain: two II-client credentials sharing
        // (iss, ii_client_id, sso_domain) but differing in (sub, stable_id).
        // Both stable-id index entries point at this anchor.
        // `add_openid_credential` refuses a second account on one domain, so
        // the credentials are stored directly, in the shape an existing anchor
        // may still hold.
        let cred_a =
            resolve_ii_client_identity(&sso_verification(false, "oid", "ii-sub-a", Some("oid-a")))
                .unwrap()
                .credential;
        let cred_b =
            resolve_ii_client_identity(&sso_verification(false, "oid", "ii-sub-b", Some("oid-b")))
                .unwrap()
                .credential;
        // Two separate writes, each reconciling the stable-id index on its own.
        let anchor_no = crate::state::storage_borrow_mut(|storage| {
            let mut anchor = storage.allocate_anchor(0).unwrap();
            anchor.openid_credentials.push(cred_a);
            let n = anchor.anchor_number();
            storage.write(anchor).unwrap();
            n
        });
        crate::state::storage_borrow_mut(|storage| {
            let mut anchor = storage.read(anchor_no).unwrap();
            anchor.openid_credentials.push(cred_b);
            storage.write(anchor).unwrap();
        });

        // Each gated login must resolve to *its own* stable id's II-client sub.
        // The read selects by the full index key, not the first credential that
        // shares (iss, ii_client_id, sso_domain): the delegation seed is keyed
        // on `sub`, so reading back the other credential's `sub` would be a
        // wrong principal.
        assert_eq!(
            resolve_ii_client_identity(&sso_verification(true, "oid", "per-app-a", Some("oid-a")))
                .unwrap()
                .credential
                .sub,
            "ii-sub-a"
        );
        assert_eq!(
            resolve_ii_client_identity(&sso_verification(true, "oid", "per-app-b", Some("oid-b")))
                .unwrap()
                .credential
                .sub,
            "ii-sub-b"
        );
    }
}
