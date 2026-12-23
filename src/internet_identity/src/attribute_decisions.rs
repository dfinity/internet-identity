//! Remembers what the user chose on the attribute consent screen, per account at an app, so
//! the screen can start from those choices on any device.
//!
//! A choice is kept under the key as the app asked for it (`email`,
//! `openid:https://accounts.google.com:email`), and a shared value only as its SHA-256.
//! Every write of an account's choices bounds them: a choice older than
//! [`ATTRIBUTE_DECISION_RETENTION_NS`], one for a scope the identity no longer holds and a
//! shared value the identity no longer has are dropped, and at most
//! [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`] are kept.

use crate::account_management;
use crate::delegation;
use crate::state;
use crate::storage::anchor::Anchor;
use crate::storage::StorageError;
use crate::DAY_NS;
use candid::Principal;
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeDecisionsAccount, AttributeKey, AttributeMetadata, AttributeName, AttributeScope,
    ListAvailableAttributesResponse,
};
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, FrontendHostname, Timestamp,
};
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet};

/// How long a choice is kept: one made longer ago is dropped the next time the account's
/// choices are written.
const ATTRIBUTE_DECISION_RETENTION_NS: u64 = 30 * DAY_NS;

/// How many choices are kept per account at an app. Bounds what an app can make II store
/// by asking for many keys; the oldest choices go first.
const MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT: usize = 32;

/// What the user chose for one attribute key.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AttributeChoice {
    /// Shared the value whose SHA-256 is `value_sha256`.
    Shared {
        value_sha256: [u8; 32],
    },
    Declined,
}

/// A choice and when it was made.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttributeDecision {
    pub choice: AttributeChoice,
    pub decided_at_ns: Timestamp,
}

/// The problems with `declined_attributes`, keys an app asked for that the user did not
/// share: one per key whose scope `anchor` holds no linked account for.
pub fn check_declined_attributes(
    anchor: &Anchor,
    declined_attributes: &[AttributeKey],
) -> Vec<String> {
    declined_attributes
        .iter()
        .filter(|key| !holds_scope(anchor, key.scope.as_ref()))
        .map(|key| format!("No linked account holds the declined attribute {key}"))
        .collect()
}

/// Remembers, for the account whose principal is `account_principal` at `origin`, the
/// values in `shared_values` (by the key as the app asked for it) as shared and the keys in
/// `declined_attributes` as declined, at `now`. A key both shared and declined is
/// remembered as shared. Choices for other keys stay.
pub fn record_attribute_decisions(
    anchor: &Anchor,
    origin: &FrontendHostname,
    account_principal: Principal,
    shared_values: BTreeMap<String, String>,
    declined_attributes: &[AttributeKey],
    now: Timestamp,
) -> Result<(), StorageError> {
    if shared_values.is_empty() && declined_attributes.is_empty() {
        return Ok(());
    }

    let anchor_number = anchor.anchor_number();
    state::storage_borrow_mut(|storage| {
        let mut config = storage
            .read_anchor_application_config(anchor_number, origin)
            .unwrap_or_default();
        let mut decisions = config.attribute_decisions(account_principal);
        for (key, value) in &shared_values {
            let choice = AttributeChoice::Shared {
                value_sha256: sha256(value.as_bytes()),
            };
            decisions.insert(
                key.clone(),
                AttributeDecision {
                    choice,
                    decided_at_ns: now,
                },
            );
        }
        for key in declined_attributes {
            let key = key.to_string();
            if shared_values.contains_key(&key) {
                continue;
            }
            decisions.insert(
                key,
                AttributeDecision {
                    choice: AttributeChoice::Declined,
                    decided_at_ns: now,
                },
            );
        }

        config.set_attribute_decisions(
            account_principal,
            keep_newest_decisions(anchor, decisions, now),
        );
        storage.write_anchor_application_config(anchor_number, origin, config, now)
    })
}

/// `decisions`, less the ones older than [`ATTRIBUTE_DECISION_RETENTION_NS`] at `now`, the
/// ones whose key `anchor` no longer holds a scope or a shared value for, and the oldest
/// beyond [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`].
fn keep_newest_decisions(
    anchor: &Anchor,
    decisions: BTreeMap<String, AttributeDecision>,
    now: Timestamp,
) -> BTreeMap<String, AttributeDecision> {
    let mut kept_decisions: Vec<(String, AttributeDecision)> = Vec::new();
    for (key, decision) in decisions {
        if is_expired(&decision, now) {
            continue;
        }
        let Ok(attribute_key) = AttributeKey::try_from(key.clone()) else {
            continue;
        };
        if !holds_scope(anchor, attribute_key.scope.as_ref()) {
            continue;
        }
        let is_value_held = match &decision.choice {
            AttributeChoice::Shared { value_sha256 } => {
                current_value_hashes(anchor, &attribute_key).contains(value_sha256)
            }
            AttributeChoice::Declined => true,
        };
        if is_value_held {
            kept_decisions.push((key, decision));
        }
    }

    kept_decisions.sort_by_key(|(_, decision)| std::cmp::Reverse(decision.decided_at_ns));
    kept_decisions
        .into_iter()
        .take(MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT)
        .collect()
}

/// Whether `anchor` holds a linked account for `scope`. Every identity holds the absent
/// scope.
fn holds_scope(anchor: &Anchor, scope: Option<&AttributeScope>) -> bool {
    let Some(scope) = scope else {
        return true;
    };
    anchor
        .openid_credentials
        .iter()
        .any(|credential| credential.matched_attribute_scope().as_ref() == Some(scope))
}

/// The SHA-256 of every value `anchor` holds for `key`: an unscoped key covers every
/// linked account and the verified emails, a scoped one its own linked account.
fn current_value_hashes(anchor: &Anchor, key: &AttributeKey) -> BTreeSet<[u8; 32]> {
    use AttributeName::*;
    let mut value_hashes = BTreeSet::new();
    for credential in &anchor.openid_credentials {
        let Some(scope) = credential.matched_attribute_scope() else {
            continue;
        };
        if key
            .scope
            .as_ref()
            .is_some_and(|key_scope| *key_scope != scope)
        {
            continue;
        }
        let value = match key.attribute_name {
            Email => credential.get_email(),
            Name => credential.get_name(),
            VerifiedEmail => credential.get_verified_email(),
        };
        if let Some(value) = value {
            value_hashes.insert(sha256(value.as_bytes()));
        }
    }

    let is_email = match key.attribute_name {
        Email | VerifiedEmail => true,
        Name => false,
    };
    if key.scope.is_none() && is_email {
        for verified_email in &anchor.verified_emails {
            value_hashes.insert(sha256(verified_email.address.as_bytes()));
        }
    }
    value_hashes
}

/// `rows` of available attributes, `(key, value)`, each with what the user chose for it
/// earlier at the account `decisions_account` names: `previously_shared` from the choice
/// for its key, `previously_shared_unscoped` from the choice for its unscoped attribute
/// name. Each is `Some(true)` where that choice shared this value, `Some(false)` where it
/// declined or shared another value, `None` where there is no such choice. A row with
/// neither choice has no metadata. Choices older than [`ATTRIBUTE_DECISION_RETENTION_NS`]
/// at `now` count as none. No row has metadata where `decisions_account` is `None` or names
/// no account of `anchor_number`.
pub fn add_attribute_metadata(
    anchor_number: AnchorNumber,
    rows: Vec<(String, Vec<u8>)>,
    decisions_account: Option<AttributeDecisionsAccount>,
    now: Timestamp,
) -> ListAvailableAttributesResponse {
    let decisions = match decisions_account {
        Some(AttributeDecisionsAccount {
            origin,
            account_number,
        }) => read_attribute_decisions(anchor_number, origin, account_number, now),
        None => BTreeMap::new(),
    };

    let mut rows_with_metadata = Vec::with_capacity(rows.len());
    for (key, value) in rows {
        let value_sha256 = sha256(&value);
        let shared_this_value = |decision: &AttributeDecision| {
            decision.choice == AttributeChoice::Shared { value_sha256 }
        };
        let previously_shared = decisions.get(&key).map(shared_this_value);
        let previously_shared_unscoped = AttributeKey::try_from(key.clone())
            .ok()
            .and_then(|attribute_key| decisions.get(&attribute_key.attribute_name.to_string()))
            .map(shared_this_value);
        let metadata = (previously_shared.is_some() || previously_shared_unscoped.is_some())
            .then_some(AttributeMetadata {
                previously_shared,
                previously_shared_unscoped,
            });
        rows_with_metadata.push((key, value, metadata));
    }
    rows_with_metadata
}

/// What the account numbered `account_number` (the unnumbered account where `None`) of
/// `anchor_number` at `origin` chose within [`ATTRIBUTE_DECISION_RETENTION_NS`] before
/// `now`. None where there is no such account.
fn read_attribute_decisions(
    anchor_number: AnchorNumber,
    origin: FrontendHostname,
    account_number: Option<AccountNumber>,
    now: Timestamp,
) -> BTreeMap<String, AttributeDecision> {
    let Ok(account) =
        account_management::get_account_for_origin(anchor_number, origin.clone(), account_number)
    else {
        return BTreeMap::new();
    };
    let account_principal =
        delegation::canister_sig_principal(ic_cdk::id(), account.calculate_seed().to_vec());
    state::storage_borrow(|storage| storage.read_anchor_application_config(anchor_number, &origin))
        .map(|config| config.attribute_decisions(account_principal))
        .unwrap_or_default()
        .into_iter()
        .filter(|(_, decision)| !is_expired(decision, now))
        .collect()
}

/// Whether `decision` was made longer than [`ATTRIBUTE_DECISION_RETENTION_NS`] before `now`.
fn is_expired(decision: &AttributeDecision, now: Timestamp) -> bool {
    now.saturating_sub(decision.decided_at_ns) > ATTRIBUTE_DECISION_RETENTION_NS
}

fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::openid::{Domain, OpenIdCredential};
    use internet_identity_interface::internet_identity::types::MetadataEntryV2;
    use std::collections::HashMap;

    const NOW_NS: Timestamp = 100 * DAY_NS;

    /// An identity with one SSO account per domain in `domains`, each with the email
    /// `user@<domain>` and the name `User`.
    fn anchor_with_sso_accounts(domains: &[String]) -> Anchor {
        let mut anchor = Anchor::new(1, 0);
        for domain in domains {
            let metadata = HashMap::from([
                (
                    "email".to_string(),
                    MetadataEntryV2::String(format!("user@{domain}")),
                ),
                (
                    "name".to_string(),
                    MetadataEntryV2::String("User".to_string()),
                ),
            ]);
            anchor.openid_credentials.push(OpenIdCredential {
                iss: format!("https://{domain}"),
                sub: "user".to_string(),
                aud: "client".to_string(),
                last_usage_timestamp: None,
                created_at_ns: None,
                metadata,
                sso_domain: Some(Domain::try_from(domain.as_str()).expect("a valid domain")),
                sso_name: None,
                stable_id: None,
            });
        }
        anchor
    }

    fn shared_value(value: &str, decided_at_ns: Timestamp) -> AttributeDecision {
        AttributeDecision {
            choice: AttributeChoice::Shared {
                value_sha256: sha256(value.as_bytes()),
            },
            decided_at_ns,
        }
    }

    fn declined(decided_at_ns: Timestamp) -> AttributeDecision {
        AttributeDecision {
            choice: AttributeChoice::Declined,
            decided_at_ns,
        }
    }

    #[test]
    fn should_drop_choices_the_identity_no_longer_backs() {
        let anchor = anchor_with_sso_accounts(&["a.example".to_string()]);
        let decisions = BTreeMap::from([
            ("email".to_string(), shared_value("user@a.example", NOW_NS)),
            ("name".to_string(), shared_value("Someone Else", NOW_NS)),
            (
                "sso:a.example:name".to_string(),
                declined(NOW_NS - 30 * DAY_NS),
            ),
            (
                "sso:a.example:email".to_string(),
                declined(NOW_NS - 30 * DAY_NS - 1),
            ),
            ("sso:b.example:email".to_string(), declined(NOW_NS)),
            ("favorite_color".to_string(), declined(NOW_NS)),
        ]);

        let kept_keys: Vec<String> = keep_newest_decisions(&anchor, decisions, NOW_NS)
            .into_keys()
            .collect();

        assert_eq!(kept_keys, vec!["email", "sso:a.example:name"]);
    }

    #[test]
    fn should_keep_the_32_newest_choices() {
        let domains: Vec<String> = (0..11).map(|index| format!("d{index}.example")).collect();
        let anchor = anchor_with_sso_accounts(&domains);
        let mut decisions = BTreeMap::new();
        let mut decided_at_ns = NOW_NS;
        for domain in &domains {
            for attribute_name in ["email", "name", "verified_email"] {
                decisions.insert(
                    format!("sso:{domain}:{attribute_name}"),
                    declined(decided_at_ns),
                );
                decided_at_ns -= 1;
            }
        }
        assert_eq!(decisions.len(), 33);

        let kept_decisions = keep_newest_decisions(&anchor, decisions, NOW_NS);

        assert_eq!(kept_decisions.len(), 32);
        assert!(!kept_decisions.contains_key("sso:d10.example:verified_email"));
        assert!(kept_decisions.contains_key("sso:d10.example:name"));
    }
}
