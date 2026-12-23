//! Remembers what the user chose on the attribute consent screen, per account at an app, so
//! the screen can start from those choices on any device.
//!
//! A choice is kept under the key as the app asked for it (`email`,
//! `openid:https://accounts.google.com:email`), and a shared value only as its SHA-256.
//! Shared means that the user chose to share the value and that it was certified for the app,
//! not that the app received it. A choice does not expire: an account keeps its newest
//! [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`], and [`storage`](crate::storage) bounds how many an
//! identity keeps over all of its accounts.

use crate::account_management;
use crate::delegation;
use crate::state;
use crate::storage::anchor::Anchor;
use crate::storage::StorageError;
use candid::Principal;
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeDecisionsAccount, AttributeKey, AttributeMetadata, AttributeScope,
    ListAvailableAttributesResponse, PreviousAttributeChoice,
};
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, FrontendHostname, Timestamp,
};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;

/// How many choices are kept per account at an app. Bounds what an app can make II store
/// by asking for many keys; the oldest choices go first.
const MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT: usize = 32;

/// What the user chose for one attribute key.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum AttributeChoice {
    /// Chose to share the value whose SHA-256 is `value_sha256`, which was then certified
    /// for the app.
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

/// Checks `declined_attributes`, keys an app asked for that the user did not share, and
/// returns one problem per key whose scope `anchor` holds no linked account for.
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

/// Remembers, for the account of `anchor_number` whose principal is `account_principal` at
/// `origin`, the values in `shared_values` (by the key as the app asked for it) as shared
/// and the keys in `declined_attributes` as declined, at `now`. A key both shared and
/// declined is remembered as shared. Choices for other keys stay.
pub fn record_attribute_decisions(
    anchor_number: AnchorNumber,
    origin: &FrontendHostname,
    account_principal: Principal,
    shared_values: BTreeMap<String, String>,
    declined_attributes: &[AttributeKey],
    now: Timestamp,
) -> Result<(), StorageError> {
    if shared_values.is_empty() && declined_attributes.is_empty() {
        return Ok(());
    }

    state::storage_borrow_mut(|storage| {
        let mut decisions = storage
            .read_anchor_application_config(anchor_number, origin)
            .map(|config| config.attribute_decisions(account_principal))
            .unwrap_or_default();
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

        storage.write_attribute_decisions(
            anchor_number,
            origin,
            account_principal,
            keep_newest_decisions(decisions),
            now,
        )
    })
}

/// `decisions`, less the oldest beyond [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`].
fn keep_newest_decisions(
    decisions: BTreeMap<String, AttributeDecision>,
) -> BTreeMap<String, AttributeDecision> {
    let mut newest_decisions: Vec<(String, AttributeDecision)> = decisions.into_iter().collect();
    newest_decisions.sort_by_key(|(_, decision)| std::cmp::Reverse(decision.decided_at_ns));
    newest_decisions.truncate(MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT);
    newest_decisions.into_iter().collect()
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

/// `rows` of available attributes, `(key, value)`, each with what the user chose for it
/// earlier at the account `decisions_account` names: `previous_choice` from the choice for
/// its key, `previous_choice_unscoped` from the choice for its unscoped attribute name. A
/// row with neither has no metadata. No row has metadata where `decisions_account` is
/// `None` or names no account of `anchor_number`.
pub fn add_attribute_metadata(
    anchor_number: AnchorNumber,
    rows: Vec<(String, Vec<u8>)>,
    decisions_account: Option<AttributeDecisionsAccount>,
) -> ListAvailableAttributesResponse {
    let decisions = match decisions_account {
        Some(AttributeDecisionsAccount {
            origin,
            account_number,
        }) => read_attribute_decisions(anchor_number, origin, account_number),
        None => BTreeMap::new(),
    };

    let mut rows_with_metadata = Vec::with_capacity(rows.len());
    for (key, value) in rows {
        let value_sha256 = sha256(&value);
        let find_previous_choice = |requested_key: &str| {
            let decision = decisions.get(requested_key)?;
            derive_previous_choice(&decision.choice, value_sha256)
        };
        let previous_choice = find_previous_choice(&key);
        let previous_choice_unscoped =
            AttributeKey::try_from(key.clone())
                .ok()
                .and_then(|attribute_key| {
                    find_previous_choice(&attribute_key.attribute_name.to_string())
                });
        let metadata = (previous_choice.is_some() || previous_choice_unscoped.is_some()).then_some(
            AttributeMetadata {
                previous_choice,
                previous_choice_unscoped,
            },
        );
        rows_with_metadata.push((key, value, metadata));
    }
    rows_with_metadata
}

/// What `choice` says about the value whose SHA-256 is `value_sha256`: nothing where
/// another value was shared.
fn derive_previous_choice(
    choice: &AttributeChoice,
    value_sha256: [u8; 32],
) -> Option<PreviousAttributeChoice> {
    match choice {
        AttributeChoice::Shared {
            value_sha256: shared_value_sha256,
        } => (*shared_value_sha256 == value_sha256).then_some(PreviousAttributeChoice::Shared),
        AttributeChoice::Declined => Some(PreviousAttributeChoice::Declined),
    }
}

/// What the account numbered `account_number` (the unnumbered account where `None`) of
/// `anchor_number` at `origin` chose. None where there is no such account.
fn read_attribute_decisions(
    anchor_number: AnchorNumber,
    origin: FrontendHostname,
    account_number: Option<AccountNumber>,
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
}

fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn should_keep_the_32_newest_choices() {
        let mut decisions = BTreeMap::new();
        for index in 0..33 {
            decisions.insert(
                format!("sso:d{index}.example:email"),
                AttributeDecision {
                    choice: AttributeChoice::Declined,
                    decided_at_ns: 100 - index,
                },
            );
        }

        let kept_decisions = keep_newest_decisions(decisions);

        assert_eq!(kept_decisions.len(), 32);
        assert!(!kept_decisions.contains_key("sso:d32.example:email"));
        assert!(kept_decisions.contains_key("sso:d31.example:email"));
    }
}
