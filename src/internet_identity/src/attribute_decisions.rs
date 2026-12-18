//! Remembers what the user chose on the attribute consent screen, per account at an app, so
//! the screen can start from those choices on any device, and so an app that asks again
//! can get the same answer without the screen while nothing changed.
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
use crate::storage::account::Account;
use crate::storage::anchor::Anchor;
use crate::storage::StorageError;
use crate::DAY_NS;
use candid::Principal;
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeDecisionsAccount, AttributeKey, AttributeMetadata, AttributeName, AttributeScope,
    ListAvailableAttributesResponse, ValidatedAttributeSpec,
};
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, FrontendHostname, Timestamp,
};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;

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

/// A value an identity holds for an attribute.
struct AttributeOption {
    /// Where the value is certified from: the attribute under the linked account's scope,
    /// or under no scope for a verified email.
    key: AttributeKey,
    value: String,
    /// When the linked account was added or the email verified; `None` where II did not
    /// record it.
    added_at_ns: Option<Timestamp>,
}

/// Why an attribute spec without a value can't be answered from the account's earlier
/// choices, so the user has to be asked.
#[derive(Debug)]
pub enum EarlierChoiceError {
    /// No choice for the key within [`ATTRIBUTE_DECISION_RETENTION_NS`].
    NoChoice,
    /// No email for an unscoped email key the account did not decline, so the user can
    /// verify one.
    NoEmail,
    /// A value for the attribute was added after the choice.
    NewOption,
    /// The identity no longer holds the shared value where this sign-in can certify it.
    ValueGone,
}

/// Attribute specs whose values are all set, with the keys the account declined earlier.
pub struct ResolvedAttributeSpecs {
    pub attribute_specs: Vec<ValidatedAttributeSpec>,
    /// Keys, as the app asked for them, left out because the account declined them.
    pub declined_attributes: Vec<AttributeKey>,
}

/// The key as the app asked for it that `spec` answers: the attribute name where
/// `spec.omit_scope` is set, the spec's own key otherwise.
pub fn requested_key(spec: &ValidatedAttributeSpec) -> AttributeKey {
    if spec.omit_scope {
        AttributeKey {
            scope: None,
            attribute_name: spec.key.attribute_name,
        }
    } else {
        spec.key.clone()
    }
}

/// `attribute_specs` with every spec that has no value answered from the choices of
/// `account` at `origin` made within [`ATTRIBUTE_DECISION_RETENTION_NS`] before `now`
/// (see [`answer_from_earlier_choice`]). Specs with a value stay as they are. Fails where
/// any spec without a value can't be answered that way.
pub fn resolve_earlier_choices(
    anchor: &Anchor,
    origin: &FrontendHostname,
    account: &Account,
    attribute_specs: Vec<ValidatedAttributeSpec>,
    sso_session_domain: Option<&str>,
    now: Timestamp,
) -> Result<ResolvedAttributeSpecs, EarlierChoiceError> {
    if attribute_specs.iter().all(|spec| spec.value.is_some()) {
        return Ok(ResolvedAttributeSpecs {
            attribute_specs,
            declined_attributes: Vec::new(),
        });
    }

    let account_principal =
        delegation::canister_sig_principal(ic_cdk::id(), account.calculate_seed().to_vec());
    let decisions = read_account_decisions(anchor.anchor_number(), origin, account_principal, now);
    let mut resolved_specs = ResolvedAttributeSpecs {
        attribute_specs: Vec::with_capacity(attribute_specs.len()),
        declined_attributes: Vec::new(),
    };
    for spec in attribute_specs {
        if spec.value.is_some() {
            resolved_specs.attribute_specs.push(spec);
            continue;
        }
        let earlier_answer =
            answer_from_earlier_choice(anchor, &spec, &decisions, sso_session_domain)?;
        match earlier_answer {
            EarlierAnswer::Shared(shared_spec) => resolved_specs.attribute_specs.push(shared_spec),
            EarlierAnswer::Declined(requested_key) => {
                resolved_specs.declined_attributes.push(requested_key)
            }
            EarlierAnswer::NoOption => {}
        }
    }
    Ok(resolved_specs)
}

/// What an earlier choice answers for an attribute spec without a value.
enum EarlierAnswer {
    /// The spec to certify in its place.
    Shared(ValidatedAttributeSpec),
    /// The key as the app asked for it, left out.
    Declined(AttributeKey),
    /// The identity holds no value for the key that this sign-in can certify, so it is
    /// left out.
    NoOption,
}

/// What `decisions`, choices by the key as the app asked for it, answer for `spec`, which
/// has no value. Only the values `anchor` holds that this sign-in can certify count (see
/// [`is_certifiable`] for `sso_session_domain`). A key with no such value needs no choice
/// and is left out, except an unscoped email key (see [`answer_without_options`]). A
/// declined choice declines the key. A shared choice becomes a spec for the value with
/// that SHA-256, keeping the attribute's scope out of the message where the app asked
/// without one. Fails where there is no choice, a value for the attribute was added after
/// it, or a shared value is gone.
fn answer_from_earlier_choice(
    anchor: &Anchor,
    spec: &ValidatedAttributeSpec,
    decisions: &BTreeMap<String, AttributeDecision>,
    sso_session_domain: Option<&str>,
) -> Result<EarlierAnswer, EarlierChoiceError> {
    let requested_key = requested_key(spec);
    let decision = decisions.get(&requested_key.to_string());
    let options: Vec<AttributeOption> = attribute_options(anchor, &spec.key)
        .into_iter()
        .filter(|option| is_certifiable(option, sso_session_domain))
        .collect();
    if options.is_empty() {
        return answer_without_options(&spec.key, requested_key, decision);
    }

    let Some(decision) = decision else {
        return Err(EarlierChoiceError::NoChoice);
    };
    let is_newer_option_added = options.iter().any(|option| {
        option
            .added_at_ns
            .is_some_and(|added_at_ns| added_at_ns > decision.decided_at_ns)
    });
    if is_newer_option_added {
        return Err(EarlierChoiceError::NewOption);
    }

    let value_sha256 = match decision.choice {
        AttributeChoice::Declined => return Ok(EarlierAnswer::Declined(requested_key)),
        AttributeChoice::Shared { value_sha256 } => value_sha256,
    };
    let Some(option) = options
        .into_iter()
        .find(|option| sha256(option.value.as_bytes()) == value_sha256)
    else {
        return Err(EarlierChoiceError::ValueGone);
    };
    Ok(EarlierAnswer::Shared(ValidatedAttributeSpec {
        key: option.key,
        value: Some(option.value.into_bytes()),
        omit_scope: spec.omit_scope || spec.key.scope.is_none(),
    }))
}

/// What a spec for `key` answers when the identity holds no value for it that this sign-in
/// can certify: any key but an unscoped email key is left out. An unscoped email key,
/// `requested_key` as the app asked for it, is declined again where `decision` declined
/// it, and otherwise asks the user, who can verify an email.
fn answer_without_options(
    key: &AttributeKey,
    requested_key: AttributeKey,
    decision: Option<&AttributeDecision>,
) -> Result<EarlierAnswer, EarlierChoiceError> {
    use AttributeName::*;
    if key.scope.is_some() {
        return Ok(EarlierAnswer::NoOption);
    }
    match key.attribute_name {
        Email | VerifiedEmail => match decision.map(|decision| &decision.choice) {
            Some(AttributeChoice::Declined) => Ok(EarlierAnswer::Declined(requested_key)),
            Some(AttributeChoice::Shared { .. }) | None => Err(EarlierChoiceError::NoEmail),
        },
        Name => Ok(EarlierAnswer::NoOption),
    }
}

/// Whether a sign-in through the SSO domain `sso_session_domain` (`None` for any other
/// sign-in) can certify `option`: an `sso:` value only through its own domain, and never
/// as `verified_email`.
fn is_certifiable(option: &AttributeOption, sso_session_domain: Option<&str>) -> bool {
    let Some(AttributeScope::Sso { domain }) = &option.key.scope else {
        return true;
    };
    sso_session_domain == Some(domain.as_str())
        && option.key.attribute_name != AttributeName::VerifiedEmail
}

/// The problems with `declined_attributes`, keys an app asked for that the user did not
/// share: one per key whose scope `anchor` holds no linked account for.
pub fn declined_attribute_problems(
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

        config
            .set_attribute_decisions(account_principal, bounded_decisions(anchor, decisions, now));
        storage.write_anchor_application_config(anchor_number, origin, config, now)
    })
}

/// `decisions`, less the ones older than [`ATTRIBUTE_DECISION_RETENTION_NS`] at `now`, the
/// ones whose key `anchor` no longer holds a scope or a shared value for, and the oldest
/// beyond [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`].
fn bounded_decisions(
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
            AttributeChoice::Shared { value_sha256 } => attribute_options(anchor, &attribute_key)
                .iter()
                .any(|option| sha256(option.value.as_bytes()) == *value_sha256),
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

/// Every value `anchor` holds for `key`: an unscoped key covers every linked account and
/// the verified emails, a scoped one its own linked account.
fn attribute_options(anchor: &Anchor, key: &AttributeKey) -> Vec<AttributeOption> {
    use AttributeName::*;
    let mut options = Vec::new();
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
            options.push(AttributeOption {
                key: AttributeKey {
                    scope: Some(scope),
                    attribute_name: key.attribute_name,
                },
                value,
                added_at_ns: credential.created_at_ns,
            });
        }
    }

    let is_email = match key.attribute_name {
        Email | VerifiedEmail => true,
        Name => false,
    };
    if key.scope.is_none() && is_email {
        for verified_email in &anchor.verified_emails {
            options.push(AttributeOption {
                key: AttributeKey {
                    scope: None,
                    attribute_name: key.attribute_name,
                },
                value: verified_email.address.clone(),
                added_at_ns: Some(verified_email.verified_at),
            });
        }
    }
    options
}

/// `rows` of available attributes, `(key, value)`, each with what the user chose for it
/// earlier at the account `decisions_account` names: `previously_shared` from the choice
/// for its key, `previously_shared_unscoped` from the choice for its unscoped attribute
/// name. Each is `Some(true)` where that choice shared this value, `Some(false)` where it
/// declined or shared another value, `None` where there is no such choice. A row with
/// neither choice has no metadata. Choices older than [`ATTRIBUTE_DECISION_RETENTION_NS`]
/// at `now` count as none. No row has metadata where `decisions_account` is `None` or names
/// no account of `anchor_number`.
pub fn with_attribute_metadata(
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
    read_account_decisions(anchor_number, &origin, account_principal, now)
}

/// What the account whose principal is `account_principal` of `anchor_number` at `origin`
/// chose within [`ATTRIBUTE_DECISION_RETENTION_NS`] before `now`.
fn read_account_decisions(
    anchor_number: AnchorNumber,
    origin: &FrontendHostname,
    account_principal: Principal,
    now: Timestamp,
) -> BTreeMap<String, AttributeDecision> {
    state::storage_borrow(|storage| storage.read_anchor_application_config(anchor_number, origin))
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

        let kept_keys: Vec<String> = bounded_decisions(&anchor, decisions, NOW_NS)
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

        let kept_decisions = bounded_decisions(&anchor, decisions, NOW_NS);

        assert_eq!(kept_decisions.len(), 32);
        assert!(!kept_decisions.contains_key("sso:d10.example:verified_email"));
        assert!(kept_decisions.contains_key("sso:d10.example:name"));
    }
}
