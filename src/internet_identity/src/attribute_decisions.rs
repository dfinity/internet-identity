//! Remembers what the user chose on the attribute consent screen, per account at an app, so
//! the screen can start from those choices on any device, and so an app that asks again
//! can get the same answer without the screen while nothing changed.
//!
//! A choice is kept under the key as the app asked for it (`email`,
//! `openid:https://accounts.google.com:email`), and a shared value only as its SHA-256.
//! Shared means that the user chose to share the value and that it was certified for the app,
//! not that the app received it. A choice does not expire. [`storage`](crate::storage) bounds
//! how many an account keeps, and how many an identity keeps over all of its accounts. A choice
//! answers an app without the screen only up to [`MAX_REUSED_DECISION_AGE_NS`] after it was
//! made.

use crate::account_management;
use crate::delegation;
use crate::openid::OpenIdCredential;
use crate::state;
use crate::storage::account::Account;
use crate::storage::anchor::Anchor;
use crate::storage::StorageError;
use crate::DAY_NS;
use candid::Principal;
use internet_identity_interface::internet_identity::types::attributes::{
    AttributeDecisionsAccount, AttributeKey, AttributeMetadata, AttributeName, AttributeScope,
    ListAvailableAttributesResponse, PreviousAttributeChoice, ValidatedAttributeSpec,
};
use internet_identity_interface::internet_identity::types::{
    AccountNumber, AnchorNumber, FrontendHostname, Timestamp,
};
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;

/// How long after a choice it can still answer the app without the consent screen. Every
/// sign-in it answers renews it.
const MAX_REUSED_DECISION_AGE_NS: Timestamp = 30 * DAY_NS;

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

/// A value an identity holds for an attribute.
struct AttributeOption {
    /// Where the value is certified from: the attribute under the linked account's scope,
    /// or under no scope for a verified email.
    key: AttributeKey,
    value: String,
    /// When the linked account was added or the email verified; `None` where II did not
    /// record it.
    added_at_ns: Option<Timestamp>,
    /// Whether `value` is an Apple private relay address.
    is_private_relay: bool,
}

/// Why an attribute spec without a value can't be answered from the account's earlier
/// choices, so the user has to be asked.
#[derive(Debug)]
pub enum EarlierChoiceError {
    /// No choice for the key within [`MAX_REUSED_DECISION_AGE_NS`].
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
pub fn derive_requested_key(spec: &ValidatedAttributeSpec) -> AttributeKey {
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
/// `account` at `origin` made within [`MAX_REUSED_DECISION_AGE_NS`] before `now_ns`
/// (see [`answer_from_earlier_choice`] for `sso_session_domain` and
/// `include_private_relay_emails`). Specs with a value stay as they are. Fails where any
/// spec without a value can't be answered that way.
pub fn resolve_earlier_choices(
    anchor: &Anchor,
    origin: &FrontendHostname,
    account: &Account,
    attribute_specs: Vec<ValidatedAttributeSpec>,
    sso_session_domain: Option<&str>,
    include_private_relay_emails: bool,
    now_ns: Timestamp,
) -> Result<ResolvedAttributeSpecs, EarlierChoiceError> {
    if attribute_specs.iter().all(|spec| spec.value.is_some()) {
        return Ok(ResolvedAttributeSpecs {
            attribute_specs,
            declined_attributes: Vec::new(),
        });
    }

    let account_principal =
        delegation::canister_sig_principal(ic_cdk::id(), account.calculate_seed().to_vec());
    let mut decisions = read_account_decisions(anchor.anchor_number(), origin, account_principal);
    decisions.retain(|_, decision| is_reusable(decision, now_ns));

    let mut resolved_specs = ResolvedAttributeSpecs {
        attribute_specs: Vec::with_capacity(attribute_specs.len()),
        declined_attributes: Vec::new(),
    };
    for spec in attribute_specs {
        if spec.value.is_some() {
            resolved_specs.attribute_specs.push(spec);
            continue;
        }
        let earlier_answer = answer_from_earlier_choice(
            anchor,
            &spec,
            &decisions,
            sso_session_domain,
            include_private_relay_emails,
        )?;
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
/// [`is_certifiable`] for `sso_session_domain`), and an Apple private relay address only
/// where `include_private_relay_emails` is set. A key with no such value needs no choice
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
    include_private_relay_emails: bool,
) -> Result<EarlierAnswer, EarlierChoiceError> {
    let requested_key = derive_requested_key(spec);
    let decision = decisions.get(&requested_key.to_string());
    let options: Vec<AttributeOption> = list_attribute_options(anchor, &spec.key)
        .into_iter()
        .filter(|option| is_certifiable(option, sso_session_domain))
        .filter(|option| include_private_relay_emails || !option.is_private_relay)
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
    use AttributeScope::*;
    match &option.key.scope {
        None | Some(OpenId { .. }) => true,
        Some(Sso { domain }) => {
            sso_session_domain == Some(domain.as_str())
                && option.key.attribute_name != AttributeName::VerifiedEmail
        }
    }
}

/// Checks `declined_attributes`, keys an app asked for that the user did not share, and
/// returns one problem per key whose scope none of `openid_credentials`, the linked accounts
/// of the identity, has.
pub fn check_declined_attributes(
    openid_credentials: &[OpenIdCredential],
    declined_attributes: &[AttributeKey],
) -> Vec<String> {
    declined_attributes
        .iter()
        .filter(|key| !holds_scope(openid_credentials, key.scope.as_ref()))
        .map(|key| format!("No linked account holds the declined attribute {key}"))
        .collect()
}

/// Remembers, for the account of `anchor_number` whose principal is `account_principal` at
/// `origin`, the values in `shared_values` (by the key as the app asked for it) as shared
/// and the keys in `declined_attributes` as declined, at `now_ns`. A key both shared and
/// declined is remembered as shared. Choices for other keys stay.
pub fn record_attribute_decisions(
    anchor_number: AnchorNumber,
    origin: &FrontendHostname,
    account_principal: Principal,
    shared_values: BTreeMap<String, String>,
    declined_attributes: &[AttributeKey],
    now_ns: Timestamp,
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
                    decided_at_ns: now_ns,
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
                    decided_at_ns: now_ns,
                },
            );
        }

        storage.write_attribute_decisions(
            anchor_number,
            origin,
            account_principal,
            decisions,
            now_ns,
        )
    })
}

/// Whether one of `openid_credentials` is a linked account for `scope`. The absent scope
/// needs none.
fn holds_scope(openid_credentials: &[OpenIdCredential], scope: Option<&AttributeScope>) -> bool {
    let Some(scope) = scope else {
        return true;
    };
    openid_credentials
        .iter()
        .any(|credential| credential.matched_attribute_scope().as_ref() == Some(scope))
}

/// Every value `anchor` holds for `key`: an unscoped key covers every linked account and
/// the verified emails, a scoped one its own linked account.
fn list_attribute_options(anchor: &Anchor, key: &AttributeKey) -> Vec<AttributeOption> {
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
        let (value, is_private_relay) = match key.attribute_name {
            Email => (credential.get_email(), credential.has_private_relay_email()),
            Name => (credential.get_name(), false),
            VerifiedEmail => (
                credential.get_verified_email(),
                credential.has_private_relay_email(),
            ),
        };
        if let Some(value) = value {
            options.push(AttributeOption {
                key: AttributeKey {
                    scope: Some(scope),
                    attribute_name: key.attribute_name,
                },
                value,
                added_at_ns: credential.created_at_ns,
                is_private_relay,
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
                is_private_relay: verified_email.is_private_relay == Some(true),
            });
        }
    }
    options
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
    read_account_decisions(anchor_number, &origin, account_principal)
}

/// What the account whose principal is `account_principal` of `anchor_number` at `origin`
/// chose.
fn read_account_decisions(
    anchor_number: AnchorNumber,
    origin: &FrontendHostname,
    account_principal: Principal,
) -> BTreeMap<String, AttributeDecision> {
    state::storage_borrow(|storage| storage.read_anchor_application_config(anchor_number, origin))
        .map(|config| config.attribute_decisions(account_principal))
        .unwrap_or_default()
}

/// Whether `decision` was made at most [`MAX_REUSED_DECISION_AGE_NS`] before `now_ns`.
fn is_reusable(decision: &AttributeDecision, now_ns: Timestamp) -> bool {
    now_ns.saturating_sub(decision.decided_at_ns) <= MAX_REUSED_DECISION_AGE_NS
}

fn sha256(bytes: &[u8]) -> [u8; 32] {
    Sha256::digest(bytes).into()
}
