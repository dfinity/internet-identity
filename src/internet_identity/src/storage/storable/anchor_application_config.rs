use crate::attribute_decisions::{AttributeChoice, AttributeDecision};
use crate::origin::OriginSha256;
use crate::storage::anchor::WebPushSubscription;
use crate::storage::storable::account_number::StorableAccountNumber;
use crate::storage::storable::application::StorableOriginSha256;
use crate::storage::storable::browser_id::StorableBrowserId;
use crate::storage::storable::notifications::webpush::subscription::StorableWebPushSubscription;
use candid::Principal;
use ic_stable_structures::storable::Bound;
use ic_stable_structures::Storable;
use internet_identity_interface::internet_identity::types::{BrowserId, Timestamp};
use minicbor::bytes::ByteVec;
use minicbor::{Decode, Encode};
use std::borrow::Cow;
use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet};

/// How many attribute choices are kept per account at an app. Bounds what an app can make II
/// store by asking for many keys; the oldest choices go first.
const MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT: usize = 32;

/// An installed web app's subscription on one browser entry, and the account it delivers
/// for: the one whose session subscribed last, by the principal the account keeps when it
/// is given a number.
#[derive(Encode, Decode, Clone, Ord, Eq, PartialEq, PartialOrd, Debug)]
#[cbor(map)]
pub struct StorablePwaSubscription {
    #[n(0)]
    pub subscription: Option<StorableWebPushSubscription>, // None on a slot its app disabled before any subscribe
    #[cbor(n(1), with = "minicbor::bytes")]
    pub account_principal: Vec<u8>,
    #[n(2)]
    pub disabled_at_ns: Option<Timestamp>, // None while the app has not disabled it
}

/// [`StorablePwaSubscription`] read back.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PwaSubscription {
    /// What the installed web app registered. `None` on a slot its app disabled before it
    /// prepared or set a subscription there.
    pub subscription: Option<WebPushSubscription>,
    pub account_principal: Principal,
    /// When the app disabled the subscription on its device: nothing is sent to it from
    /// then on, and the device is not notified another way, until the slot is prepared or
    /// set again or the user allows notifications there again. A disabled slot outlives
    /// its sessions, its endpoint and a removal without a subscription. `None` while the
    /// app has not.
    pub disabled_at_ns: Option<Timestamp>,
}

impl PwaSubscription {
    /// Whether the device is notified through this slot or, once its app disabled it, not at
    /// all. A slot that is still being prepared takes nothing.
    pub fn takes_notifications(&self) -> bool {
        let is_ready = matches!(self.subscription, Some(WebPushSubscription::Ready(_)));
        is_ready || self.disabled_at_ns.is_some()
    }
}

impl TryFrom<StorablePwaSubscription> for PwaSubscription {
    type Error = String;

    /// A row this canister wrote, read back: refusing it means the row is not what it
    /// claims to be.
    fn try_from(value: StorablePwaSubscription) -> Result<Self, Self::Error> {
        let StorablePwaSubscription {
            subscription,
            account_principal,
            disabled_at_ns,
        } = value;
        let subscription = subscription
            .map(WebPushSubscription::try_from)
            .transpose()?;
        let account_principal = Principal::try_from_slice(&account_principal)
            .map_err(|err| format!("the account principal does not read back: {err}"))?;
        Ok(Self {
            subscription,
            account_principal,
            disabled_at_ns,
        })
    }
}

impl From<PwaSubscription> for StorablePwaSubscription {
    fn from(value: PwaSubscription) -> Self {
        let PwaSubscription {
            subscription,
            account_principal,
            disabled_at_ns,
        } = value;
        let subscription = subscription.map(StorableWebPushSubscription::from);
        let account_principal = account_principal.as_slice().to_vec();
        Self {
            subscription,
            account_principal,
            disabled_at_ns,
        }
    }
}

/// Which installed web app a subscription is for: the browser entry it was subscribed on,
/// and the frontend of the app it was subscribed from, by the SHA-256 of that frontend's
/// origin. An app served from several origins has one installed web app per origin.
#[derive(Encode, Decode, Clone, Copy, Ord, Eq, PartialEq, PartialOrd, Debug)]
#[cbor(array)]
pub struct StorablePwaSlot {
    #[n(0)]
    pub browser_id: StorableBrowserId,
    #[n(1)]
    pub frontend_origin_hash: StorableOriginSha256,
}

/// What the identity holds for one app. Keys 1 and 4 are retired and never reused: rows
/// that carry them decode with them skipped.
#[derive(Encode, Decode, Default, Clone, Ord, Eq, PartialEq, PartialOrd, Debug)]
#[cbor(map)]
pub struct AnchorApplicationConfig {
    #[n(0)]
    pub default_account_number: Option<StorableAccountNumber>, // None is the unreserved synthetic account
    #[n(2)]
    pub last_notified_at_ns: Option<Timestamp>, // None if the app never reached a browser
    #[n(3)]
    pub notifications: Option<PermissionDecision>, // None if the identity never decided
    // #[n(4)] RETIRED, never reuse
    /// The app's own installed web app subscriptions, one per browser entry and frontend.
    /// None if the app never subscribed one, or every one it did was removed.
    #[n(5)]
    pub pwa_webpush_subscriptions: Option<BTreeMap<StorablePwaSlot, StorablePwaSubscription>>,
    /// What the user chose on the attribute consent screen, by the principal of the account
    /// it was for (the one the account keeps when the default account is given a number),
    /// then by the key as the app asked for it. None if no account decided anything.
    #[n(6)]
    pub attribute_decisions: Option<BTreeMap<ByteVec, StorableAttributeDecisions>>,
}

/// One account's attribute choices at an app, by the key as the app asked for it.
pub type StorableAttributeDecisions = BTreeMap<String, StorableAttributeDecision>;

/// [`AttributeDecision`] as stored.
#[derive(Encode, Decode, Clone, Ord, Eq, PartialEq, PartialOrd, Debug)]
#[cbor(map)]
pub struct StorableAttributeDecision {
    #[n(0)]
    pub choice: StorableAttributeChoice,
    #[n(1)]
    pub decided_at_ns: Timestamp,
}

/// [`AttributeChoice`] as stored.
#[derive(Encode, Decode, Clone, Ord, Eq, PartialEq, PartialOrd, Debug)]
pub enum StorableAttributeChoice {
    #[n(0)]
    Shared {
        #[cbor(n(0), with = "minicbor::bytes")]
        value_sha256: [u8; 32],
    },
    #[n(1)]
    Declined,
}

impl From<StorableAttributeDecision> for AttributeDecision {
    fn from(value: StorableAttributeDecision) -> Self {
        let StorableAttributeDecision {
            choice,
            decided_at_ns,
        } = value;
        let choice = match choice {
            StorableAttributeChoice::Shared { value_sha256 } => {
                AttributeChoice::Shared { value_sha256 }
            }
            StorableAttributeChoice::Declined => AttributeChoice::Declined,
        };
        Self {
            choice,
            decided_at_ns,
        }
    }
}

impl From<AttributeDecision> for StorableAttributeDecision {
    fn from(value: AttributeDecision) -> Self {
        let AttributeDecision {
            choice,
            decided_at_ns,
        } = value;
        let choice = match choice {
            AttributeChoice::Shared { value_sha256 } => {
                StorableAttributeChoice::Shared { value_sha256 }
            }
            AttributeChoice::Declined => StorableAttributeChoice::Declined,
        };
        Self {
            choice,
            decided_at_ns,
        }
    }
}

/// The identity's answer to an app asking for a permission. Switching the permission keeps
/// the decision, so a permission that was allowed and then denied is remembered as denied.
/// Only forgetting the app clears it.
#[derive(Encode, Decode, Clone, Copy, Ord, Eq, PartialEq, PartialOrd, Debug)]
#[cbor(map)]
pub struct PermissionDecision {
    #[n(0)]
    pub allowed: bool,
    #[n(1)]
    pub changed_at_ns: Timestamp,
}

impl AnchorApplicationConfig {
    pub fn notifications_allowed(&self) -> bool {
        self.notifications.is_some_and(|decision| decision.allowed)
    }

    /// Whether the identity decided any permission for the app, which is what lists it.
    pub fn has_permission_decision(&self) -> bool {
        let Self {
            default_account_number: _,
            last_notified_at_ns: _,
            notifications,
            pwa_webpush_subscriptions: _,
            attribute_decisions: _,
        } = self;
        notifications.is_some()
    }

    /// The config without its permission decisions, what followed from them, and the
    /// attribute choices of every account.
    pub fn forgotten(self) -> Self {
        let Self {
            default_account_number,
            last_notified_at_ns: _,
            notifications: _,
            pwa_webpush_subscriptions: _,
            attribute_decisions: _,
        } = self;
        Self {
            default_account_number,
            last_notified_at_ns: None,
            notifications: None,
            pwa_webpush_subscriptions: None,
            attribute_decisions: None,
        }
    }

    /// What the account whose principal is `account_principal` chose on the attribute
    /// consent screen, by the key as the app asked for it.
    pub fn attribute_decisions(
        &self,
        account_principal: Principal,
    ) -> BTreeMap<String, AttributeDecision> {
        let account_principal = ByteVec::from(account_principal.as_slice().to_vec());
        let Some(decisions) = self
            .attribute_decisions
            .as_ref()
            .and_then(|decisions_by_account| decisions_by_account.get(&account_principal))
        else {
            return BTreeMap::new();
        };
        decisions
            .iter()
            .map(|(key, decision)| (key.clone(), AttributeDecision::from(decision.clone())))
            .collect()
    }

    /// Replaces the choices of the account whose principal is `account_principal` with
    /// `decisions`, less the oldest beyond [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`]. An
    /// account without choices is dropped, and a map holding no account is stored as `None`.
    pub fn set_attribute_decisions(
        &mut self,
        account_principal: Principal,
        decisions: BTreeMap<String, AttributeDecision>,
    ) {
        let account_principal = ByteVec::from(account_principal.as_slice().to_vec());
        let mut decisions_by_account = self.attribute_decisions.take().unwrap_or_default();
        if decisions.is_empty() {
            decisions_by_account.remove(&account_principal);
        } else {
            let decisions = keep_newest_decisions(decisions)
                .into_iter()
                .map(|(key, decision)| (key, StorableAttributeDecision::from(decision)))
                .collect();
            decisions_by_account.insert(account_principal, decisions);
        }
        self.attribute_decisions =
            (!decisions_by_account.is_empty()).then_some(decisions_by_account);
    }

    /// How many attribute choices each account keeps, by the account's principal. An account
    /// without choices, or whose stored principal does not read back, is left out.
    pub fn attribute_decision_counts(&self) -> BTreeMap<Principal, u64> {
        let mut decision_counts = BTreeMap::new();
        for (account_principal, decisions) in self.attribute_decisions.iter().flatten() {
            let Ok(account_principal) = Principal::try_from_slice(account_principal) else {
                continue;
            };
            decision_counts.insert(account_principal, count_decisions(decisions));
        }
        decision_counts
    }

    /// How many attribute choices the config holds, over all accounts.
    pub fn attribute_decision_count(&self) -> u64 {
        self.attribute_decisions
            .iter()
            .flatten()
            .map(|(_, decisions)| count_decisions(decisions))
            .sum()
    }

    /// Drops the attribute choices of every account whose principal is not in
    /// `account_principals`.
    pub fn retain_attribute_decisions_of(&mut self, account_principals: &BTreeSet<Principal>) {
        let Some(mut decisions_by_account) = self.attribute_decisions.take() else {
            return;
        };
        decisions_by_account.retain(|account_principal, _| {
            Principal::try_from_slice(account_principal)
                .is_ok_and(|account_principal| account_principals.contains(&account_principal))
        });
        self.attribute_decisions =
            (!decisions_by_account.is_empty()).then_some(decisions_by_account);
    }

    /// The installed app subscription on `browser_id` for the frontend whose origin hashes
    /// to `frontend_origin_hash`. One that does not read back reads as none, which the app
    /// recovers from by subscribing again.
    pub fn pwa_webpush_subscription(
        &self,
        browser_id: BrowserId,
        frontend_origin_hash: OriginSha256,
    ) -> Option<PwaSubscription> {
        let stored_subscriptions = self.pwa_webpush_subscriptions.as_ref()?;
        let frontend_origin_hash = StorableOriginSha256::from(frontend_origin_hash);
        let stored_subscription = stored_subscriptions.get(&StorablePwaSlot {
            browser_id,
            frontend_origin_hash,
        })?;
        read_back_pwa_subscription(browser_id, stored_subscription)
    }

    /// Every installed app subscription on `browser_id`, whichever frontend it is for, with
    /// the hash of that frontend's origin. Ones that do not read back are left out.
    pub fn pwa_webpush_subscriptions_of_browser(
        &self,
        browser_id: BrowserId,
    ) -> Vec<(OriginSha256, PwaSubscription)> {
        let mut subscriptions = Vec::new();
        for (slot, stored_subscription) in self.pwa_webpush_subscriptions.iter().flatten() {
            if slot.browser_id != browser_id {
                continue;
            }
            if let Some(subscription) = read_back_pwa_subscription(browser_id, stored_subscription)
            {
                subscriptions.push((OriginSha256::from(slot.frontend_origin_hash), subscription));
            }
        }
        subscriptions
    }

    /// Every installed app subscription, on every browser entry and for every frontend,
    /// with the entry and the hash of the frontend's origin it is held under. Ones that do
    /// not read back are left out.
    pub fn pwa_webpush_subscription_slots(
        &self,
    ) -> Vec<(BrowserId, OriginSha256, PwaSubscription)> {
        let mut subscriptions = Vec::new();
        for (slot, stored_subscription) in self.pwa_webpush_subscriptions.iter().flatten() {
            if let Some(subscription) =
                read_back_pwa_subscription(slot.browser_id, stored_subscription)
            {
                let frontend_origin_hash = OriginSha256::from(slot.frontend_origin_hash);
                subscriptions.push((slot.browser_id, frontend_origin_hash, subscription));
            }
        }
        subscriptions
    }

    /// Puts `subscription` on `browser_id` for the frontend whose origin hashes to
    /// `frontend_origin_hash`, or with `None` empties that slot. A map holding nothing is
    /// stored as `None`.
    pub fn set_pwa_webpush_subscription(
        &mut self,
        browser_id: BrowserId,
        frontend_origin_hash: OriginSha256,
        subscription: Option<PwaSubscription>,
    ) {
        let frontend_origin_hash = StorableOriginSha256::from(frontend_origin_hash);
        let slot = StorablePwaSlot {
            browser_id,
            frontend_origin_hash,
        };
        let mut subscriptions = self.pwa_webpush_subscriptions.take().unwrap_or_default();
        match subscription {
            Some(subscription) => {
                subscriptions.insert(slot, StorablePwaSubscription::from(subscription));
            }
            None => {
                subscriptions.remove(&slot);
            }
        }
        self.pwa_webpush_subscriptions = (!subscriptions.is_empty()).then_some(subscriptions);
    }

    /// Empties every slot of every browser entry in `browser_ids`, answering whether any
    /// held anything.
    pub fn remove_pwa_webpush_subscriptions_of_browsers(
        &mut self,
        browser_ids: &BTreeSet<StorableBrowserId>,
    ) -> bool {
        let Some(mut subscriptions) = self.pwa_webpush_subscriptions.take() else {
            return false;
        };
        let held_count = subscriptions.len();
        subscriptions.retain(|slot, _| !browser_ids.contains(&slot.browser_id));
        let has_removed = subscriptions.len() != held_count;
        self.pwa_webpush_subscriptions = (!subscriptions.is_empty()).then_some(subscriptions);
        has_removed
    }

    /// Empties every slot.
    pub fn clear_pwa_webpush_subscriptions(&mut self) {
        self.pwa_webpush_subscriptions = None;
    }
}

/// `decisions`, less the oldest beyond [`MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT`].
fn keep_newest_decisions(
    decisions: BTreeMap<String, AttributeDecision>,
) -> BTreeMap<String, AttributeDecision> {
    let mut newest_decisions: Vec<(String, AttributeDecision)> = decisions.into_iter().collect();
    newest_decisions.sort_by_key(|(_, decision)| Reverse(decision.decided_at_ns));
    newest_decisions.truncate(MAX_ATTRIBUTE_DECISIONS_PER_ACCOUNT);
    newest_decisions.into_iter().collect()
}

/// The number of choices in `decisions`.
fn count_decisions(decisions: &StorableAttributeDecisions) -> u64 {
    u64::try_from(decisions.len()).unwrap_or(u64::MAX)
}

/// `stored_subscription`, held on `browser_id`, read back. `None`, logged, where it does
/// not read back.
fn read_back_pwa_subscription(
    browser_id: BrowserId,
    stored_subscription: &StorablePwaSubscription,
) -> Option<PwaSubscription> {
    PwaSubscription::try_from(stored_subscription.clone())
        .inspect_err(|reason| {
            ic_cdk::println!(
                "ERROR: dropped an installed app subscription of browser {browser_id} as unreadable: {reason}"
            );
        })
        .ok()
}

impl Storable for AnchorApplicationConfig {
    fn to_bytes(&self) -> Cow<'_, [u8]> {
        let mut buffer = Vec::new();
        minicbor::encode(self, &mut buffer).expect("failed to encode AnchorApplicationConfig");
        Cow::Owned(buffer)
    }

    fn from_bytes(bytes: Cow<'_, [u8]>) -> Self {
        minicbor::decode(&bytes).expect("failed to decode AnchorApplicationConfig")
    }

    const BOUND: Bound = Bound::Unbounded;
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn should_roundtrip_through_storable() {
        let config = AnchorApplicationConfig {
            default_account_number: None,
            last_notified_at_ns: Some(2),
            notifications: Some(PermissionDecision {
                allowed: false,
                changed_at_ns: 3,
            }),
            pwa_webpush_subscriptions: Some(BTreeMap::from([(
                StorablePwaSlot {
                    browser_id: 4,
                    frontend_origin_hash: StorableOriginSha256::from_origin(
                        &"https://app.example".to_string(),
                    ),
                },
                StorablePwaSubscription {
                    subscription: Some(StorableWebPushSubscription::Pending {
                        secret_key: vec![1; 32],
                        sender_seed: vec![2; 32],
                        minted_at_ns: 6,
                    }),
                    account_principal: vec![5; 29],
                    disabled_at_ns: None,
                },
            )])),
            attribute_decisions: Some(BTreeMap::from([(
                ByteVec::from(vec![5; 29]),
                BTreeMap::from([
                    (
                        "email".to_string(),
                        StorableAttributeDecision {
                            choice: StorableAttributeChoice::Shared {
                                value_sha256: [7; 32],
                            },
                            decided_at_ns: 8,
                        },
                    ),
                    (
                        "name".to_string(),
                        StorableAttributeDecision {
                            choice: StorableAttributeChoice::Declined,
                            decided_at_ns: 9,
                        },
                    ),
                ]),
            )])),
        };
        assert_eq!(
            AnchorApplicationConfig::from_bytes(config.to_bytes()),
            config
        );
    }

    /// Rows carrying the retired key 1 decode as an app the identity decided nothing for.
    #[test]
    fn should_skip_the_retired_consent_key() {
        let mut buffer = Vec::new();
        let mut encoder = minicbor::Encoder::new(&mut buffer);
        encoder.map(2).unwrap();
        encoder.u8(1).unwrap().u64(7).unwrap();
        encoder.u8(2).unwrap().u64(9).unwrap();

        let decoded = AnchorApplicationConfig::from_bytes(Cow::Borrowed(&buffer));
        assert_eq!(decoded.notifications, None);
        assert_eq!(decoded.last_notified_at_ns, Some(9));
        assert!(!decoded.has_permission_decision());
    }

    fn pending_subscription(seed: u8) -> StorablePwaSubscription {
        StorablePwaSubscription {
            subscription: Some(StorableWebPushSubscription::Pending {
                secret_key: vec![seed; 32],
                sender_seed: vec![seed; 32],
                minted_at_ns: 6,
            }),
            account_principal: vec![5; 29],
            disabled_at_ns: None,
        }
    }

    fn frontend(origin: &str) -> OriginSha256 {
        OriginSha256::from_origin(origin)
    }

    /// Rows carrying the retired key 4, subscriptions keyed by browser entry alone, decode
    /// as holding none.
    #[test]
    fn should_skip_the_retired_per_browser_subscriptions_key() {
        let mut buffer = Vec::new();
        let mut encoder = minicbor::Encoder::new(&mut buffer);
        encoder.map(2).unwrap();
        encoder.u8(2).unwrap().u64(9).unwrap();
        encoder.u8(4).unwrap().map(1).unwrap().u32(4).unwrap();
        encoder.encode(pending_subscription(1)).unwrap();

        let decoded = AnchorApplicationConfig::from_bytes(Cow::Borrowed(&buffer));
        assert_eq!(decoded.pwa_webpush_subscriptions, None);
        assert_eq!(decoded.last_notified_at_ns, Some(9));
    }

    /// A subscription written before it could be disabled, without key 2, decodes as
    /// enabled, and a disabled one keeps when it was disabled.
    #[test]
    fn should_read_a_subscription_without_a_disabled_time_as_enabled() {
        #[derive(Encode)]
        #[cbor(map)]
        struct StorablePwaSubscriptionWithoutDisabledTime {
            #[n(0)]
            subscription: Option<StorableWebPushSubscription>,
            #[cbor(n(1), with = "minicbor::bytes")]
            account_principal: Vec<u8>,
        }
        let StorablePwaSubscription {
            subscription,
            account_principal,
            disabled_at_ns: _,
        } = pending_subscription(1);
        let mut buffer = Vec::new();
        minicbor::encode(
            StorablePwaSubscriptionWithoutDisabledTime {
                subscription,
                account_principal,
            },
            &mut buffer,
        )
        .unwrap();

        let decoded: StorablePwaSubscription = minicbor::decode(&buffer).unwrap();
        assert_eq!(decoded, pending_subscription(1));

        let disabled_subscription = StorablePwaSubscription {
            disabled_at_ns: Some(8),
            ..pending_subscription(1)
        };
        let mut buffer = Vec::new();
        minicbor::encode(&disabled_subscription, &mut buffer).unwrap();
        let decoded: StorablePwaSubscription = minicbor::decode(&buffer).unwrap();
        assert_eq!(decoded, disabled_subscription);
    }

    /// A slot its app disabled before any subscribe is written without key 0, and reads
    /// back as disabled with no subscription.
    #[test]
    fn should_roundtrip_a_disabled_slot_without_a_subscription() {
        let disabled_slot = StorablePwaSubscription {
            subscription: None,
            account_principal: vec![5; 29],
            disabled_at_ns: Some(8),
        };
        let mut buffer = Vec::new();
        minicbor::encode(&disabled_slot, &mut buffer).unwrap();

        let decoded: StorablePwaSubscription = minicbor::decode(&buffer).unwrap();
        assert_eq!(decoded, disabled_slot);
        let read_back = PwaSubscription::try_from(decoded).expect("a readable row");
        assert_eq!(read_back.subscription, None);
        assert_eq!(read_back.disabled_at_ns, Some(8));
    }

    #[test]
    fn should_keep_one_slot_per_frontend_on_a_browser_entry() {
        let mut config = AnchorApplicationConfig::default();
        let subscription_of =
            |seed| PwaSubscription::try_from(pending_subscription(seed)).expect("a readable row");
        config.set_pwa_webpush_subscription(
            4,
            frontend("https://a.example"),
            Some(subscription_of(1)),
        );
        config.set_pwa_webpush_subscription(
            4,
            frontend("https://b.example"),
            Some(subscription_of(2)),
        );
        config.set_pwa_webpush_subscription(
            5,
            frontend("https://a.example"),
            Some(subscription_of(3)),
        );

        assert_eq!(
            config.pwa_webpush_subscription(4, frontend("https://b.example")),
            Some(subscription_of(2))
        );
        assert_eq!(
            config.pwa_webpush_subscription(4, frontend("https://c.example")),
            None
        );
        let mut frontends_of_browser: Vec<OriginSha256> = config
            .pwa_webpush_subscriptions_of_browser(4)
            .into_iter()
            .map(|(frontend_origin_hash, _)| frontend_origin_hash)
            .collect();
        frontends_of_browser.sort();
        let mut expected_frontends =
            vec![frontend("https://a.example"), frontend("https://b.example")];
        expected_frontends.sort();
        assert_eq!(frontends_of_browser, expected_frontends);

        config.set_pwa_webpush_subscription(4, frontend("https://a.example"), None);
        assert_eq!(
            config.pwa_webpush_subscription(4, frontend("https://b.example")),
            Some(subscription_of(2))
        );
        assert!(config.remove_pwa_webpush_subscriptions_of_browsers(&BTreeSet::from([4])));
        assert!(config.pwa_webpush_subscriptions_of_browser(4).is_empty());
        assert_eq!(
            config.pwa_webpush_subscription(5, frontend("https://a.example")),
            Some(subscription_of(3))
        );
    }

    #[test]
    fn should_keep_the_default_account_when_forgotten() {
        let config = AnchorApplicationConfig {
            default_account_number: Some(5),
            last_notified_at_ns: Some(2),
            notifications: Some(PermissionDecision {
                allowed: true,
                changed_at_ns: 3,
            }),
            pwa_webpush_subscriptions: Some(BTreeMap::from([(
                StorablePwaSlot {
                    browser_id: 4,
                    frontend_origin_hash: StorableOriginSha256::from_origin(
                        &"https://app.example".to_string(),
                    ),
                },
                StorablePwaSubscription {
                    subscription: Some(StorableWebPushSubscription::Pending {
                        secret_key: vec![1; 32],
                        sender_seed: vec![2; 32],
                        minted_at_ns: 6,
                    }),
                    account_principal: vec![5; 29],
                    disabled_at_ns: None,
                },
            )])),
            attribute_decisions: Some(BTreeMap::from([(
                ByteVec::from(vec![5; 29]),
                BTreeMap::from([(
                    "email".to_string(),
                    StorableAttributeDecision {
                        choice: StorableAttributeChoice::Declined,
                        decided_at_ns: 9,
                    },
                )]),
            )])),
        };
        assert_eq!(
            config.forgotten(),
            AnchorApplicationConfig {
                default_account_number: Some(5),
                last_notified_at_ns: None,
                notifications: None,
                pwa_webpush_subscriptions: None,
                attribute_decisions: None,
            }
        );
    }
}
