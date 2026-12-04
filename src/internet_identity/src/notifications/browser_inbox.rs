//! What each browser has yet to collect, one entry per wake-up sent.
//!
//! The canister deposits an entry before posting its wake-up, and the service worker
//! collects one on every wake-up, so wake-ups and collected notifications stay one to
//! one. What the worker renders afterwards is its own business, not this module's.
//!
//! The inbox lives on the browser's entry. An entry leaves it when the worker collects or
//! removes it, when it expires or is pushed out of a full inbox, when its wake-up fails,
//! and when the identity stops allowing its app.

use crate::notifications::delivery_metrics::{self, Reason};
use crate::notifications::dispatch::DeliveryTarget;
use crate::origin::ApplicationOrigin;
use crate::state::{storage_borrow, storage_borrow_mut};
use crate::storage::anchor::{
    Anchor, InboxNotification, InboxNotificationKind, WebPushSubscription,
};
use crate::storage::{PwaSubscriptionHolder, Storage};
use candid::Principal;
use ic_stable_structures::Memory;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, AppGetPwaNotificationResponse, BrowserId, InboxNotificationId, NotShownReason,
    NotificationToShow, PwaNotification, PwaNotificationEvent, Timestamp,
};

/// Most entries one inbox holds. A new one past it replaces the oldest.
pub(crate) const CAPACITY: usize = 100;

/// Put a notification behind the inbox's newest, dropping what expired first, and name
/// it so the wake-up announcing it can ask for that entry and no other.
///
/// Every deposit earns a wake-up of its own, including one that overflows the inbox.
/// Answers the entry as deposited, and the oldest where the inbox was full.
pub(crate) fn deposit(
    inbox: &mut Vec<InboxNotification>,
    next_id: &mut InboxNotificationId,
    mut notification: InboxNotification,
    now_ns: Timestamp,
) -> (InboxNotification, Option<InboxNotification>) {
    notification.inbox_notification_id = *next_id;
    *next_id = next_id.wrapping_add(1);
    inbox.retain(|entry| entry.expires_at_ns > now_ns);
    let overflowed_entry = (inbox.len() >= CAPACITY).then(|| inbox.remove(0));
    inbox.push(notification.clone());
    (notification, overflowed_entry)
}

/// A failed post means no wake-up is coming for the entry it named, so that entry goes
/// with it and nothing else does: every deposit is named by the push that carries it, so
/// a failure says nothing about the entries around it. Nothing goes once whoever held the
/// posted address registered elsewhere, since the new registration may have dropped it.
pub(crate) fn remove_after_failed_wake_up(
    anchor_number: AnchorNumber,
    browser_id: BrowserId,
    target: DeliveryTarget,
    notification: &InboxNotification,
    endpoint: &str,
) {
    storage_borrow_mut(|storage| {
        let Ok(mut anchor) = storage.read(anchor_number) else {
            return;
        };
        let posted_to = read_posted_endpoint(storage, &anchor, browser_id, target);
        if posted_to.is_none_or(|posted_endpoint| posted_endpoint != endpoint) {
            return;
        }
        let Some(inbox) = anchor.notifications_for_browser_mut(browser_id) else {
            return;
        };
        // Already gone, so there is nothing owed: an entry that outlived its own wake-up
        // was taken by one, and the entries beside it have wake-ups of their own.
        let Some(own) = inbox.iter().position(|entry| entry == notification) else {
            return;
        };
        inbox.remove(own);
        if let Err(err) = storage.write(anchor) {
            ic_cdk::println!("Failed to drop a notification whose wake-up failed: {err}");
        }
    });
}

/// The endpoint `anchor`'s browser `browser_id` is registered at through `target`, read
/// through the registration `target` names, or `None` where it has none ready.
fn read_posted_endpoint<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    browser_id: BrowserId,
    target: DeliveryTarget,
) -> Option<String> {
    use DeliveryTarget::*;

    match target {
        Browser => anchor
            .webpush_subscription(browser_id)
            .and_then(WebPushSubscription::ready)
            .map(|registered_subscription| registered_subscription.endpoint.as_str().to_string()),
        Pwa { .. } => target
            .pwa_holder(anchor.anchor_number(), browser_id)
            .and_then(|holder| {
                let config = storage
                    .anchor_application_config(holder.anchor_number, holder.application_number)?;
                config.pwa_webpush_subscription(holder.browser_id, holder.frontend_origin_hash)
            })
            .and_then(|held_subscription| held_subscription.subscription)
            .and_then(WebPushSubscription::into_ready)
            .map(|registered_subscription| registered_subscription.endpoint.into_string()),
        App(app_id) => {
            // The app's address stands for this entry only while the entry still
            // points at it. A switch to another record, or an install started, makes
            // the queue somebody else's, and a late failure from the old address
            // would drop a notification this entry can still show.
            let browser = anchor.browser(browser_id)?;
            if !browser.is_pointing_at(app_id) {
                return None;
            }
            storage
                .notification_app(app_id)
                .and_then(|app| app.webpush_subscription)
                .and_then(WebPushSubscription::into_ready)
                .map(|registered_subscription| registered_subscription.endpoint.into_string())
        }
    }
}

/// Drop what an app deposited in every browser's inbox, so consent granted again later
/// brings none of it back.
pub(crate) fn remove_app_entries(anchor_number: AnchorNumber, origin: &ApplicationOrigin) {
    let origin = &origin.as_str().to_string();
    storage_borrow_mut(|storage| {
        let Ok(mut anchor) = storage.read(anchor_number) else {
            return;
        };
        // The app's entries, and those whose account no longer resolves, which are gone.
        let is_removed = |entry: &InboxNotification| match entry.kind {
            InboxNotificationKind::App { account_principal }
            | InboxNotificationKind::InstalledAppProbe { account_principal } => storage
                .lookup_account_with_principal(account_principal)
                .is_none_or(|account| {
                    account.anchor_number != anchor_number || account.origin == *origin
                }),
            InboxNotificationKind::Identity { .. } => false,
        };
        let browser_ids: Vec<BrowserId> =
            anchor.browsers().iter().map(|browser| browser.id).collect();
        let mut removed_entries = Vec::new();
        for browser_id in browser_ids {
            if let Some(inbox) = anchor.notifications_for_browser_mut(browser_id) {
                let (theirs, others): (Vec<_>, Vec<_>) =
                    std::mem::take(inbox).into_iter().partition(is_removed);
                *inbox = others;
                if !theirs.is_empty() {
                    removed_entries.push((browser_id, theirs));
                }
            }
        }
        if removed_entries.is_empty() {
            return;
        }
        if let Err(err) = storage.write(anchor) {
            ic_cdk::println!("Failed to drop what an app without consent deposited: {err}");
            return;
        }
        for (browser_id, entries) in removed_entries {
            delivery_metrics::count_removed_entries(
                anchor_number,
                browser_id,
                &entries,
                Reason::ConsentRevoked,
            );
        }
    });
}

/// The entry this id names, where it has not expired and the identity still allows the
/// origin it came from. An id is unique within its inbox, so there is one or none.
pub(crate) fn notification_named(
    anchor: &Anchor,
    browser_id: BrowserId,
    inbox_notification_id: InboxNotificationId,
    now_ns: Timestamp,
) -> Option<NotificationToShow> {
    let anchor_number = anchor.anchor_number();
    let entry = anchor
        .notifications_for_browser(browser_id)
        .iter()
        .find(|entry| {
            entry.inbox_notification_id == inbox_notification_id && entry.expires_at_ns > now_ns
        })?;
    let account_principal = match &entry.kind {
        InboxNotificationKind::App { account_principal } => *account_principal,
        // Ours names no app, so there is no origin to resolve and no consent to read: the
        // words for it are written in the service worker.
        InboxNotificationKind::Identity { event } => {
            let event = Some(event.clone());
            return Some(NotificationToShow {
                origin: None,
                account_number: None,
                canister_id: entry.sender,
                id: entry.notification_id,
                event,
            });
        }
        // The installed web app's to read, never this worker's.
        InboxNotificationKind::InstalledAppProbe { .. } => return None,
    };
    storage_borrow(|storage| {
        // The app and the account as it is numbered now, which naming the default account
        // changes. An account the identity no longer holds has nothing left to show.
        let account = storage
            .lookup_account_with_principal(account_principal)
            .filter(|account| account.anchor_number == anchor_number)?;
        storage
            .read_anchor_application_config(anchor_number, &account.origin)
            .filter(|config| config.notifications_allowed())
            .map(|_| NotificationToShow {
                origin: Some(account.origin.clone()),
                account_number: account.account_number,
                canister_id: entry.sender,
                id: entry.notification_id,
                event: None,
            })
    })
}

/// Remove the entry the service worker collected, which it showed unless it names how the
/// app failed to give it the content. One already gone is no error: expiry, a full inbox
/// or a failed wake-up may have dropped it first.
///
/// The id names one entry of one inbox, so nothing else is needed to tell it from an
/// expired entry, or from another application's notification carrying the same sender id.
///
/// An entry for an installed web app is left to that app's session.
pub(crate) fn remove_collected(
    anchor: Anchor,
    browser_id: BrowserId,
    inbox_notification_id: InboxNotificationId,
    not_shown: Option<NotShownReason>,
    now_ns: Timestamp,
) -> Result<(), String> {
    let is_installed_app_probe = anchor
        .notifications_for_browser(browser_id)
        .iter()
        .find(|entry| entry.inbox_notification_id == inbox_notification_id)
        .is_some_and(|entry| matches!(entry.kind, InboxNotificationKind::InstalledAppProbe { .. }));
    if is_installed_app_probe {
        return Ok(());
    }
    remove_entry(anchor, browser_id, inbox_notification_id, not_shown, now_ns)
}

/// Removes the entry `inbox_notification_id` names from `browser_id`'s inbox, counting it
/// collected unless `not_shown` names why it was not shown or it expired first. One
/// already gone is no error.
fn remove_entry(
    mut anchor: Anchor,
    browser_id: BrowserId,
    inbox_notification_id: InboxNotificationId,
    not_shown: Option<NotShownReason>,
    now_ns: Timestamp,
) -> Result<(), String> {
    storage_borrow_mut(|storage| {
        let anchor_number = anchor.anchor_number();
        let Some(inbox) = anchor.notifications_for_browser_mut(browser_id) else {
            return Ok(());
        };
        let Some(position) = inbox
            .iter()
            .position(|entry| entry.inbox_notification_id == inbox_notification_id)
        else {
            return Ok(());
        };
        let entry = inbox.remove(position);
        storage.write(anchor).map_err(|err| format!("{err}"))?;
        // `collect` hands out only unexpired entries, so one past its expiry was asked
        // for too late to be shown.
        let loss_reason = if entry.expires_at_ns <= now_ns {
            Some(Reason::FetchedTooLate)
        } else {
            not_shown.map(|not_shown| match not_shown {
                NotShownReason::PayloadUnreachable => Reason::PayloadUnreachable,
                NotShownReason::PayloadRejected => Reason::PayloadRejected,
            })
        };
        match loss_reason {
            None => delivery_metrics::count_collected(anchor_number, browser_id, &entry, now_ns),
            Some(reason) => {
                delivery_metrics::count_removed_entries(anchor_number, browser_id, [&entry], reason)
            }
        }
        Ok(())
    })
}

/// [`notification_named`] for an installed web app: only an entry of `holder`'s app for
/// the account `account_principal` names, in its browser entry's inbox. For an app's
/// notification, only what the app fetches the content with; for a probe, what Internet
/// Identity has to say. Both `None` where there is no such entry, or it expired.
pub(crate) fn find_pwa_notification(
    holder: PwaSubscriptionHolder,
    account_principal: Principal,
    inbox_notification_id: InboxNotificationId,
    now_ns: Timestamp,
) -> AppGetPwaNotificationResponse {
    let empty_response = AppGetPwaNotificationResponse {
        notification: None,
        event: None,
    };
    let Ok(anchor) = storage_borrow(|storage| storage.read(holder.anchor_number)) else {
        return empty_response;
    };
    let Some(entry) = pwa_entry(&anchor, holder, account_principal, inbox_notification_id)
        .filter(|entry| entry.expires_at_ns > now_ns)
    else {
        return empty_response;
    };
    match entry.kind {
        InboxNotificationKind::InstalledAppProbe { .. } => AppGetPwaNotificationResponse {
            notification: None,
            event: Some(PwaNotificationEvent::NotificationsOn),
        },
        InboxNotificationKind::App { .. } | InboxNotificationKind::Identity { .. } => {
            AppGetPwaNotificationResponse {
                notification: notification_named(
                    &anchor,
                    holder.browser_id,
                    inbox_notification_id,
                    now_ns,
                )
                .map(|shown_notification| PwaNotification {
                    canister_id: shown_notification.canister_id,
                    id: shown_notification.id,
                }),
                event: None,
            }
        }
    }
}

/// [`remove_collected`] for an installed web app: only an entry of `holder`'s app for the
/// account `account_principal` names, in its browser entry's inbox. Any other is no error,
/// as one already gone.
pub(crate) fn remove_pwa_collected(
    holder: PwaSubscriptionHolder,
    account_principal: Principal,
    inbox_notification_id: InboxNotificationId,
    not_shown: Option<NotShownReason>,
    now_ns: Timestamp,
) -> Result<(), String> {
    let anchor = storage_borrow(|storage| storage.read(holder.anchor_number))
        .map_err(|err| format!("{err}"))?;
    if pwa_entry(&anchor, holder, account_principal, inbox_notification_id).is_none() {
        return Ok(());
    }
    remove_entry(
        anchor,
        holder.browser_id,
        inbox_notification_id,
        not_shown,
        now_ns,
    )
}

/// The entry `inbox_notification_id` names in the inbox of `holder`'s browser entry, where
/// it is for the account `account_principal` names, which is an account at `holder`'s app.
fn pwa_entry(
    anchor: &Anchor,
    holder: PwaSubscriptionHolder,
    account_principal: Principal,
    inbox_notification_id: InboxNotificationId,
) -> Option<InboxNotification> {
    anchor
        .notifications_for_browser(holder.browser_id)
        .iter()
        .find(|entry| entry.inbox_notification_id == inbox_notification_id)
        .filter(|entry| entry.account_principal() == Some(account_principal))
        .cloned()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::notifications::installed_app::NotificationAppId;
    use crate::notifications::webpush::fixtures::subscription_at;
    use crate::notifications::webpush::fixtures::{
        anchor, app_for_key, app_key, setup, subscribe, APP_RELAY,
    };
    use crate::notifications::write_notifications_decision;
    use crate::SECOND_NS;

    fn app_origin(origin: &str) -> ApplicationOrigin {
        ApplicationOrigin::try_from(origin).expect("a bare origin")
    }
    use candid::Principal;
    use internet_identity_interface::internet_identity::types::{
        AccountNumber, IdentityForNotification, NotificationEvent,
    };
    use pretty_assertions::assert_eq;

    fn entry(notification_id: u64, expires_at_ns: Timestamp) -> InboxNotification {
        InboxNotification {
            // `deposit` names it; a fixture placed in an inbox by hand keeps the id it
            // was built with.
            inbox_notification_id: notification_id,
            kind: InboxNotificationKind::App {
                account_principal: Principal::from_slice(&[9; 10]),
            },
            sender: Principal::from_slice(&[7; 10]),
            notification_id,
            expires_at_ns,
        }
    }

    fn ids(inbox: &[InboxNotification]) -> Vec<u64> {
        inbox.iter().map(|one| one.notification_id).collect()
    }

    #[test]
    fn an_entry_is_added_behind_the_newest() {
        let mut inbox = Vec::new();
        let mut next_id = 0;

        for id in 1..=3 {
            deposit(
                &mut inbox,
                &mut next_id,
                entry(id, 60 * SECOND_NS),
                SECOND_NS,
            );
        }

        assert_eq!(ids(&inbox), vec![1, 2, 3]);
    }

    #[test]
    fn each_deposit_takes_the_next_id_of_the_inbox_it_lands_in() {
        let mut inbox = Vec::new();
        let mut next_id = 7;

        for id in 1..=3 {
            let (deposited_entry, _) = deposit(
                &mut inbox,
                &mut next_id,
                entry(id, 60 * SECOND_NS),
                SECOND_NS,
            );
            // What the wake-up announcing it names, which is also what is stored.
            assert_eq!(
                deposited_entry.inbox_notification_id,
                inbox.last().unwrap().inbox_notification_id
            );
        }

        assert_eq!(
            inbox
                .iter()
                .map(|one| one.inbox_notification_id)
                .collect::<Vec<_>>(),
            vec![7, 8, 9]
        );
        assert_eq!(next_id, 10);
    }

    /// The same notification reaching two devices is two entries, and a wake-up has to
    /// name one of them rather than both.
    #[test]
    fn one_notification_deposited_twice_is_named_twice() {
        let mut first = Vec::new();
        let mut second = Vec::new();
        let mut next_id = 0;

        let (to_first, _) = deposit(
            &mut first,
            &mut next_id,
            entry(1, 60 * SECOND_NS),
            SECOND_NS,
        );
        let (to_second, _) = deposit(
            &mut second,
            &mut next_id,
            entry(1, 60 * SECOND_NS),
            SECOND_NS,
        );

        assert_ne!(
            to_first.inbox_notification_id,
            to_second.inbox_notification_id
        );
    }

    #[test]
    fn adding_drops_what_expired_first() {
        let mut inbox = vec![entry(1, 2 * SECOND_NS), entry(2, 60 * SECOND_NS)];
        let mut next_id = 3;

        deposit(
            &mut inbox,
            &mut next_id,
            entry(3, 60 * SECOND_NS),
            2 * SECOND_NS,
        );

        assert_eq!(ids(&inbox), vec![2, 3]);
    }

    #[test]
    fn a_full_inbox_replaces_its_oldest() {
        let mut inbox: Vec<_> = (0..CAPACITY as u64)
            .map(|id| entry(id, 60 * SECOND_NS))
            .collect();
        let mut next_id = CAPACITY as u64;

        let (_, overflowed_entry) = deposit(
            &mut inbox,
            &mut next_id,
            entry(1_000, 60 * SECOND_NS),
            SECOND_NS,
        );

        // The entry pushed out is handed back, so it can be counted as lost.
        assert_eq!(overflowed_entry.map(|entry| entry.notification_id), Some(0));
        assert_eq!(inbox.len(), CAPACITY);
        assert_eq!(inbox.first().map(|one| one.notification_id), Some(1));
        assert_eq!(inbox.last().map(|one| one.notification_id), Some(1_000));
    }

    /// A full inbox of expired entries is a free one.
    #[test]
    fn a_full_inbox_of_expired_entries_takes_a_new_one() {
        let mut inbox: Vec<_> = (0..CAPACITY as u64)
            .map(|id| entry(id, 2 * SECOND_NS))
            .collect();
        let mut next_id = CAPACITY as u64;

        deposit(
            &mut inbox,
            &mut next_id,
            entry(1_000, 60 * SECOND_NS),
            2 * SECOND_NS,
        );

        assert_eq!(ids(&inbox), vec![1_000]);
    }

    const ORIGIN: &str = "https://app.example";
    const RELAY: &str = "https://relay.example/a";

    /// An identity signed in at `ORIGIN` from a registered browser, with the app
    /// allowed to notify it.
    fn signed_in() -> (AnchorNumber, BrowserId) {
        setup();
        let anchor_number = storage_borrow_mut(|storage| {
            let anchor = storage.allocate_anchor(0).expect("allocating an anchor");
            let anchor_number = anchor.anchor_number();
            storage.write(anchor).expect("writing the anchor");
            storage.sign_in_for_testing(anchor_number, &ORIGIN.to_string());
            anchor_number
        });
        let browser_id = anchor(anchor_number)
            .browsers()
            .first()
            .expect("signing in registers the browser")
            .id;
        subscribe(anchor_number, browser_id, RELAY, 0);
        write_notifications_decision(anchor_number, &app_origin(ORIGIN), true, 0)
            .expect("granting consent");
        (anchor_number, browser_id)
    }

    /// An entry of the app at `ORIGIN` for `anchor_number`'s unreserved default account.
    fn from_app(
        anchor_number: AnchorNumber,
        notification_id: u64,
        expires_at_ns: Timestamp,
    ) -> InboxNotification {
        let account_principal = storage_borrow(|storage| {
            storage.default_account_principal_for_testing(anchor_number, &ORIGIN.to_string())
        });
        InboxNotification {
            kind: InboxNotificationKind::App { account_principal },

            ..entry(notification_id, expires_at_ns)
        }
    }

    /// A named account of `anchor_number` at `ORIGIN`: its number and its principal.
    fn named_account(anchor_number: AnchorNumber) -> (Option<AccountNumber>, Principal) {
        storage_borrow_mut(|storage| {
            let account = storage
                .create_account(anchor_number, ORIGIN.to_string(), "Work".to_string(), 0)
                .expect("creating an account");
            (
                account.account_number,
                storage.account_principal_for_testing(&account),
            )
        })
    }

    fn put(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        notifications: impl IntoIterator<Item = InboxNotification>,
    ) {
        let mut stored = anchor(anchor_number);
        stored
            .notifications_for_browser_mut(browser_id)
            .expect("a listed browser")
            .extend(notifications);
        storage_borrow_mut(|storage| storage.write(stored)).expect("writing the anchor");
    }

    /// The first entry `collect` still hands out. Production never asks this, since a
    /// wake-up names its own entry, but what the filters let through is what these tests
    /// are about.
    fn first_collectable(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        now_ns: Timestamp,
    ) -> Option<NotificationToShow> {
        let anchor = anchor(anchor_number);
        let ids: Vec<_> = anchor
            .notifications_for_browser(browser_id)
            .iter()
            .map(|entry| entry.inbox_notification_id)
            .collect();
        ids.into_iter()
            .find_map(|id| notification_named(&anchor, browser_id, id, now_ns))
    }

    fn first_collectable_id(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        now_ns: Timestamp,
    ) -> Option<u64> {
        first_collectable(anchor_number, browser_id, now_ns).map(|one| one.id)
    }

    fn remove(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        notification: &NotificationToShow,
        now_ns: Timestamp,
    ) {
        // Every fixture here is named after the sender id it carries.
        remove_collected(
            anchor(anchor_number),
            browser_id,
            notification.id,
            None,
            now_ns,
        )
        .expect("removing");
    }

    fn left_for(anchor_number: AnchorNumber, browser_id: BrowserId) -> Vec<u64> {
        ids(anchor(anchor_number).notifications_for_browser(browser_id))
    }

    /// The iOS case: the entry holds no registration of its own and is delivered through
    /// the app it points at.
    fn routed_through_an_app() -> (AnchorNumber, BrowserId, NotificationAppId) {
        setup();
        let anchor_number = storage_borrow_mut(|storage| {
            let anchor = storage.allocate_anchor(0).expect("allocating an anchor");
            let anchor_number = anchor.anchor_number();
            storage.write(anchor).expect("writing the anchor");
            storage.sign_in_for_testing(anchor_number, &ORIGIN.to_string());
            anchor_number
        });
        let browser_id = anchor(anchor_number)
            .browsers()
            .first()
            .expect("signing in registers the browser")
            .id;
        // Outside the borrow below: it takes one of its own.
        let app = app_for_key(app_key(9), 0);
        let app_id = storage_borrow_mut(|storage| {
            storage
                .set_notification_app_subscription(app.id, Some(subscription_at(APP_RELAY, 0)), 0)
                .expect("the record is there");
            let mut stored = storage.read(anchor_number).expect("reading the anchor");
            stored.point_at_notification_app(browser_id, app.id);
            storage.write(stored).expect("pointing at the app");
            app.id
        });
        write_notifications_decision(anchor_number, &app_origin(ORIGIN), true, 0)
            .expect("granting consent");
        (anchor_number, browser_id, app_id)
    }

    #[test]
    fn a_failed_app_routed_wake_up_drops_its_entry() {
        let (anchor_number, browser_id, app_id) = routed_through_an_app();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS)],
        );

        remove_after_failed_wake_up(
            anchor_number,
            browser_id,
            DeliveryTarget::App(app_id),
            &from_app(anchor_number, 7, 60 * SECOND_NS),
            APP_RELAY,
        );

        assert_eq!(left_for(anchor_number, browser_id), Vec::<u64>::new());
    }

    #[test]
    fn a_failed_app_routed_wake_up_drops_its_entry_though_delivery_was_switched_off() {
        let (anchor_number, browser_id, app_id) = routed_through_an_app();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS)],
        );
        let mut stored = anchor(anchor_number);
        stored.disable_notification_app(browser_id);
        storage_borrow_mut(|storage| storage.write(stored)).expect("switching delivery off");

        remove_after_failed_wake_up(
            anchor_number,
            browser_id,
            DeliveryTarget::App(app_id),
            &from_app(anchor_number, 7, 60 * SECOND_NS),
            APP_RELAY,
        );

        assert_eq!(left_for(anchor_number, browser_id), Vec::<u64>::new());
    }

    /// A record another identity still points at keeps its address, so a failure posted
    /// for the app this entry has left still matches on endpoint. Only the entry's own
    /// route says whose queue this is.
    #[test]
    fn a_failed_wake_up_from_the_app_this_entry_left_removes_nothing() {
        use serde_bytes::ByteBuf;

        let (anchor_number, browser_id, left_behind) = routed_through_an_app();
        // Another identity keeps the record alive after this entry moves off it.
        storage_borrow_mut(|storage| {
            let other = storage
                .allocate_anchor(0)
                .expect("allocating a second anchor");
            let other_number = other.anchor_number();
            storage.write(other).expect("writing the second anchor");
            storage.sign_in_for_testing(other_number, &ORIGIN.to_string());
            let mut stored = storage.read(other_number).expect("reading it back");
            let other_browser = stored.browsers().first().expect("a browser").id;
            stored.point_at_notification_app(other_browser, left_behind);
            storage
                .write(stored)
                .expect("pointing the second identity at the app");
        });
        // Outside the borrow below: it takes one of its own.
        let app = app_for_key(ByteBuf::from(vec![8u8; 91]), 0);
        let moved_to = storage_borrow_mut(|storage| {
            storage
                .set_notification_app_subscription(
                    app.id,
                    Some(subscription_at("https://web.push.apple.com/second", 0)),
                    0,
                )
                .expect("the record is there");
            let mut stored = storage.read(anchor_number).expect("reading the anchor");
            stored.point_at_notification_app(browser_id, app.id);
            storage.write(stored).expect("pointing at the second app");
            app.id
        });
        assert_ne!(left_behind, moved_to);
        assert_eq!(
            storage_borrow(|storage| storage.notification_app(left_behind))
                .and_then(|app| app.webpush_subscription)
                .and_then(WebPushSubscription::into_ready)
                .map(|registered| registered.endpoint.into_string()),
            Some(APP_RELAY.to_string()),
            "the app this entry left should keep its address"
        );
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS)],
        );

        remove_after_failed_wake_up(
            anchor_number,
            browser_id,
            DeliveryTarget::App(left_behind),
            &from_app(anchor_number, 9, 60 * SECOND_NS),
            APP_RELAY,
        );

        assert_eq!(left_for(anchor_number, browser_id), vec![7]);
    }

    #[test]
    fn a_failed_app_routed_wake_up_for_an_old_endpoint_removes_nothing() {
        let (anchor_number, browser_id, app_id) = routed_through_an_app();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS)],
        );

        remove_after_failed_wake_up(
            anchor_number,
            browser_id,
            DeliveryTarget::App(app_id),
            &from_app(anchor_number, 7, 60 * SECOND_NS),
            "https://web.push.apple.com/b",
        );

        assert_eq!(left_for(anchor_number, browser_id), vec![7]);
    }

    #[test]
    fn an_acknowledgement_takes_the_entry_it_names_and_not_the_one_its_origin_points_at() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                identity_event(1, 60 * SECOND_NS),
                from_app(anchor_number, 1, 60 * SECOND_NS),
            ],
        );
        let shown = first_collectable(anchor_number, browser_id, 2 * SECOND_NS)
            .expect("the oldest is shown");
        assert!(shown.event.is_some());

        let crafted = NotificationToShow {
            origin: Some(ORIGIN.to_string()),
            event: None,
            ..shown
        };
        remove(anchor_number, browser_id, &crafted, 2 * SECOND_NS);

        assert_eq!(
            anchor(anchor_number).notifications_for_browser(browser_id),
            [from_app(anchor_number, 1, 60 * SECOND_NS)]
        );
    }

    fn identity_event(notification_id: u64, expires_at_ns: Timestamp) -> InboxNotification {
        InboxNotification {
            kind: InboxNotificationKind::Identity {
                event: NotificationEvent::NotificationsOn(IdentityForNotification {
                    anchor_number: 10_000,
                    name: None,
                }),
            },

            ..entry(notification_id, expires_at_ns)
        }
    }

    #[test]
    fn an_identity_event_can_be_acknowledged_and_leaves_the_queue() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                identity_event(1, 60 * SECOND_NS),
                from_app(anchor_number, 2, 60 * SECOND_NS),
            ],
        );

        let shown = first_collectable(anchor_number, browser_id, 2 * SECOND_NS)
            .expect("the event is shown");
        assert_eq!(shown.id, 1);
        assert!(shown.event.is_some());
        assert_eq!(shown.origin, None);

        remove(anchor_number, browser_id, &shown, 2 * SECOND_NS);

        assert_eq!(left_for(anchor_number, browser_id), vec![2]);
        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            Some(2)
        );
    }

    #[test]
    fn the_first_collectable_is_the_oldest_and_nothing_is_removed() {
        let (anchor_number, browser_id) = signed_in();
        let (account_number, account_principal) = named_account(anchor_number);
        let for_account = InboxNotification {
            kind: InboxNotificationKind::App { account_principal },
            ..from_app(anchor_number, 7, 60 * SECOND_NS)
        };
        put(
            anchor_number,
            browser_id,
            [for_account, from_app(anchor_number, 8, 60 * SECOND_NS)],
        );

        assert!(account_number.is_some());
        assert_eq!(
            first_collectable(anchor_number, browser_id, 2 * SECOND_NS),
            Some(NotificationToShow {
                origin: Some(ORIGIN.to_string()),
                account_number,
                canister_id: Principal::from_slice(&[7; 10]),
                id: 7,
                event: None,
            })
        );
        assert_eq!(left_for(anchor_number, browser_id), vec![7, 8]);
    }

    /// An app's entry whose account principal no longer resolves names no app and no
    /// account, so nothing shows it, and the next sweep of the inbox drops it.
    #[test]
    fn an_entry_whose_account_no_longer_resolves_is_gone() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                entry(7, 60 * SECOND_NS),
                from_app(anchor_number, 8, 60 * SECOND_NS),
            ],
        );

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            Some(8)
        );
        remove_app_entries(anchor_number, &app_origin("https://another.example"));
        assert_eq!(left_for(anchor_number, browser_id), vec![8]);
    }

    #[test]
    fn an_empty_inbox_has_nothing_collectable() {
        let (anchor_number, browser_id) = signed_in();

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, SECOND_NS),
            None
        );
    }

    #[test]
    fn the_one_behind_comes_once_what_was_collected_is_removed() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                from_app(anchor_number, 7, 60 * SECOND_NS),
                from_app(anchor_number, 8, 60 * SECOND_NS),
            ],
        );
        let collected =
            first_collectable(anchor_number, browser_id, 2 * SECOND_NS).expect("one to collect");

        remove(anchor_number, browser_id, &collected, 2 * SECOND_NS);

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            Some(8)
        );
    }

    #[test]
    fn what_expired_is_passed_over() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                from_app(anchor_number, 1, 2 * SECOND_NS),
                from_app(anchor_number, 2, 60 * SECOND_NS),
            ],
        );

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 3 * SECOND_NS),
            Some(2)
        );
    }

    #[test]
    fn an_app_ii_no_longer_holds_is_passed_over() {
        let (anchor_number, browser_id) = signed_in();
        let unknown = InboxNotification {
            ..entry(1, 60 * SECOND_NS)
        };
        put(
            anchor_number,
            browser_id,
            [unknown, from_app(anchor_number, 2, 60 * SECOND_NS)],
        );

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            Some(2)
        );
    }

    #[test]
    fn an_app_that_lost_consent_is_passed_over() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 1, 60 * SECOND_NS)],
        );
        write_notifications_decision(anchor_number, &app_origin(ORIGIN), false, SECOND_NS)
            .expect("revoking consent");

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            None
        );
    }

    #[test]
    fn consent_granted_again_brings_back_nothing_deposited_before_it_was_revoked() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 1, 60 * SECOND_NS)],
        );
        crate::notifications::revoke_consent(anchor_number, &app_origin(ORIGIN), SECOND_NS)
            .expect("revoking consent");
        write_notifications_decision(anchor_number, &app_origin(ORIGIN), true, SECOND_NS)
            .expect("granting consent again");

        assert_eq!(
            first_collectable_id(anchor_number, browser_id, 2 * SECOND_NS),
            None
        );
        assert!(left_for(anchor_number, browser_id).is_empty());
    }

    #[test]
    fn a_signed_out_browser_keeps_what_it_has_waiting() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 1, 60 * SECOND_NS)],
        );
        storage_borrow_mut(|storage| {
            storage.revoke_browser_sessions(anchor_number, browser_id, SECOND_NS)
        })
        .expect("signing the browser out");

        assert_eq!(left_for(anchor_number, browser_id), vec![1]);
    }

    #[test]
    fn removing_what_was_collected_leaves_the_rest() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [
                from_app(anchor_number, 7, 60 * SECOND_NS),
                from_app(anchor_number, 8, 60 * SECOND_NS),
            ],
        );
        let seven =
            first_collectable(anchor_number, browser_id, 2 * SECOND_NS).expect("a first one");

        remove(anchor_number, browser_id, &seven, 2 * SECOND_NS);

        assert_eq!(left_for(anchor_number, browser_id), vec![8]);
    }

    #[test]
    fn removing_tells_accounts_apart() {
        let (anchor_number, browser_id) = signed_in();
        let (_, account_principal) = named_account(anchor_number);
        let for_account = InboxNotification {
            kind: InboxNotificationKind::App { account_principal },
            ..from_app(anchor_number, 7, 60 * SECOND_NS)
        };
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS), for_account],
        );
        let without_account =
            first_collectable(anchor_number, browser_id, 2 * SECOND_NS).expect("a first one");

        remove(anchor_number, browser_id, &without_account, 2 * SECOND_NS);

        assert_eq!(
            anchor(anchor_number).notifications_for_browser(browser_id),
            [InboxNotification {
                kind: InboxNotificationKind::App { account_principal },
                ..from_app(anchor_number, 7, 60 * SECOND_NS)
            }]
        );
    }

    #[test]
    fn removing_what_is_no_longer_held_changes_nothing() {
        let (anchor_number, browser_id) = signed_in();
        put(
            anchor_number,
            browser_id,
            [from_app(anchor_number, 7, 60 * SECOND_NS)],
        );
        let gone = NotificationToShow {
            origin: Some(ORIGIN.to_string()),
            account_number: None,
            canister_id: Principal::from_slice(&[7; 10]),
            id: 8,
            event: None,
        };

        remove(anchor_number, browser_id, &gone, 2 * SECOND_NS);

        assert_eq!(left_for(anchor_number, browser_id), vec![7]);
    }
}
