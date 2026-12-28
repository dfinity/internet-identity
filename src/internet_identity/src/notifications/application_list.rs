//! The apps one ICP Alerts install may notify an identity for, and what else notifies the
//! identity for each of them.
//!
//! An app the user also installed as a web app of its own is notified twice where nothing
//! linked its browser entry to the one ICP Alerts was installed from. The canister cannot
//! tell which device such an entry is on, so it names the devices those entries describe and
//! leaves it to the page, which knows the device it runs on, to say which may be this one.

use crate::authz_utils::NotificationKey;
use crate::notifications::application_switches;
use crate::notifications::dispatch;
use crate::notifications::dispatch::{InstalledAppSubscription, PathState};
use crate::notifications::BROWSER_GONE_AFTER_NS;
use crate::origin::OriginSha256;
use crate::storage::anchor::{Anchor, Browser, WebPushSubscription};
use crate::storage::storable::anchor_application_config::AnchorApplicationConfig;
use crate::storage::Storage;
use candid::Principal;
use ic_stable_structures::Memory;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, ApplicationNumber, BrowserDescription, FrontendHostname,
    NotificationAppApplication, NotificationAppApplicationDelivery, NotificationAppApplications,
    Timestamp,
};
use std::collections::BTreeSet;

/// The browser entry of `anchor` that delivers through the ICP Alerts install the apps are
/// listed for.
struct Install<'a> {
    anchor: &'a Anchor,
    browser: &'a Browser,
}

/// Every app `anchor` allows to notify it, as the ICP Alerts install `key` speaks for
/// delivers it at `now_ns`. None where no signed-in entry of `anchor` delivers through one.
pub(crate) fn list_applications<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    key: NotificationKey,
    now_ns: Timestamp,
) -> Option<NotificationAppApplications> {
    let (browser, _) = application_switches::find_delivering_app(anchor, key)
        .filter(|(_, app_id)| storage.notification_app(*app_id).is_some())?;
    let install = Install { anchor, browser };

    let mut applications = Vec::new();
    for application_number in storage.applications_allowed_to_notify(anchor.anchor_number()) {
        let (Some(origin), Some(config)) = (
            storage.lookup_application_origin_with_number(application_number),
            storage.anchor_application_config(anchor.anchor_number(), application_number),
        ) else {
            continue;
        };
        applications.push(describe_application(
            storage,
            &install,
            application_number,
            origin,
            &config,
            now_ns,
        ));
    }
    Some(NotificationAppApplications {
        identity_name: anchor.name(),
        identity_created_at: anchor.created_at(),
        applications,
    })
}

/// The app numbered `application_number` at `origin`, which `config` allows, as `install`
/// delivers it at `now_ns`.
fn describe_application<M: Memory + Clone>(
    storage: &Storage<M>,
    install: &Install,
    application_number: ApplicationNumber,
    origin: FrontendHostname,
    config: &AnchorApplicationConfig,
    now_ns: Timestamp,
) -> NotificationAppApplication {
    let anchor_number = install.anchor.anchor_number();
    let (entries_here, other_entries): (Vec<_>, Vec<_>) =
        read_installed_app_entries(storage, install, application_number, config, now_ns)
            .into_iter()
            .partition(|entry| {
                entry.browser.id == install.browser.id
                    || application_switches::is_on_the_device_of(entry.browser, install.browser)
            });
    let unlinked_entries: Vec<_> = other_entries
        .into_iter()
        .filter(|entry| {
            !is_on_the_device_of_an_install(storage, install.anchor, entry.browser, now_ns)
        })
        .collect();

    let mut signed_out_installed_apps = list_signed_out_devices(&unlinked_entries);
    if are_all_routes_taken(
        storage,
        anchor_number,
        application_number,
        config,
        &collect_routes_once_signed_in(&entries_here),
    ) {
        signed_out_installed_apps.extend(list_signed_out_devices(&entries_here));
    }

    NotificationAppApplication {
        delivery: find_delivery(
            storage,
            anchor_number,
            application_number,
            config,
            &merge_subscriptions(entries_here, install.browser),
        ),
        origin,
        last_notified: config.last_notified_at_ns,
        muted: install.browser.is_application_muted(application_number),
        unlinked_installed_apps: unlinked_entries
            .iter()
            .filter(|entry| can_any_wake(&entry.subscriptions))
            .map(|entry| entry.browser.description.clone())
            .collect(),
        signed_out_installed_apps: Some(signed_out_installed_apps),
    }
}

/// What a browser entry holds for the installed web apps of one app.
struct InstalledAppEntry<'a> {
    browser: &'a Browser,
    /// The ones that deliver or that the app disabled.
    subscriptions: Vec<InstalledAppSubscription>,
    /// What the signed-out ones take once they are signed in again.
    signed_out_routes: BTreeSet<(Principal, OriginSha256)>,
}

/// The entries of `install`'s identity that hold a subscription in `config`, its config for
/// the app numbered `application_number`, as they are at `now_ns`.
fn read_installed_app_entries<'a, M: Memory + Clone>(
    storage: &Storage<M>,
    install: &Install<'a>,
    application_number: ApplicationNumber,
    config: &AnchorApplicationConfig,
    now_ns: Timestamp,
) -> Vec<InstalledAppEntry<'a>> {
    let anchor_number = install.anchor.anchor_number();
    let subscribed_browser_ids: BTreeSet<_> = config
        .pwa_webpush_subscription_slots()
        .into_iter()
        .map(|(browser_id, _, _)| browser_id)
        .collect();
    install
        .anchor
        .browsers()
        .iter()
        .filter(|browser| subscribed_browser_ids.contains(&browser.id))
        .map(|browser| {
            let subscriptions = dispatch::installed_app_subscriptions(
                storage,
                anchor_number,
                application_number,
                config,
                browser,
                now_ns,
            );
            let signed_out_routes = find_signed_out_routes(config, browser, &subscriptions, now_ns);
            InstalledAppEntry {
                browser,
                subscriptions,
                signed_out_routes,
            }
        })
        .collect()
}

/// What `browser`'s installed web apps take once they are signed in again: the routes of the
/// subscriptions `config` holds that are not among `subscriptions`, the ones that deliver or
/// were disabled at `now_ns`. Leaves out one whose pushes went unanswered past the limit and
/// every one of a browser unused for [`BROWSER_GONE_AFTER_NS`], as the app is probably gone.
fn find_signed_out_routes(
    config: &AnchorApplicationConfig,
    browser: &Browser,
    subscriptions: &[InstalledAppSubscription],
    now_ns: Timestamp,
) -> BTreeSet<(Principal, OriginSha256)> {
    if now_ns.saturating_sub(browser.last_used) >= BROWSER_GONE_AFTER_NS {
        return BTreeSet::new();
    }
    let handled_routes: BTreeSet<_> = subscriptions
        .iter()
        .map(InstalledAppSubscription::route)
        .collect();
    let mut signed_out_routes = BTreeSet::new();
    for (frontend_origin_hash, held_subscription) in
        config.pwa_webpush_subscriptions_of_browser(browser.id)
    {
        let route = (held_subscription.account_principal, frontend_origin_hash);
        if handled_routes.contains(&route) {
            continue;
        }
        let Some(ready_subscription) = held_subscription
            .subscription
            .and_then(WebPushSubscription::into_ready)
        else {
            continue;
        };
        let is_past_limit = ready_subscription
            .unanswered_pushes
            .is_some_and(|push_count| push_count.is_past_limit(now_ns));
        if !is_past_limit {
            signed_out_routes.insert(route);
        }
    }
    signed_out_routes
}

/// The devices of the `entries` with a signed-out installed web app.
fn list_signed_out_devices(entries: &[InstalledAppEntry]) -> Vec<BrowserDescription> {
    entries
        .iter()
        .filter(|entry| !entry.signed_out_routes.is_empty())
        .map(|entry| entry.browser.description.clone())
        .collect()
}

/// What the installed web apps of `entries` take once the signed-out ones are signed in.
fn collect_routes_once_signed_in(
    entries: &[InstalledAppEntry],
) -> BTreeSet<(Principal, OriginSha256)> {
    entries
        .iter()
        .flat_map(|entry| {
            entry
                .subscriptions
                .iter()
                .map(InstalledAppSubscription::route)
                .chain(entry.signed_out_routes.iter().copied())
        })
        .collect()
}

/// Whether `browser` is on the device of an ICP Alerts install of `anchor` that still
/// delivers at `now_ns`: its own entry delivers through one, or the entry it is linked to
/// does. One linked to an entry nothing delivers through may be on any device: clearing a
/// browser's data leaves such an entry behind.
fn is_on_the_device_of_an_install<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    browser: &Browser,
    now_ns: Timestamp,
) -> bool {
    let linked_browser_id = anchor.same_device_browser_of(browser.id);
    anchor
        .browsers()
        .iter()
        .filter(|other_browser| {
            other_browser.id == browser.id || Some(other_browser.id) == linked_browser_id
        })
        .any(|install_browser| {
            dispatch::routed_app(storage, install_browser)
                .is_some_and(|app| app.is_still_delivering(now_ns))
                && dispatch::routed_subscription(storage, install_browser, now_ns).is_some()
        })
}

/// The subscriptions that deliver on the device of an install, whose entries are
/// `entries_here`. One of an entry linked to `install_browser`, the install's own, silences
/// that entry's own for the same account and frontend, even once its app disabled it.
fn merge_subscriptions(
    entries_here: Vec<InstalledAppEntry>,
    install_browser: &Browser,
) -> Vec<InstalledAppSubscription> {
    let (own_entries, linked_entries): (Vec<_>, Vec<_>) = entries_here
        .into_iter()
        .partition(|entry| entry.browser.id == install_browser.id);
    let linked_subscriptions: Vec<_> = linked_entries
        .into_iter()
        .flat_map(|entry| entry.subscriptions)
        .collect();
    let linked_routes: BTreeSet<_> = linked_subscriptions
        .iter()
        .map(InstalledAppSubscription::route)
        .collect();
    own_entries
        .into_iter()
        .flat_map(|entry| entry.subscriptions)
        .filter(|subscription| !linked_routes.contains(&subscription.route()))
        .chain(linked_subscriptions)
        .collect()
}

fn can_any_wake(subscriptions: &[InstalledAppSubscription]) -> bool {
    use PathState::*;

    subscriptions
        .iter()
        .any(|subscription| match subscription.state {
            Wakes(_) => true,
            Disabled(_) => false,
        })
}

/// What delivers the notifications of the app numbered `application_number`, whose config is
/// `config`, on the device of the ICP Alerts install, where `subscriptions_here` are those of
/// its installed web apps there. ICP Alerts does, unless they take all of them.
fn find_delivery<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    config: &AnchorApplicationConfig,
    subscriptions_here: &[InstalledAppSubscription],
) -> NotificationAppApplicationDelivery {
    use NotificationAppApplicationDelivery::*;

    if subscriptions_here.is_empty() {
        return NotificationApp;
    }
    let taken_routes: BTreeSet<(Principal, OriginSha256)> = subscriptions_here
        .iter()
        .map(InstalledAppSubscription::route)
        .collect();
    if !are_all_routes_taken(
        storage,
        anchor_number,
        application_number,
        config,
        &taken_routes,
    ) {
        return NotificationApp;
    }
    if can_any_wake(subscriptions_here) {
        InstalledApp
    } else {
        InstalledAppDisabled
    }
}

/// Whether `taken_routes`, each an account by its principal and a frontend by the hash of
/// its origin, hold every account `anchor_number` used at the app numbered
/// `application_number`, on the app's own origin and on each frontend that has a
/// subscription in `config`, the app's config for that identity, on whichever device.
fn are_all_routes_taken<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    config: &AnchorApplicationConfig,
    taken_routes: &BTreeSet<(Principal, OriginSha256)>,
) -> bool {
    let Some(origin) = storage.lookup_application_origin_with_number(application_number) else {
        return false;
    };
    let mut frontend_origin_hashes = BTreeSet::from([OriginSha256::from_origin(&origin)]);
    frontend_origin_hashes.extend(
        config
            .pwa_webpush_subscription_slots()
            .into_iter()
            .map(|(_, frontend_origin_hash, _)| frontend_origin_hash),
    );

    let mut taken_account_routes = BTreeSet::new();
    for (account_principal, frontend_origin_hash) in taken_routes {
        let account_key = storage
            .lookup_account_with_principal(*account_principal)
            .filter(|account_key| account_key.anchor_number == anchor_number);
        if let Some(account_key) = account_key {
            taken_account_routes.insert((account_key.account_number, *frontend_origin_hash));
        }
    }

    let mut used_account_numbers = storage
        .list_accounts(anchor_number, &origin)
        .into_iter()
        .filter(|account| account.last_used.is_some())
        .map(|account| account.account_number)
        .peekable();
    used_account_numbers.peek().is_some()
        && used_account_numbers.all(|account_number| {
            frontend_origin_hashes.iter().all(|frontend_origin_hash| {
                taken_account_routes.contains(&(account_number, *frontend_origin_hash))
            })
        })
}
