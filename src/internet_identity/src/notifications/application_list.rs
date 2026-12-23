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
use crate::notifications::installed_app::NotificationApp;
use crate::origin::OriginSha256;
use crate::storage::anchor::{Anchor, Browser};
use crate::storage::storable::anchor_application_config::AnchorApplicationConfig;
use crate::storage::Storage;
use candid::Principal;
use ic_stable_structures::Memory;
use internet_identity_interface::internet_identity::types::{
    AccountNumber, ApplicationNumber, FrontendHostname, NotificationAppApplication,
    NotificationAppApplicationDelivery, NotificationAppApplications, Timestamp,
};
use std::collections::BTreeSet;

/// The ICP Alerts install `app` the apps are listed for, and the browser entry of `anchor` that
/// delivers through it.
struct Install<'a> {
    anchor: &'a Anchor,
    browser: &'a Browser,
    app: NotificationApp,
}

/// Every app `anchor` allows to notify it, as the ICP Alerts install `key` speaks for
/// delivers it at `now_ns`. None where no signed-in entry of `anchor` delivers through one.
pub(crate) fn list_applications<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    key: NotificationKey,
    now_ns: Timestamp,
) -> Option<NotificationAppApplications> {
    let (browser, app_id) = application_switches::find_delivering_app(anchor, key)?;
    let app = storage.notification_app(app_id)?;
    let install = Install {
        anchor,
        browser,
        app,
    };

    let mut applications = Vec::new();
    for (origin, _, config) in storage.list_applications(anchor.anchor_number()) {
        if !config.notifications_allowed() {
            continue;
        }
        let Some(application_number) = storage.lookup_application_number_with_origin(&origin)
        else {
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
    let subscribed_browser_ids: BTreeSet<_> = config
        .pwa_webpush_subscription_slots()
        .into_iter()
        .map(|(browser_id, _, _)| browser_id)
        .collect();
    let mut subscriptions_here = Vec::new();
    let mut unlinked_installed_apps = Vec::new();

    for browser in install.anchor.browsers() {
        if !subscribed_browser_ids.contains(&browser.id) {
            continue;
        }
        let subscriptions = dispatch::installed_app_subscriptions(
            storage,
            anchor_number,
            application_number,
            browser,
            now_ns,
        );
        if is_on_the_device_of(browser, install.browser) {
            subscriptions_here.extend(subscriptions);
        } else if can_any_wake(&subscriptions)
            && !is_linked_to_another_install(storage, install.anchor, browser, now_ns)
        {
            unlinked_installed_apps.push(browser.description.clone());
        }
    }

    NotificationAppApplication {
        delivery: find_delivery(storage, install.anchor, &origin, &subscriptions_here),
        origin,
        last_notified: config.last_notified_at_ns,
        muted: install
            .app
            .is_application_muted(anchor_number, application_number),
        unlinked_installed_apps,
    }
}

/// Whether `browser` is known to be on the device of `install_browser`: the same entry, or
/// one linked to it.
fn is_on_the_device_of(browser: &Browser, install_browser: &Browser) -> bool {
    browser.id == install_browser.id || browser.same_device_browser_id == Some(install_browser.id)
}

/// Whether `browser` is linked to an entry of `anchor` that another ICP Alerts install still
/// delivers through at `now_ns`, which puts it on another device. One linked to an entry
/// nothing delivers through may be on any device: clearing a browser's data leaves such an
/// entry behind.
fn is_linked_to_another_install<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    browser: &Browser,
    now_ns: Timestamp,
) -> bool {
    let Some(linked_browser_id) = anchor.same_device_browser_of(browser.id) else {
        return false;
    };
    anchor
        .browsers()
        .iter()
        .find(|other_browser| other_browser.id == linked_browser_id)
        .and_then(|linked_browser| dispatch::routed_app(storage, linked_browser))
        .is_some_and(|app| app.is_still_delivering(now_ns))
}

fn can_any_wake(subscriptions: &[InstalledAppSubscription]) -> bool {
    subscriptions
        .iter()
        .any(|subscription| matches!(subscription.state, PathState::Wakes(_)))
}

/// What delivers the notifications of the app at `origin` on the device of the ICP Alerts install, where `subscriptions_here` are those of its
/// installed web apps there. ICP Alerts does, unless they take every account the identity
/// used at the app, on the app's own origin and on every frontend one was installed from.
fn find_delivery<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    origin: &FrontendHostname,
    subscriptions_here: &[InstalledAppSubscription],
) -> NotificationAppApplicationDelivery {
    use NotificationAppApplicationDelivery::*;

    if subscriptions_here.is_empty() {
        return NotificationApp;
    }
    let taken_routes: BTreeSet<(Option<AccountNumber>, OriginSha256)> = subscriptions_here
        .iter()
        .filter_map(|subscription| {
            let account_number =
                find_account_number(storage, anchor, subscription.account_principal)?;
            Some((account_number, subscription.frontend_origin_hash))
        })
        .collect();
    let mut frontend_origin_hashes = BTreeSet::from([OriginSha256::from_origin(origin)]);
    frontend_origin_hashes.extend(
        subscriptions_here
            .iter()
            .map(|subscription| subscription.frontend_origin_hash),
    );

    let mut used_account_numbers = storage
        .list_accounts(anchor.anchor_number(), origin)
        .into_iter()
        .filter(|account| account.last_used.is_some())
        .map(|account| account.account_number)
        .peekable();
    let is_every_route_taken = used_account_numbers.peek().is_some()
        && used_account_numbers.all(|account_number| {
            frontend_origin_hashes.iter().all(|frontend_origin_hash| {
                taken_routes.contains(&(account_number, *frontend_origin_hash))
            })
        });
    if !is_every_route_taken {
        return NotificationApp;
    }
    if can_any_wake(subscriptions_here) {
        InstalledApp
    } else {
        InstalledAppDisabled
    }
}

/// The account of `anchor` that `account_principal` names, `None` inside for the default one.
fn find_account_number<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    account_principal: Principal,
) -> Option<Option<AccountNumber>> {
    storage
        .lookup_account_with_principal(account_principal)
        .filter(|account| account.anchor_number == anchor.anchor_number())
        .map(|account| account.account_number)
}
