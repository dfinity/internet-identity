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
    AnchorNumber, ApplicationNumber, FrontendHostname, NotificationAppApplication,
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
    let mut own_subscriptions = Vec::new();
    let mut linked_subscriptions = Vec::new();
    let mut unlinked_installed_apps = Vec::new();

    for browser in install.anchor.browsers() {
        if !subscribed_browser_ids.contains(&browser.id) {
            continue;
        }
        let subscriptions = dispatch::installed_app_subscriptions(
            storage,
            anchor_number,
            application_number,
            config,
            browser,
            now_ns,
        );
        if browser.id == install.browser.id {
            own_subscriptions.extend(subscriptions);
        } else if application_switches::is_on_the_device_of(browser, install.browser) {
            linked_subscriptions.extend(subscriptions);
        } else if can_any_wake(&subscriptions)
            && !is_on_the_device_of_an_install(storage, install.anchor, browser, now_ns)
        {
            unlinked_installed_apps.push(browser.description.clone());
        }
    }

    let subscriptions_here = merge_subscriptions(own_subscriptions, linked_subscriptions);
    NotificationAppApplication {
        delivery: find_delivery(
            storage,
            anchor_number,
            application_number,
            config,
            &subscriptions_here,
        ),
        origin,
        last_notified: config.last_notified_at_ns,
        muted: install
            .app
            .is_application_muted(anchor_number, application_number),
        unlinked_installed_apps,
    }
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

/// The subscriptions that deliver on a device whose install's entry holds
/// `own_subscriptions` and whose linked entries hold `linked_subscriptions`. A linked one
/// silences the entry's own for the same account and frontend, even once its app disabled it.
fn merge_subscriptions(
    mut own_subscriptions: Vec<InstalledAppSubscription>,
    linked_subscriptions: Vec<InstalledAppSubscription>,
) -> Vec<InstalledAppSubscription> {
    let linked_routes: BTreeSet<(Principal, OriginSha256)> = linked_subscriptions
        .iter()
        .map(InstalledAppSubscription::route)
        .collect();
    own_subscriptions.retain(|subscription| !linked_routes.contains(&subscription.route()));
    own_subscriptions.extend(linked_subscriptions);
    own_subscriptions
}

fn can_any_wake(subscriptions: &[InstalledAppSubscription]) -> bool {
    subscriptions
        .iter()
        .any(|subscription| matches!(subscription.state, PathState::Wakes(_)))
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

    let taken_routes: BTreeSet<(Principal, OriginSha256)> = subscriptions_here
        .iter()
        .map(InstalledAppSubscription::route)
        .collect();
    if !storage.are_all_routes_taken(anchor_number, application_number, config, &taken_routes) {
        return NotificationApp;
    }
    if can_any_wake(subscriptions_here) {
        InstalledApp
    } else {
        InstalledAppDisabled
    }
}
