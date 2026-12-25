//! Switching single apps off in one ICP Alerts install.
//!
//! On iOS an app the user put on their Home Screen can notify them itself while ICP Alerts
//! notifies them for it too, and where nothing linked the two the canister cannot tell they
//! share a phone. The user can: they switch the app off in the ICP Alerts install they are
//! looking at. That holds for one identity on that install only, so their other devices are
//! still notified, and the app keeps its permission to notify the identity.

use crate::authz_utils::NotificationKey;
use crate::notifications::dispatch;
use crate::notifications::installed_app::NotificationAppRef;
use crate::origin::ApplicationOrigin;
use crate::state;
use crate::storage::anchor::{Anchor, Browser};
use crate::storage::storable::anchor_application_config::AnchorApplicationConfig;
use crate::storage::{Storage, StorageError};
use ic_stable_structures::Memory;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, ApplicationNumber, FrontendHostname, NotificationAppId, Timestamp,
};
use std::collections::BTreeSet;

/// Why an app could not be switched.
#[derive(Debug)]
pub(crate) enum SwitchApplicationError {
    /// The identity is signed in at no entry that delivers through an ICP Alerts install
    /// the key speaks for.
    NoNotificationApp,
    /// The identity does not allow the app to notify it, so there is nothing to switch off.
    NotificationsNotAllowed,
    /// The identity's record could not be read, or the switch not be stored.
    StorageError(StorageError),
}

/// Switches the app at `origin` off, or with `is_muted` false back on, for `anchor_number`
/// on the ICP Alerts install `key` speaks for. Switching on an app that is not off changes
/// nothing, and neither does switching one off at `now_ns` that installed web apps deliver
/// in its place on the install's device: ICP Alerts is silent for it there already, and takes
/// over once they stop.
pub(crate) fn set_application_muted(
    anchor_number: AnchorNumber,
    key: NotificationKey,
    origin: ApplicationOrigin,
    is_muted: bool,
    now_ns: Timestamp,
) -> Result<(), SwitchApplicationError> {
    let anchor = state::storage_borrow(|storage| storage.read(anchor_number))
        .map_err(SwitchApplicationError::StorageError)?;
    let (install_browser, app_id) =
        find_delivering_app(&anchor, key).ok_or(SwitchApplicationError::NoNotificationApp)?;
    let origin: FrontendHostname = origin.as_str().to_string();
    let Some(application_number) =
        state::storage_borrow(|storage| storage.lookup_application_number_with_origin(&origin))
    else {
        return if is_muted {
            Err(SwitchApplicationError::NotificationsNotAllowed)
        } else {
            Ok(())
        };
    };

    let is_silent_already = is_muted
        && state::storage_borrow(|storage| {
            is_delivered_by_installed_apps(
                storage,
                &anchor,
                install_browser,
                application_number,
                now_ns,
            )
        });
    if is_silent_already {
        return Ok(());
    }

    state::storage_borrow_mut(|storage| {
        storage.set_notification_app_application_muted(
            app_id,
            anchor_number,
            application_number,
            is_muted,
        )
    })
    .map_err(|err| match err {
        StorageError::ApplicationConfigNotFound { .. } => {
            SwitchApplicationError::NotificationsNotAllowed
        }
        err => SwitchApplicationError::StorageError(err),
    })
}

/// Whether installed web apps on the device of `install_browser`, the entry of `anchor` that
/// delivers through an ICP Alerts install, take all notifications of the app numbered
/// `application_number` at `now_ns`. Never for an app the identity does not allow.
fn is_delivered_by_installed_apps<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor: &Anchor,
    install_browser: &Browser,
    application_number: ApplicationNumber,
    now_ns: Timestamp,
) -> bool {
    let anchor_number = anchor.anchor_number();
    let Some(config) = storage
        .anchor_application_config(anchor_number, application_number)
        .filter(AnchorApplicationConfig::notifications_allowed)
    else {
        return false;
    };
    let mut taken_routes = BTreeSet::new();
    for browser in anchor.browsers() {
        if !is_on_the_device_of(browser, install_browser) {
            continue;
        }
        let subscriptions = dispatch::installed_app_subscriptions(
            storage,
            anchor_number,
            application_number,
            &config,
            browser,
            now_ns,
        );
        taken_routes.extend(subscriptions.iter().map(|subscription| {
            (
                subscription.account_principal,
                subscription.frontend_origin_hash,
            )
        }));
    }
    storage.are_all_routes_taken(anchor_number, application_number, &config, &taken_routes)
}

/// Whether `browser` is known to be on the device of `install_browser`: the same entry, or
/// one linked to it.
fn is_on_the_device_of(browser: &Browser, install_browser: &Browser) -> bool {
    browser.id == install_browser.id || browser.same_device_browser_id == Some(install_browser.id)
}

/// The ICP Alerts install `key` speaks for that delivers to `anchor`, with the browser entry
/// it delivers through: the install itself, or the one the browser entry points at. None
/// where the entry is signed out or the identity switched delivery off there.
fn find_delivering_app(
    anchor: &Anchor,
    key: NotificationKey,
) -> Option<(&Browser, NotificationAppId)> {
    let app_id = match key {
        NotificationKey::Browser(browser_id) => anchor
            .notification_app(browser_id)
            .and_then(NotificationAppRef::linked_app),
        NotificationKey::App(app_id) => Some(app_id),
    }?;
    let browser_id = anchor.browser_delivering_through(app_id)?;
    let browser = anchor
        .browsers()
        .iter()
        .find(|browser| browser.id == browser_id && browser.session_count > 0)?;
    Some((browser, app_id))
}
