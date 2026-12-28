//! Switching single apps off in one ICP Alerts install.
//!
//! On iOS an app the user put on their Home Screen can notify them itself while ICP Alerts
//! notifies them for it too, and where nothing linked the two the canister cannot tell they
//! share a phone. The user can: they switch the app off in the ICP Alerts install they are
//! looking at. That holds for one identity on that install only, so their other devices are
//! still notified, and the app keeps its permission to notify the identity.

use crate::authz_utils::NotificationKey;
use crate::notifications::installed_app::NotificationAppRef;
use crate::origin::ApplicationOrigin;
use crate::state;
use crate::storage::anchor::{Anchor, Browser};
use crate::storage::StorageError;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, FrontendHostname, NotificationAppId,
};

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
/// on the ICP Alerts install `key` speaks for. Off is stored also where an installed web app of
/// it notifies the device instead. Switching on an app that is not off changes nothing.
pub(crate) fn set_application_muted(
    anchor_number: AnchorNumber,
    key: NotificationKey,
    origin: ApplicationOrigin,
    is_muted: bool,
) -> Result<(), SwitchApplicationError> {
    let origin: FrontendHostname = origin.as_str().to_string();

    state::storage_borrow_mut(|storage| {
        let mut anchor = storage
            .read(anchor_number)
            .map_err(SwitchApplicationError::StorageError)?;
        let (_, app_id) =
            find_delivering_app(&anchor, key).ok_or(SwitchApplicationError::NoNotificationApp)?;
        let application_number = storage.lookup_application_number_with_origin(&origin);
        let is_changed = if is_muted {
            let application_number =
                application_number.ok_or(SwitchApplicationError::NotificationsNotAllowed)?;
            let allowed_applications = storage.applications_allowed_to_notify(anchor_number);
            anchor
                .mute_application_on_notification_app(
                    app_id,
                    application_number,
                    &allowed_applications,
                )
                .map_err(|_| SwitchApplicationError::NotificationsNotAllowed)?
        } else {
            application_number
                .is_some_and(|number| anchor.unmute_application_on_notification_app(app_id, number))
        };
        if !is_changed {
            return Ok(());
        }
        storage
            .write(anchor)
            .map_err(SwitchApplicationError::StorageError)
    })
}

/// Whether `browser` is known to be on the device of `install_browser`: the same entry, or
/// one linked to it.
pub(crate) fn is_on_the_device_of(browser: &Browser, install_browser: &Browser) -> bool {
    browser.id == install_browser.id || browser.same_device_browser_id == Some(install_browser.id)
}

/// The ICP Alerts install `key` speaks for that delivers to `anchor`, with the browser entry
/// it delivers through: the install itself, or the one the browser entry points at. None
/// where the entry is signed out or the identity switched delivery off there.
pub(crate) fn find_delivering_app(
    anchor: &Anchor,
    key: NotificationKey,
) -> Option<(&Browser, NotificationAppId)> {
    use NotificationKey::*;

    let app_id = match key {
        Browser(browser_id) => anchor
            .notification_app(browser_id)
            .and_then(NotificationAppRef::linked_app),
        App(app_id) => Some(app_id),
    }?;
    let browser_id = anchor.browser_delivering_through(app_id)?;
    let browser = anchor
        .browsers()
        .iter()
        .find(|browser| browser.id == browser_id && browser.session_count > 0)?;
    Some((browser, app_id))
}
