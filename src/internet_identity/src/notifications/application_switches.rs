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
use crate::storage::anchor::Anchor;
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
///
/// Switching an app off first drops the apps the identity no longer allows from the ones it
/// has off there, so they never outnumber the apps it allowed at the last switch-off.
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
        let app_id =
            find_delivering_app(&anchor, key).ok_or(SwitchApplicationError::NoNotificationApp)?;
        let application_number = storage.lookup_application_number_with_origin(&origin);
        let is_allowed = |application_number| {
            storage
                .anchor_application_config(anchor_number, application_number)
                .is_some_and(|config| config.notifications_allowed())
        };
        if is_muted && !application_number.is_some_and(is_allowed) {
            return Err(SwitchApplicationError::NotificationsNotAllowed);
        }
        let Some(application_number) = application_number else {
            return Ok(());
        };

        let is_any_dropped = is_muted && anchor.retain_muted_applications(app_id, is_allowed);
        let is_switched = anchor.set_application_muted(app_id, application_number, is_muted);
        if !is_any_dropped && !is_switched {
            return Ok(());
        }
        storage
            .write(anchor)
            .map_err(SwitchApplicationError::StorageError)
    })
}

/// The ICP Alerts install `key` speaks for, where it delivers to `anchor`: the install itself,
/// or the one the browser entry points at. None where the entry it delivers through is signed
/// out or the identity switched delivery off there.
fn find_delivering_app(anchor: &Anchor, key: NotificationKey) -> Option<NotificationAppId> {
    use NotificationKey::*;

    let app_id = match key {
        Browser(browser_id) => anchor
            .notification_app(browser_id)
            .and_then(NotificationAppRef::linked_app),
        App(app_id) => Some(app_id),
    }?;
    let browser_id = anchor.browser_delivering_through(app_id)?;
    let is_signed_in = anchor
        .browsers()
        .iter()
        .any(|browser| browser.id == browser_id && browser.session_count > 0);
    is_signed_in.then_some(app_id)
}
