//! Checking, after a sign-in, that the ways an app's notifications reach a device still
//! work.
//!
//! Nothing tells Internet Identity that a Home Screen app was deleted or a subscription
//! broke, so each subscription counts the pushes whose notifications nobody removed (see
//! [`crate::notifications::webpush::unanswered`]). A browser reads those counts for one
//! path, probes the path with Internet Identity's own notification where they are past
//! the limit, and removes an installed web app that does not answer, so its app's
//! notifications go back to where the browser itself delivers them. An installed web app
//! its app disabled is on its path too, and is removed the same way, without a probe.

use crate::notifications::backlog::identity::IdentityWakeUpPath;
use crate::notifications::dispatch::{self, InstalledAppSubscription, PathState};
use crate::notifications::webpush;
use crate::notifications::webpush::pwa_subscription;
use crate::notifications::webpush::rotation::{Destination, RegistrationId};
use crate::notifications::webpush::unanswered;
use crate::origin::ApplicationOrigin;
use crate::origin::OriginSha256;
use crate::state::storage_borrow;
use crate::storage::anchor::{Anchor, Browser};
use crate::storage::PwaSubscriptionHolder;
use candid::Principal;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, ApplicationNumber, BrowserId, IdentityForNotification, InstalledAppsPath,
    NotificationPath, NotificationPathStatus, SubscriptionDeliveryStatus, Timestamp,
};

/// A way an identity's notifications reach the calling browser's device, with the app
/// already resolved.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum DevicePath {
    /// Where the calling browser's wake-ups go.
    ThisBrowser,
    /// The installed web apps of the app numbered `application_number`, at its frontend
    /// whose origin hashes to `frontend_origin_hash`, that deliver for the account
    /// `account_principal` names: on the entries linked to the calling browser's as
    /// sharing its device, and on the calling browser's own entry where the app disabled
    /// them. `None` for an app nobody has signed in to, which has none.
    ///
    /// Not one on the calling browser's own entry that the app did not disable: an
    /// installed app sharing that entry holds the session a sign-in from the browser
    /// replaces, so it could not answer a probe sent now. It checks its own path when it
    /// next starts. A disabled one is never probed, and it keeps the entry's own path
    /// muted, so it is on the path whether or not the installed app is still there.
    InstalledApps {
        application_number: Option<ApplicationNumber>,
        frontend_origin_hash: OriginSha256,
        account_principal: Principal,
    },
}

impl DevicePath {
    /// Resolves `path`'s app to the number it is stored under.
    pub(crate) fn resolve(path: NotificationPath) -> Result<Self, String> {
        use NotificationPath::*;

        match path {
            ThisBrowser => Ok(DevicePath::ThisBrowser),
            InstalledApps(InstalledAppsPath {
                origin,
                account_principal,
                frontend_origin,
            }) => {
                let application_number = lookup_application_number(&origin)?;
                let frontend_origin_hash =
                    hash_frontend_origin(&origin, frontend_origin.as_deref())?;
                Ok(DevicePath::InstalledApps {
                    application_number,
                    frontend_origin_hash,
                    account_principal,
                })
            }
        }
    }
}

/// The number the app at `origin` is stored under. `None` for an app nobody has signed in
/// to; an error for a string that is not an origin.
pub(crate) fn lookup_application_number(origin: &str) -> Result<Option<ApplicationNumber>, String> {
    let origin = ApplicationOrigin::try_from(origin)?;
    Ok(storage_borrow(|storage| {
        storage.lookup_application_number_with_origin(&origin.as_str().to_string())
    }))
}

/// The origin hash of the frontend at `frontend_origin` of the app at `origin`, which is
/// the app's own origin where `frontend_origin` is `None`. An error for a string that is
/// not an origin.
pub(crate) fn hash_frontend_origin(
    origin: &str,
    frontend_origin: Option<&str>,
) -> Result<OriginSha256, String> {
    let frontend_origin = ApplicationOrigin::try_from(frontend_origin.unwrap_or(origin))?;
    Ok(OriginSha256::from_origin(frontend_origin.as_str()))
}

/// Why a probe was not sent.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum ProbeRefusal {
    /// Nothing on the path can be woken now.
    NotReachable,
    /// The identity's share of the backlog for its own notifications is full.
    BacklogFull,
}

/// One subscription on a path that can deliver now, or an installed web app on it that its
/// app disabled.
struct PathSubscription {
    /// The entry it is woken through.
    browser_id: BrowserId,
    /// Which registration it is, which is what a probe is recorded on.
    registration: RegistrationId,
    /// Where it is woken, or that its app disabled it, so nothing, probes included, is
    /// sent to it.
    state: PathState,
    /// How a probe reaches it.
    wake_up_path: IdentityWakeUpPath,
}

impl PathSubscription {
    /// Whether its app disabled it.
    fn is_disabled(&self) -> bool {
        use PathState::*;

        match self.state {
            Wakes(_) => false,
            Disabled(_) => true,
        }
    }

    /// Whether this is an installed web app of the app numbered `application_number`, at
    /// its frontend whose origin hashes to `frontend_origin_hash`, that delivers for the
    /// account `account_principal` names.
    fn is_installed_app_for(
        &self,
        application_number: ApplicationNumber,
        frontend_origin_hash: OriginSha256,
        account_principal: Principal,
    ) -> bool {
        use IdentityWakeUpPath::*;

        match self.wake_up_path {
            Routed => false,
            InstalledApp {
                application_number: path_application_number,
                frontend_origin_hash: path_frontend_origin_hash,
                account_principal: path_account_principal,
            } => {
                path_application_number == application_number
                    && path_frontend_origin_hash == frontend_origin_hash
                    && path_account_principal == account_principal
            }
        }
    }
}

/// The subscriptions on `path`, for `browser_id` of `anchor`, and their unanswered
/// pushes as at `now_ns`.
pub(crate) fn read_path_status(
    anchor: &Anchor,
    browser_id: BrowserId,
    path: DevicePath,
    now_ns: Timestamp,
) -> NotificationPathStatus {
    NotificationPathStatus {
        subscriptions: path_subscriptions(anchor, browser_id, path, now_ns)
            .iter()
            .map(|path_subscription| delivery_status_of(&path_subscription.state, now_ns))
            .collect(),
    }
}

/// What the browser is told about a subscription on a path in state `state`, as at
/// `now_ns`. One its app disabled with no subscription that can be woken has no pushes and
/// no probe to report.
fn delivery_status_of(state: &PathState, now_ns: Timestamp) -> SubscriptionDeliveryStatus {
    use PathState::*;

    let (subscription, is_disabled) = match state {
        Wakes(subscription) => (Some(subscription), false),
        Disabled(subscription) => (subscription.as_ref(), true),
    };
    let Some(subscription) = subscription else {
        return SubscriptionDeliveryStatus {
            unanswered_pushes: None,
            probe_sent_at_ns: None,
            has_probe_had_its_answer_time: false,
            is_disabled: Some(is_disabled),
        };
    };
    SubscriptionDeliveryStatus {
        unanswered_pushes: webpush::unanswered_pushes_of(subscription, now_ns),
        probe_sent_at_ns: subscription.probe_sent_at_ns,
        has_probe_had_its_answer_time: unanswered::has_probe_had_its_answer_time(
            subscription,
            now_ns,
        ),
        is_disabled: Some(is_disabled),
    }
}

/// Sends Internet Identity's own notification about `identity` through every
/// subscription on `path` for `browser_id` of `anchor` that its app did not disable and
/// has no probe outstanding.
///
/// Every subscription is tried: one the backlog refused leaves the others probed, so the
/// refusal is answered only where none of them was.
pub(crate) fn probe_device_path(
    anchor: &Anchor,
    browser_id: BrowserId,
    path: DevicePath,
    identity: &IdentityForNotification,
    now_ns: Timestamp,
) -> Result<(), ProbeRefusal> {
    let path_subscriptions: Vec<PathSubscription> =
        path_subscriptions(anchor, browser_id, path, now_ns)
            .into_iter()
            .filter(|path_subscription| !path_subscription.is_disabled())
            .collect();
    if path_subscriptions.is_empty() {
        return Err(ProbeRefusal::NotReachable);
    }
    let mut num_refused = 0usize;
    let num_path_subscriptions = path_subscriptions.len();
    for path_subscription in path_subscriptions {
        if let Err(refusal) =
            probe_path_subscription(anchor.anchor_number(), path_subscription, identity, now_ns)
        {
            ic_cdk::println!("ERROR: A probe was not sent: {refusal:?}");
            num_refused = num_refused.saturating_add(1);
        }
    }
    if num_refused == num_path_subscriptions {
        return Err(ProbeRefusal::BacklogFull);
    }
    Ok(())
}

/// Sends Internet Identity's own notification about `identity` to the installed web app
/// `holder` names, where it can be woken now for the account `account_principal` names,
/// its app did not disable it, and it has no probe outstanding.
pub(crate) fn probe_installed_app(
    anchor: &Anchor,
    holder: PwaSubscriptionHolder,
    account_principal: Principal,
    identity: &IdentityForNotification,
    now_ns: Timestamp,
) -> Result<(), ProbeRefusal> {
    let browser = anchor
        .browser(holder.browser_id)
        .ok_or(ProbeRefusal::NotReachable)?;
    let Some(path_subscription) = installed_apps_on_path(
        browser,
        holder.anchor_number,
        holder.application_number,
        now_ns,
    )
    .into_iter()
    .find(|path_subscription| {
        path_subscription.registration == RegistrationId::Pwa(holder)
            && !path_subscription.is_disabled()
            && path_subscription.is_installed_app_for(
                holder.application_number,
                holder.frontend_origin_hash,
                account_principal,
            )
    }) else {
        return Err(ProbeRefusal::NotReachable);
    };
    probe_path_subscription(holder.anchor_number, path_subscription, identity, now_ns)
}

/// Submits a probe through `path_subscription`, unless one is outstanding there or its
/// app disabled it. It is recorded there only once the push service accepts it: one still
/// waiting for its pass, or refused, reached no device and is no evidence that nothing
/// answers.
fn probe_path_subscription(
    anchor_number: AnchorNumber,
    path_subscription: PathSubscription,
    identity: &IdentityForNotification,
    now_ns: Timestamp,
) -> Result<(), ProbeRefusal> {
    let PathState::Wakes(subscription) = &path_subscription.state else {
        return Err(ProbeRefusal::NotReachable);
    };
    if unanswered::is_probe_outstanding(subscription, now_ns) {
        return Ok(());
    }
    let is_admitted = dispatch::probe_path(
        anchor_number,
        path_subscription.browser_id,
        identity.clone(),
        path_subscription.wake_up_path,
        now_ns,
    );
    if !is_admitted {
        return Err(ProbeRefusal::BacklogFull);
    }
    Ok(())
}

/// Removes the installed web app subscriptions of the app numbered `application_number`,
/// at its frontend whose origin hashes to `frontend_origin_hash`, that deliver for the
/// account `account_principal` names, on the path [`DevicePath::InstalledApps`] names for
/// `browser_id` of `anchor`: one its app disabled, and one that can deliver now whose
/// probe was never removed in [`unanswered::MIN_PROBE_ANSWER_TIME_NS`]. One that answered
/// its probe, or whose probe is younger than that, is kept. `None` for an app nobody has
/// signed in to, which has none.
///
/// Every one is tried, so a failure to remove one leaves the others removed; failures
/// are logged.
pub(crate) fn remove_unanswered_installed_apps(
    anchor: &Anchor,
    browser_id: BrowserId,
    application_number: Option<ApplicationNumber>,
    frontend_origin_hash: OriginSha256,
    account_principal: Principal,
    now_ns: Timestamp,
) {
    use PathState::*;

    let path = DevicePath::InstalledApps {
        application_number,
        frontend_origin_hash,
        account_principal,
    };
    for path_subscription in path_subscriptions(anchor, browser_id, path, now_ns) {
        // Only a probe nobody removed, in the time it takes to answer one, is evidence: a
        // count raised again by an ordinary push after the installed app answered its
        // probe is not, and neither is a probe the push service accepted a moment ago.
        let is_removed = match &path_subscription.state {
            Wakes(subscription) => unanswered::has_probe_had_its_answer_time(subscription, now_ns),
            Disabled(_) => true,
        };
        if !is_removed {
            continue;
        }
        let RegistrationId::Pwa(holder) = path_subscription.registration else {
            continue;
        };
        if let Err(err) = pwa_subscription::write_pwa_subscription(holder, None, None, now_ns) {
            ic_cdk::println!("ERROR: Failed to remove an unanswered installed app: {err:?}");
        }
    }
}

/// The subscriptions on `path` for `browser_id` of `anchor` that can deliver now, and the
/// installed web apps on it that their app disabled.
fn path_subscriptions(
    anchor: &Anchor,
    browser_id: BrowserId,
    path: DevicePath,
    now_ns: Timestamp,
) -> Vec<PathSubscription> {
    use DevicePath::*;

    let Some(browser) = anchor.browser(browser_id) else {
        return Vec::new();
    };
    match path {
        ThisBrowser => routed_on_path(browser, anchor.anchor_number(), now_ns)
            .into_iter()
            .collect(),
        InstalledApps {
            application_number: None,
            ..
        } => Vec::new(),
        InstalledApps {
            application_number: Some(application_number),
            frontend_origin_hash,
            account_principal,
        } => installed_apps_path_subscriptions(
            anchor,
            browser,
            application_number,
            frontend_origin_hash,
            account_principal,
            now_ns,
        ),
    }
}

/// The installed web apps on the path [`DevicePath::InstalledApps`] names for `browser`
/// of `anchor`: of the app numbered `application_number`, at its frontend whose origin
/// hashes to `frontend_origin_hash`, delivering for the account `account_principal`
/// names, on the entries linked to `browser`'s and, where the app disabled them, on
/// `browser`'s own, as at `now_ns`.
fn installed_apps_path_subscriptions(
    anchor: &Anchor,
    browser: &Browser,
    application_number: ApplicationNumber,
    frontend_origin_hash: OriginSha256,
    account_principal: Principal,
    now_ns: Timestamp,
) -> Vec<PathSubscription> {
    let is_on_path = |path_subscription: &PathSubscription| {
        path_subscription.is_installed_app_for(
            application_number,
            frontend_origin_hash,
            account_principal,
        )
    };

    let mut path_subscriptions: Vec<PathSubscription> =
        installed_apps_on_path(browser, anchor.anchor_number(), application_number, now_ns)
            .into_iter()
            .filter(|path_subscription| {
                path_subscription.is_disabled() && is_on_path(path_subscription)
            })
            .collect();

    for entry in same_device_entries(anchor, browser) {
        path_subscriptions.extend(
            installed_apps_on_path(entry, anchor.anchor_number(), application_number, now_ns)
                .into_iter()
                .filter(is_on_path),
        );
    }

    path_subscriptions
}

/// Where `browser`'s wake-ups go now, as a subscription on a path.
fn routed_on_path(
    browser: &Browser,
    anchor_number: AnchorNumber,
    now_ns: Timestamp,
) -> Option<PathSubscription> {
    let (subscription, target) =
        storage_borrow(|storage| dispatch::routed_subscription(storage, browser, now_ns))?;
    Some(PathSubscription {
        browser_id: browser.id,
        registration: Destination {
            anchor_number,
            browser_id: browser.id,
            target,
        }
        .registration(),
        state: PathState::Wakes(subscription),
        wake_up_path: IdentityWakeUpPath::Routed,
    })
}

/// `browser`'s installed web apps of the app numbered `application_number`, one per
/// frontend, as subscriptions on a path, where they can deliver now or their app disabled
/// them.
fn installed_apps_on_path(
    browser: &Browser,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    now_ns: Timestamp,
) -> Vec<PathSubscription> {
    let installed_app_subscriptions = storage_borrow(|storage| {
        let Some(config) = storage.anchor_application_config(anchor_number, application_number)
        else {
            return Vec::new();
        };
        dispatch::installed_app_subscriptions(
            storage,
            anchor_number,
            application_number,
            &config,
            browser,
            now_ns,
        )
    });

    let mut path_subscriptions = Vec::new();

    for InstalledAppSubscription {
        frontend_origin_hash,
        account_principal,
        state,
    } in installed_app_subscriptions
    {
        path_subscriptions.push(PathSubscription {
            browser_id: browser.id,
            registration: RegistrationId::Pwa(PwaSubscriptionHolder {
                anchor_number,
                application_number,
                browser_id: browser.id,
                frontend_origin_hash,
            }),
            state,
            wake_up_path: IdentityWakeUpPath::InstalledApp {
                application_number,
                frontend_origin_hash,
                account_principal,
            },
        });
    }

    path_subscriptions
}

/// Every entry of `anchor` linked to `browser` as sharing its device.
fn same_device_entries<'a>(anchor: &'a Anchor, browser: &'a Browser) -> Vec<&'a Browser> {
    anchor
        .browsers()
        .iter()
        .filter(|other_browser| {
            other_browser.id != browser.id
                && other_browser.same_device_browser_id == Some(browser.id)
        })
        .collect()
}
