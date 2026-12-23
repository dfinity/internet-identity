//! Listing the apps ICP Alerts notifies an identity for on one device: who may ask, which
//! apps are listed, and what is said to notify the identity for each.

use super::disable::{another_accounts_installed_app_session, disable};
use super::same_device::{link, phone, Phone};
use super::switch_off::{
    alerts, install_alerts, install_with_alerts, safari, subscribe_browser, switch_off,
};
use super::*;
use candid::Principal;
use canister_tests::api::internet_identity::notifications::{
    disable_notification_app, list_notification_app_applications,
};
use internet_identity_interface::internet_identity::types::{
    AppDisablePwaWebPushSubscriptionResult, DisableNotificationAppRequest,
    ListNotificationAppApplicationsError, ListNotificationAppApplicationsRequest,
    NotificationAppApplication, NotificationAppApplicationDelivery, NotificationAppApplications,
};

/// The seed of the browser on the identity's second phone.
const OTHER_PHONE_SEED: u8 = 60;
/// The seed of the key the ICP Alerts install on that phone signs with.
const OTHER_PHONE_ALERTS_SEED: u8 = 110;
const OTHER_PHONE_ALERTS_ENDPOINT: &str = "https://alerts.push.example/other-device";

fn try_list(
    env: &PocketIc,
    canister_id: CanisterId,
    key: Principal,
    anchor: AnchorNumber,
) -> Result<NotificationAppApplications, ListNotificationAppApplicationsError> {
    list_notification_app_applications(
        env,
        canister_id,
        key,
        ListNotificationAppApplicationsRequest {
            anchor_number: anchor,
        },
    )
    .expect("list rejected")
}

/// The one app `anchor` allows, as the install `key` speaks for lists it.
fn only_application(
    env: &PocketIc,
    canister_id: CanisterId,
    key: Principal,
    anchor: AnchorNumber,
) -> NotificationAppApplication {
    let mut applications = try_list(env, canister_id, key, anchor)
        .expect("list refused")
        .applications;
    assert_eq!(applications.len(), 1);
    applications.remove(0)
}

/// [`APP`] as ICP Alerts alone delivers it, never notified yet.
fn delivered_by_alerts() -> NotificationAppApplication {
    NotificationAppApplication {
        origin: APP.to_string(),
        last_notified: None,
        muted: false,
        delivery: NotificationAppApplicationDelivery::NotificationApp,
        unlinked_installed_apps: vec![],
    }
}

fn on_phone(env: &PocketIc, phone: &Phone) -> NotificationAppApplication {
    only_application(env, phone.canister_id, alerts(), phone.anchor)
}

// ---- Who may ask ----

#[test]
fn should_refuse_to_list_for_a_key_of_no_browser_or_install_of_the_identity() {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);
    second_identity_at(&env, canister_id, APP);

    for stranger in [
        Principal::anonymous(),
        principal_1(),
        principal_2(),
        BrowserKey::new(2).successor().principal(),
    ] {
        assert_eq!(
            try_list(&env, canister_id, stranger, anchor),
            Err(ListNotificationAppApplicationsError::InvalidBrowserKey)
        );
    }
}

#[test]
fn should_refuse_to_list_while_notifications_are_disabled() {
    let env = env();
    let canister_id =
        install_ii_canister_with_arg(&env, II_WASM.clone(), arg_with_captcha_disabled());
    let anchor = flows::register_anchor(&env, canister_id);

    assert!(matches!(
        try_list(&env, canister_id, safari(), anchor),
        Err(ListNotificationAppApplicationsError::InternalCanisterError(
            _
        ))
    ));
}

#[test]
fn should_refuse_to_list_where_icp_alerts_does_not_deliver() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, _) = install_signed_in(&env, None, None);
    assert_eq!(
        try_list(&env, canister_id, safari(), anchor),
        Err(ListNotificationAppApplicationsError::NoNotificationApp)
    );

    install_alerts(&env, canister_id, anchor);
    disable_notification_app(
        &env,
        canister_id,
        safari(),
        DisableNotificationAppRequest {
            anchor_number: anchor,
        },
    )?
    .expect("disable refused");
    for key in [safari(), alerts()] {
        assert_eq!(
            try_list(&env, canister_id, key, anchor),
            Err(ListNotificationAppApplicationsError::NoNotificationApp)
        );
    }
    Ok(())
}

// ---- What is listed ----

#[test]
fn should_list_the_apps_the_identity_allows_and_no_others() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    grant_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("grant refused");
    revoke_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("revoke refused");

    for key in [safari(), alerts()] {
        let listed = try_list(&env, canister_id, key, anchor).expect("list refused");
        assert_eq!(listed.identity_name, None);
        assert_eq!(listed.applications, vec![delivered_by_alerts()]);
    }

    deliver(&env, canister_id, recipient, 1, 201);
    assert!(only_application(&env, canister_id, alerts(), anchor)
        .last_notified
        .is_some());
    Ok(())
}

#[test]
fn should_name_the_device_of_an_installed_web_app_until_it_is_linked() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let maybe_duplicate = NotificationAppApplication {
        unlinked_installed_apps: vec![chrome_on_a_mac()],
        ..delivered_by_alerts()
    };
    assert_eq!(on_phone(&env, &phone), maybe_duplicate);

    switch_off(&env, &phone);
    assert_eq!(
        on_phone(&env, &phone),
        NotificationAppApplication {
            muted: true,
            ..maybe_duplicate
        }
    );

    let phone = link(&env, phone);
    assert_eq!(
        on_phone(&env, &phone),
        NotificationAppApplication {
            delivery: NotificationAppApplicationDelivery::InstalledApp,
            ..delivered_by_alerts()
        }
    );

    assert_eq!(
        disable(&env, &phone),
        AppDisablePwaWebPushSubscriptionResult::Ok
    );
    assert_eq!(
        on_phone(&env, &phone),
        NotificationAppApplication {
            delivery: NotificationAppApplicationDelivery::InstalledAppDisabled,
            ..delivered_by_alerts()
        }
    );
}

#[test]
fn should_say_icp_alerts_delivers_while_an_account_is_not_the_installed_web_apps() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    assert_eq!(
        on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::InstalledApp
    );

    another_accounts_installed_app_session(&env, &phone);

    assert_eq!(
        on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::NotificationApp
    );
}

#[test]
fn should_name_an_installed_web_app_linked_elsewhere_only_once_nothing_delivers_there(
) -> Result<(), RejectResponse> {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    let other_phone = BrowserKey::new(OTHER_PHONE_SEED);
    sign_in(
        &env,
        phone.canister_id,
        principal_1(),
        session_request(phone.anchor, APP, &other_phone),
    );
    let (other_alerts, _) = link_app(
        &env,
        phone.canister_id,
        phone.anchor,
        OTHER_PHONE_SEED,
        OTHER_PHONE_ALERTS_SEED,
    );
    subscribe_browser(
        &env,
        phone.canister_id,
        phone.anchor,
        other_alerts,
        OTHER_PHONE_ALERTS_ENDPOINT,
    );
    let on_other_phone = || only_application(&env, phone.canister_id, other_alerts, phone.anchor);
    assert_eq!(on_other_phone(), delivered_by_alerts());

    disable_notification_app(
        &env,
        phone.canister_id,
        safari(),
        DisableNotificationAppRequest {
            anchor_number: phone.anchor,
        },
    )?
    .expect("disable refused");

    assert_eq!(
        on_other_phone(),
        NotificationAppApplication {
            unlinked_installed_apps: vec![chrome_on_a_mac()],
            ..delivered_by_alerts()
        }
    );
    Ok(())
}
