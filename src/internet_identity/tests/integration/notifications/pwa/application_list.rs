//! Listing the apps ICP Alerts notifies an identity for on one device: who may ask, which
//! apps are listed, and what is said to notify the identity for each.

use super::disable::{
    another_accounts_installed_app_session, disable, end_the_installed_apps_session,
};
use super::same_device::{link, linked_phone, phone, shared_entry_phone, Phone};
use super::suite::subscribe_suite_frontend;
use super::switch_off::{
    alerts_key, install_alerts, install_with_alerts, safari_key, subscribe_browser,
    switch_application_off, ALERTS_SEED,
};
use super::*;
use candid::Principal;
use canister_tests::api::internet_identity::api_v2::{identity_info, identity_properties_replace};
use canister_tests::api::internet_identity::notifications::{
    disable_notification_app, list_notification_app_applications,
};
use internet_identity_interface::internet_identity::types::{
    AppDisablePwaWebPushSubscriptionResult, DisableNotificationAppRequest,
    IdentityPropertiesReplace, ListNotificationAppApplicationsError,
    ListNotificationAppApplicationsRequest, NotificationAppApplication,
    NotificationAppApplicationDelivery, NotificationAppApplications,
};

/// The seed of the browser on the identity's second phone.
const OTHER_PHONE_SEED: u8 = 60;
/// The seed of the key the ICP Alerts install on that phone signs with.
const OTHER_PHONE_ALERTS_SEED: u8 = 110;
/// The push endpoint of that install.
const OTHER_PHONE_ALERTS_ENDPOINT: &str = "https://alerts.push.example/other-device";

fn try_list_applications(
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
    let mut applications = try_list_applications(env, canister_id, key, anchor)
        .expect("list refused")
        .applications;
    assert_eq!(applications.len(), 1);
    applications.remove(0)
}

/// [`APP`] as ICP Alerts alone delivers it, never notified yet.
fn application_delivered_by_alerts() -> NotificationAppApplication {
    NotificationAppApplication {
        origin: APP.to_string(),
        last_notified: None,
        muted: false,
        delivery: NotificationAppApplicationDelivery::NotificationApp,
        unlinked_installed_apps: vec![],
        signed_out_installed_apps: Some(vec![]),
    }
}

/// The one app allowed by the identity of `phone`, as the ICP Alerts install there lists it.
fn only_application_on_phone(env: &PocketIc, phone: &Phone) -> NotificationAppApplication {
    only_application(env, phone.canister_id, alerts_key(), phone.anchor)
}

// ---- Who may ask ----

#[test]
fn should_refuse_to_list_for_a_key_of_no_browser_or_install_of_the_identity() {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);
    second_identity_at(&env, canister_id, APP);
    // Identity numbers are handed out in sequence, so the last one is of no identity.
    for other_anchor in [anchor + 1, anchor + 100] {
        assert_eq!(
            try_list_applications(&env, canister_id, alerts_key(), other_anchor),
            Err(ListNotificationAppApplicationsError::InvalidBrowserKey)
        );
    }

    for stranger in [
        Principal::anonymous(),
        principal_1(),
        principal_2(),
        BrowserKey::new(2).successor().principal(),
    ] {
        assert_eq!(
            try_list_applications(&env, canister_id, stranger, anchor),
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
        try_list_applications(&env, canister_id, safari_key(), anchor),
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
        try_list_applications(&env, canister_id, safari_key(), anchor),
        Err(ListNotificationAppApplicationsError::NoNotificationApp)
    );

    install_alerts(&env, canister_id, anchor);
    disable_notification_app(
        &env,
        canister_id,
        safari_key(),
        DisableNotificationAppRequest {
            anchor_number: anchor,
        },
    )?
    .expect("disable refused");
    for key in [safari_key(), alerts_key()] {
        assert_eq!(
            try_list_applications(&env, canister_id, key, anchor),
            Err(ListNotificationAppApplicationsError::NoNotificationApp)
        );
    }
    Ok(())
}

#[test]
fn should_refuse_to_list_where_the_identity_is_signed_out() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, account_session) = install_signed_in(&env, None, None);
    install_alerts(&env, canister_id, anchor);
    for key in [safari_key(), alerts_key()] {
        assert!(try_list_applications(&env, canister_id, key, anchor).is_ok());
    }

    revoke_browser_sessions(
        &env,
        canister_id,
        principal_1(),
        RevokeBrowserSessionsRequest {
            identity_number: anchor,
            browser_id: account_session.browser_id,
        },
    )?
    .expect("sign-out refused");

    for key in [safari_key(), alerts_key()] {
        assert_eq!(
            try_list_applications(&env, canister_id, key, anchor),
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
    for key in [safari_key(), alerts_key()] {
        assert_eq!(
            try_list_applications(&env, canister_id, key, anchor)
                .expect("list refused")
                .applications,
            vec![
                application_delivered_by_alerts(),
                NotificationAppApplication {
                    origin: OTHER_APP.to_string(),
                    ..application_delivered_by_alerts()
                },
            ]
        );
    }

    revoke_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("revoke refused");

    for key in [safari_key(), alerts_key()] {
        let application_list =
            try_list_applications(&env, canister_id, key, anchor).expect("list refused");
        assert_eq!(application_list.identity_name, None);
        assert_eq!(
            application_list.applications,
            vec![application_delivered_by_alerts()]
        );
    }

    deliver(&env, canister_id, recipient, 1, 201);
    assert!(only_application(&env, canister_id, alerts_key(), anchor)
        .last_notified
        .is_some());
    Ok(())
}

#[test]
fn should_answer_the_identitys_name_and_when_it_was_created() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);
    let identity_name = Some("Alice".to_string());
    identity_properties_replace(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &IdentityPropertiesReplace {
            name: identity_name.clone(),
        },
    )?
    .expect("naming the identity refused");
    let created_at = identity_info(&env, canister_id, principal_1(), anchor)?
        .expect("identity_info refused")
        .created_at
        .expect("a new identity has a creation time");

    for key in [safari_key(), alerts_key()] {
        let application_list =
            try_list_applications(&env, canister_id, key, anchor).expect("list refused");
        assert_eq!(application_list.identity_name, identity_name);
        assert_eq!(application_list.identity_created_at, Some(created_at));
    }
    Ok(())
}

#[test]
fn should_list_each_identity_on_a_shared_install_with_its_own_name_and_apps(
) -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, _) = install_signed_in(&env, None, None);
    second_identity_at(&env, canister_id, OTHER_APP);
    // Identity numbers are handed out in sequence.
    let other_anchor = anchor + 1;
    let (_, app_id) = link_app(&env, canister_id, anchor, 1, ALERTS_SEED);
    link_known_app(
        &env,
        canister_id,
        other_anchor,
        2,
        ALERTS_SEED,
        Some(app_id),
    );
    identity_properties_replace(
        &env,
        canister_id,
        principal_1(),
        anchor,
        &IdentityPropertiesReplace {
            name: Some("Alice".to_string()),
        },
    )?
    .expect("naming the identity refused");

    for (listed_anchor, identity_name, origin) in [
        (anchor, Some("Alice"), APP),
        (other_anchor, None, OTHER_APP),
    ] {
        let application_list =
            try_list_applications(&env, canister_id, alerts_key(), listed_anchor)
                .expect("list refused");
        assert_eq!(application_list.identity_name.as_deref(), identity_name);
        assert_eq!(
            application_list.applications,
            vec![NotificationAppApplication {
                origin: origin.to_string(),
                ..application_delivered_by_alerts()
            }]
        );
    }
    Ok(())
}

#[test]
fn should_name_the_device_of_an_installed_web_app_until_it_is_linked() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let maybe_duplicate = NotificationAppApplication {
        unlinked_installed_apps: vec![chrome_on_a_mac()],
        ..application_delivered_by_alerts()
    };
    assert_eq!(only_application_on_phone(&env, &phone), maybe_duplicate);

    switch_application_off(&env, &phone);
    assert_eq!(
        only_application_on_phone(&env, &phone),
        NotificationAppApplication {
            muted: true,
            ..maybe_duplicate
        }
    );

    let phone = link(&env, phone);
    assert_eq!(
        only_application_on_phone(&env, &phone),
        NotificationAppApplication {
            muted: true,
            delivery: NotificationAppApplicationDelivery::InstalledApp,
            ..application_delivered_by_alerts()
        }
    );

    assert_eq!(
        disable(&env, &phone),
        AppDisablePwaWebPushSubscriptionResult::Ok
    );
    assert_eq!(
        only_application_on_phone(&env, &phone),
        NotificationAppApplication {
            muted: true,
            delivery: NotificationAppApplicationDelivery::InstalledAppDisabled,
            ..application_delivered_by_alerts()
        }
    );
}

#[test]
fn should_not_name_the_device_of_an_unlinked_installed_web_app_once_it_is_disabled() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    assert_eq!(
        only_application_on_phone(&env, &phone).unlinked_installed_apps,
        vec![chrome_on_a_mac()]
    );

    assert_eq!(
        disable(&env, &phone),
        AppDisablePwaWebPushSubscriptionResult::Ok
    );

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_say_icp_alerts_delivers_while_an_account_is_not_the_installed_web_apps() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::InstalledApp
    );

    another_accounts_installed_app_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::NotificationApp
    );
}

/// Signs `phone`'s identity in on another phone and installs ICP Alerts there. Answers the
/// key that install signs with.
fn install_alerts_on_another_phone(env: &PocketIc, phone: &Phone) -> Principal {
    let other_phone = BrowserKey::new(OTHER_PHONE_SEED);
    sign_in(
        env,
        phone.canister_id,
        principal_1(),
        session_request(phone.anchor, APP, &other_phone),
    );
    let (other_alerts, _) = link_app(
        env,
        phone.canister_id,
        phone.anchor,
        OTHER_PHONE_SEED,
        OTHER_PHONE_ALERTS_SEED,
    );
    subscribe_browser(
        env,
        phone.canister_id,
        phone.anchor,
        other_alerts,
        OTHER_PHONE_ALERTS_ENDPOINT,
    );
    other_alerts
}

#[test]
fn should_name_an_installed_web_app_linked_elsewhere_only_once_nothing_delivers_there(
) -> Result<(), RejectResponse> {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    let other_alerts = install_alerts_on_another_phone(&env, &phone);
    let only_application_on_other_phone =
        || only_application(&env, phone.canister_id, other_alerts, phone.anchor);
    assert_eq!(
        only_application_on_other_phone(),
        application_delivered_by_alerts()
    );

    disable_notification_app(
        &env,
        phone.canister_id,
        safari_key(),
        DisableNotificationAppRequest {
            anchor_number: phone.anchor,
        },
    )?
    .expect("disable refused");

    assert_eq!(
        only_application_on_other_phone(),
        NotificationAppApplication {
            unlinked_installed_apps: vec![chrome_on_a_mac()],
            ..application_delivered_by_alerts()
        }
    );
    Ok(())
}

#[test]
fn should_not_name_an_installed_web_app_that_shares_its_entry_with_another_install() {
    let env = env();
    let phone = shared_entry_phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);

    let other_alerts = install_alerts_on_another_phone(&env, &phone);

    assert_eq!(
        only_application(&env, phone.canister_id, other_alerts, phone.anchor),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_name_an_installed_web_app_linked_to_an_entry_unused_for_too_long_to_notify() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    let other_alerts = install_alerts_on_another_phone(&env, &phone);
    assert_eq!(
        only_application(&env, phone.canister_id, other_alerts, phone.anchor),
        application_delivered_by_alerts()
    );
    // Signing in prunes the old sessions at that app only, so this one keeps the unused entry
    // signed in.
    second_app_on_the_same_browser(&env, phone.canister_id, phone.anchor);

    env.advance_time(Duration::from_secs(61 * 24 * 60 * 60));
    for browser_seed in [5, OTHER_PHONE_SEED] {
        sign_in(
            &env,
            phone.canister_id,
            principal_1(),
            session_request(
                phone.anchor,
                APP,
                &BrowserKey::new(browser_seed).successor(),
            ),
        );
    }

    assert_eq!(
        only_application(&env, phone.canister_id, other_alerts, phone.anchor)
            .unlinked_installed_apps,
        vec![chrome_on_a_mac()]
    );
}

#[test]
fn should_say_the_linked_installed_web_app_is_disabled_whatever_the_installs_own_entry_holds() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    subscribe_pwa_webpush(
        &env,
        phone.canister_id,
        phone.safari_session,
        "https://own-entry.push.example/device",
        p256dh(9),
        &TEST_AUTH_SECRET,
    )
    .expect("subscribe rejected")
    .expect("subscribe refused");
    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::InstalledApp
    );

    assert_eq!(
        disable(&env, &phone),
        AppDisablePwaWebPushSubscriptionResult::Ok
    );

    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::InstalledAppDisabled
    );
}

#[test]
fn should_say_icp_alerts_delivers_while_a_frontend_is_only_installed_on_another_phone() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    let other_phone_session = sign_in(
        &env,
        phone.canister_id,
        principal_1(),
        session_request(phone.anchor, APP, &BrowserKey::new(OTHER_PHONE_SEED)),
    );
    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::InstalledApp
    );

    subscribe_suite_frontend(&env, phone.canister_id, session_of(&other_phone_session));

    assert_eq!(
        only_application_on_phone(&env, &phone).delivery,
        NotificationAppApplicationDelivery::NotificationApp
    );
}

// ---- Which installed web apps are only signed out ----

/// [`APP`] as ICP Alerts alone delivers it, with a signed-out installed web app that may be on
/// the same phone.
fn application_with_a_signed_out_installed_app() -> NotificationAppApplication {
    NotificationAppApplication {
        signed_out_installed_apps: Some(vec![chrome_on_a_mac()]),
        ..application_delivered_by_alerts()
    }
}

#[test]
fn should_name_the_device_of_an_installed_web_app_once_it_is_only_signed_out() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    switch_application_off(&env, &phone);
    assert_eq!(
        only_application_on_phone(&env, &phone).signed_out_installed_apps,
        Some(vec![])
    );

    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        NotificationAppApplication {
            muted: true,
            ..application_with_a_signed_out_installed_app()
        }
    );
}

#[test]
fn should_name_the_device_of_a_linked_installed_web_app_once_it_is_only_signed_out() {
    let env = env();
    let phone = linked_phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    assert_eq!(
        only_application_on_phone(&env, &phone).signed_out_installed_apps,
        Some(vec![])
    );

    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_with_a_signed_out_installed_app()
    );
}

#[test]
fn should_name_a_signed_out_installed_web_app_only_on_the_phone_it_is_linked_on() {
    let env = env();
    let phone = linked_phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let other_alerts = install_alerts_on_another_phone(&env, &phone);

    end_the_installed_apps_session(&env, &phone);
    sign_in(
        &env,
        phone.canister_id,
        principal_1(),
        session_request(
            phone.anchor,
            APP,
            &BrowserKey::new(OTHER_PHONE_SEED).successor(),
        ),
    );

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_with_a_signed_out_installed_app()
    );
    assert_eq!(
        only_application(&env, phone.canister_id, other_alerts, phone.anchor),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_name_a_signed_out_installed_web_app_until_three_notifications_went_unanswered() {
    for (push_count, signed_out_installed_apps) in [(2, vec![chrome_on_a_mac()]), (3, vec![])] {
        let env = env();
        let phone = phone(&env);
        install_alerts(&env, phone.canister_id, phone.anchor);
        for id in 1..=push_count {
            deliver(&env, phone.canister_id, phone.account_principal, id, 201);
        }

        end_the_installed_apps_session(&env, &phone);

        let application = only_application_on_phone(&env, &phone);
        assert_eq!(
            application.signed_out_installed_apps,
            Some(signed_out_installed_apps),
            "after {push_count} unanswered notifications"
        );
        assert_eq!(application.unlinked_installed_apps, vec![]);
    }
}

#[test]
fn should_not_name_a_signed_out_installed_web_app_unused_for_too_long() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);

    env.advance_time(Duration::from_secs(61 * 24 * 60 * 60));
    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_not_name_a_signed_out_installed_web_app_that_disabled_its_notifications() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    assert_eq!(
        disable(&env, &phone),
        AppDisablePwaWebPushSubscriptionResult::Ok
    );

    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_not_name_a_linked_signed_out_installed_web_app_while_another_account_is_not_its() {
    let env = env();
    let phone = linked_phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    another_accounts_installed_app_session(&env, &phone);

    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_not_name_a_signed_out_installed_web_app_of_another_identity() {
    let env = env();
    let phone = phone(&env);
    let (_, app_id) = link_app(&env, phone.canister_id, phone.anchor, 1, ALERTS_SEED);
    second_identity_at(&env, phone.canister_id, APP);
    // Identity numbers are handed out in sequence.
    let other_anchor = phone.anchor + 1;
    link_known_app(
        &env,
        phone.canister_id,
        other_anchor,
        2,
        ALERTS_SEED,
        Some(app_id),
    );

    end_the_installed_apps_session(&env, &phone);

    assert_eq!(
        only_application_on_phone(&env, &phone),
        application_with_a_signed_out_installed_app()
    );
    assert_eq!(
        only_application(&env, phone.canister_id, alerts_key(), other_anchor),
        application_delivered_by_alerts()
    );
}

#[test]
fn should_name_no_signed_out_installed_web_app_where_none_was_installed() {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);

    env.advance_time(Duration::from_secs(8 * 24 * 60 * 60));
    sign_in(
        &env,
        canister_id,
        principal_1(),
        session_request(anchor, APP, &BrowserKey::new(1).successor()),
    );

    assert_eq!(
        only_application(&env, canister_id, alerts_key(), anchor).signed_out_installed_apps,
        Some(vec![])
    );
}
