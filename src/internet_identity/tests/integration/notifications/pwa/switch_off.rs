//! Switching one app off in ICP Alerts on one device: who may, what it stops, what it
//! leaves alone, and how long the app stays off.

use super::disable::{disable_as, end_the_installed_apps_session};
use super::same_device::{link, link_status, linked_phone, phone, phone_with, Phone};
use super::*;
use candid::Principal;
use canister_tests::api::internet_identity::notifications::{
    disable_notification_app, set_notification_app_application_muted,
};
use internet_identity_interface::internet_identity::types::{
    AppDisablePwaWebPushSubscriptionResult, DisableNotificationAppRequest, SameDeviceLinkStatus,
    SetNotificationAppApplicationMutedError, SetNotificationAppApplicationMutedRequest,
};

/// Where the ICP Alerts install on the identity's phone is subscribed.
const ALERTS_ENDPOINT: &str = "https://alerts.push.example/device";
/// The seed of the key that ICP Alerts install signs with.
pub(super) const ALERTS_SEED: u8 = 100;
/// The seed of the browser on the identity's second device.
const OTHER_DEVICE_SEED: u8 = 60;
/// The seed of the key the ICP Alerts install on that second device signs with.
const OTHER_ALERTS_SEED: u8 = 120;

/// The key calls from the entry [`install_signed_in`] signs in from are signed with.
pub(super) fn safari_key() -> Principal {
    BrowserKey::new(1).successor().principal()
}

/// The key the ICP Alerts install from [`install_alerts`] signs with.
pub(super) fn alerts_key() -> Principal {
    BrowserKey::new(ALERTS_SEED).principal()
}

/// Installs ICP Alerts from `anchor`'s Safari and subscribes it at [`ALERTS_ENDPOINT`].
pub(super) fn install_alerts(env: &PocketIc, canister_id: CanisterId, anchor: AnchorNumber) {
    link_app(env, canister_id, anchor, 1, ALERTS_SEED);
    subscribe_browser(env, canister_id, anchor, alerts_key(), ALERTS_ENDPOINT);
}

/// Subscribes at `endpoint` with `key`, a browser's or an ICP Alerts install's.
pub(super) fn subscribe_browser(
    env: &PocketIc,
    canister_id: CanisterId,
    anchor: AnchorNumber,
    key: Principal,
    endpoint: &str,
) {
    subscribe_webpush(
        env,
        canister_id,
        key,
        SetWebPushSubscriptionRequest {
            anchor_number: anchor,
            endpoint: endpoint.to_string(),
            p256dh: p256dh(7),
            transport_key: p256dh(7),
            sealed_auth: ByteBuf::from(vec![0u8; 32]),
        },
    )
    .expect("subscribe rejected")
    .expect("subscribe refused");
}

/// `principal_1`'s identity, allowing [`APP`], on a phone with ICP Alerts. Answers the
/// identity and its account at [`APP`].
pub(super) fn install_with_alerts(env: &PocketIc) -> (CanisterId, AnchorNumber, Principal) {
    let (canister_id, anchor, account_session) = install_signed_in(env, None, None);
    install_alerts(env, canister_id, anchor);
    (canister_id, anchor, account_session.account_principal)
}

/// Signs `principal_1`'s identity `anchor` in to [`APP`] on a second device. Answers the key
/// of its browser.
fn sign_in_other_device(
    env: &PocketIc,
    canister_id: CanisterId,
    anchor: AnchorNumber,
) -> BrowserKey {
    let other_device = BrowserKey::new(OTHER_DEVICE_SEED);
    sign_in(
        env,
        canister_id,
        principal_1(),
        session_request(anchor, APP, &other_device),
    );
    other_device
}

/// Switches [`APP`] off, or with `muted` false back on, for `anchor` with `key`, a browser's
/// or an ICP Alerts install's. Answers what the canister does.
pub(super) fn try_switch_application(
    env: &PocketIc,
    canister_id: CanisterId,
    key: Principal,
    anchor: AnchorNumber,
    muted: bool,
) -> Result<(), SetNotificationAppApplicationMutedError> {
    set_notification_app_application_muted(
        env,
        canister_id,
        key,
        SetNotificationAppApplicationMutedRequest {
            anchor_number: anchor,
            origin: APP.to_string(),
            muted,
        },
    )
    .expect("switch rejected")
}

/// Switches [`APP`] off for `phone`'s identity in the ICP Alerts install on the phone.
pub(super) fn switch_application_off(env: &PocketIc, phone: &Phone) {
    assert_eq!(
        try_switch_application(env, phone.canister_id, safari_key(), phone.anchor, true),
        Ok(())
    );
}

// ---- Who may switch ----

#[test]
fn should_switch_an_app_off_and_on_with_the_browsers_key_and_with_the_installs() {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    assert_eq!(
        deliver(&env, canister_id, recipient, 1, 201),
        vec![ALERTS_ENDPOINT]
    );

    let mut notification_id = 2;
    for key in [safari_key(), alerts_key()] {
        assert_eq!(
            try_switch_application(&env, canister_id, key, anchor, true),
            Ok(())
        );
        assert_eq!(
            send_refusal(&env, canister_id, recipient, notification_id),
            Some(NotAcceptedReason::NoChannel)
        );

        assert_eq!(
            try_switch_application(&env, canister_id, key, anchor, false),
            Ok(())
        );
        assert_eq!(
            deliver(&env, canister_id, recipient, notification_id + 1, 201),
            vec![ALERTS_ENDPOINT]
        );
        notification_id += 2;
    }
}

#[test]
fn should_refuse_to_switch_for_a_key_of_no_browser_or_install_of_the_identity() {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    second_identity_at(&env, canister_id, APP);

    for stranger in [
        Principal::anonymous(),
        principal_1(),
        principal_2(),
        BrowserKey::new(2).successor().principal(),
    ] {
        assert_eq!(
            try_switch_application(&env, canister_id, stranger, anchor, true),
            Err(SetNotificationAppApplicationMutedError::InvalidBrowserKey)
        );
    }
    // No identity has this number.
    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor + 100, true),
        Err(SetNotificationAppApplicationMutedError::InvalidBrowserKey)
    );
    assert_eq!(
        deliver(&env, canister_id, recipient, 1, 201),
        vec![ALERTS_ENDPOINT]
    );
}

#[test]
fn should_refuse_to_switch_while_notifications_are_disabled() {
    let env = env();
    let canister_id =
        install_ii_canister_with_arg(&env, II_WASM.clone(), arg_with_captcha_disabled());
    let anchor = flows::register_anchor(&env, canister_id);

    assert!(matches!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        Err(SetNotificationAppApplicationMutedError::InternalCanisterError(_))
    ));
}

#[test]
fn should_refuse_to_switch_where_icp_alerts_does_not_deliver() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, _) = install_signed_in(&env, None, None);
    let no_notification_app = Err(SetNotificationAppApplicationMutedError::NoNotificationApp);
    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        no_notification_app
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
            try_switch_application(&env, canister_id, key, anchor, true),
            no_notification_app
        );
    }

    Ok(())
}

#[test]
fn should_refuse_to_switch_where_the_identity_is_signed_out() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, account_session) = install_signed_in(&env, None, None);
    install_alerts(&env, canister_id, anchor);
    for key in [safari_key(), alerts_key()] {
        assert_eq!(
            try_switch_application(&env, canister_id, key, anchor, false),
            Ok(())
        );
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
            try_switch_application(&env, canister_id, key, anchor, true),
            Err(SetNotificationAppApplicationMutedError::NoNotificationApp)
        );
    }
    Ok(())
}

#[test]
fn should_refuse_to_switch_off_only_an_app_the_identity_does_not_allow(
) -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);
    revoke_consent(&env, canister_id, principal_1(), anchor, APP.into())?.expect("revoke refused");

    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, true),
        Err(SetNotificationAppApplicationMutedError::NotificationsNotAllowed)
    );
    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, false),
        Ok(())
    );
    Ok(())
}

#[test]
fn should_refuse_to_switch_off_an_app_that_is_not_allowed_and_disabled_its_installed_web_app(
) -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, account_session) = install_signed_in(&env, None, None);
    install_alerts(&env, canister_id, anchor);
    revoke_consent(&env, canister_id, principal_1(), anchor, APP.into())?.expect("revoke refused");
    assert_eq!(
        disable_as(&env, canister_id, session_of(&account_session))?,
        AppDisablePwaWebPushSubscriptionResult::Ok
    );

    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, true),
        Err(SetNotificationAppApplicationMutedError::NotificationsNotAllowed)
    );
    Ok(())
}

// ---- What it stops ----

#[test]
fn should_keep_delivering_other_apps() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    let other_app = sign_in(
        &env,
        canister_id,
        principal_1(),
        session_request(anchor, OTHER_APP, &BrowserKey::new(1).successor()),
    );
    grant_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("grant refused");

    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, true),
        Ok(())
    );

    assert_eq!(
        send_refusal(&env, canister_id, recipient, 1),
        Some(NotAcceptedReason::NoChannel)
    );
    send_accepted_from(
        &env,
        canister_id,
        OTHER_APP,
        other_app.account_principal,
        2,
        201,
    );
    assert_eq!(answer_outcalls(&env, 201), vec![ALERTS_ENDPOINT]);
    Ok(())
}

#[test]
fn should_keep_delivering_to_another_identity_in_its_own_browser() {
    let env = env();
    let (canister_id, anchor, _) = install_with_alerts(&env);
    let other_identity = second_identity_at(&env, canister_id, APP);
    // Identity numbers are handed out in sequence.
    let other_anchor = anchor + 1;
    let other_identity_browser = BrowserKey::new(2).successor().principal();
    let other_identity_endpoint = "https://other-identity.push.example/device";
    subscribe_browser(
        &env,
        canister_id,
        other_anchor,
        other_identity_browser,
        other_identity_endpoint,
    );

    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        Ok(())
    );

    assert_eq!(
        deliver(&env, canister_id, other_identity.account_principal, 1, 201),
        vec![other_identity_endpoint]
    );
}

#[test]
fn should_keep_delivering_to_another_device_of_the_identity() {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    let other_device = sign_in_other_device(&env, canister_id, anchor);
    subscribe_browser(
        &env,
        canister_id,
        anchor,
        other_device.successor().principal(),
        BROWSER_ENDPOINT,
    );

    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        Ok(())
    );

    assert_eq!(
        deliver(&env, canister_id, recipient, 1, 201),
        vec![BROWSER_ENDPOINT]
    );
}

#[test]
fn should_keep_delivering_to_another_install_of_the_identity() {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    sign_in_other_device(&env, canister_id, anchor);
    let (other_alerts_key, _) = link_app(
        &env,
        canister_id,
        anchor,
        OTHER_DEVICE_SEED,
        OTHER_ALERTS_SEED,
    );
    let other_alerts_endpoint = "https://alerts.push.example/other-device";
    subscribe_browser(
        &env,
        canister_id,
        anchor,
        other_alerts_key,
        other_alerts_endpoint,
    );

    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, true),
        Ok(())
    );

    assert_eq!(
        deliver(&env, canister_id, recipient, 1, 201),
        vec![other_alerts_endpoint]
    );
}

#[test]
fn should_keep_delivering_to_another_identity_on_the_same_install() {
    let env = env();
    let (canister_id, anchor, account_session) = install_signed_in(&env, None, None);
    let other_identity = second_identity_at(&env, canister_id, APP);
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
    subscribe_browser(&env, canister_id, anchor, alerts_key(), ALERTS_ENDPOINT);

    assert_eq!(
        try_switch_application(&env, canister_id, alerts_key(), anchor, true),
        Ok(())
    );

    assert_eq!(
        send_refusal(&env, canister_id, account_session.account_principal, 1),
        Some(NotAcceptedReason::NoChannel)
    );
    assert_eq!(
        deliver(&env, canister_id, other_identity.account_principal, 2, 201),
        vec![ALERTS_ENDPOINT]
    );
}

#[test]
fn should_leave_the_installed_web_app_as_the_only_one_notifying_a_phone() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    let mut pushed_urls = deliver(&env, phone.canister_id, phone.account_principal, 1, 201);
    pushed_urls.sort();
    assert_eq!(pushed_urls, vec![ALERTS_ENDPOINT, PWA_ENDPOINT]);

    switch_application_off(&env, &phone);

    assert_eq!(
        deliver(&env, phone.canister_id, phone.account_principal, 2, 201),
        vec![PWA_ENDPOINT]
    );
}

#[test]
fn should_not_offer_an_installed_web_app_to_link_to_an_install_that_has_it_switched_off() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    assert_eq!(
        link_status(&env, &phone),
        SameDeviceLinkStatus::OtherPathMayDeliver
    );

    switch_application_off(&env, &phone);

    assert_eq!(link_status(&env, &phone), SameDeviceLinkStatus::NoOtherPath);
}

// ---- How long it stays off ----

#[test]
fn should_keep_an_app_switched_off_when_its_permission_is_withdrawn_and_given_again(
) -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        Ok(())
    );

    revoke_consent(&env, canister_id, principal_1(), anchor, APP.into())?.expect("revoke refused");
    grant_consent(&env, canister_id, principal_1(), anchor, APP.into())?.expect("grant refused");

    assert_eq!(
        send_refusal(&env, canister_id, recipient, 1),
        Some(NotAcceptedReason::NoChannel)
    );
    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, false),
        Ok(())
    );
    assert_eq!(
        deliver(&env, canister_id, recipient, 2, 201),
        vec![ALERTS_ENDPOINT]
    );
    Ok(())
}

#[test]
fn should_forget_an_app_that_is_no_longer_allowed_when_another_is_switched_off(
) -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, anchor, recipient) = install_with_alerts(&env);
    let other_app = sign_in(
        &env,
        canister_id,
        principal_1(),
        session_request(anchor, OTHER_APP, &BrowserKey::new(2)),
    );
    grant_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("grant refused");
    let switched_off = set_notification_app_application_muted(
        &env,
        canister_id,
        safari_key(),
        SetNotificationAppApplicationMutedRequest {
            anchor_number: anchor,
            origin: OTHER_APP.to_string(),
            muted: true,
        },
    )?;
    assert_eq!(switched_off, Ok(()));
    revoke_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("revoke refused");

    assert_eq!(
        try_switch_application(&env, canister_id, safari_key(), anchor, true),
        Ok(())
    );

    grant_consent(&env, canister_id, principal_1(), anchor, OTHER_APP.into())?
        .expect("grant refused");
    assert_eq!(
        send_refusal(&env, canister_id, recipient, 1),
        Some(NotAcceptedReason::NoChannel)
    );
    send_accepted_from(
        &env,
        canister_id,
        OTHER_APP,
        other_app.account_principal,
        2,
        201,
    );
    assert_eq!(answer_outcalls(&env, 201), vec![ALERTS_ENDPOINT]);
    Ok(())
}

/// Ends the session of `phone`'s installed web app, so only ICP Alerts could still notify the
/// phone, and asserts that it doesn't.
fn assert_app_stays_off(env: &PocketIc, phone: &Phone) {
    end_the_installed_apps_session(env, phone);
    assert_eq!(
        send_refusal(env, phone.canister_id, phone.account_principal, 100),
        Some(NotAcceptedReason::NoChannel)
    );
}

#[test]
fn should_keep_an_app_switched_off_when_its_installed_web_app_is_linked_to_the_phone() {
    let env = env();
    let phone = phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);
    switch_application_off(&env, &phone);

    let phone = link(&env, phone);

    assert_app_stays_off(&env, &phone);
}

#[test]
fn should_keep_an_app_switched_off_when_its_linked_installed_web_app_subscribes() {
    let env = env();
    let phone = phone_with(&env, |_, _, _| {});
    install_alerts(&env, phone.canister_id, phone.anchor);
    let phone = link(&env, phone);
    switch_application_off(&env, &phone);

    subscribe_pwa_webpush(
        &env,
        phone.canister_id,
        phone.pwa,
        PWA_ENDPOINT,
        p256dh(9),
        &TEST_AUTH_SECRET,
    )
    .expect("subscribe rejected")
    .expect("subscribe refused");

    assert_app_stays_off(&env, &phone);
}

#[test]
fn should_switch_an_app_off_until_the_user_switches_it_on_while_its_linked_installed_web_app_delivers(
) {
    let env = env();
    let phone = linked_phone(&env);
    install_alerts(&env, phone.canister_id, phone.anchor);

    switch_application_off(&env, &phone);

    assert_eq!(
        deliver(&env, phone.canister_id, phone.account_principal, 1, 201),
        vec![PWA_ENDPOINT]
    );
    assert_app_stays_off(&env, &phone);

    assert_eq!(
        try_switch_application(&env, phone.canister_id, alerts_key(), phone.anchor, false),
        Ok(())
    );
    assert_eq!(
        deliver(&env, phone.canister_id, phone.account_principal, 2, 201),
        vec![ALERTS_ENDPOINT]
    );
}

#[test]
fn should_keep_an_app_switched_off_when_the_install_moves_to_the_entry_its_web_app_is_linked_to() {
    let env = env();
    let phone = linked_phone(&env);
    let other_entry = BrowserKey::new(OTHER_DEVICE_SEED);
    sign_in(
        &env,
        phone.canister_id,
        principal_1(),
        session_request(phone.anchor, APP, &other_entry),
    );
    let (_, app_id) = link_app(
        &env,
        phone.canister_id,
        phone.anchor,
        OTHER_DEVICE_SEED,
        ALERTS_SEED,
    );
    subscribe_browser(
        &env,
        phone.canister_id,
        phone.anchor,
        alerts_key(),
        ALERTS_ENDPOINT,
    );
    assert_eq!(
        try_switch_application(&env, phone.canister_id, alerts_key(), phone.anchor, true),
        Ok(())
    );

    link_known_app(
        &env,
        phone.canister_id,
        phone.anchor,
        1,
        ALERTS_SEED,
        Some(app_id),
    );

    assert_app_stays_off(&env, &phone);
}
