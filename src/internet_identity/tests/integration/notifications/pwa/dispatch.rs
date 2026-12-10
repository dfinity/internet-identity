//! How a dispatch pass shares out among recipients: a notification waiting on its relay
//! leaves the ones behind it to go out.

use super::*;
use canister_tests::api::internet_identity::notifications::subscribe_webpush;

/// An endpoint at a relay these tests never answer, so its probe stays on the wire.
const UNANSWERED_ENDPOINT: &str = "https://unanswered.push.example/device";
/// The origin of [`UNANSWERED_ENDPOINT`].
const UNANSWERED_RELAY: &str = "https://unanswered.push.example";
/// Rounds of [`ROUND_MILLIS`] each that span several dispatch passes.
const PASS_ROUNDS: usize = 12;

/// Sends [`APP`]'s notifications `ids` to `recipient` in one call, every one accepted.
fn send_all_accepted(
    env: &PocketIc,
    canister_id: CanisterId,
    recipient: Principal,
    ids: impl Iterator<Item = u64>,
) {
    let notifications: Vec<Notification> = ids
        .map(|id| Notification {
            id,
            recipient,
            expires_at: None,
            urgency: None,
        })
        .collect();
    let response = app_send_notification(
        env,
        canister_id,
        app_sender(),
        SendNotificationArg {
            origin: APP.to_string(),
            notifications,
            derivation_origin: None,
        },
    )
    .expect("send rejected")
    .expect("send refused");
    assert_eq!(response.not_accepted, vec![]);
}

#[test]
fn should_post_for_other_recipients_while_one_waits_on_its_relay() -> Result<(), RejectResponse> {
    let env = env();
    let (canister_id, _, first_account_session) = install_signed_in(&env, None, None);
    let second_anchor = flows::register_anchor_with_device(&env, canister_id, &device_data_2());
    let second_browser = BrowserKey::new(2);
    let second_account_session = sign_in(
        &env,
        canister_id,
        principal_2(),
        session_request(second_anchor, APP, &second_browser),
    );
    grant_consent(&env, canister_id, principal_2(), second_anchor, APP.into())?
        .expect("grant refused");
    subscribe_webpush(
        &env,
        canister_id,
        second_browser.successor().principal(),
        SetWebPushSubscriptionRequest {
            anchor_number: second_anchor,
            endpoint: UNANSWERED_ENDPOINT.to_string(),
            p256dh: p256dh(8),
            transport_key: p256dh(8),
            sealed_auth: ByteBuf::from(vec![0u8; 32]),
        },
    )?
    .expect("subscribe refused");
    // The first identity's relay is known and its sender list fetched.
    assert_eq!(
        deliver(
            &env,
            canister_id,
            first_account_session.account_principal,
            1,
            200
        ),
        vec![BROWSER_ENDPOINT.to_string()]
    );

    // The notification waiting on its relay is due first, so it is offered first.
    send_all_accepted(
        &env,
        canister_id,
        second_account_session.account_principal,
        2..=2,
    );
    env.advance_time(Duration::from_millis(1));
    send_all_accepted(
        &env,
        canister_id,
        first_account_session.account_principal,
        3..=3,
    );

    let mut pushed_urls = Vec::new();
    let mut is_unanswered_relay_asked = false;
    for _ in 0..PASS_ROUNDS {
        env.advance_time(Duration::from_millis(ROUND_MILLIS));
        env.tick();
        for request in env.get_canister_http() {
            if request.url.starts_with(UNANSWERED_RELAY) {
                is_unanswered_relay_asked = true;
                continue;
            }
            if request.http_method == CanisterHttpMethod::POST {
                pushed_urls.push(request.url.clone());
            }
            env.mock_canister_http_response(MockCanisterHttpResponse {
                subnet_id: request.subnet_id,
                request_id: request.request_id,
                response: CanisterHttpResponse::CanisterHttpReply(CanisterHttpReply {
                    status: 200,
                    headers: vec![],
                    body: vec![],
                }),
                additional_responses: vec![],
            });
        }
    }

    assert!(
        is_unanswered_relay_asked,
        "the second recipient's relay was never asked"
    );
    assert_eq!(pushed_urls, vec![BROWSER_ENDPOINT.to_string()]);

    // The waiting notification is still in the backlog: once its relay answers, it goes out.
    assert_eq!(
        answer_outcalls(&env, 201),
        vec![UNANSWERED_ENDPOINT.to_string()]
    );
    Ok(())
}
