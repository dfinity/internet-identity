//! Post a wake-up per notification deposited in a browser's inbox, each carrying a
//! sealed payload naming that one entry and signed for its relay. A pass deposits
//! before it posts, and spawns the posts rather than awaiting them. Nothing is
//! retried; every outcome is counted.

use crate::admission_queue::{Admission, PassDecision, Taken};
use crate::notifications::backlog::app::PendingNotification;
use crate::notifications::backlog::identity::{IdentityWakeUpPath, PendingIdentityNotification};
use crate::notifications::browser_inbox;
use crate::notifications::delivery_metrics::{self, Labels, Path, PlannedPush, Reason};
use crate::notifications::installed_app::{NotificationApp, NotificationAppId, NotificationAppRef};
use crate::notifications::webpush::rotation;
use crate::notifications::webpush::unanswered;
use crate::notifications::webpush::{
    clear_gone_subscription, payload, relays, vapid_key, PayloadIkm, PayloadKeyId, SubscriberKey,
};
use crate::notifications::{notifications_enabled, BROWSER_GONE_AFTER_NS};
use crate::origin::OriginSha256;
use crate::state::{self, storage_borrow, storage_borrow_mut};
use crate::storage::account::Session;
use crate::storage::anchor::{
    Browser, InboxNotification, InboxNotificationKind, ReadySubscription, WebPushSubscription,
};
use crate::storage::storable::anchor_application_config::AnchorApplicationConfig;
use crate::storage::{PwaSubscriptionHolder, Storage};
use crate::{DAY_NS, HOUR_NS, MINUTE_NS, SECOND_NS};
use base64::prelude::BASE64_URL_SAFE_NO_PAD;
use base64::Engine;
use candid::Principal;
use ic_stable_structures::Memory;
use internet_identity_interface::internet_identity::types::{
    AnchorNumber, ApplicationNumber, BrowserId, IdentityForNotification, InboxNotificationId,
    NotificationEvent, NotificationId, Timestamp, Urgency,
};
use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

pub(crate) const INTERVAL: Duration = Duration::from_secs(1);

/// Wake-ups one pass posts. Only a pass's last recipient may take it over.
pub(crate) const MAX_POSTS_PER_PASS: usize = 65;

/// Notifications one pass takes, however few wake-ups they turn into.
pub(crate) const MAX_TAKEN_PER_PASS: usize = 200;

/// Wake-ups of Internet Identity's own a pass posts before the app backlog gets the rest
/// of [`MAX_POSTS_PER_PASS`].
///
/// Half, so a flood of them can never take more than it leaves. A ceiling rather than a
/// ratio of turns: a ratio only binds while both queues are busy, and the only way this
/// one is busy is the flood the queue exists to contain, so a ratio favouring it would
/// hand an attacker most of the budget by design. Going first with a cap gives the
/// latency a ratio was wanted for while the queue is nearly empty, and the opposite
/// behaviour under load.
///
/// Measured against the pass rate rather than [`MAX_WAKEUP_OUTCALLS`]: that one is a
/// stall backstop sized at two passes' worth, so splitting it would split the backstop.
pub(crate) const MAX_IDENTITY_POSTS_PER_PASS: usize = MAX_POSTS_PER_PASS / 2;

/// Wake-up posts allowed in flight at once.
///
/// A pass spawns its posts rather than awaiting them, so without this the number in
/// flight is bounded by how long a relay takes rather than by the pass budget: at
/// [`MAX_POSTS_PER_PASS`] a second and a ~60s outcall timeout, a stalled relay would
/// put thousands of outcalls in flight.
///
/// Two passes' worth, because the budget a pass finds free is what trims it, and it
/// trims in whole passes: a budget of one pass would halve the rate the moment relays
/// hold a post past a single [`INTERVAL`], which is a large step for a small change
/// in a relay. At two the first step waits until they hold one past two intervals,
/// and takes the rate to a third rather than to a half. A healthy relay is nowhere
/// near either — 65 posts a second each lasting 200ms is 13 in flight.
const MAX_WAKEUP_OUTCALLS: usize = 2 * MAX_POSTS_PER_PASS;

/// The share of [`MAX_WAKEUP_OUTCALLS`] a relay nobody named may hold at once. A browser
/// subscribes through one of the named relays, so what is left is a population that only
/// claimed its address. Its own share means a jammed one can hold no slot a named relay
/// needs; the price is that a wake-up refused here is dropped rather than delayed.
const MAX_UNKNOWN_WAKEUP_OUTCALLS: usize = 10;

/// What is left of [`MAX_WAKEUP_OUTCALLS`] for the relays browsers actually subscribe
/// through, which is what a pass plans against.
const MAX_KNOWN_WAKEUP_OUTCALLS: usize = MAX_WAKEUP_OUTCALLS - MAX_UNKNOWN_WAKEUP_OUTCALLS;

thread_local! {
    /// The relays we name and the hosts under their domains, which are one population
    /// here: both are an operator's own address. The 90s reclaim age is above the ~60s
    /// outcall timeout, so a live call is never reclaimed early.
    static KNOWN_WAKEUP_OUTCALL_LIMIT: RefCell<crate::concurrency::ConcurrencyLimiter> =
        RefCell::new(crate::concurrency::ConcurrencyLimiter::new(
            crate::concurrency::LimiterConfig {
                max_concurrent: MAX_KNOWN_WAKEUP_OUTCALLS,
                max_age_secs: 90,
            },
        ));

    static UNKNOWN_WAKEUP_OUTCALL_LIMIT: RefCell<crate::concurrency::ConcurrencyLimiter> =
        RefCell::new(crate::concurrency::ConcurrencyLimiter::new(
            crate::concurrency::LimiterConfig {
                max_concurrent: MAX_UNKNOWN_WAKEUP_OUTCALLS,
                max_age_secs: 90,
            },
        ));
}

/// How many more wake-ups may be posted to a known relay before that budget is full. The
/// unknown share is left out: a pass plans before it knows which relays its items expand
/// to, and sizing it against a budget that carries almost nothing would trim every pass
/// to that.
fn post_capacity() -> usize {
    crate::concurrency::num_available_slots(&KNOWN_WAKEUP_OUTCALL_LIMIT)
}

/// What became of one wake-up post.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum PostOutcome {
    Sent,
    /// 404 or 410: the relay no longer holds the subscription.
    Gone,
    RateLimited,
    /// Any other answer outside 2xx and 5xx.
    RelayError,
    /// 5xx.
    RelayServerError,
    /// The outcall failed, so the relay never answered.
    Rejected,
    /// No outcall slot was free, so the wake-up never left.
    // Answered by the outcalls, which tests stub out.
    #[cfg_attr(test, allow(dead_code))]
    NoCapacity,
    /// The wake-up could not be sealed for its destination, so it never left.
    Unsealed,
    /// The registration it was planned for was replaced before it was sealed, so it never
    /// left.
    Superseded,
}

impl PostOutcome {
    /// Why the push was lost, or `Ok` where a push service took it. `None` where nothing
    /// was posted and the entry stays in the inbox, so its copy stays open for whatever
    /// wakes the browser next.
    fn loss(self) -> Option<Result<(), Reason>> {
        match self {
            PostOutcome::Sent => Some(Ok(())),
            PostOutcome::Gone => Some(Err(Reason::RelayGone)),
            PostOutcome::RateLimited => Some(Err(Reason::RelayRateLimited)),
            PostOutcome::RelayError => Some(Err(Reason::RelayRejected)),
            PostOutcome::RelayServerError => Some(Err(Reason::RelayServerError)),
            PostOutcome::Rejected => Some(Err(Reason::RelayNoAnswer)),
            PostOutcome::NoCapacity => Some(Err(Reason::NoOutcallCapacity)),
            PostOutcome::Unsealed => Some(Err(Reason::SealFailed)),
            PostOutcome::Superseded => None,
        }
    }

    pub(crate) fn of_status(status: u32) -> Self {
        match status {
            200..=299 => PostOutcome::Sent,
            404 | 410 => PostOutcome::Gone,
            429 => PostOutcome::RateLimited,
            500..=599 => PostOutcome::RelayServerError,
            _ => PostOutcome::RelayError,
        }
    }
}

/// Wake-up posts since the last upgrade, by outcome.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub(crate) struct PostOutcomes {
    pub(crate) sent: u64,
    pub(crate) gone: u64,
    pub(crate) rate_limited: u64,
    pub(crate) relay_error: u64,
    pub(crate) rejected: u64,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
struct PassSchedule {
    /// When the armed pass runs. A pass that trapped never cleared it, so one overdue
    /// by an interval counts as lost and is armed again.
    due_at_ns: Option<Timestamp>,
    last_started_ns: Option<Timestamp>,
    /// Counts every arming, so a timer armed before a re-arm runs no pass of its own.
    armed: u64,
}

thread_local! {
    static POST_OUTCOMES: Cell<PostOutcomes> = Cell::new(PostOutcomes::default());
    static PASS_SCHEDULE: Cell<PassSchedule> = Cell::new(PassSchedule::default());
}

pub(crate) fn post_outcomes() -> PostOutcomes {
    POST_OUTCOMES.with(Cell::get)
}

fn record_post_outcome(outcome: PostOutcome) {
    POST_OUTCOMES.with(|counts| {
        let mut tally = counts.get();
        let count = match outcome {
            PostOutcome::Sent => &mut tally.sent,
            PostOutcome::Gone => &mut tally.gone,
            PostOutcome::RateLimited => &mut tally.rate_limited,
            PostOutcome::RelayError | PostOutcome::RelayServerError => &mut tally.relay_error,
            PostOutcome::Rejected
            | PostOutcome::NoCapacity
            | PostOutcome::Unsealed
            | PostOutcome::Superseded => &mut tally.rejected,
        };
        *count = count.saturating_add(1);
        counts.set(tally);
    });
}

/// Which registration a wake-up was posted to, carried with the post because the entry may
/// point somewhere else by the time an answer comes back.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum DeliveryTarget {
    /// The entry's own registration.
    Browser,
    /// The app record the entry routes through, shared with every identity pointing at it.
    App(NotificationAppId),
    /// The app's own installed web app on this entry, at the frontend whose origin hashes
    /// to `frontend_origin_hash`.
    Pwa {
        application_number: ApplicationNumber,
        frontend_origin_hash: OriginSha256,
    },
}

impl DeliveryTarget {
    /// The installed web app slot a wake-up to `browser_id` of `anchor_number` was posted
    /// to, where this target is one.
    pub(crate) fn pwa_holder(
        self,
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
    ) -> Option<PwaSubscriptionHolder> {
        use DeliveryTarget::*;

        match self {
            Pwa {
                application_number,
                frontend_origin_hash,
            } => Some(PwaSubscriptionHolder {
                anchor_number,
                application_number,
                browser_id,
                frontend_origin_hash,
            }),
            Browser | App(_) => None,
        }
    }
}

/// How long past now a session on a browser entry must stay live for the entry's
/// installed web app to be woken rather than the entry itself: the push's latency and the
/// two calls its service worker signs with that session.
const PWA_SESSION_MARGIN_NS: u64 = MINUTE_NS;

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct Delivery {
    pub(crate) anchor_number: AnchorNumber,
    pub(crate) browser_id: BrowserId,
    /// Which registration the endpoint below belongs to.
    pub(crate) target: DeliveryTarget,
    /// The inbox entry this wake-up announces, named by the deposit that stored it.
    pub(crate) notification: Option<InboxNotification>,
    pub(crate) endpoint: String,
    /// The `p256dh` of the registration at `endpoint` when the pass planned this, which a
    /// refresh checks the registration still has.
    pub(crate) subscriber_key: SubscriberKey,
    /// When the registration at `endpoint` was made, which a re-subscribe at the same
    /// endpoint, for another account included, replaces: what an answer to this wake-up
    /// may be counted against.
    pub(crate) registered_at_ns: Timestamp,
    /// The sealed payload naming the entry above. `None` only where sealing failed, and
    /// such a wake-up is dropped rather than posted.
    pub(crate) body: Option<Vec<u8>>,
    /// What this destination seals with, read once when the pass planned it. A refresh
    /// replaces it before anything is sealed.
    pub(crate) sealing: rotation::SealingKeys,
    pub(crate) jwt: String,
    pub(crate) urgency: Urgency,
    /// Relay retention time, capped by the notification's remaining lifetime.
    pub(crate) ttl_seconds: u64,
}

/// Run a pass as soon as the budget allows: at once after a quiet spell, otherwise one
/// interval after the last pass started. Does nothing while a pass is already due.
pub(crate) fn schedule_pass(now_ns: Timestamp) {
    let delay = PASS_SCHEDULE.with(|schedule| {
        let current = schedule.get();
        let interval_ns = INTERVAL.as_nanos() as u64;
        if current
            .due_at_ns
            .is_some_and(|due_at_ns| now_ns <= due_at_ns.saturating_add(interval_ns))
        {
            return None;
        }
        let delay = delay_until_next_pass(current.last_started_ns, now_ns);
        let armed = current.armed.wrapping_add(1);
        schedule.set(PassSchedule {
            due_at_ns: Some(now_ns.saturating_add(delay.as_nanos() as u64)),
            armed,
            ..current
        });
        Some((delay, armed))
    });
    if let Some((delay, armed)) = delay {
        outcalls::arm(delay, armed);
    }
}

#[cfg(test)]
pub(crate) fn pass_due_at_for_testing() -> Option<Timestamp> {
    PASS_SCHEDULE.with(Cell::get).due_at_ns
}

#[cfg(test)]
pub(crate) fn reset_pass_schedule_for_testing() {
    PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));
}

fn delay_until_next_pass(last_started_ns: Option<Timestamp>, now_ns: Timestamp) -> Duration {
    let next_ns = last_started_ns.map_or(now_ns, |last| {
        last.saturating_add(INTERVAL.as_nanos() as u64)
    });
    Duration::from_nanos(next_ns.saturating_sub(now_ns))
}

/// Post this pass's wake-ups without waiting on them, then come back while work is left.
/// A timer armed before the latest arming runs nothing.
fn run_pass(armed: u64, now_ns: Timestamp) {
    let is_latest = PASS_SCHEDULE.with(|schedule| {
        let is_latest = schedule.get().armed == armed;
        if is_latest {
            schedule.set(PassSchedule {
                due_at_ns: None,
                last_started_ns: Some(now_ns),
                armed,
            });
        }
        is_latest
    });
    if !is_latest {
        return;
    }
    // Internet Identity's own wake-ups go first, capped at half the pass, and the app
    // backlog plans against whatever is left of the budget.
    let identity = plan_identity_pass(MAX_IDENTITY_POSTS_PER_PASS, now_ns);
    let app = plan_pass(MAX_POSTS_PER_PASS.saturating_sub(identity.len()), now_ns);
    let deliveries: Vec<Delivery> = identity.into_iter().chain(app).collect();
    if !deliveries.is_empty() {
        post_pass(deliveries, now_ns);
    }
    let work_left =
        state::notification_backlog_mut(now_ns, |backlog| backlog.stats(now_ns).stored_total > 0)
            || state::identity_backlog_mut(now_ns, |backlog| {
                backlog.stats(now_ns).stored_total > 0
            });
    if work_left {
        schedule_pass(now_ns);
    }
}

/// Seals this pass's wake-ups against randomness of its own, then posts them.
///
/// The draw happens here and nowhere else: a pass with nothing to send asks for nothing,
/// and one that does gets bytes no other pass has had, which is what keeps two passes
/// from sealing under the same salt when their indices both start at zero.
#[cfg(not(test))]
fn post_pass(deliveries: Vec<Delivery>, now_ns: Timestamp) {
    ic_cdk::spawn(async move {
        match crate::notifications::webpush::seed_pool::raw_rand().await {
            Ok(pass_bytes) => seal_and_post(deliveries, &pass_bytes, now_ns),
            // The entries are deposited either way, so what could not be posted is
            // announced by the next wake-up these browsers get rather than lost.
            Err(err) => ic_cdk::println!(
                "A pass could not draw its randomness, so nothing was posted: {err}"
            ),
        }
    });
}

/// As above, for tests, which have no executor to spawn onto and no management canister
/// to draw from. Fixed bytes stand in for the draw, and nothing else differs.
#[cfg(test)]
fn post_pass(deliveries: Vec<Delivery>, now_ns: Timestamp) {
    seal_and_post(deliveries, &[0u8; 32], now_ns);
}

/// A wake-up carries the entry it announces, so one that could not be sealed is one the
/// service worker can do nothing with: it is not posted, and its entry is taken out of
/// the inbox rather than left to block what arrives next.
fn seal_and_post(mut deliveries: Vec<Delivery>, pass_bytes: &[u8; 32], now_ns: Timestamp) {
    let superseded_indices = seal_pass(&mut deliveries, pass_bytes, now_ns);
    for (index, delivery) in deliveries.into_iter().enumerate() {
        if superseded_indices.contains(&index) {
            settle(&delivery, PostOutcome::Superseded, now_ns);
            continue;
        }
        if delivery.body.is_none() {
            settle(&delivery, PostOutcome::Unsealed, now_ns);
            continue;
        }
        outcalls::spawn_post(delivery);
    }
}

/// The pass both backlogs run: offer one item at a time, expand it into the posts its
/// entries name, and stop at the budget or once [`MAX_TAKEN_PER_PASS`] items were
/// examined, so items that wake nothing cannot run on.
///
/// The budget counts posts rather than the items they came from. The item that reaches
/// it ends the pass as it is taken, so the next pass starts at the item after it, and
/// it may expand past the budget. The real gate on over-committing is the permit a post
/// has to acquire before it leaves, which settles what it cannot get as rejected.
///
/// An item waiting on the check of a relay it reaches is skipped: it stays where it is
/// in its queue and the pass goes on to the items behind it. An item waiting on Internet
/// Identity's push key ends the pass, since every other item waits on that key too.
///
/// `run_pass` runs the backlog's [`crate::admission_queue::AdmissionQueue::take_pass`]
/// with the decision it is given, and `fan_out` plans one item into the deliveries it is
/// given.
fn plan_from_backlog<Sender, Item>(
    max_posts: usize,
    run_pass: impl FnOnce(&mut dyn FnMut(&Taken<Sender, Item>) -> PassDecision),
    mut fan_out: impl FnMut(&Taken<Sender, Item>, &mut Vec<Delivery>) -> FanOutOutcome,
) -> Vec<Delivery> {
    if !notifications_enabled() {
        return Vec::new();
    }
    // Planning past the outcall budget would queue entries for browsers whose wake-up is
    // then refused a slot, so the pass takes on no more than it can post.
    let budget = max_posts.min(post_capacity());
    if budget == 0 {
        return Vec::new();
    }

    let mut deliveries = Vec::new();
    run_pass(&mut |taken| {
        use FanOutOutcome::*;

        // An item that woke nobody is still spent: only something on its way is reason
        // to leave one where it is.
        match fan_out(taken, &mut deliveries) {
            Planned if deliveries.len() >= budget => PassDecision::TakeAndStop,
            Planned => PassDecision::Take,
            WaitingForRelay => PassDecision::Skip,
            WaitingForKey => PassDecision::Stop,
        }
    });
    deliveries
}

pub(crate) fn plan_identity_pass(max_posts: usize, now_ns: Timestamp) -> Vec<Delivery> {
    plan_from_backlog(
        max_posts,
        |decide| {
            state::identity_backlog_mut(now_ns, |backlog| {
                backlog.take_pass(MAX_TAKEN_PER_PASS, now_ns, decide)
            })
        },
        |taken, deliveries| fan_out_to_destinations(&taken.entry.item, now_ns, deliveries),
    )
}

/// The kind of inbox entry `pending` deposits, and the installed web app route it wakes
/// through where `pending.path` names one rather than each entry's own route.
fn resolve_identity_wake_up<M: Memory + Clone>(
    storage: &Storage<M>,
    pending: &PendingIdentityNotification,
) -> (InboxNotificationKind, Option<PwaRoute<'static>>) {
    use IdentityWakeUpPath::*;

    match pending.path {
        Routed => (
            InboxNotificationKind::Identity {
                event: pending.event.clone(),
            },
            None,
        ),
        InstalledApp {
            application_number,
            frontend_origin_hash,
            account_principal,
        } => {
            let pwa_route = PwaRoute::read(
                storage,
                pending.anchor_number,
                application_number,
                frontend_origin_hash,
                account_principal,
            );
            (
                InboxNotificationKind::InstalledAppProbe { account_principal },
                Some(pwa_route),
            )
        }
    }
}

/// Where `browser` is woken for an identity notification: through the installed web app
/// `pwa_route` describes where one is given, and otherwise at the address
/// [`wake_up_address`] gives.
fn find_identity_wake_up_address<M: Memory + Clone>(
    storage: &Storage<M>,
    browser: &Browser,
    pwa_route: Option<&PwaRoute>,
    now_ns: Timestamp,
) -> Option<(ReadySubscription, String, DeliveryTarget)> {
    match pwa_route {
        None => {
            let app = routed_app(storage, browser);
            let (subscription, relay_origin, target) =
                wake_up_address(browser, app.as_ref(), now_ns)?;
            Some((subscription.clone(), relay_origin, target))
        }
        Some(route) => find_pwa_wake_up_address(browser, route, now_ns),
    }
}

/// One wake-up per entry the item names, at the address its kind reaches that entry by.
/// An absent destination is every entry of the identity.
/// Answers whether this notification was planned or is still waiting on something that
/// is coming, which leaves it in the backlog rather than spending it.
fn fan_out_to_destinations(
    pending: &PendingIdentityNotification,
    now_ns: Timestamp,
    deliveries: &mut Vec<Delivery>,
) -> FanOutOutcome {
    // Every push names the key its subscription was made with, so without ours there is
    // nothing to post. Asked for once; the next pass finds it.
    if vapid_key::public_key().is_none() {
        vapid_key::ensure_public_key();
        return FanOutOutcome::WaitingForKey;
    }
    let labels = Labels::identity(&pending.urgency);
    storage_borrow_mut(|storage| {
        let Ok(mut anchor) = storage.read(pending.anchor_number) else {
            delivery_metrics::count_lost(Reason::StorageError, &labels);
            return FanOutOutcome::Planned;
        };
        let destinations: Vec<BrowserId> = match &pending.destination {
            Some(named) => named.clone(),
            None => anchor.browsers().iter().map(|browser| browser.id).collect(),
        };
        let expires_at_ns = now_ns.saturating_add(IDENTITY_NOTIFICATION_TTL_NS);
        let (kind, pwa_route) = resolve_identity_wake_up(storage, pending);
        let queued_entry = InboxNotification {
            // Named by `deposit`, which is what draws from the inbox's own run of ids.
            inbox_notification_id: 0,
            // Ours, so the worker signs to us for it rather than fetching it from an app.
            sender: crate::storage::canister_id(),
            notification_id: pending.notification_id,
            expires_at_ns,
            kind,
        };
        let mut planned = Vec::new();
        for browser_id in destinations {
            let Some(browser) = anchor
                .browsers()
                .iter()
                .find(|browser| browser.id == browser_id)
            else {
                continue;
            };
            let Some((subscription, relay_origin, target)) =
                find_identity_wake_up_address(storage, browser, pwa_route.as_ref(), now_ns)
            else {
                continue;
            };
            planned.push((
                relay_origin,
                browser_id,
                queued_entry.clone(),
                Delivery {
                    anchor_number: pending.anchor_number,
                    browser_id,
                    target,
                    notification: None,
                    endpoint: subscription.endpoint.as_str().to_string(),
                    subscriber_key: subscription.subscriber_key.clone(),
                    registered_at_ns: subscription.created_at_ns,
                    body: None,
                    sealing: rotation::SealingKeys::from(&subscription),
                    // Filled in below, once every relay this reaches has one.
                    jwt: String::new(),
                    urgency: pending.urgency.clone(),
                    ttl_seconds: IDENTITY_NOTIFICATION_TTL_NS / SECOND_NS,
                },
            ));
        }

        if planned.is_empty() {
            delivery_metrics::count_lost(Reason::NoDevice, &labels);
            return FanOutOutcome::Planned;
        }
        // All or none, and before anything is deposited: an entry left in the backlog for
        // one browser and deposited for another would be shown twice.
        let relay_origins: Vec<String> = planned.iter().map(|one| one.0.clone()).collect();
        let Some(jwts) = relays::live_tokens_for(&relay_origins, now_ns) else {
            return FanOutOutcome::WaitingForRelay;
        };

        let mut to_post = Vec::new();
        let mut deposits = Deposits::default();
        for ((_, browser_id, entry, mut delivery), jwt) in planned.into_iter().zip(jwts) {
            let path = Path::of(delivery.target, &delivery.endpoint);
            // Nothing answers at this browser's relay, so it is left out of the fan-out
            // rather than deposited for: it cannot be woken, and the entry it would sit
            // behind would never be shown.
            let Some(jwt) = jwt else {
                deposits.count_unreachable(path, browser_id);
                continue;
            };
            delivery.jwt = jwt;
            let Some((queue, next_id)) = anchor.inbox_and_next_id_for_browser_mut(browser_id)
            else {
                continue;
            };
            let (deposited_entry, overflowed_entry) =
                browser_inbox::deposit(queue, next_id, entry, now_ns);
            deposits.count_deposit(path, browser_id, overflowed_entry);
            // The body is sealed once the pass is planned, because what it is sealed with
            // may be refreshed first and the salt comes from the pass rather than the entry.
            delivery.notification = Some(deposited_entry);
            to_post.push(delivery);
        }
        // Posted only once the deposits are persisted, as the app half does: a wake-up
        // names an entry, and one naming an entry a failed write never stored is one the
        // service worker can ask nothing for.
        match storage.write(anchor) {
            Ok(()) => {
                deposits.count(pending.anchor_number, &queued_entry, None, labels, now_ns);
                deliveries.extend(to_post)
            }
            Err(err) => {
                delivery_metrics::count_lost(Reason::StorageError, &labels);
                ic_cdk::println!("Failed to queue what Internet Identity has to say: {err}")
            }
        }
        FanOutOutcome::Planned
    })
}

/// Take notifications in backlog order and queue each for its recipient's browsers,
/// returning the wake-ups to post. Offered one at a time, so a pass stops at its budget,
/// and never more than [`MAX_TAKEN_PER_PASS`], so ones that wake nothing cannot run on.
pub(crate) fn plan_pass(max_posts: usize, now_ns: Timestamp) -> Vec<Delivery> {
    plan_from_backlog(
        max_posts,
        |decide| {
            state::notification_backlog_mut(now_ns, |backlog| {
                backlog.take_pass(MAX_TAKEN_PER_PASS, now_ns, decide)
            })
        },
        |taken, deliveries| fan_out_to_browsers(taken, now_ns, deliveries),
    )
}

/// Queue the notification for every browser that can be woken, preparing a wake-up
/// for each entry that needs one. A full queue's replaced entry already has one. The
/// queues live on the anchor, so one write covers every browser.
///
/// Queued anywhere, the app has notified the identity, which is what its list of apps
/// shows as last notified: from here on only that browser decides whether it is shown.
/// Answers whether this notification was planned or is still waiting on something that
/// is coming, which leaves it in the backlog rather than spending it.
fn fan_out_to_browsers(
    taken: &Taken<OriginSha256, PendingNotification>,
    now_ns: Timestamp,
    out: &mut Vec<Delivery>,
) -> FanOutOutcome {
    // Every push names the key its subscription was made with, so without ours there is
    // nothing to post. Asked for once; the next pass finds it.
    if vapid_key::public_key().is_none() {
        vapid_key::ensure_public_key();
        return FanOutOutcome::WaitingForKey;
    }
    let pending = &taken.entry.item;
    let queued_entry = InboxNotification {
        // Named by `deposit`, once per browser this is deposited for.
        inbox_notification_id: 0,
        sender: pending.sender,
        notification_id: pending.notification_id,
        expires_at_ns: app_expiry_ns(pending.expires_at_ns, taken.entry.received_at_ns),
        kind: InboxNotificationKind::App {
            account_principal: pending.recipient,
        },
    };
    let ttl_seconds = queued_entry.expires_at_ns.saturating_sub(now_ns) / SECOND_NS;
    let labels = Labels::app_number(pending.application_number, &pending.urgency);
    storage_borrow_mut(|storage| {
        let Ok(mut anchor) = storage.read(pending.anchor_number) else {
            delivery_metrics::count_lost(Reason::StorageError, &labels);
            return FanOutOutcome::Planned;
        };
        let apps: Vec<Option<NotificationApp>> = anchor
            .browsers()
            .iter()
            .map(|browser| routed_app(storage, browser))
            .collect();
        let pwa_route = PwaRoute::read(
            storage,
            pending.anchor_number,
            pending.application_number,
            pending.frontend_origin_hash,
            pending.recipient,
        );
        // The sealing keys travel with each wake-up: the deposit that names its entry
        // happens below, after this borrow of the browsers has ended.
        let browsers = anchor.browsers();
        let woken: Vec<(String, Delivery)> = browsers
            .iter()
            .zip(apps.iter())
            .filter_map(|(browser, app)| {
                let (subscription, relay_origin, target) =
                    app_wake_up_address(browsers, browser, app.as_ref(), &pwa_route, now_ns)?;
                Some((
                    relay_origin,
                    Delivery {
                        anchor_number: pending.anchor_number,
                        browser_id: browser.id,
                        target,
                        // Filled in below, where the deposit names the entry for this browser.
                        notification: None,
                        endpoint: subscription.endpoint.as_str().to_string(),
                        subscriber_key: subscription.subscriber_key.clone(),
                        registered_at_ns: subscription.created_at_ns,
                        body: None,
                        sealing: rotation::SealingKeys::from(&subscription),
                        // Filled in below, once every relay this reaches has one.
                        jwt: String::new(),
                        urgency: pending.urgency.clone(),
                        ttl_seconds,
                    },
                ))
            })
            .collect();
        if woken.is_empty() {
            delivery_metrics::count_lost(Reason::NoDevice, &labels);
            return FanOutOutcome::Planned;
        }
        // All or none, and before anything is deposited: an entry left in the backlog for
        // one browser and deposited for another would be shown twice.
        let relay_origins: Vec<String> = woken.iter().map(|one| one.0.clone()).collect();
        let Some(jwts) = relays::live_tokens_for(&relay_origins, now_ns) else {
            return FanOutOutcome::WaitingForRelay;
        };
        let mut to_post = Vec::new();
        let mut deposits = Deposits::default();
        let mut queued_anywhere = false;
        for ((_, mut delivery), jwt) in woken.into_iter().zip(jwts) {
            let path = Path::of(delivery.target, &delivery.endpoint);
            // Nothing answers at this browser's relay; see the identity fan-out.
            let Some(jwt) = jwt else {
                deposits.count_unreachable(path, delivery.browser_id);
                continue;
            };
            delivery.jwt = jwt;
            let Some((queue, next_id)) =
                anchor.inbox_and_next_id_for_browser_mut(delivery.browser_id)
            else {
                continue;
            };
            queued_anywhere = true;
            let (deposited_entry, overflowed_entry) =
                browser_inbox::deposit(queue, next_id, queued_entry.clone(), now_ns);
            deposits.count_deposit(path, delivery.browser_id, overflowed_entry);
            delivery.notification = Some(deposited_entry);
            to_post.push(delivery);
        }
        match storage.write(anchor) {
            Ok(()) => {
                deposits.count(
                    pending.anchor_number,
                    &queued_entry,
                    Some(pending.application_number),
                    labels,
                    now_ns,
                );
                out.extend(to_post);
                if queued_anywhere {
                    storage.record_notified(
                        pending.anchor_number,
                        pending.application_number,
                        now_ns,
                    );
                }
            }
            Err(err) => {
                delivery_metrics::count_lost(Reason::StorageError, &labels);
                ic_cdk::println!("Failed to queue a notification for its browsers: {err}")
            }
        }
        FanOutOutcome::Planned
    })
}

/// What became of one notification a pass offered to its fan-out.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum FanOutOutcome {
    /// Spent: deposited and planned for, or lost and counted as such.
    Planned,
    /// Internet Identity's push key is being fetched, which every wake-up waits on.
    WaitingForKey,
    /// A token for one of the relays it reaches is on its way.
    WaitingForRelay,
}

/// What one fan-out deposited, counted once the write that stores it has gone through.
#[derive(Default)]
struct Deposits {
    pushes: Vec<PlannedPush>,
    /// The entries pushed out of a full inbox, by the browser whose inbox it is.
    overflowed_entries: Vec<(BrowserId, InboxNotification)>,
}

impl Deposits {
    fn count_unreachable(&mut self, path: Path, browser_id: BrowserId) {
        self.pushes.push(PlannedPush {
            path,
            browser_id,
            is_deposited: false,
        });
    }

    fn count_deposit(
        &mut self,
        path: Path,
        browser_id: BrowserId,
        overflowed_entry: Option<InboxNotification>,
    ) {
        self.pushes.push(PlannedPush {
            path,
            browser_id,
            is_deposited: true,
        });
        self.overflowed_entries
            .extend(overflowed_entry.map(|entry| (browser_id, entry)));
    }

    fn count(
        self,
        anchor_number: AnchorNumber,
        entry: &InboxNotification,
        application_number: Option<ApplicationNumber>,
        labels: Labels,
        now_ns: Timestamp,
    ) {
        for (browser_id, overflowed_entry) in &self.overflowed_entries {
            delivery_metrics::count_removed_entries(
                anchor_number,
                *browser_id,
                [overflowed_entry],
                Reason::InboxFull,
            );
        }
        delivery_metrics::track_fan_out(
            anchor_number,
            entry,
            application_number,
            labels,
            self.pushes,
            now_ns,
        );
    }
}

/// How long an app's notification is worth showing where the app named no deadline of
/// its own.
const DEFAULT_APP_NOTIFICATION_TTL_NS: u64 = HOUR_NS;

/// The longest an app may ask for. Its deadline holds an inbox entry and a relay's
/// storage, both of which are somebody else's room to take.
const MAX_APP_NOTIFICATION_TTL_NS: u64 = DAY_NS;

/// The deadline an app named, within what Internet Identity keeps one for. It says how
/// long the notification is worth showing, which is how long its inbox entry stands and
/// how long a relay may store the wake-up carrying it. How long the notification has to
/// be posted at all is the backlog's own window, and a shorter one.
///
/// Counted from when the app sent it, so waiting in the backlog spends the window
/// rather than extending it.
fn app_expiry_ns(chosen_ns: Option<Timestamp>, sent_at_ns: Timestamp) -> Timestamp {
    chosen_ns
        .unwrap_or_else(|| sent_at_ns.saturating_add(DEFAULT_APP_NOTIFICATION_TTL_NS))
        .min(sent_at_ns.saturating_add(MAX_APP_NOTIFICATION_TTL_NS))
}

/// It says something just happened, so one reaching a device a day later says nothing true.
const IDENTITY_NOTIFICATION_TTL_NS: u64 = HOUR_NS;

/// Submits one of Internet Identity's own wake-ups for one entry. Silent where the entry
/// cannot be woken or the identity's own share of the backlog is full.
///
/// What the entry is given to show is written when the pass expands this, as it is for
/// an app's notifications. A probe's own record of having been asked is written here,
/// because that is what the caller is answered with.
pub(crate) fn notify_identity(
    anchor_number: AnchorNumber,
    browser_id: BrowserId,
    event: NotificationEvent,
    now_ns: Timestamp,
) -> Option<NotificationId> {
    if !notifications_enabled() {
        return None;
    }
    storage_borrow_mut(|storage| {
        let anchor = storage.read(anchor_number).ok()?;
        let browser = anchor
            .browsers()
            .iter()
            .find(|browser| browser.id == browser_id)?
            .clone();
        // Read for the refusal alone: an entry with no address has nothing to be told, so
        // nothing is queued for it. The address the post uses is resolved again when the
        // pass expands this.
        let app = routed_app(storage, &browser);
        wake_up_address(&browser, app.as_ref(), now_ns)?;

        // Asked before the event is handed over, which is the whole point of reading it
        // off the event rather than off a second argument.
        let proves_the_app_is_reachable = proves_the_app_is_reachable(&event);
        let notification_id = storage.allocate_identity_notification_id();
        if !submit_identity_wake_up(
            PendingIdentityNotification {
                anchor_number,
                destination: Some(vec![browser_id]),
                notification_id,
                event,
                path: IdentityWakeUpPath::Routed,
                urgency: Urgency::Normal,
                expires_at_ns: Some(now_ns.saturating_add(IDENTITY_NOTIFICATION_TTL_NS)),
            },
            now_ns,
        ) {
            return None;
        }

        // The ask goes on the record the answer lands on, now rather than when the pass
        // posts it: a second ask inside the window is handed this one back instead of
        // sending another to the same address.
        if proves_the_app_is_reachable {
            storage.set_notification_app_probe(app?.id, notification_id, now_ns);
        }
        Some(notification_id)
    })
}

/// Submits Internet Identity's own notification for `browser_id` of `anchor_number`,
/// through `path`, to check that the device behind that address receives it. Answers
/// whether it was admitted; nothing is submitted where the address cannot be woken now.
///
/// Unlike [`notify_identity`], this records nothing on a Home Screen app's record:
/// removing the notification resets the subscription's unanswered pushes, which is the
/// answer.
pub(crate) fn probe_path(
    anchor_number: AnchorNumber,
    browser_id: BrowserId,
    identity: IdentityForNotification,
    path: IdentityWakeUpPath,
    now_ns: Timestamp,
) -> bool {
    if !notifications_enabled() {
        return false;
    }
    let notification_id = storage_borrow_mut(|storage| storage.allocate_identity_notification_id());
    submit_identity_wake_up(
        PendingIdentityNotification {
            anchor_number,
            destination: Some(vec![browser_id]),
            notification_id,
            event: NotificationEvent::NotificationsOn(identity),
            path,
            urgency: Urgency::Normal,
            expires_at_ns: Some(now_ns.saturating_add(IDENTITY_NOTIFICATION_TTL_NS)),
        },
        now_ns,
    )
}

/// The subscription `browser` is woken at right now, the way [`wake_up_address`] finds
/// it, and which registration it is.
pub(crate) fn routed_subscription<M: Memory + Clone>(
    storage: &Storage<M>,
    browser: &Browser,
    now_ns: Timestamp,
) -> Option<(ReadySubscription, DeliveryTarget)> {
    let app = routed_app(storage, browser);
    let (subscription, _, target) = wake_up_address(browser, app.as_ref(), now_ns)?;
    Some((subscription.clone(), target))
}

/// An installed web app subscription [`installed_app_subscriptions`] finds.
pub(crate) struct InstalledAppSubscription {
    /// The hash of the origin of the frontend it was subscribed from.
    pub(crate) frontend_origin_hash: OriginSha256,
    /// The principal of the account it delivers for.
    pub(crate) account_principal: Principal,
    pub(crate) state: PathState,
}

/// Whether a subscription on one of a device's notification paths is woken or its app
/// disabled it.
pub(crate) enum PathState {
    /// It can be woken right now at this subscription.
    Wakes(ReadySubscription),
    /// Its app disabled it, so nothing is sent to it. It holds the subscription it could
    /// be woken at, or `None` where it holds none that can be woken: its app disabled it
    /// before it subscribed, or while its subscription awaited its set.
    Disabled(Option<ReadySubscription>),
}

/// The subscriptions `browser`'s installed web apps of the app numbered
/// `application_number`, one per frontend, can be woken at right now, and the ones the
/// app disabled, whether or not they hold a subscription that can be woken. Leaves out
/// each one that is not disabled and whose account has no session on `browser` live past
/// [`PWA_SESSION_MARGIN_NS`].
pub(crate) fn installed_app_subscriptions<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    browser: &Browser,
    now_ns: Timestamp,
) -> Vec<InstalledAppSubscription> {
    use InstalledAppDelivery::*;

    let Some(config) = storage.anchor_application_config(anchor_number, application_number) else {
        return Vec::new();
    };

    let mut sessions_by_account: BTreeMap<Principal, Vec<Session>> = BTreeMap::new();
    let mut installed_app_subscriptions = Vec::new();

    for (frontend_origin_hash, held_subscription) in
        config.pwa_webpush_subscriptions_of_browser(browser.id)
    {
        let account_principal = held_subscription.account_principal;
        let sessions = sessions_by_account
            .entry(account_principal)
            .or_insert_with(|| {
                read_account_sessions(
                    storage,
                    anchor_number,
                    application_number,
                    account_principal,
                )
            });
        let route = PwaRoute::new(
            anchor_number,
            &config,
            sessions,
            application_number,
            frontend_origin_hash,
            account_principal,
        );
        let state = match find_installed_app_delivery(browser, &route, now_ns) {
            Some(Wakes { subscription, .. }) => PathState::Wakes(subscription),
            Some(Disabled { subscription }) => PathState::Disabled(subscription),
            None => continue,
        };
        installed_app_subscriptions.push(InstalledAppSubscription {
            frontend_origin_hash,
            account_principal,
            state,
        });
    }

    installed_app_subscriptions
}

/// Puts one of Internet Identity's own wake-ups in the backlog, answering whether it was
/// admitted. Identities take turns there, and each has a quota per kind, which is what
/// stops one of them taking the outcall budget from the rest.
fn submit_identity_wake_up(pending: PendingIdentityNotification, now_ns: Timestamp) -> bool {
    let anchor_number = pending.anchor_number;
    let labels = Labels::identity(&pending.urgency);
    let admitted = state::identity_backlog_mut(now_ns, |backlog| {
        backlog.admit(anchor_number, vec![pending], now_ns)
    });
    for answer in &admitted {
        match answer.admission {
            Admission::Accepted => {
                delivery_metrics::count_received(&labels);
                delivery_metrics::count_accepted(&labels);
            }
            Admission::Folded => delivery_metrics::count_folded(&labels),
            Admission::Dropped => {
                delivery_metrics::count_received(&labels);
                delivery_metrics::count_accepted(&labels);
                delivery_metrics::count_lost(Reason::ExpiredOnArrival, &labels);
            }
            // Nobody is told to send it again, so it is lost here.
            Admission::Full { .. } => {
                delivery_metrics::count_received(&labels);
                delivery_metrics::count_lost(Reason::BacklogFull, &labels);
            }
        }
    }
    let accepted = admitted
        .iter()
        .any(|answer| matches!(answer.admission, Admission::Accepted | Admission::Folded));
    if accepted {
        schedule_pass(now_ns);
    }
    accepted
}

/// Whether delivering this is also how a Home Screen app proves it is still installed.
/// The ask is recorded on the app's record so a second one inside the window is handed
/// the first one back.
///
/// Answered per variant rather than passed alongside: a caller that could say otherwise
/// could say it wrongly.
fn proves_the_app_is_reachable(event: &NotificationEvent) -> bool {
    match event {
        // Switching delivery on is what it proves, so arriving is the proof.
        NotificationEvent::NotificationsOn(_) => true,
    }
}

/// A browser that registered an address of its own is woken at it. Otherwise the app it
/// points at is, as long as this identity has it enabled. A browser the identity is
/// signed out of is woken at neither.
fn wake_up_address<'a>(
    browser: &'a Browser,
    app: Option<&'a NotificationApp>,
    now_ns: Timestamp,
) -> Option<(&'a ReadySubscription, String, DeliveryTarget)> {
    if browser.session_count == 0 {
        return None;
    }
    // An install that has not completed has no app to reach and no flag to read.
    match browser.notification_app {
        Some(NotificationAppRef::Pending { .. }) => return None,
        Some(NotificationAppRef::Linked { enabled: false, .. }) => return None,
        Some(NotificationAppRef::Linked { .. }) | None => {}
    }
    // Only the ready half on either side: a registration still waiting on the subscribe
    // that spends its transport key has no address to post to.
    let (subscription, target) = match browser
        .webpush_subscription
        .as_ref()
        .and_then(WebPushSubscription::ready)
    {
        Some(own) => (own, DeliveryTarget::Browser),
        None => {
            let app = app?;
            (
                app.webpush_subscription
                    .as_ref()
                    .and_then(WebPushSubscription::ready)?,
                DeliveryTarget::App(app.id),
            )
        }
    };
    let (subscription, jwt) = authorized_wake_up(browser, subscription, now_ns)?;
    Some((subscription, jwt, target))
}

/// What decides whether an app's notification wakes an entry's installed web app: the
/// identity's config for the app, which holds the subscriptions, the frontend the
/// notification is for, and the sessions of the recipient account there. Also names what
/// the identity can have switched off on an ICP Alerts install: itself and the app.
///
/// Owns what [`PwaRoute::read`] loads, and borrows what [`PwaRoute::new`] is handed by a
/// caller that already loaded it.
pub(crate) struct PwaRoute<'a> {
    anchor_number: AnchorNumber,
    config: Option<Cow<'a, AnchorApplicationConfig>>,
    sessions: Cow<'a, [Session]>,
    application_number: ApplicationNumber,
    frontend_origin_hash: OriginSha256,
    account_principal: Principal,
}

impl PwaRoute<'static> {
    /// What `anchor_number` holds for the account `account_principal` names at
    /// `application_number`, for its frontend whose origin hashes to
    /// `frontend_origin_hash`. No sessions where it names no account of the identity.
    pub(crate) fn read<M: Memory + Clone>(
        storage: &Storage<M>,
        anchor_number: AnchorNumber,
        application_number: ApplicationNumber,
        frontend_origin_hash: OriginSha256,
        account_principal: Principal,
    ) -> Self {
        let sessions = read_account_sessions(
            storage,
            anchor_number,
            application_number,
            account_principal,
        );
        let config = storage
            .anchor_application_config(anchor_number, application_number)
            .map(Cow::Owned);
        Self {
            anchor_number,
            config,
            sessions: Cow::Owned(sessions),
            application_number,
            frontend_origin_hash,
            account_principal,
        }
    }
}

impl<'a> PwaRoute<'a> {
    /// The route for the account `account_principal` names of the identity `anchor_number`
    /// at `application_number`, for its frontend whose origin hashes to
    /// `frontend_origin_hash`, from the identity's `config` for the app and the account's
    /// `sessions` there, as the caller loaded them.
    pub(crate) fn new(
        anchor_number: AnchorNumber,
        config: &'a AnchorApplicationConfig,
        sessions: &'a [Session],
        application_number: ApplicationNumber,
        frontend_origin_hash: OriginSha256,
        account_principal: Principal,
    ) -> Self {
        Self {
            anchor_number,
            config: Some(Cow::Borrowed(config)),
            sessions: Cow::Borrowed(sessions),
            application_number,
            frontend_origin_hash,
            account_principal,
        }
    }
}

/// The sessions on any browser entry of the account `account_principal` names at
/// `application_number`. None where it names no account of the identity `anchor_number`.
pub(crate) fn read_account_sessions<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    account_principal: Principal,
) -> Vec<Session> {
    storage
        .lookup_account_with_principal(account_principal)
        .filter(|account| account.anchor_number == anchor_number)
        .map(|account| {
            storage.read_account_sessions(anchor_number, application_number, account.account_number)
        })
        .unwrap_or_default()
}

/// Whether `browser`, one of the identity's `browsers`, could be woken right now for the
/// app notification `route` describes.
pub(crate) fn can_wake_for_app<M: Memory + Clone>(
    storage: &Storage<M>,
    browsers: &[Browser],
    browser: &Browser,
    route: &PwaRoute,
    now_ns: Timestamp,
) -> bool {
    let app = routed_app(storage, browser);
    app_wake_up_address(browsers, browser, app.as_ref(), route, now_ns).is_some()
}

/// Where `browser`, one of the identity's `browsers`, is woken for the app notification
/// `route` describes. Nowhere where an installed web app of the notification's frontend,
/// on an entry linked to `browser` as sharing its device, delivers it or was disabled by
/// its app: the device is notified once, through that one, or not at all, whatever
/// `browser` registered of its own. Otherwise its own installed web app of that frontend,
/// where that can deliver it, nowhere where the app disabled that one, and else the
/// address [`wake_up_address`] gives: never an installed web app of another frontend,
/// whose links open another app, and nowhere where that address is an ICP Alerts install the
/// identity switched the app off on.
fn app_wake_up_address(
    browsers: &[Browser],
    browser: &Browser,
    app: Option<&NotificationApp>,
    route: &PwaRoute,
    now_ns: Timestamp,
) -> Option<(ReadySubscription, String, DeliveryTarget)> {
    use InstalledAppDelivery::*;

    let is_handled_on_same_device = browsers.iter().any(|other_browser| {
        other_browser.id != browser.id
            && other_browser.same_device_browser_id == Some(browser.id)
            && find_installed_app_delivery(other_browser, route, now_ns).is_some()
    });
    if is_handled_on_same_device {
        return None;
    }
    match find_installed_app_delivery(browser, route, now_ns) {
        Some(Wakes {
            subscription,
            relay_origin,
            target,
        }) => return Some((subscription, relay_origin, target)),
        Some(Disabled { .. }) => return None,
        None => {}
    }
    let (subscription, relay_origin, target) = wake_up_address(browser, app, now_ns)?;
    if is_muted_at(target, app, route.anchor_number, route.application_number) {
        return None;
    }
    Some((subscription.clone(), relay_origin, target))
}

/// Whether a notification of the app numbered `application_number` for `anchor_number` would
/// go to `target`, and that is the ICP Alerts install `app` with the app switched off there.
fn is_muted_at(
    target: DeliveryTarget,
    app: Option<&NotificationApp>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
) -> bool {
    use DeliveryTarget::*;

    match target {
        App(_) => {
            app.is_some_and(|app| app.is_application_muted(anchor_number, application_number))
        }
        Browser | Pwa { .. } => false,
    }
}

/// What an entry's installed web app of a route's frontend does with the notifications
/// for that route, where [`find_installed_app_delivery`] finds one.
enum InstalledAppDelivery {
    /// It is woken at `subscription`, through the relay at `relay_origin`.
    Wakes {
        subscription: ReadySubscription,
        relay_origin: String,
        target: DeliveryTarget,
    },
    /// Its app disabled it: nothing is sent to it, and the device it is on is not notified
    /// another way. `subscription` is where it could be woken, `None` where it holds no
    /// subscription that can be woken: its app disabled it before it subscribed, or while
    /// its subscription awaited its set.
    Disabled {
        subscription: Option<ReadySubscription>,
    },
}

/// The entry's installed web app of the route's frontend, where its slot is held for the
/// recipient account, and whether it is woken or its app disabled it. A disabled one is
/// found whatever its sessions and whether or not it holds a subscription that can be
/// woken; one that is woken needs a ready subscription and a session of that account on
/// this entry that stays live past [`PWA_SESSION_MARGIN_NS`].
fn find_installed_app_delivery(
    browser: &Browser,
    route: &PwaRoute,
    now_ns: Timestamp,
) -> Option<InstalledAppDelivery> {
    let config = route.config.as_ref()?;
    let held_subscription =
        config.pwa_webpush_subscription(browser.id, route.frontend_origin_hash)?;
    if held_subscription.account_principal != route.account_principal {
        return None;
    }
    let subscription = held_subscription
        .subscription
        .and_then(WebPushSubscription::into_ready);
    if held_subscription.disabled_at_ns.is_some() {
        return Some(InstalledAppDelivery::Disabled { subscription });
    }
    let subscription = subscription?;
    if browser.session_count == 0 {
        return None;
    }

    let live_until_ns = now_ns.checked_add(PWA_SESSION_MARGIN_NS)?;
    let has_live_session = route.sessions.iter().any(|session| {
        session.browser_id == browser.id && !session.is_expired_or_idle(live_until_ns)
    });
    if !has_live_session {
        return None;
    }

    let relay_origin = vapid_key::relay_origin_of(subscription.endpoint.as_str())?;
    let target = DeliveryTarget::Pwa {
        application_number: route.application_number,
        frontend_origin_hash: route.frontend_origin_hash,
    };
    Some(InstalledAppDelivery::Wakes {
        subscription,
        relay_origin,
        target,
    })
}

/// Where the entry's installed web app of the route's frontend is woken, as
/// [`find_installed_app_delivery`] finds it. Nowhere where its app disabled it.
fn find_pwa_wake_up_address(
    browser: &Browser,
    route: &PwaRoute,
    now_ns: Timestamp,
) -> Option<(ReadySubscription, String, DeliveryTarget)> {
    use InstalledAppDelivery::*;

    match find_installed_app_delivery(browser, route, now_ns)? {
        Wakes {
            subscription,
            relay_origin,
            target,
        } => Some((subscription, relay_origin, target)),
        Disabled { .. } => None,
    }
}

/// Liveness is the entry's, whichever address this is: the app has none of its own.
fn authorized_wake_up<'a>(
    browser: &Browser,
    subscription: &'a ReadySubscription,
    now_ns: Timestamp,
) -> Option<(&'a ReadySubscription, String)> {
    if now_ns.saturating_sub(browser.last_used) >= BROWSER_GONE_AFTER_NS {
        return None;
    }
    let relay_origin = vapid_key::relay_origin_of(subscription.endpoint.as_str())?;
    // Nothing waits on a signature. A relay we hold no JWT for leaves its notifications
    // where they are and the next pass asks again, by which time the fill this started
    // has landed.
    Some((subscription, relay_origin))
}

/// The app this entry routes through, where it has one and wants it. A reference alone is
/// not routing: it survives signing out and switching delivery off.
pub(crate) fn routed_app<M: Memory + Clone>(
    storage: &Storage<M>,
    browser: &Browser,
) -> Option<NotificationApp> {
    let Some(NotificationAppRef::Linked { app_id, enabled }) = browser.notification_app else {
        return None;
    };
    if !enabled || browser.session_count == 0 {
        return None;
    }
    storage.notification_app(app_id)
}

/// Whether `browser`'s own address, or the ICP Alerts install it routes through, could be
/// woken right now for the app numbered `application_number` of the identity
/// `anchor_number`. Not where the identity switched the app off on that install.
pub(crate) fn can_wake_outside_installed_app<M: Memory + Clone>(
    storage: &Storage<M>,
    anchor_number: AnchorNumber,
    application_number: ApplicationNumber,
    browser: &Browser,
    now_ns: Timestamp,
) -> bool {
    let app = routed_app(storage, browser);
    wake_up_address(browser, app.as_ref(), now_ns).is_some_and(|(_, _, target)| {
        !is_muted_at(target, app.as_ref(), anchor_number, application_number)
    })
}

/// Whether `notification` is Internet Identity's own check that a path still delivers:
/// the notification a browser's own path is probed with, or an installed app's probe.
fn is_probe(notification: &InboxNotification) -> bool {
    match &notification.kind {
        InboxNotificationKind::Identity {
            event: NotificationEvent::NotificationsOn(_),
        }
        | InboxNotificationKind::InstalledAppProbe { .. } => true,
        InboxNotificationKind::App { .. } => false,
    }
}

/// Count the outcome and keep the browser's queue in step with the wake-ups on their
/// way: a failed post removes the entry it announced, since no wake-up is coming for it,
/// and a relay that lost the subscription also takes the registration with it.
pub(crate) fn settle(delivery: &Delivery, outcome: PostOutcome, now_ns: Timestamp) {
    use PostOutcome::*;

    record_post_outcome(outcome);
    if let (Some(notification), Some(loss)) = (delivery.notification.as_ref(), outcome.loss()) {
        delivery_metrics::count_push_outcome(
            delivery.anchor_number,
            delivery.browser_id,
            notification,
            Path::of(delivery.target, &delivery.endpoint),
            loss,
        );
    }
    match outcome {
        Sent => count_accepted_push(delivery, now_ns),
        // Nothing was posted, and the entry stays for whatever wakes this browser next.
        Superseded => {}
        Gone => drop_gone_subscription(delivery, now_ns),
        RateLimited | RelayError | RelayServerError | Rejected | NoCapacity | Unsealed => {
            drop_failed_wake_up(delivery)
        }
    }
}

/// Settles a `delivery` the push service accepted at `now_ns`: it counts as unanswered
/// on its subscription, and a probe is recorded there, while what it announced is still
/// waiting. A worker that took the entry before the push service's answer arrived has
/// already answered.
fn count_accepted_push(delivery: &Delivery, now_ns: Timestamp) {
    let Some(notification) = delivery.notification.as_ref() else {
        return;
    };
    let is_waiting =
        storage_borrow(|storage| storage.read(delivery.anchor_number)).is_ok_and(|anchor| {
            anchor
                .notifications_for_browser(delivery.browser_id)
                .contains(notification)
        });
    if !is_waiting {
        return;
    }
    let registration = rotation::Destination {
        anchor_number: delivery.anchor_number,
        browser_id: delivery.browser_id,
        target: delivery.target,
    }
    .registration();
    if let Err(err) = unanswered::count_unanswered_push(
        registration,
        &delivery.endpoint,
        delivery.registered_at_ns,
        now_ns,
    ) {
        ic_cdk::println!("ERROR: Failed to count a push posted through a subscription: {err}");
    }
    // A probe is evidence only once the push service has taken it: one still
    // waiting for its pass, or refused, reached no device.
    if is_probe(notification) {
        unanswered::mark_probed(
            registration,
            &delivery.endpoint,
            delivery.registered_at_ns,
            now_ns,
        );
    }
}

/// Settles a `delivery` whose relay called its subscription gone: the entry it announced
/// goes, and only that one, while the registration still names the endpoint that
/// answered. That read is what tells the two apart, so it runs before the registration is
/// cleared.
fn drop_gone_subscription(delivery: &Delivery, now_ns: Timestamp) {
    if let Some(notification) = delivery.notification.as_ref() {
        browser_inbox::remove_after_failed_wake_up(
            delivery.anchor_number,
            delivery.browser_id,
            delivery.target,
            notification,
            &delivery.endpoint,
        );
    }
    if let Err(err) = clear_gone_subscription(
        delivery.anchor_number,
        delivery.browser_id,
        delivery.target,
        &delivery.endpoint,
        now_ns,
    ) {
        ic_cdk::println!("Failed to drop a push registration the relay called gone: {err}");
    }
}

/// Settles a `delivery` whose post failed: the entry it announced is removed, since no
/// wake-up is coming for it. A wake-up that announced nothing new leaves the queue alone:
/// the entry it was for is one the service worker has already been told about.
fn drop_failed_wake_up(delivery: &Delivery) {
    let Some(notification) = delivery.notification.as_ref() else {
        return;
    };
    browser_inbox::remove_after_failed_wake_up(
        delivery.anchor_number,
        delivery.browser_id,
        delivery.target,
        notification,
        &delivery.endpoint,
    );
}

/// What the service worker is handed: the identity and inbox the entry sits in, and the
/// name that inbox gave it. Enough to ask for that notification and no other.
#[derive(serde::Serialize)]
struct WakeUpPayload {
    anchor_number: AnchorNumber,
    browser_id: BrowserId,
    inbox_notification_id: InboxNotificationId,
}

/// What an installed web app's service worker is handed: the name the inbox gave the
/// entry. Its session says which identity and inbox, so no identity number travels.
#[derive(serde::Serialize)]
struct PwaWakeUpPayload {
    inbox_notification_id: InboxNotificationId,
}

/// Seals what names `deposited`. `None` where it could not be sealed, which leaves a
/// wake-up carrying nothing rather than one carrying something the browser will not open.
fn sealed_for(
    payload_ikm: &PayloadIkm,
    payload_keyid: &PayloadKeyId,
    destination: rotation::Destination,
    deposited: &InboxNotification,
    salt: u128,
) -> Option<Vec<u8>> {
    let inbox_notification_id = deposited.inbox_notification_id;
    let named_payload = match destination.target {
        DeliveryTarget::Browser | DeliveryTarget::App(_) => serde_json::to_vec(&WakeUpPayload {
            anchor_number: destination.anchor_number,
            browser_id: destination.browser_id,
            inbox_notification_id,
        }),
        DeliveryTarget::Pwa { .. } => serde_json::to_vec(&PwaWakeUpPayload {
            inbox_notification_id,
        }),
    }
    .inspect_err(|err| ic_cdk::println!("ERROR: could not write a wake-up's payload: {err}"))
    .ok()?;
    payload::seal(payload_ikm, payload_keyid, salt, &named_payload)
        .inspect_err(|err| ic_cdk::println!("ERROR: could not seal a wake-up's payload: {err}"))
        .ok()
}

/// Seals every wake-up this pass is about to post, refreshing the stalest keying material
/// on the way past, and returns the indices of `deliveries` whose registration was
/// replaced or removed while the pass waited for `pass_bytes`, which are left unsealed.
///
/// Separate from planning because both halves need the pass's own random bytes, which are
/// drawn once the pass knows it has something to send. The refresh comes first, so a
/// subscription picked for it seals with the key it was just given rather than the one it
/// arrived with. Every registration is read once, after the await, and that one reading
/// serves the whole pass: nothing else runs between it and the end of the pass.
fn seal_pass(
    deliveries: &mut [Delivery],
    pass_bytes: &[u8; 32],
    now_ns: Timestamp,
) -> BTreeSet<usize> {
    let destinations: Vec<rotation::Destination> = deliveries.iter().map(destination_of).collect();
    let registrations = rotation::read_registrations(&destinations);
    // Every registration the pass planned for, and not only the ones it rotates: any of
    // them may have been replaced while the pass waited for its randomness.
    let mut superseded_indices = find_superseded(deliveries, &registrations);
    refresh_stalest(
        deliveries,
        &registrations,
        pass_bytes,
        now_ns,
        &mut superseded_indices,
    );
    for (index, delivery) in deliveries.iter_mut().enumerate() {
        if superseded_indices.contains(&index) {
            continue;
        }
        let Some(deposited) = delivery.notification.clone() else {
            continue;
        };
        let sealing = delivery.sealing.clone();
        delivery.body = sealed_for(
            &sealing.payload_ikm,
            &sealing.payload_keyid,
            destination_of(delivery),
            &deposited,
            payload::salt_at(pass_bytes, index),
        );
    }
    superseded_indices
}

/// The indices of `deliveries` whose registration in `registrations` no longer posts to
/// the endpoint with the key the delivery was planned for, or is gone.
fn find_superseded(
    deliveries: &[Delivery],
    registrations: &BTreeMap<rotation::RegistrationId, ReadySubscription>,
) -> BTreeSet<usize> {
    let mut superseded_indices = BTreeSet::new();
    for (index, delivery) in deliveries.iter().enumerate() {
        let registration_id = destination_of(delivery).registration();
        let is_registered =
            registrations
                .get(&registration_id)
                .is_some_and(|registered_subscription| {
                    rotation::is_planned_registration(
                        registered_subscription,
                        &delivery.endpoint,
                        &delivery.subscriber_key,
                    )
                });
        if !is_registered {
            superseded_indices.insert(index);
        }
    }
    superseded_indices
}

/// Refreshes the keying material of the [`rotation::ROTATIONS_PER_PASS`] stalest
/// registrations among `deliveries` against this pass's sender key, drawn from
/// `pass_bytes`, and copies it onto every delivery planned through each of them. A
/// registration found replaced adds its deliveries to `superseded_indices`.
fn refresh_stalest(
    deliveries: &mut [Delivery],
    registrations: &BTreeMap<rotation::RegistrationId, ReadySubscription>,
    pass_bytes: &[u8; 32],
    now_ns: Timestamp,
    superseded_indices: &mut BTreeSet<usize>,
) {
    let candidates: Vec<(rotation::Destination, Timestamp)> = deliveries
        .iter()
        .map(|delivery| (destination_of(delivery), delivery.sealing.last_rotated_ns))
        .collect();
    if candidates.is_empty() {
        return;
    }
    let sender = rotation::pass_sender(pass_bytes);
    for destination in rotation::stalest(candidates, rotation::ROTATIONS_PER_PASS) {
        let registered_subscription = registrations.get(&destination.registration());
        refresh_destination(
            deliveries,
            destination,
            registered_subscription,
            &sender,
            now_ns,
            superseded_indices,
        );
    }
}

/// Refreshes the keying material of `destination`'s registration, which the pass read as
/// `registered_subscription`, against `sender`, and copies it onto every one of
/// `deliveries` planned through that registration; where it was replaced, their indices
/// go into `superseded_indices` instead.
fn refresh_destination(
    deliveries: &mut [Delivery],
    destination: rotation::Destination,
    registered_subscription: Option<&ReadySubscription>,
    sender: &p256::SecretKey,
    now_ns: Timestamp,
    superseded_indices: &mut BTreeSet<usize>,
) {
    let Some((endpoint, subscriber_key)) = deliveries
        .iter()
        .find(|delivery| destination_of(delivery) == destination)
        .map(|delivery| (delivery.endpoint.clone(), delivery.subscriber_key.clone()))
    else {
        return;
    };
    // On the registration, not the destination: a Home Screen app's is shared, and
    // the wake-ups through it come from different identities and browsers.
    let is_planned_for_destination = |delivery: &Delivery| {
        destination_of(delivery).registration() == destination.registration()
            && delivery.endpoint == endpoint
            && delivery.subscriber_key == subscriber_key
    };
    match rotation::refresh(
        destination,
        registered_subscription,
        &endpoint,
        &subscriber_key,
        sender,
        now_ns,
    ) {
        // Onto every wake-up for that registration, not only the one that was picked:
        // a stale copy left on the others would seal against a key the header does
        // not name.
        Ok(rotation::Refresh::Refreshed(refreshed_sealing)) => {
            for delivery in deliveries
                .iter_mut()
                .filter(|delivery| is_planned_for_destination(delivery))
            {
                delivery.sealing = refreshed_sealing.clone();
            }
        }
        Ok(rotation::Refresh::Absent) => {}
        // What the pass planned would be sealed for the replacement's keys and posted
        // to the old endpoint, which no device can open.
        Ok(rotation::Refresh::Replaced) => {
            for (index, delivery) in deliveries.iter().enumerate() {
                if is_planned_for_destination(delivery) {
                    superseded_indices.insert(index);
                }
            }
        }
        Err(err) => {
            ic_cdk::println!("Could not refresh what a subscription seals with: {err}")
        }
    }
}

fn destination_of(delivery: &Delivery) -> rotation::Destination {
    rotation::Destination {
        anchor_number: delivery.anchor_number,
        browser_id: delivery.browser_id,
        target: delivery.target,
    }
}

/// Build retention, urgency, and VAPID authorization headers.
pub(crate) fn push_headers(delivery: &Delivery) -> Vec<(String, String)> {
    let mut headers = vec![
        ("TTL".to_string(), delivery.ttl_seconds.to_string()),
        (
            "Urgency".to_string(),
            urgency_header(&delivery.urgency).to_string(),
        ),
        (
            "Authorization".to_string(),
            format!(
                "vapid t={}, k={}",
                delivery.jwt,
                BASE64_URL_SAFE_NO_PAD.encode(vapid_key::public_key().unwrap_or_default())
            ),
        ),
    ];
    if delivery.body.is_some() {
        headers.push((
            "Content-Encoding".to_string(),
            payload::CONTENT_ENCODING.to_string(),
        ));
    }
    headers
}

fn urgency_header(urgency: &Urgency) -> &'static str {
    match urgency {
        Urgency::High => "high",
        Urgency::Normal => "normal",
        Urgency::Low => "low",
        Urgency::VeryLow => "very-low",
    }
}

#[cfg(test)]
mod outcalls {
    use super::Delivery;
    use std::time::Duration;

    pub(super) fn arm(_delay: Duration, _armed: u64) {}

    pub(super) fn spawn_post(_delivery: Delivery) {}
}

#[cfg(not(test))]
mod outcalls {
    use super::*;
    use candid::Principal;
    use ic_cdk::api::management_canister::http_request::{
        HttpHeader, HttpMethod, HttpResponse, TransformContext,
    };

    /// Cycle budget per POST; unused cycles are refunded.
    const RELAY_CYCLES: u128 = 20_000_000_000;
    /// Allow room for relay headers even though only the status is used.
    const MAX_RESPONSE_BYTES: u64 = 8 * 1024;

    /// This SDK lacks `is_replicated`; set it explicitly to avoid one POST per replica.
    #[derive(candid::CandidType)]
    struct NonReplicatedHttpRequest {
        url: String,
        max_response_bytes: Option<u64>,
        method: HttpMethod,
        headers: Vec<HttpHeader>,
        body: Option<Vec<u8>>,
        transform: Option<TransformContext>,
        is_replicated: Option<bool>,
    }

    pub(super) fn arm(delay: Duration, armed: u64) {
        ic_cdk_timers::set_timer(delay, move || run_pass(armed, ic_cdk::api::time()));
    }

    pub(super) fn spawn_post(delivery: Delivery) {
        // Each population posts from its own budget, so a jammed relay refuses only its
        // own wake-ups. A pass plans against the known budget and nothing runs between
        // planning and here, so a refusal is either the last recipient's browsers taking
        // that budget over or an unknown relay holding its share. Either way the wake-up
        // never leaves, which is what `Rejected` already stands for.
        let limit = if relays::is_unknown_relay(&delivery.endpoint) {
            &UNKNOWN_WAKEUP_OUTCALL_LIMIT
        } else {
            &KNOWN_WAKEUP_OUTCALL_LIMIT
        };
        let Some(permit) = crate::concurrency::acquire(limit) else {
            settle(&delivery, PostOutcome::NoCapacity, ic_cdk::api::time());
            return;
        };
        ic_cdk::spawn(async move {
            let _permit = permit;
            let outcome = post_wake_up(&delivery).await;
            settle(&delivery, outcome, ic_cdk::api::time());
        });
    }

    async fn post_wake_up(delivery: &Delivery) -> PostOutcome {
        let request = NonReplicatedHttpRequest {
            url: delivery.endpoint.clone(),
            max_response_bytes: Some(MAX_RESPONSE_BYTES),
            method: HttpMethod::POST,
            headers: push_headers(delivery)
                .into_iter()
                .map(|(name, value)| HttpHeader { name, value })
                .collect(),
            body: delivery.body.clone(),
            transform: None,
            is_replicated: Some(false),
        };

        let result: ic_cdk::api::call::CallResult<(HttpResponse,)> =
            ic_cdk::api::call::call_with_payment128(
                Principal::management_canister(),
                "http_request",
                (request,),
                RELAY_CYCLES,
            )
            .await;
        match result {
            Ok((response,)) => {
                PostOutcome::of_status(u32::try_from(&response.status.0).unwrap_or(0))
            }
            Err(_) => PostOutcome::Rejected,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::admission_queue::FullCause;
    use crate::notifications::backlog::app::APP_BACKLOG;
    use crate::notifications::backlog::identity::IDENTITY_BACKLOG;
    use crate::notifications::webpush::fixtures::subscription_at;
    use crate::notifications::webpush::fixtures::{
        anchor, anchor_with_browsers, app_for_key, app_key, setup, stored_subscription, subscribe,
        APP_RELAY, OTHER_APP_RELAY,
    };
    use crate::state::storage_borrow;
    use candid::Principal;
    use internet_identity_interface::internet_identity::types::{
        AnchorNumber, ApplicationNumber, BrowserId, IdentityForNotification,
    };
    use pretty_assertions::assert_eq;

    const APP: &str = "https://app.example";
    const MINUTE_NS: u64 = 60 * SECOND_NS;
    const RELAY: &str = "https://relay.example/wpush/abc";
    const ROTATED: &str = "https://relay.example/wpush/def";

    fn sender() -> Principal {
        Principal::from_slice(&[7; 10])
    }

    fn link_principal() -> Principal {
        Principal::from_slice(&[11; 10])
    }

    fn submit(anchor_number: AnchorNumber, notification_id: u64, expires_at_ns: Timestamp) {
        submit_at(anchor_number, notification_id, expires_at_ns, 0);
    }

    /// For a test whose clock has moved: the backlog drops what it has held too long,
    /// so a notification admitted at zero is gone by the time such a test looks.
    fn submit_at(
        anchor_number: AnchorNumber,
        notification_id: u64,
        expires_at_ns: Timestamp,
        now_ns: Timestamp,
    ) {
        submit_for(
            anchor_number,
            1,
            notification_id,
            Some(expires_at_ns),
            now_ns,
        );
    }

    /// For a test that looks at the app the notification comes from, which has to be one
    /// II holds.
    fn submit_for(
        anchor_number: AnchorNumber,
        application_number: ApplicationNumber,
        notification_id: u64,
        expires_at_ns: Option<Timestamp>,
        now_ns: Timestamp,
    ) {
        state::notification_backlog_mut(now_ns, |backlog| {
            backlog.admit(
                OriginSha256::from_origin(APP),
                vec![PendingNotification {
                    recipient: Principal::from_slice(&anchor_number.to_be_bytes()),
                    anchor_number,
                    application_number,
                    frontend_origin_hash: OriginSha256::from_origin(APP),
                    sender: sender(),
                    notification_id,
                    urgency: Urgency::Normal,
                    expires_at_ns,
                }],
                now_ns,
            );
        });
    }

    /// A normal-urgency notification from [`APP`] to `anchor_number`, due in ten minutes.
    fn pending_from_app(anchor_number: AnchorNumber, notification_id: u64) -> PendingNotification {
        PendingNotification {
            recipient: Principal::from_slice(&anchor_number.to_be_bytes()),
            anchor_number,
            application_number: 1,
            frontend_origin_hash: OriginSha256::from_origin(APP),
            sender: sender(),
            notification_id,
            urgency: Urgency::Normal,
            expires_at_ns: Some(10 * MINUTE_NS),
        }
    }

    fn still_in_backlog(now_ns: Timestamp) -> usize {
        state::notification_backlog_mut(now_ns, |backlog| backlog.stats(now_ns).stored_total)
    }

    fn queued(anchor_number: AnchorNumber, browser_id: BrowserId) -> Vec<u64> {
        anchor(anchor_number)
            .notifications_for_browser(browser_id)
            .iter()
            .map(|queued| queued.notification_id)
            .collect()
    }

    fn change_queue(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        change: impl FnOnce(&mut Vec<InboxNotification>),
    ) {
        let mut stored = anchor(anchor_number);
        change(
            stored
                .notifications_for_browser_mut(browser_id)
                .expect("a registered browser"),
        );
        storage_borrow_mut(|storage| storage.write(stored)).expect("writing the anchor");
    }

    /// What the service worker does on a wake-up.
    fn take_oldest(anchor_number: AnchorNumber, browser_id: BrowserId) {
        change_queue(anchor_number, browser_id, |queue| {
            queue.remove(0);
        });
    }

    /// Points `browser_id` at the app record the key `seed` names, creating and registering
    /// it where needed.
    fn route_through_an_app(
        anchor_number: AnchorNumber,
        browser_id: BrowserId,
        seed: u8,
        endpoint: Option<&str>,
    ) -> NotificationAppId {
        use std::collections::BTreeMap;

        // Outside the borrow below: it takes one of its own.
        let app = app_for_key(app_key(seed), 0);
        storage_borrow_mut(|storage| {
            if let Some(endpoint) = endpoint {
                storage
                    .set_notification_app_subscription(
                        app.id,
                        Some(subscription_at(endpoint, 0)),
                        0,
                    )
                    .expect("the record is there");
            }
            let mut stored = storage.read(anchor_number).expect("reading the anchor");
            stored.point_at_notification_app(browser_id, app.id);
            stored.move_browser_session_counts(&BTreeMap::from([(browser_id, 1)]));
            storage.write(stored).expect("pointing at the app");
            app.id
        })
    }

    fn stored_app(app_id: NotificationAppId) -> Option<NotificationAppId> {
        storage_borrow(|storage| storage.notification_app(app_id)).map(|app| app.id)
    }

    /// An identity with `count` browsers, every one registered with the relay.
    fn subscribed_recipient(count: u8) -> (AnchorNumber, Vec<BrowserId>) {
        let (recipient, browsers) = anchor_with_browsers(count);
        for browser in &browsers {
            subscribe(recipient, *browser, RELAY, 0);
        }
        (recipient, browsers)
    }

    fn identity_backlog_len(now_ns: Timestamp) -> usize {
        state::identity_backlog_mut(now_ns, |backlog| backlog.stats(now_ns).stored_total)
    }

    /// The one notification Internet Identity sends, which is also what proves a Home
    /// Screen app is still installed.
    fn notify(anchor_number: AnchorNumber, browser_id: BrowserId) -> Option<NotificationId> {
        notify_identity(
            anchor_number,
            browser_id,
            NotificationEvent::NotificationsOn(IdentityForNotification {
                anchor_number,
                name: None,
            }),
            SECOND_NS,
        )
    }

    /// A probe asks the record to prove it is installed, so it goes to the record's
    /// address and there is nowhere else to send it. A browser pointing at a record has
    /// no address of its own, and news has nowhere to go either.
    #[test]
    fn a_probe_at_a_record_with_no_address_sends_nothing() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        let browser = browsers.first().copied().expect("one browser");
        route_through_an_app(recipient, browser, 9, None);

        assert_eq!(notify(recipient, browser), None);
        assert!(queued(recipient, browser).is_empty());
        assert!(notify(recipient, browser).is_none());
    }

    #[test]
    fn a_probe_through_a_switched_off_app_sends_nothing() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        let mut stored = anchor(recipient);
        stored.disable_notification_app(browsers[0]);
        storage_borrow_mut(|storage| storage.write(stored)).expect("switching off");

        assert_eq!(notify(recipient, browsers[0]), None);
        assert!(queued(recipient, browsers[0]).is_empty());
    }

    #[test]
    fn an_app_switched_off_is_not_woken_through_the_browser_registration() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        let mut stored = anchor(recipient);
        stored.disable_notification_app(browsers[0]);
        storage_borrow_mut(|storage| storage.write(stored)).expect("switching off");

        submit(recipient, 7, 10 * SECOND_NS);

        assert!(
            plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty(),
            "a wake-up was planned for an identity that switched delivery off"
        );
        assert!(queued(recipient, browsers[0]).is_empty());
    }

    #[test]
    fn an_install_that_has_not_completed_is_not_woken() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        let mut stored = anchor(recipient);
        stored.start_notification_app_link(browsers[0], link_principal(), 10 * SECOND_NS);
        storage_borrow_mut(|storage| storage.write(stored)).expect("starting the install");

        submit(recipient, 7, 10 * SECOND_NS);

        assert!(
            plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty(),
            "a wake-up was planned for an entry whose install has not completed"
        );
        assert!(queued(recipient, browsers[0]).is_empty());
    }

    #[test]
    fn an_install_that_has_not_completed_routes_through_no_app() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(1);
        route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        let mut stored = anchor(recipient);
        stored.start_notification_app_link(browsers[0], link_principal(), 10 * SECOND_NS);
        storage_borrow_mut(|storage| storage.write(stored)).expect("starting a second install");

        let stored = anchor(recipient);
        let browser = stored
            .browsers()
            .iter()
            .find(|browser| browser.id == browsers[0])
            .expect("a registered browser");

        assert_eq!(storage_borrow(|storage| routed_app(storage, browser)), None);
    }

    #[test]
    fn a_notification_is_queued_and_woken_once_per_registered_browser() {
        setup();
        let (recipient, browsers) = subscribed_recipient(2);
        submit(recipient, 7, 10 * SECOND_NS);

        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(
            deliveries
                .iter()
                .map(|one| one.browser_id)
                .collect::<Vec<_>>(),
            browsers
        );
        assert!(deliveries.iter().all(|one| one.endpoint == RELAY));
        for browser in &browsers {
            assert_eq!(queued(recipient, *browser), vec![7]);
        }
        assert_eq!(still_in_backlog(SECOND_NS), 0);
    }

    #[test]
    fn a_browser_that_never_registered_is_neither_queued_nor_woken() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(3);
        subscribe(recipient, browsers[1], RELAY, 0);
        submit(recipient, 7, 10 * SECOND_NS);

        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(deliveries.len(), 1);
        assert_eq!(deliveries[0].browser_id, browsers[1]);
        assert!(queued(recipient, browsers[0]).is_empty());
    }

    /// The wake-up leads to a fetch nobody is waiting for, so it is not worth an outcall.
    #[test]
    fn a_browser_unused_past_the_window_is_not_woken() {
        setup();
        let long_after = BROWSER_GONE_AFTER_NS + SECOND_NS;
        let (recipient, browsers) = subscribed_recipient(2);
        submit(recipient, 7, long_after + 10 * SECOND_NS);

        assert!(plan_pass(MAX_POSTS_PER_PASS, long_after).is_empty());
        assert!(queued(recipient, browsers[0]).is_empty());
        // Taken all the same: nothing can deliver it.
        assert_eq!(still_in_backlog(long_after), 0);
    }

    #[test]
    fn a_recipient_with_no_registration_is_taken_all_the_same() {
        setup();
        let (recipient, _) = anchor_with_browsers(2);
        submit(recipient, 7, 10 * SECOND_NS);

        assert!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty());

        assert_eq!(still_in_backlog(SECOND_NS), 0);
    }

    /// The queue is the ration: an identity holds only so many wake-ups of one kind, so
    /// a worker asking in a loop fills its own quota and takes no turns from anyone else.
    #[test]
    fn a_browser_asking_in_a_loop_fills_its_own_quota_and_no_more() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        let (other, other_browsers) = subscribed_recipient(1);
        // Far enough out that the deadline does not ration the lane on its own: what is
        // under test is the identity's quota.
        submit(recipient, 7, 20 * MINUTE_NS);
        submit(other, 7, 20 * MINUTE_NS);
        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        let quota = IDENTITY_BACKLOG.max_pending_per_group;
        for _ in 0..quota + 5 {
            notify(recipient, browsers[0]);
        }

        assert_eq!(
            identity_backlog_len(SECOND_NS),
            quota,
            "the loop is held at the identity's own quota"
        );
        notify(other, other_browsers[0]);
        assert_eq!(
            identity_backlog_len(SECOND_NS),
            quota + 1,
            "another identity still gets in"
        );
    }

    /// Both queues are drained by one pass, and the identity half can take no more than
    /// half of it however much is waiting.
    #[test]
    fn a_flood_of_identity_wake_ups_leaves_the_app_backlog_its_share() {
        setup();
        let mut identities = Vec::new();
        for _ in 0..8 {
            let (recipient, browsers) = subscribed_recipient(1);
            submit(recipient, 7, 20 * MINUTE_NS);
            identities.push((recipient, browsers[0]));
        }
        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        for (recipient, browser_id) in &identities {
            for _ in 0..IDENTITY_BACKLOG.max_pending_per_group {
                notify(*recipient, *browser_id);
            }
        }

        let posted = plan_identity_pass(MAX_IDENTITY_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(posted.len(), MAX_IDENTITY_POSTS_PER_PASS);
        assert!(MAX_POSTS_PER_PASS - posted.len() >= MAX_POSTS_PER_PASS / 2);
    }

    #[test]
    fn a_pass_stops_once_its_budget_is_spent() {
        setup();
        // Spread over recipients to stay within the per-recipient cap.
        for _ in 0..4 {
            let (recipient, _) = subscribed_recipient(1);
            for notification_id in 0..20 {
                submit(recipient, notification_id, 10 * SECOND_NS);
            }
        }

        assert_eq!(
            plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).len(),
            MAX_POSTS_PER_PASS
        );
        assert_eq!(still_in_backlog(SECOND_NS), 80 - MAX_POSTS_PER_PASS);

        assert_eq!(
            plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).len(),
            80 - MAX_POSTS_PER_PASS
        );
    }

    /// A pass ends on the notification that fills its budget, so the next pass starts at
    /// the app after it rather than at the same app again.
    #[test]
    fn consecutive_passes_on_a_one_post_budget_take_turns_between_apps() {
        setup();
        let (first_recipient, first_browsers) = subscribed_recipient(1);
        let (second_recipient, second_browsers) = subscribed_recipient(1);
        let admit_from = |app_origin: &str, anchor_number: AnchorNumber, notification_id| {
            state::notification_backlog_mut(0, |backlog| {
                backlog.admit(
                    OriginSha256::from_origin(app_origin),
                    vec![pending_from_app(anchor_number, notification_id)],
                    0,
                )
            })
        };
        for notification_id in 1..=2 {
            admit_from(APP, first_recipient, notification_id);
            admit_from(
                "https://other-app.example",
                second_recipient,
                notification_id,
            );
        }

        assert_eq!(plan_pass(1, SECOND_NS).len(), 1);
        assert_eq!(plan_pass(1, SECOND_NS).len(), 1);

        assert_eq!(queued(first_recipient, first_browsers[0]).len(), 1);
        assert_eq!(queued(second_recipient, second_browsers[0]).len(), 1);
    }

    #[test]
    fn consecutive_passes_on_a_one_post_budget_take_turns_between_identities() {
        setup();
        let (first_recipient, first_browsers) = subscribed_recipient(1);
        let (second_recipient, second_browsers) = subscribed_recipient(1);
        for _ in 0..2 {
            notify(first_recipient, first_browsers[0]);
            notify(second_recipient, second_browsers[0]);
        }
        assert_eq!(identity_backlog_len(SECOND_NS), 4);

        assert_eq!(plan_identity_pass(1, SECOND_NS).len(), 1);
        assert_eq!(plan_identity_pass(1, SECOND_NS).len(), 1);

        let num_identities_waiting = state::identity_backlog_mut(SECOND_NS, |backlog| {
            backlog.stats(SECOND_NS).active_senders
        });
        assert_eq!(identity_backlog_len(SECOND_NS), 2);
        assert_eq!(num_identities_waiting, 2);
    }

    /// Taking an entry out of a full recipient's group, even to put it back, would restart
    /// the backoff an app is sent away with.
    #[test]
    fn a_pass_with_no_budget_leaves_a_full_recipients_backoff_running() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        let admit_at = |notification_id, now_ns| -> Vec<Admission> {
            state::notification_backlog_mut(now_ns, |backlog| {
                backlog.admit(
                    OriginSha256::from_origin(APP),
                    vec![pending_from_app(recipient, notification_id)],
                    now_ns,
                )
            })
            .into_iter()
            .map(|admitted| admitted.admission)
            .collect()
        };
        for notification_id in 0..20 {
            assert_eq!(admit_at(notification_id, 0), vec![Admission::Accepted]);
        }
        assert_eq!(
            admit_at(20, 0),
            vec![Admission::Full {
                retry_after_ns: 5 * SECOND_NS,
                cause: FullCause::Group,
            }]
        );

        assert!(plan_pass(0, 45 * SECOND_NS).is_empty());

        assert_eq!(still_in_backlog(45 * SECOND_NS), 20);
        assert_eq!(
            admit_at(21, 45 * SECOND_NS),
            vec![Admission::Full {
                retry_after_ns: 10 * SECOND_NS,
                cause: FullCause::Group,
            }]
        );
    }

    /// The slots a real pass's posts would be holding, so a test can put the outcall
    /// budget under pressure without an outcall.
    fn hold_outcall_slots(count: usize) -> Vec<crate::concurrency::Permit> {
        (0..count)
            .map(|_| crate::concurrency::acquire(&KNOWN_WAKEUP_OUTCALL_LIMIT).expect("a free slot"))
            .collect()
    }

    #[test]
    fn a_pass_plans_nothing_while_the_outcall_budget_is_full() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);

        let held = hold_outcall_slots(MAX_KNOWN_WAKEUP_OUTCALLS);
        assert!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty());
        assert_eq!(
            still_in_backlog(SECOND_NS),
            1,
            "it keeps its place rather than being queued for a wake-up with no slot to go out on"
        );

        drop(held);
        assert_eq!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).len(), 1);
    }

    #[test]
    fn a_pass_plans_no_more_than_the_outcall_budget_leaves() {
        setup();
        // Spread over recipients to stay within the per-recipient cap.
        for _ in 0..4 {
            let (recipient, _) = subscribed_recipient(1);
            for notification_id in 0..20 {
                submit(recipient, notification_id, 10 * SECOND_NS);
            }
        }

        let _held = hold_outcall_slots(MAX_KNOWN_WAKEUP_OUTCALLS - 10);

        assert_eq!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).len(), 10);
        assert_eq!(still_in_backlog(SECOND_NS), 80 - 10);
    }

    /// A full budget decides when a wake-up is posted, never whether it was asked for:
    /// it waits in the backlog instead of being lost.
    #[test]
    fn a_wake_up_waits_in_the_backlog_while_the_outcall_budget_is_full() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        let held = hold_outcall_slots(MAX_KNOWN_WAKEUP_OUTCALLS);
        notify(recipient, browsers[0]);
        assert!(plan_identity_pass(MAX_IDENTITY_POSTS_PER_PASS, SECOND_NS).is_empty());

        drop(held);
        assert_eq!(
            plan_identity_pass(MAX_IDENTITY_POSTS_PER_PASS, SECOND_NS).len(),
            1,
            "the wake-up is still there once there is room"
        );
    }

    #[test]
    fn a_pass_stops_taking_at_its_bound_when_nothing_is_woken() {
        setup();
        let per_recipient = APP_BACKLOG.max_pending_per_group as u64;
        let recipients = MAX_TAKEN_PER_PASS as u64 / per_recipient + 1;
        for _ in 0..recipients {
            let (recipient, _) = anchor_with_browsers(1);
            for notification_id in 0..per_recipient {
                submit(recipient, notification_id, 10 * SECOND_NS);
            }
        }

        assert!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty());

        assert_eq!(
            still_in_backlog(SECOND_NS) as u64,
            recipients * per_recipient - MAX_TAKEN_PER_PASS as u64
        );
    }

    /// Otherwise a recipient with more browsers than the budget left is split across
    /// passes, and one with more than the whole budget is never served.
    #[test]
    fn the_last_recipient_of_a_pass_may_take_it_over_budget() {
        setup();
        let (first, _) = subscribed_recipient(2);
        let (second, _) = subscribed_recipient(2);
        submit(first, 1, 10 * SECOND_NS);
        submit(second, 2, 10 * SECOND_NS);

        let deliveries = plan_pass(3, SECOND_NS);

        assert_eq!(deliveries.len(), 4);
        assert_eq!(still_in_backlog(SECOND_NS), 0);
    }

    #[test]
    fn a_full_browser_inbox_drops_its_oldest_and_still_earns_a_wake_up() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        change_queue(recipient, browsers[0], |queue| {
            queue.extend((0..browser_inbox::CAPACITY as u64).map(|notification_id| {
                InboxNotification {
                    inbox_notification_id: notification_id,
                    kind: InboxNotificationKind::App {
                        account_principal: Principal::from_slice(&recipient.to_be_bytes()),
                    },
                    sender: sender(),
                    notification_id,
                    expires_at_ns: 10 * SECOND_NS,
                }
            }))
        });
        submit(recipient, 1_000, 10 * SECOND_NS);

        // A wake-up names the entry it was posted for, so the one this deposit displaced
        // cannot stand in for it and the new entry needs a wake-up of its own.
        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        assert_eq!(deliveries.len(), 1);
        assert_eq!(
            deliveries[0]
                .notification
                .as_ref()
                .map(|one| one.notification_id),
            Some(1_000)
        );

        let left = queued(recipient, browsers[0]);
        assert_eq!(left.len(), browser_inbox::CAPACITY);
        assert_eq!(left.last(), Some(&1_000));
    }

    /// `APP` allowed to notify the identity, which gives the app a config to record
    /// against. Returns the number II holds the app under.
    fn allow_app(anchor_number: AnchorNumber) -> ApplicationNumber {
        crate::notifications::write_notifications_decision(
            anchor_number,
            &crate::origin::ApplicationOrigin::try_from(APP).expect("a bare origin"),
            true,
            0,
        )
        .expect("allowing the app");
        storage_borrow(|storage| storage.lookup_application_number_with_origin(&APP.to_string()))
            .expect("allowing the app stores it")
    }

    fn last_notified(anchor_number: AnchorNumber) -> Option<Timestamp> {
        storage_borrow(|storage| {
            storage.read_anchor_application_config(anchor_number, &APP.to_string())
        })
        .and_then(|config| config.last_notified_at_ns)
    }

    #[test]
    fn queuing_for_a_browser_records_when_the_app_last_notified() {
        setup();
        let (recipient, _) = subscribed_recipient(2);
        let app = allow_app(recipient);
        submit_for(recipient, app, 7, Some(10 * SECOND_NS), 0);

        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(last_notified(recipient), Some(SECOND_NS));
    }

    #[test]
    fn a_notification_that_reaches_no_browser_records_nothing() {
        setup();
        let (recipient, _) = anchor_with_browsers(1);
        let app = allow_app(recipient);
        submit_for(recipient, app, 7, Some(10 * SECOND_NS), 0);

        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(last_notified(recipient), None);
    }

    /// A stamp starts no config of its own: only the account-state write reclaims one.
    #[test]
    fn an_app_with_no_config_is_left_without_one() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        let app =
            storage_borrow_mut(|storage| storage.sign_in_for_testing(recipient, &APP.to_string()));
        submit_for(recipient, app, 7, Some(10 * SECOND_NS), 0);

        assert!(!plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty());

        assert!(storage_borrow(|storage| {
            storage.read_anchor_application_config(recipient, &APP.to_string())
        })
        .is_none());
    }

    #[test]
    fn a_pass_does_nothing_while_notifications_are_off() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        crate::state::persistent_state_mut(|s| s.notifications_enabled = None);

        assert!(plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).is_empty());

        assert_eq!(still_in_backlog(SECOND_NS), 1);
    }

    #[test]
    fn queuing_for_a_browser_drops_what_expired_in_its_queue() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        submit(recipient, 8, 20 * SECOND_NS);

        plan_pass(MAX_POSTS_PER_PASS, 10 * SECOND_NS);

        assert_eq!(queued(recipient, browsers[0]), vec![8]);
    }

    #[test]
    fn a_wake_up_carries_what_the_service_worker_fetches_with() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        assert_eq!(
            delivery.notification,
            Some(InboxNotification {
                inbox_notification_id: 0,
                kind: InboxNotificationKind::App {
                    account_principal: Principal::from_slice(&recipient.to_be_bytes())
                },
                sender: sender(),
                notification_id: 7,
                expires_at_ns: 10 * SECOND_NS,
            })
        );
    }

    #[test]
    fn an_apps_deadline_outlives_the_window_it_had_to_be_posted_in() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 60 * MINUTE_NS);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        assert_eq!(
            delivery.notification.map(|one| one.expires_at_ns),
            Some(60 * MINUTE_NS),
            "the hour the app asked for, which the backlog's five minutes is not"
        );
        assert_eq!(delivery.ttl_seconds, 3_599);
    }

    #[test]
    fn a_notification_whose_app_named_no_deadline_gets_the_default() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit_for(recipient, 1, 7, None, 0);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        assert_eq!(
            delivery.notification.map(|one| one.expires_at_ns),
            Some(DEFAULT_APP_NOTIFICATION_TTL_NS),
            "an hour from when it was sent, which is where this test's clock starts"
        );
    }

    #[test]
    fn a_deadline_past_the_ceiling_is_cut_to_it() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 7 * 24 * 60 * MINUTE_NS);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        assert_eq!(
            delivery.notification.map(|one| one.expires_at_ns),
            Some(MAX_APP_NOTIFICATION_TTL_NS)
        );
    }

    #[test]
    fn the_headers_carry_retention_urgency_and_the_vapid_pair() {
        setup();
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 61 * SECOND_NS);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        let headers = push_headers(&delivery);

        assert_eq!(delivery.ttl_seconds, 60);
        assert_eq!(headers[0], ("TTL".to_string(), "60".to_string()));
        assert_eq!(headers[1], ("Urgency".to_string(), "normal".to_string()));
        let (name, value) = &headers[2];
        assert_eq!(name, "Authorization");
        assert_eq!(
            *value,
            format!(
                "vapid t={}, k={}",
                delivery.jwt,
                BASE64_URL_SAFE_NO_PAD.encode(vapid_key::public_key().unwrap_or_default())
            )
        );
    }

    #[test]
    fn a_sent_wake_up_leaves_its_entry_for_the_service_worker() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        settle(&delivery, PostOutcome::Sent, 0);

        assert_eq!(queued(recipient, browsers[0]), vec![7]);
    }

    #[test]
    fn a_superseded_copy_counts_as_delivered_once_a_later_wake_up_collects_it() {
        setup();
        delivery_metrics::reset_for_testing();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        let entry = delivery.notification.clone().expect("an announced entry");

        settle(&delivery, PostOutcome::Superseded, 0);
        // The entry is still in the inbox, for the next wake-up's worker to collect.
        assert_eq!(queued(recipient, browsers[0]), vec![7]);
        delivery_metrics::count_collected(recipient, browsers[0], &entry, 2 * SECOND_NS);

        assert_eq!(
            delivery_metrics::notification_count_for_testing("delivered"),
            1
        );
        assert_eq!(
            delivery_metrics::push_loss_count_for_testing("seal_failed"),
            0
        );
    }

    #[test]
    fn a_sent_wake_up_counts_as_unanswered_while_its_entry_waits() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        settle(&delivery, PostOutcome::Sent, 2 * SECOND_NS);

        assert_eq!(
            stored_subscription(recipient, browsers[0])
                .and_then(|ready_subscription| ready_subscription.unanswered_pushes)
                .map(|unanswered_pushes| unanswered_pushes.count),
            Some(1)
        );
    }

    /// A wake-up for the registration that held the endpoint before is no push to the one
    /// that holds it now, though the endpoint is the same.
    #[test]
    fn a_push_to_a_registration_replaced_at_the_same_endpoint_is_not_counted() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        subscribe(recipient, browsers[0], RELAY, 3 * SECOND_NS);

        settle(&delivery, PostOutcome::Sent, 4 * SECOND_NS);

        assert_eq!(
            stored_subscription(recipient, browsers[0])
                .and_then(|ready_subscription| ready_subscription.unanswered_pushes),
            None
        );
    }

    /// The push service may answer after the worker has already taken the entry, and the
    /// taking is the answer.
    #[test]
    fn a_push_answered_before_the_push_service_replied_is_not_counted() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        take_oldest(recipient, browsers[0]);

        settle(&delivery, PostOutcome::Sent, 2 * SECOND_NS);

        assert_eq!(
            stored_subscription(recipient, browsers[0])
                .and_then(|ready_subscription| ready_subscription.unanswered_pushes),
            None
        );
    }

    #[test]
    fn a_failed_wake_up_removes_the_entry_it_announced() {
        for outcome in [
            PostOutcome::RateLimited,
            PostOutcome::RelayError,
            PostOutcome::Rejected,
        ] {
            setup();
            let (recipient, browsers) = subscribed_recipient(1);
            submit(recipient, 7, 10 * SECOND_NS);
            submit(recipient, 8, 10 * SECOND_NS);
            let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

            settle(&deliveries[1], outcome, 0);

            assert_eq!(queued(recipient, browsers[0]), vec![7], "{outcome:?}");
            assert!(stored_subscription(recipient, browsers[0]).is_some());
        }
    }

    #[test]
    fn a_relay_that_lost_the_subscription_takes_the_registration_and_the_entry_it_announced() {
        setup();
        let (recipient, browsers) = subscribed_recipient(2);
        submit(recipient, 7, 10 * SECOND_NS);
        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        settle(&deliveries[0], PostOutcome::Gone, 0);

        assert!(stored_subscription(recipient, browsers[0]).is_none());
        assert!(queued(recipient, browsers[0]).is_empty());
        assert!(stored_subscription(recipient, browsers[1]).is_some());
        assert_eq!(queued(recipient, browsers[1]), vec![7]);
    }

    #[test]
    fn a_gone_app_endpoint_is_forgotten_though_the_browser_registered_its_own() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(1);
        let app = route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        assert_eq!(delivery.target, DeliveryTarget::App(app));
        assert_eq!(delivery.endpoint, APP_RELAY);
        subscribe(recipient, browsers[0], RELAY, SECOND_NS);

        settle(&delivery, PostOutcome::Gone, 0);

        assert_eq!(stored_app(app), None);
        assert!(stored_subscription(recipient, browsers[0]).is_some());
    }

    #[test]
    fn a_gone_app_endpoint_is_forgotten_though_the_browser_switched_apps() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(1);
        let (other, other_browsers) = anchor_with_browsers(1);
        let app = route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        route_through_an_app(other, other_browsers[0], 9, None);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        route_through_an_app(recipient, browsers[0], 8, Some(OTHER_APP_RELAY));

        settle(&delivery, PostOutcome::Gone, 0);

        assert_eq!(stored_app(app), None);
        assert_eq!(anchor(other).notification_app(other_browsers[0]), None);
    }

    /// A browser has one route: pointing at a record takes the address it registered for
    /// itself, so the pass wakes it at the record's and there is no own address left for
    /// a `Gone` to come back about.
    #[test]
    fn pointing_at_an_app_takes_over_from_the_browsers_own_address() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        let browser = browsers.first().copied().expect("one browser");
        let app = route_through_an_app(recipient, browser, 9, Some(APP_RELAY));
        submit(recipient, 7, 10 * SECOND_NS);

        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);

        assert_eq!(delivery.target, DeliveryTarget::App(app));
        assert_eq!(delivery.endpoint, APP_RELAY);
        assert!(stored_subscription(recipient, browser).is_none());
    }

    #[test]
    fn one_pass_wakes_an_app_routed_entry_and_a_self_registered_one() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(2);
        let app = route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        subscribe(recipient, browsers[1], RELAY, 0);
        submit(recipient, 7, 10 * SECOND_NS);

        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        assert_eq!(
            deliveries
                .iter()
                .map(|one| (one.browser_id, one.target, one.endpoint.as_str()))
                .collect::<Vec<_>>(),
            vec![
                (browsers[0], DeliveryTarget::App(app), APP_RELAY),
                (browsers[1], DeliveryTarget::Browser, RELAY),
            ]
        );
        assert_eq!(queued(recipient, browsers[0]), vec![7]);
        assert_eq!(queued(recipient, browsers[1]), vec![7]);
    }

    /// Two identities' browsers can point at one Home Screen app, and they share its
    /// registration. A refresh has to land on both wake-ups: the header names the sender
    /// key the material was derived against, so a stale copy left on the second would
    /// seal against a key its own header does not name, which the browser silently
    /// fails to open.
    #[test]
    fn a_refresh_reaches_every_wake_up_through_one_app() {
        setup();
        let app = {
            let (first, browsers) = anchor_with_browsers(1);
            let app = route_through_an_app(first, browsers[0], 9, Some(APP_RELAY));
            submit(first, 7, 10 * SECOND_NS);
            app
        };
        let (second, browsers) = anchor_with_browsers(1);
        route_through_an_app(second, browsers[0], 9, None);
        submit(second, 7, 10 * SECOND_NS);

        let mut deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        assert_eq!(deliveries.len(), 2, "one wake-up per identity");
        assert!(
            deliveries
                .iter()
                .all(|delivery| delivery.target == DeliveryTarget::App(app)),
            "both through the one app"
        );
        let before = deliveries[0].sealing.clone();

        seal_pass(&mut deliveries, &[3u8; 32], 2 * SECOND_NS);

        let first = deliveries[0].sealing.clone();
        let second = deliveries[1].sealing.clone();
        assert_ne!(first, before, "the pass refreshed the registration");
        assert_eq!(
            first, second,
            "and both wake-ups carry what it refreshed to"
        );
        assert!(
            deliveries.iter().all(|delivery| delivery.body.is_some()),
            "both sealed"
        );
    }

    /// Whether a Home Screen app has called is the whole of the evidence that it is still
    /// installed: deleting one tells the canister nothing and the push service goes on
    /// accepting wake-ups for it. A pass refreshing what that app seals with is this
    /// canister's own work, so it must not look like the app was heard from, or no probe
    /// could ever go unanswered and a deleted app would never be found out.
    #[test]
    fn refreshing_an_app_does_not_say_the_app_called() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(1);
        let app_id = route_through_an_app(recipient, browsers[0], 9, Some(APP_RELAY));
        submit(recipient, 7, 10 * SECOND_NS);
        let before = crate::notifications::webpush::fixtures::app(app_id).last_used_ns;

        let mut deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        assert_eq!(deliveries.len(), 1);
        let sealed_with = deliveries[0].sealing.clone();
        seal_pass(&mut deliveries, &[3u8; 32], 5 * SECOND_NS);

        assert_ne!(
            deliveries[0].sealing.clone(),
            sealed_with,
            "the pass refreshed what the app seals with"
        );
        assert_eq!(
            crate::notifications::webpush::fixtures::app(app_id).last_used_ns,
            before,
            "and said nothing about the app having called"
        );
    }

    /// Each wake-up in a pass gets its own salt, since the key and the nonce both follow
    /// from it and two payloads under one would share a keystream.
    #[test]
    fn two_wake_ups_in_one_pass_are_sealed_under_different_salts() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(2);
        subscribe(recipient, browsers[0], RELAY, 0);
        subscribe(recipient, browsers[1], ROTATED, 0);
        submit(recipient, 7, 10 * SECOND_NS);

        let mut deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        seal_pass(&mut deliveries, &[3u8; 32], 2 * SECOND_NS);

        let salts: Vec<Vec<u8>> = deliveries
            .iter()
            .map(|delivery| delivery.body.clone().expect("sealed")[..16].to_vec())
            .collect();
        assert_eq!(salts.len(), 2);
        assert_ne!(salts[0], salts[1]);
    }

    /// The check after the draw covers every registration the pass planned for, past
    /// the few it rotates.
    #[test]
    fn wake_ups_past_the_rotation_limit_whose_registrations_were_replaced_are_not_posted() {
        setup();
        let (recipient, browsers) = anchor_with_browsers(9);
        for (index, browser) in browsers.iter().enumerate() {
            subscribe(recipient, *browser, &format!("{RELAY}/{index}"), 0);
        }
        submit(recipient, 7, 10 * SECOND_NS);
        let mut deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        assert_eq!(deliveries.len(), 9);
        for (index, browser) in browsers.iter().enumerate() {
            subscribe(
                recipient,
                *browser,
                &format!("{ROTATED}/{index}"),
                SECOND_NS,
            );
        }

        let superseded_indices = seal_pass(&mut deliveries, &[0u8; 32], 2 * SECOND_NS);

        assert_eq!(superseded_indices, (0..9).collect::<BTreeSet<usize>>());
        assert!(deliveries.iter().all(|delivery| delivery.body.is_none()));
    }

    /// The pass draws its randomness between planning and sealing, and a subscribe can
    /// land in between. What it planned is not sealed for the new keys nor posted to the
    /// old address, and its entry stays for whatever wakes the browser next.
    #[test]
    fn a_wake_up_whose_registration_was_replaced_before_sealing_is_not_posted() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let mut deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        subscribe(recipient, browsers[0], ROTATED, SECOND_NS);
        let replacement = stored_subscription(recipient, browsers[0]);

        let superseded_indices = seal_pass(&mut deliveries, &[0u8; 32], 2 * SECOND_NS);

        assert_eq!(superseded_indices, BTreeSet::from([0]));
        assert!(deliveries.iter().all(|delivery| delivery.body.is_none()));
        assert_eq!(stored_subscription(recipient, browsers[0]), replacement);
        for delivery in &deliveries {
            settle(delivery, PostOutcome::Superseded, 0);
        }
        assert_eq!(queued(recipient, browsers[0]), vec![7]);
    }

    #[test]
    fn a_late_gone_for_an_old_endpoint_leaves_the_new_registration() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        subscribe(recipient, browsers[0], ROTATED, SECOND_NS);

        settle(&delivery, PostOutcome::Gone, 0);

        assert_eq!(
            stored_subscription(recipient, browsers[0])
                .map(|registered| registered.endpoint.into_string()),
            Some(ROTATED.to_string())
        );
    }

    #[test]
    fn a_failed_wake_up_whose_entry_was_taken_removes_nothing() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        for notification_id in [7, 8, 9] {
            submit(recipient, notification_id, 10 * SECOND_NS);
        }
        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        take_oldest(recipient, browsers[0]);

        settle(&deliveries[0], PostOutcome::RelayError, 0);

        // 8 and 9 were each named by a wake-up of their own, so the failure of the one
        // that named 7 says nothing about them.
        assert_eq!(queued(recipient, browsers[0]), vec![8, 9]);
    }

    #[test]
    fn a_failed_wake_up_past_its_deadline_removes_nothing_more() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        submit(recipient, 8, 20 * SECOND_NS);
        let deliveries = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);
        take_oldest(recipient, browsers[0]);

        settle(&deliveries[0], PostOutcome::RelayError, 0);

        assert_eq!(queued(recipient, browsers[0]), vec![8]);
    }

    #[test]
    fn a_failed_wake_up_for_an_old_endpoint_removes_nothing_from_the_new_one() {
        setup();
        let (recipient, browsers) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        let delivery = plan_pass(MAX_POSTS_PER_PASS, SECOND_NS).remove(0);
        subscribe(recipient, browsers[0], ROTATED, SECOND_NS);
        submit(recipient, 8, 10 * SECOND_NS);
        plan_pass(MAX_POSTS_PER_PASS, SECOND_NS);

        settle(&delivery, PostOutcome::RelayError, 0);

        assert_eq!(queued(recipient, browsers[0]), vec![7, 8]);
    }

    #[test]
    fn a_404_and_a_410_both_mean_the_subscription_is_gone() {
        assert_eq!(PostOutcome::of_status(404), PostOutcome::Gone);
        assert_eq!(PostOutcome::of_status(410), PostOutcome::Gone);
    }

    #[test]
    fn every_other_answer_lands_in_its_outcome() {
        for (status, outcome) in [
            (200, PostOutcome::Sent),
            (201, PostOutcome::Sent),
            (429, PostOutcome::RateLimited),
            (400, PostOutcome::RelayError),
            (403, PostOutcome::RelayError),
            (500, PostOutcome::RelayServerError),
            (503, PostOutcome::RelayServerError),
        ] {
            assert_eq!(PostOutcome::of_status(status), outcome, "status {status}");
        }
    }

    #[test]
    fn post_outcomes_are_tallied_by_kind() {
        let before = post_outcomes();

        for outcome in [
            PostOutcome::Sent,
            PostOutcome::Sent,
            PostOutcome::Gone,
            PostOutcome::RateLimited,
            PostOutcome::RelayError,
            PostOutcome::Rejected,
        ] {
            record_post_outcome(outcome);
        }

        assert_eq!(
            post_outcomes(),
            PostOutcomes {
                sent: before.sent + 2,
                gone: before.gone + 1,
                rate_limited: before.rate_limited + 1,
                relay_error: before.relay_error + 1,
                rejected: before.rejected + 1,
            }
        );
    }

    #[test]
    fn the_first_pass_after_a_quiet_spell_runs_at_once() {
        assert_eq!(delay_until_next_pass(None, 5 * SECOND_NS), Duration::ZERO);
        assert_eq!(
            delay_until_next_pass(Some(SECOND_NS), 5 * SECOND_NS),
            Duration::ZERO
        );
    }

    #[test]
    fn a_pass_follows_the_last_one_by_an_interval() {
        assert_eq!(
            delay_until_next_pass(Some(SECOND_NS), SECOND_NS + 300_000_000),
            Duration::from_millis(700)
        );
    }

    #[test]
    fn scheduling_while_a_pass_is_due_arms_nothing_more() {
        PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));

        schedule_pass(SECOND_NS);
        schedule_pass(SECOND_NS + 1);

        assert_eq!(
            PASS_SCHEDULE.with(Cell::get),
            PassSchedule {
                due_at_ns: Some(SECOND_NS),
                last_started_ns: None,
                armed: 1,
            }
        );
    }

    #[test]
    fn a_pass_that_never_ran_is_armed_again_once_overdue() {
        PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));
        schedule_pass(SECOND_NS);

        schedule_pass(3 * SECOND_NS);

        assert_eq!(PASS_SCHEDULE.with(Cell::get).due_at_ns, Some(3 * SECOND_NS));
    }

    /// Otherwise a timer that was only late runs beside the one that replaced it, and
    /// both keep arming.
    #[test]
    fn a_timer_armed_before_a_re_arm_runs_no_pass() {
        setup();
        PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);
        schedule_pass(SECOND_NS);
        schedule_pass(3 * SECOND_NS);

        run_pass(1, 3 * SECOND_NS);

        assert_eq!(still_in_backlog(3 * SECOND_NS), 1);
        assert_eq!(PASS_SCHEDULE.with(Cell::get).due_at_ns, Some(3 * SECOND_NS));

        run_pass(2, 3 * SECOND_NS);

        assert_eq!(still_in_backlog(3 * SECOND_NS), 0);
    }

    #[test]
    fn a_pass_that_leaves_work_behind_schedules_the_next_one() {
        setup();
        PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));
        for _ in 0..4 {
            let (recipient, _) = subscribed_recipient(1);
            for notification_id in 0..20 {
                submit(recipient, notification_id, 10 * SECOND_NS);
            }
        }

        run_pass(0, SECOND_NS);

        assert_eq!(
            PASS_SCHEDULE.with(Cell::get),
            PassSchedule {
                due_at_ns: Some(2 * SECOND_NS),
                last_started_ns: Some(SECOND_NS),
                armed: 1,
            }
        );
    }

    #[test]
    fn a_pass_that_empties_the_backlog_schedules_nothing() {
        setup();
        PASS_SCHEDULE.with(|schedule| schedule.set(PassSchedule::default()));
        let (recipient, _) = subscribed_recipient(1);
        submit(recipient, 7, 10 * SECOND_NS);

        run_pass(0, SECOND_NS);

        assert_eq!(PASS_SCHEDULE.with(Cell::get).due_at_ns, None);
        assert_eq!(still_in_backlog(SECOND_NS), 0);
    }

    #[test]
    fn every_urgency_has_its_rfc_8030_spelling() {
        let spellings: Vec<&str> = [
            Urgency::High,
            Urgency::Normal,
            Urgency::Low,
            Urgency::VeryLow,
        ]
        .iter()
        .map(urgency_header)
        .collect();

        assert_eq!(spellings, vec!["high", "normal", "low", "very-low"]);
    }
}
