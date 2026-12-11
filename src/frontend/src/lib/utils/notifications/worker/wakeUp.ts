/**
 * What the service worker does with a Web Push wake-up.
 *
 * A wake-up names one entry of one browser's inbox. Showing an app's own text takes a
 * delegation Internet Identity signs for that app and account, so a worker holding none
 * shows a placeholder and replaces it once the mint lands.
 */

import {
  Actor,
  HttpAgent,
  RejectError,
  type ActorSubclass,
  type Identity,
} from "@icp-sdk/core/agent";
import { Principal } from "@icp-sdk/core/principal";
import { idlFactory as internetIdentityIDL } from "$lib/generated/internet_identity_idl";
import type {
  _SERVICE,
  NotShownReason,
  NotificationToShow,
} from "$lib/generated/internet_identity_types";
import { signingIdentities, type SigningIdentity } from "../signingIdentities";
import { config } from "../workerConfig";
import { fetchAppMetadata, logoAsDataUrl } from "$lib/utils/appMetadata";
import {
  fetchNotificationContent,
  reportNotificationReceived,
} from "./appNotifications";
import { allowedLink, fetchAlternativeOrigins } from "./notificationLink";
import { loadPullIdentity, mintPullIdentity } from "./pullDelegation";
import { dataOf, refOf, tagOf, type NotificationRef } from "./notificationRef";
import { isTheApp } from "./openTarget";
import { recordShown, shownRecently } from "./recentlyShown";
import { identityNotificationText } from "./identityNotification";
import { NOTIFICATION_APP_PATH } from "../appPath";

/** Measured on a phone, the mint took 3.25 seconds; a shorter deadline spends the placeholder on every ordinary notification.
 *  Eight seconds is well inside the budget a push handler gets. */
const MINT_DEADLINE_MS = 8_000;

/** The sweep asks every app that has something on screen whether it still wants it, and
 *  one that cannot answer must not hold up a notification from another. Closing a stale
 *  banner late costs nothing, so this is short. */
const SWEEP_DEADLINE_MS = 2_000;

/** The most apps the sweep asks at once, so a screen full of notifications cannot crowd
 *  out the calls the wake-up's own notification makes. */
const MAX_SWEEP_CALLS = 4;

class DeadlineError extends Error {
  constructor(deadlineMs: number) {
    super(`no answer within ${deadlineMs}ms`);
  }
}

/** The work itself carries on. */
const withDeadline = <T>(work: Promise<T>, deadlineMs: number): Promise<T> =>
  Promise.race([
    work,
    new Promise<never>((_, reject) =>
      setTimeout(() => reject(new DeadlineError(deadlineMs)), deadlineMs),
    ),
  ]);

/** Shown until the delegation that reads the app's own text has been minted. */
const PLACEHOLDER_TITLE = "Internet Identity";
const PLACEHOLDER_TAG = "internet-identity";
const PLACEHOLDER_BODY = "You have a new notification.";

/** What a `userVisibleOnly` subscription owes the user where nothing better can be
 *  shown. */
export const showPlaceholder = async (
  registration: ServiceWorkerRegistration,
): Promise<void> => {
  await closeUnder(registration, [PLACEHOLDER_TAG]);
  await registration.showNotification(PLACEHOLDER_TITLE, {
    body: PLACEHOLDER_BODY,
    tag: PLACEHOLDER_TAG,
  });
  await recordShown();
};

export interface WakeUpContext {
  /** Owns the notifications it shows. */
  registration: ServiceWorkerRegistration;
  // Both injected so a test can answer for them.
  signing?: () => Promise<SigningIdentity[]>;
  internetIdentity?: (
    signing: SigningIdentity,
  ) => Promise<ActorSubclass<_SERVICE>>;
}

/** What the sealed payload carries, which is all a woken worker has to go on. */
export interface InboxEntryId {
  anchorNumber: bigint;
  browserId: number;
  inboxNotificationId: bigint;
}

/** What the push carried, or `undefined` where it carried nothing this worker can use. */
export const entryIdFrom = (
  data: PushMessageData | null,
): InboxEntryId | undefined => {
  try {
    const payload: unknown = data?.json();
    if (payload === null || typeof payload !== "object") {
      return undefined;
    }
    const { anchor_number, browser_id, inbox_notification_id } =
      payload as Record<string, unknown>;
    if (
      typeof anchor_number !== "number" ||
      typeof browser_id !== "number" ||
      typeof inbox_notification_id !== "number"
    ) {
      return undefined;
    }
    return {
      anchorNumber: BigInt(anchor_number),
      browserId: browser_id,
      inboxNotificationId: BigInt(inbox_notification_id),
    };
  } catch {
    return undefined;
  }
};

/** An entry, as the canister answered for it. */
interface InboxEntry {
  actor: ActorSubclass<_SERVICE>;
  identityNumber: bigint;
  notification: NotificationToShow;
  id: InboxEntryId;
}

/** Nothing on screen waits on these: a notification shown a consensus round late is one
 *  iOS holds against the worker. Settled before the handler returns. */
const backgroundCalls = () => {
  const started: Promise<unknown>[] = [];
  return {
    start: (call: Promise<unknown>): void => {
      started.push(call.catch(() => undefined));
    },
    settled: (): Promise<unknown> => Promise.all(started),
  };
};

type BackgroundCalls = ReturnType<typeof backgroundCalls>;

const internetIdentityActor = ({
  identity,
}: SigningIdentity): Promise<ActorSubclass<_SERVICE>> =>
  Promise.resolve(
    Actor.createActor<_SERVICE>(internetIdentityIDL, {
      agent: HttpAgent.createSync({
        ...config.agentOptions,
        identity,
        retryTimes: 0,
      }),
      canisterId: Principal.fromText(config.canisterId),
    }),
  );

/** `notShown` says how the app failed to give the content, so Internet Identity counts
 *  the notification as lost rather than shown. */
const removeEntry = (
  actor: ActorSubclass<_SERVICE>,
  id: InboxEntryId,
  notShown?: NotShownReason,
): Promise<unknown> =>
  actor.browser_remove_notification({
    anchor_number: id.anchorNumber,
    browser_id: id.browserId,
    inbox_notification_id: id.inboxNotificationId,
    not_shown: notShown === undefined ? [] : [notShown],
  });

/** A canister that answered with a reject or a trap rejected the call; anything else
 *  never got an answer. */
const notShownReasonOf = (error: unknown): NotShownReason =>
  error instanceof RejectError
    ? { PayloadRejected: null }
    : { PayloadUnreachable: null };

/** A query: nothing the canister remembers having answered. */
const fetchEntry = async (
  context: WakeUpContext,
  signing: SigningIdentity,
  id: InboxEntryId,
  background: BackgroundCalls,
): Promise<InboxEntry | undefined> => {
  const actor = await (context.internetIdentity ?? internetIdentityActor)(
    signing,
  );
  const found = await actor.browser_get_notification({
    anchor_number: id.anchorNumber,
    browser_id: id.browserId,
    inbox_notification_id: id.inboxNotificationId,
  });
  if ("Err" in found) {
    return undefined;
  }
  const notification = found.Ok.notification[0];
  if (notification === undefined) {
    // Expired or already gone. Removing it lets Internet Identity count one that expired
    // as asked for too late; one already gone is no error.
    background.start(removeEntry(actor, id));
    return undefined;
  }
  return { actor, identityNumber: signing.identityNumber, notification, id };
};

const refFor = (
  identityNumber: bigint,
  notification: NotificationToShow,
): NotificationRef => ({
  identityNumber,
  // The worker's own key for a shown notification. Internet Identity's own names no
  // app, which an empty origin stands for here and nowhere else.
  origin: notification.origin[0] ?? "",
  accountNumber: notification.account_number[0],
  appCanisterId: notification.canister_id.toText(),
  id: notification.id,
});

/** iOS ignores `tag` entirely, so replacing a notification means closing it by hand, and the tags are compared here rather than by the browser. */
const closeUnder = async (
  registration: ServiceWorkerRegistration,
  tags: string[],
): Promise<void> => {
  for (const existing of await registration.getNotifications()) {
    if (tags.includes(existing.tag)) {
      existing.close();
    }
  }
};

/** Whether showing a notification under a tag replaces the one on screen under it.
 *  Apple's WebKit (Safari, and every browser on iOS and iPadOS) shows both, so there
 *  the one on screen is closed by hand first. */
const replacesByTag = (): boolean => {
  const userAgent = globalThis.navigator.userAgent;
  const isAppleWebKit =
    /AppleWebKit\//.test(userAgent) &&
    !/Chrome\/|Chromium\/|Edg\/|OPR\/|Android/.test(userAgent);
  return !isAppleWebKit;
};

/** What a notification says, and where acting on it takes the user. */
interface NotificationText {
  title: string;
  body?: string;
  url: string;
  icon?: string;
}

/**
 * Shows `text` under the tag of `ref`, after closing `replaced`: the copies on screen
 * it takes the place of. `isSilent` shows it without alerting the user.
 */
const show = async (
  { registration }: WakeUpContext,
  ref: NotificationRef,
  text: NotificationText,
  replaced: Notification[],
  { isSilent }: { isSilent: boolean },
): Promise<void> => {
  for (const copy of replaced) {
    copy.close();
  }
  await registration.showNotification(text.title, {
    body: text.body,
    icon: text.icon,
    tag: tagOf(ref),
    data: dataOf(ref, text.url, await isTheApp()),
    ...(isSilent ? { silent: true } : {}),
  });
  await recordShown();
};

/** Who the notification is from, as the app publishes it, falling back to the host
 *  name, which is the part no app can claim for itself. */
const senderOf = async (
  origin: string,
): Promise<{ name: string; icon?: string }> => {
  const hostname = new URL(origin).hostname;
  const metadata = await fetchAppMetadata(origin, logoAsDataUrl).catch(
    () => undefined,
  );
  return { name: metadata?.name ?? hostname, icon: metadata?.logo };
};

/**
 * What the wake-up found out about the notification it was sent for:
 *
 * - `live`: `text` is to be shown, and `onShown` reports it received to the app and
 *   spends the entry.
 * - `gone`: the app dismissed it or it expired, and the entry is spent. `dismissedText`
 *   is what a dismissed one says; one that expired has none.
 * - `minting`: the delegation that reads it was still being minted at
 *   `MINT_DEADLINE_MS`, and `late` is what the mint leads to.
 * - `unknown`: nothing to go on. The push named no entry this worker can read, or the
 *   app could not be asked.
 */
type OwnNotification =
  | {
      kind: "live";
      ref: NotificationRef;
      text: NotificationText;
      onShown: () => void;
    }
  | {
      kind: "gone";
      ref: NotificationRef;
      dismissedText?: () => Promise<NotificationText>;
    }
  | {
      kind: "minting";
      ref: NotificationRef;
      origin: string;
      late: Promise<SettledOwnNotification>;
    }
  | { kind: "unknown" };

/** An {@link OwnNotification} that no longer waits on a mint. */
type SettledOwnNotification = Exclude<OwnNotification, { kind: "minting" }>;

/** The app's text under its sender, with the link checked against the app's own
 *  origins. */
const publishedText = async (
  origin: string,
  { title, body, url }: { title: string; body?: string; url?: string },
): Promise<NotificationText> => {
  const [sender, alternativeOrigins] = await Promise.all([
    senderOf(origin),
    fetchAlternativeOrigins(origin),
  ]);
  return {
    // The sender leads the title: an app's own title and body are its text to write,
    // so the one line naming who sent it has to be somewhere the app cannot claim and
    // a platform showing a single body line cannot drop.
    title: `${sender.name} · ${title}`,
    body,
    icon: sender.icon,
    url: allowedLink({ url, origin, alternativeOrigins }),
  };
};

/** What the app published under this entry. */
const resolvePublished = async (
  entry: InboxEntry,
  ref: NotificationRef,
  origin: string,
  identity: Identity,
  background: BackgroundCalls,
): Promise<SettledOwnNotification> => {
  const call = {
    appCanisterId: entry.notification.canister_id,
    id: entry.notification.id,
    identity,
  };
  let content;
  try {
    content = await fetchNotificationContent(call);
  } catch (error) {
    // The app said nothing about what is on screen, so that stays. The entry goes with
    // the reason, since no later wake-up names it again.
    background.start(
      removeEntry(entry.actor, entry.id, notShownReasonOf(error)),
    );
    return { kind: "unknown" };
  }
  if (content === undefined) {
    background.start(removeEntry(entry.actor, entry.id));
    return { kind: "gone", ref };
  }

  const { title, body, url, dismissed } = content;
  if (dismissed) {
    background.start(removeEntry(entry.actor, entry.id));
    return {
      kind: "gone",
      ref,
      dismissedText: () => publishedText(origin, { title, body, url }),
    };
  }
  return {
    kind: "live",
    ref,
    text: await publishedText(origin, { title, body, url }),
    onShown: () => {
      background.start(reportNotificationReceived(call));
      background.start(removeEntry(entry.actor, entry.id));
    },
  };
};

/** Minting is raced against a deadline, not waited for: a worker that shows nothing is
 *  one the browser answers for. */
const resolveAppNotification = async (
  entry: InboxEntry,
  ref: NotificationRef,
  origin: string,
  background: BackgroundCalls,
): Promise<OwnNotification> => {
  const target = {
    origin,
    accountNumber: entry.notification.account_number[0],
  };
  const held = await loadPullIdentity({
    identityNumber: entry.identityNumber,
    target,
    nowMillis: Date.now(),
  });
  if (held !== undefined) {
    return await resolvePublished(entry, ref, origin, held, background);
  }

  const minting = mintPullIdentity({
    actor: entry.actor,
    identityNumber: entry.identityNumber,
    target,
  });
  background.start(minting);
  const minted = await withDeadline(minting, MINT_DEADLINE_MS).catch(
    (error: unknown) => {
      console.error(
        error instanceof DeadlineError
          ? `the delegation for ${origin} was still being minted after ${MINT_DEADLINE_MS}ms`
          : error,
      );
      return undefined;
    },
  );
  if (minted !== undefined) {
    return await resolvePublished(entry, ref, origin, minted, background);
  }

  const late = minting
    .catch(() => undefined)
    .then(async (lateIdentity): Promise<SettledOwnNotification> => {
      if (lateIdentity === undefined) {
        // Spent anyway: an entry left behind puts the inbox one behind for good.
        background.start(removeEntry(entry.actor, entry.id));
        return { kind: "unknown" };
      }
      return await resolvePublished(
        entry,
        ref,
        origin,
        lateIdentity,
        background,
      );
    });
  return { kind: "minting", ref, origin, late };
};

/** The notification a wake-up names, as far as it can be found out. Shows nothing. */
const resolveOwnNotification = async (
  context: WakeUpContext,
  signing: SigningIdentity[],
  id: InboxEntryId | undefined,
  background: BackgroundCalls,
): Promise<OwnNotification> => {
  if (id === undefined) {
    return { kind: "unknown" };
  }
  // A browser keeps a key per identity signed in; a Home Screen app's single key is
  // paired with every identity that claimed it.
  const signer = signing.find((one) => one.identityNumber === id.anchorNumber);
  if (signer === undefined) {
    return { kind: "unknown" };
  }
  const entry = await fetchEntry(context, signer, id, background).catch(
    () => undefined,
  );
  if (entry === undefined) {
    return { kind: "unknown" };
  }
  const ref = refFor(entry.identityNumber, entry.notification);

  const [event] = entry.notification.event;
  if (event !== undefined) {
    // Internet Identity's own: the words are written here, so there is nothing to mint.
    return {
      kind: "live",
      ref,
      text: { ...identityNotificationText(event), url: NOTIFICATION_APP_PATH },
      onShown: () => background.start(removeEntry(entry.actor, entry.id)),
    };
  }

  // Only Internet Identity's own carries no origin, and that returned just above.
  const [origin] = entry.notification.origin;
  if (origin === undefined) {
    return { kind: "unknown" };
  }
  return await resolveAppNotification(entry, ref, origin, background).catch(
    (): OwnNotification => ({ kind: "unknown" }),
  );
};

/** Whether the app behind `copy` answers that it is dismissed or expired. Only the
 *  app's own answer counts: an app that could not be asked has said nothing about what
 *  is on screen. */
const isDismissedCopy = async (copy: Notification): Promise<boolean> => {
  const ref = refOf(copy.data);
  if (ref === undefined) {
    return false;
  }
  try {
    const identity = await loadPullIdentity({
      identityNumber: ref.identityNumber,
      target: { origin: ref.origin, accountNumber: ref.accountNumber },
      nowMillis: Date.now(),
    });
    if (identity === undefined) {
      return false;
    }
    const content = await fetchNotificationContent({
      appCanisterId: Principal.fromText(ref.appCanisterId),
      id: ref.id,
      identity,
    });
    return content === undefined || content.dismissed;
  } catch {
    return false;
  }
};

/**
 * Asks the app behind each of `onScreen` whether that copy still needs attention, at
 * most `MAX_SWEEP_CALLS` at a time and for `SWEEP_DEADLINE_MS` in all, and hands
 * `onDismissed` each copy whose app answers that it does not, as the answer arrives.
 */
const sweepScreen = async (
  onScreen: Notification[],
  onDismissed: (copy: Notification) => void,
): Promise<void> => {
  const unasked = [...onScreen];
  let isOver = false;
  const askInTurn = async (): Promise<void> => {
    let copy = unasked.shift();
    while (copy !== undefined && !isOver) {
      if ((await isDismissedCopy(copy)) && !isOver) {
        onDismissed(copy);
      }
      copy = unasked.shift();
    }
  };
  const asking = Promise.all(
    Array.from({ length: MAX_SWEEP_CALLS }, () => askInTurn()),
  );
  await withDeadline(asking, SWEEP_DEADLINE_MS).catch(() => undefined);
  isOver = true;
};

/**
 * The copies a wake-up read off the screen, less the ones it has closed. Where
 * `isLastKept`, one copy stays on screen even once its app has dismissed it, so a
 * wake-up with nothing of its own to show has an app's notification to show again
 * rather than the placeholder.
 */
interface Screen {
  remaining: Set<Notification>;
  isLastKept: boolean;
}

/** Closes `copy` and takes it off `screen`, unless it is the one copy left on a screen
 *  whose `isLastKept` is set. */
const closeOnScreen = (screen: Screen, copy: Notification): void => {
  if (
    screen.isLastKept &&
    screen.remaining.size === 1 &&
    screen.remaining.has(copy)
  ) {
    return;
  }
  screen.remaining.delete(copy);
  copy.close();
};

/** `userVisibleOnly`, on a browser that replaces by tag: a wake-up that leaves nothing
 *  on screen and has shown nothing within the stamp of `shownRecently` owes the user
 *  something. */
const showPlaceholderWhereNothingStays = async (
  context: WakeUpContext,
  screen: Screen,
): Promise<void> => {
  if (screen.remaining.size > 0 || (await shownRecently())) {
    return;
  }
  await showPlaceholder(context.registration);
};

/**
 * On Apple's WebKit, for a wake-up with nothing of its own to show: once `sweeping`, the
 * sweep of the screen, has settled, shows the copy `screen` keeps again, silently and
 * under its own tag, or the placeholder where `screen` holds no copy. WebKit counts every
 * push event that calls `showNotification` nowhere as silent, whatever is on screen,
 * and removes all the origin's push subscriptions after three of them, a count it
 * never resets.
 */
const showAgainWhatStays = async (
  context: WakeUpContext,
  screen: Screen,
  sweeping: Promise<void>,
): Promise<void> => {
  await sweeping;
  const keptCopy = [...screen.remaining].at(-1);
  if (keptCopy === undefined) {
    await showPlaceholder(context.registration);
    return;
  }
  keptCopy.close();
  await context.registration.showNotification(keptCopy.title, {
    body: keptCopy.body,
    icon: keptCopy.icon !== "" ? keptCopy.icon : undefined,
    tag: keptCopy.tag,
    data: keptCopy.data,
    silent: true,
  });
  await recordShown();
};

/** Shows what the mint that missed its deadline led to, in place of the placeholder
 *  shown under the tag of `ref`. */
const showLate = async (
  context: WakeUpContext,
  ref: NotificationRef,
  late: SettledOwnNotification,
): Promise<void> => {
  const { registration } = context;
  const tag = tagOf(ref);
  switch (late.kind) {
    case "live": {
      // The placeholder was shown after the screen was read, so where the tag does not
      // replace it, it is looked up again to be closed.
      const replaced = replacesByTag()
        ? []
        : await registration.getNotifications({ tag });
      await show(context, ref, late.text, replaced, { isSilent: false });
      late.onShown();
      return;
    }
    case "gone":
      await closeUnder(registration, [tag]);
      return;
    case "unknown":
      // The placeholder stays: nothing better is coming for this entry.
      return;
  }
};

/**
 * The text a `gone` own notification is shown again with, without alerting, on Apple's
 * WebKit, which holds a push that shows nothing against the worker. `undefined` where
 * `own` is not `gone`, where the browser is not Apple's WebKit, or where the app has no
 * text for it: such a notification is only closed.
 */
const goneTextOf = async (
  own: OwnNotification,
): Promise<NotificationText | undefined> => {
  if (own.kind !== "gone" || replacesByTag()) {
    return undefined;
  }
  return await own.dismissedText?.().catch(() => undefined);
};

/**
 * Puts the wake-up's own notification on screen as `own` says, given `goneText`, the
 * text {@link goneTextOf} found for it, `ownCopies`, the copies on screen under its
 * tag, `screen`, the copies the wake-up has not closed, and `sweeping`, the sweep of the
 * screen. A `gone` notification without `goneText` has had its copies closed already.
 * On Apple's WebKit, every outcome calls `showNotification`.
 */
const showOwnNotification = async (
  context: WakeUpContext,
  own: OwnNotification,
  goneText: NotificationText | undefined,
  ownCopies: Notification[],
  screen: Screen,
  sweeping: Promise<void>,
): Promise<void> => {
  // The placeholder an earlier wake-up showed carries a tag of its own.
  const placeholders = [...screen.remaining].filter(
    (copy) => copy.tag === PLACEHOLDER_TAG,
  );
  const replaced = [...(replacesByTag() ? [] : ownCopies), ...placeholders];
  switch (own.kind) {
    case "live":
      await show(context, own.ref, own.text, replaced, { isSilent: false });
      own.onShown();
      return;
    case "minting":
      await show(
        context,
        own.ref,
        { title: PLACEHOLDER_TITLE, body: PLACEHOLDER_BODY, url: own.origin },
        replaced,
        { isSilent: false },
      );
      // Finished under this wake-up rather than the one the canister posts when a
      // delegation is minted: a browser gets one of those per delegation lifetime, and
      // a failed post is not returned.
      await showLate(context, own.ref, await own.late);
      return;
    case "gone":
      if (goneText !== undefined) {
        await show(context, own.ref, goneText, replaced, { isSilent: true });
        return;
      }
      if (!replacesByTag()) {
        await showAgainWhatStays(context, screen, sweeping);
      }
      return;
    case "unknown":
      if (replacesByTag()) {
        await showPlaceholderWhereNothingStays(context, screen);
        return;
      }
      await showAgainWhatStays(context, screen, sweeping);
      return;
  }
};

/**
 * One wake-up: show what it named, and close what no longer needs attention.
 *
 * The screen is read once, before anything is shown. The wake-up's own notification is
 * resolved first, while the sweep asks the apps behind the other copies on screen
 * whether they still need attention. Once the own notification is resolved, it is shown
 * or closed together with the copies the sweep has answered for by then. Answers that
 * arrive later close their copies as they come, and change nothing about the wake-up's
 * own notification. On Apple's WebKit, every wake-up calls `showNotification`. One
 * with nothing of its own to show never closes the last copy on screen: of the copies
 * it would close, one stays, and once the sweep has settled that copy is shown again
 * silently, or the placeholder where the screen holds none.
 */
export const onWakeUp = async (
  context: WakeUpContext,
  /** Absent where the wake-up carried nothing, which leaves nothing to ask for. */
  id: InboxEntryId | undefined,
): Promise<void> => {
  const signing = await (context.signing ?? signingIdentities)();
  const background = backgroundCalls();

  // Started before the sweep, so the sweep's calls never hold it up.
  const resolving = resolveOwnNotification(context, signing, id, background);

  // Read once, before anything is shown, and never after. Chrome reconciles its own
  // record of what is on screen when the registration is enumerated, and an
  // enumeration that lands before the browser has displayed a notification it was
  // just given drops that notification from the record while the system goes on
  // showing it. What is left is a banner whose click reaches nothing.
  const onScreen = await context.registration.getNotifications();

  const dismissedEarly = new Set<Notification>();
  let decision: { ownTag?: string; screen: Screen } | undefined = undefined;
  const sweeping = sweepScreen(onScreen, (copy) => {
    if (decision === undefined) {
      dismissedEarly.add(copy);
      return;
    }
    if (copy.tag !== decision.ownTag) {
      closeOnScreen(decision.screen, copy);
    }
  });
  background.start(sweeping);

  const own = await resolving;
  const goneText = await goneTextOf(own);
  const ownTag = own.kind === "unknown" ? undefined : tagOf(own.ref);
  const isShowingOwn =
    own.kind === "live" || own.kind === "minting" || goneText !== undefined;
  const screen: Screen = {
    remaining: new Set(onScreen),
    isLastKept: !replacesByTag() && !isShowingOwn,
  };
  decision = { ownTag, screen };

  const ownCopies = onScreen.filter((copy) => copy.tag === ownTag);
  const isOwnClosed = own.kind === "gone" && goneText === undefined;
  for (const copy of onScreen) {
    const isClosed =
      copy.tag === ownTag ? isOwnClosed : dismissedEarly.has(copy);
    if (isClosed) {
      closeOnScreen(screen, copy);
    }
  }
  await showOwnNotification(
    context,
    own,
    goneText,
    ownCopies,
    screen,
    sweeping,
  );

  await background.settled();
};
