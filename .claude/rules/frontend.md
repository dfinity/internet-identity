---
paths:
  - "src/frontend/**"
---

# Frontend

`fe/bundle-size` The frontend ships inside the II frontend canister wasm, which has a hard size cap. Don't add large libraries, and check the cost of any new dependency. List every added, removed or changed dependency in the PR description with its reason (see `scripts-and-ci.md`).

## Design system and styling

- `fe/design-tokens` Use Tailwind design-token classes, never hardcoded values: `bg-bg-primary`, `text-text-tertiary`, `border-border-secondary`, not `bg-[#ecfdf3]`; `rounded-lg`/`rounded-xl`/`rounded-full`, not `rounded-[10px]`. Avoid arbitrary bracket values when a token exists. Use `rem`, not `px`.
- `fe/tailwind-v4` Tailwind is v4: the important modifier is a suffix (`size-3!`) and CSS variables are `max-h-(--x)`. Reject review suggestions in v3 syntax.
- `fe/reuse-ui-components` Check `src/frontend/src/lib/components/ui/` for an existing component before writing markup, and fix a bug in the shared component, not at one call site.
- `fe/no-one-off-variants` Don't push one-off variants into the design system: extend `btn` and friends with classes at the call site.
- `fe/class-arrays` Build class lists as arrays (`class={["...", isActive && "..."]}`) grouped by concern, never template strings.
- `fe/logical-properties` Use logical properties (`ms-*`, `pe-*`, `start-*`, `text-start`) instead of left/right: the UI supports RTL languages.
- `fe/component-owns-styling` A reusable component owns its own padding, radius, text size and color; it never relies on the parent's font size. Outer spacing is the parent's job (`gap`).
- `fe/icon-size-classes` Size icons with `size-*` classes.
- `fe/semantic-html` Use semantic HTML: `<p>` is text only (never a flex container), `<li>` sits directly in a `<ul>`, no interactive content inside `<button>`.
- `fe/match-design` Match the design exactly, and don't restyle parts the task didn't cover.

## Buttons

- `fe/no-icon-colors-in-buttons` Never put color classes (e.g. `text-fg-quaternary`) on icons inside `btn` elements; the button handles icon color across hover, focus and disabled states. Only add sizing (`size-5`).
- `fe/no-button-rounding` Don't add `rounded-*` to `btn` elements unless asked or in the design. Exception: a standalone `btn-icon` (not in a row of icon buttons) gets `rounded-full`.
- `fe/danger-modifier` `btn-danger` is a modifier next to the variant: `btn btn-tertiary btn-danger`, not `btn btn-tertiary-danger`.

## Svelte

- `fe/runes-only` Svelte 5 runes only (`$props`, `$state`, `$derived`, `$effect`); no `export let`. Use `SvelteMap`/`SvelteSet` for reactive collections.
- `fe/snippet-const` When a derived value is used only inside one snippet, use `{@const}` in the snippet rather than a script-level `$derived`, and reference the snippet's parameter.
- `fe/store-syntax` Use `$store`, not `get(store)`, in `.svelte` files.
- `fe/logic-in-flows` Keep business logic in the flow or store (`*.svelte.ts` flows, `lib/stores`); components render and forward events. Give child components presentational props (`isOpen`, `onRemove`), not the parent's state or whole service objects. Callbacks pass data, not functions.
- `fe/async-callback-promise` Type an action callback prop that does async work as returning a `Promise` (`onSubmit: (recoveryPhrase: string[]) => Promise<void>`), and keep `() => void` for one that completes at once. The component awaits the promise to show progress and block repeat actions: set an `is*` state, `await` the callback in `try`/`finally`, and disable the control and show a spinner meanwhile. The parent doesn't pass a separate loading prop. The parent handles the error itself (message, retry, routing). The component only learns that the promise rejected, not why, and may reflect that visually where it helps, for example by resetting the button or marking the field invalid.
- `fe/named-handlers` Extract non-trivial inline handlers into named `handle*` functions.
- `fe/form-onsubmit` Submit forms through one path: `<form onsubmit>`.
- `fe/unique-each-keys` Use unique `{#each}` keys (compound when needed).
- `fe/template-comments` Template comments: only the non-obvious why (constraint, bug avoided, visual intent). Never paraphrase the utility classes or describe what is rendered.

## Lifecycle and async

- `fe/clean-up-async` Clean up every timer, RAF, observer, listener, poll loop and in-flight request in the `$effect` cleanup or `onDestroy`, and on dialog close. Use `AbortController` and honour the signal in every await.
- `fe/reset-in-finally` Reset loading and submitting flags in `finally`. Disable a control while its write runs, and ignore stale async results through the `AbortController` signal of `fe/clean-up-async`, never a hand-rolled counter, epoch or token.
- `fe/reload-after-write` Page data comes from SvelteKit loaders, and a write is followed by `invalidate`/`invalidateAll()` to reload it. Choose per case between a progress indicator and an optimistic update:
  - Progress indicator: typical for dialog submissions. Disable the control and show a spinner until the write settles (see the async callback rule under Svelte).
  - Optimistic update: for something that should feel instant, like a toggle. Assign the next state to the `$derived` that reads the loader data, run the write, then invalidate. When the loader data comes back, the `$derived` recomputes from it: on success it matches, on failure it rolls back on its own. Don't write rollback code. Still show the error.

  Updating the UI only after the write resolves is not an optimistic update.
- `fe/reset-request-state` Reset per-request store state, and don't render until async-derived state is ready.
- `fe/open-popups-synchronously` Open popups and tabs synchronously inside the click handler; do the async work after.
- `fe/await-cleanup-before-navigation` Wait for async cleanup to finish before navigating away.

## Errors

- `fe/throw-canister-error` Unwrap canister results with `.then(throwCanisterError)` and check with `isCanisterError`; never `"Err" in result` and never fabricate a canister error. Legacy exception: the MCP methods (`get_mcp_registration_delegation` and the other `mcp_*` methods) return `Err : text`, which `throwCanisterError` can't wrap, so they unwrap with `throwTextCanisterError`. New methods return variant errors (`candid/result-variant`), so they never need it.
- `fe/route-async-errors` Route every async failure to the user-visible path (`handleError` / the flow's `onError`), the way the delegation handler does. `console.error` alone is not handling.
- `fe/no-silent-catch` `void promise.catch(...)` that drops an error needs a comment saying why; otherwise let it propagate. When the error is unused, write bare `catch { ... }`.
- `fe/retry-transient-only` Retry only transient failures (network, 408, 429, 5xx), and a query that reads what an update just changed (`fe/retry-read-after-update`).
- `fe/retry-read-after-update` A query that reads state an update call just changed goes through `retryFor`, such as a `get_*_delegation` after its `prepare_*`: the query can reach a replica that has not applied the update yet, and answers as if it never happened. Where the update's own answer already holds the change, take it from there and merge it into what the query returned instead.
- `fe/disable-known-failures` Disable an action the UI already knows will fail rather than erroring after the click.

## TypeScript

- `fe/no-casts` Never use `as` casts or `!` non-null assertions; narrow with guards and early returns, or restructure. Type props so misuse can't compile (discriminated unions, `Pick<...>`).
- `fe/type-imports` Import types at the top of the file (`import type { Foo } from "module"`); no inline `import("module").Type`.
- `fe/static-imports` Use static imports; a runtime `import()` is only for intentional lazy loading (locale catalogs in `locale.store.ts`).
- `fe/generated-candid-types` Use the generated candid types for canister calls; no `any`, no `JSON.stringify(result.Err)`.
- `fe/zod-for-untrusted` Validate untrusted data (URL params, `postMessage`, stored values) with zod schemas and derive types with `z.infer`. Don't hand-write parsers zod covers.
- `fe/uint8array` Use `Uint8Array` for bytes, never Node's `Buffer`.
- `fe/build-urls` Never concatenate URL parts. Build a `new URL()` and pass the URL object to `goto()`, `fetch()` and friends; never `goto(url.pathname + url.search)`.
- `fe/current-origin` Don't hardcode `id.ai`: use the current origin.
- `fe/no-redundant-guards` No redundant guards: no null check before `?.`, no length check on a candid `[] | [T]` already narrowed.

## Code organization

- `fe/colocate-helpers` Co-locate helpers with the route or component that uses them. Move to `$lib/utils/` only when unrelated routes share it; a `$lib` module never lives under `routes/`.
- `fe/lib-imports` Import through `$lib/...`, not long `../` chains.
- `fe/weigh-utility-options` Before writing a utility, weigh the existing options (local utils, `$lib/utils/`, `@icp-sdk` helpers, browser APIs) and recommend one in the PR description, as in `code-style.md`. Notable ones:
  - Canister calls and errors: `throwCanisterError` and `isCanisterError` (`$lib/utils/utils.ts`); `handleError` (`$lib/components/utils/error.ts`) for the user-visible error path; `anonymousActor` (`$lib/globals.ts`) for public data.
  - Encoding: `toBase64`/`fromBase64`, `toBase64URL`/`fromBase64URL`, `toHex`/`fromHex` (`$lib/utils/utils.ts`).
  - Async: `promiseQueue` (`$lib/utils/promiseQueue.ts`) to serialize work, `retryFor`, `waitFor`, `waitForStore` (`$lib/utils/utils.ts`).
  - Origins and URLs: `OriginSchema` (`$lib/utils/transport/utils.ts`), `validateDerivationOrigin` (`$lib/utils/validateDerivationOrigin.ts`), `isSameOrigin` and `originLabel` (`$lib/utils/urlUtils.ts`).
  - Fetching untrusted content: `fetchCapped` (`$lib/utils/appMetadata.ts`).
  - Ids and time: `secureRandomId` (`$lib/utils/utils.ts`), `nanosToMillis`/`millisToNanos` (`$lib/utils/time.ts`).
  - Stores and formatting: `writableStored` (`$lib/stores/writable.store.ts`), `$formatRelative` and `$formatDuration` (`$lib/stores/locale.store.ts`).
  - UI: the components in `$lib/components/ui/` (`Dialog`, `Popover`, `Tooltip`, `Alert`, `Input`, `Select`, `Toggle`, `Checkbox`, `CodeInput`, `HoldToConfirm`) before building a new one.
- `fe/stored-preferences` Persist per-identity preferences with a `writableStored` store keyed by anchor, never raw global `localStorage`.
- `fe/older-browsers` Before using a new browser API, check its support in older browsers. Core flows must work there: feature-detect and fall back. Elsewhere, degraded styling or polish is acceptable as long as the page stays usable and navigable. Don't hold back the UX in current browsers to match older ones.

## The `/authorize` route

`/authorize` is a state machine driven by app messages, not a set of URL routes. Three layers, decoupled through stores. Requests arrive all at once or one after another, in any order. A change to that order comes with a few focused tests (`e2e/authorize-screen-order`):

- `fe/authorize-channel-handlers` Channel handlers (`lib/stores/channelHandlers/*`) receive app requests: validate the params (zod, `OriginSchema`), write the request into its store (`attributeConsentStore`, `notificationConsentStore`), wait for the user's answer from a store (`waitForStore`) and reply on the channel. They never import components or touch the DOM. They register on receipt, before any `await`: a sign-in with `receiveSignIn`, a question with `receiveQuestion` (`lib/stores/signInQuestions.store.ts`), which decide whose turn it is. Sign-ins run one at a time through `serializeSignInRequest`.
- `fe/authorize-questions-first` A question (attributes, notifications) received before the user continues with the sign-in is answered before that sign-in goes out: `completeSignIn` mints, waits for the answers and sends everything for one identity. One received later waits until the sign-in is sent, and is asked for the identity the app is signed in with. The exception is a notifications question for an app the user pressed "Not now" for on the notification check in this window: until the user switches identity, it is answered as not granted, without asking. For 1-click OpenID and SSO, which have no Continue, the moment is the sign-in being authorized. A new question type uses `receiveQuestion` too; never add a wait of its own to a sign-in handler.
- `fe/authorize-one-click-details` The details scoped to the sign-in method of a 1-click flow (`isOneClickKey` in `lib/stores/channelHandlers/attributes.ts`) are never a question in that flow: they are shared whatever the user chose about them before, also in a request with other details. The consent screen asks only for the others, and the app gets one answer with both.
- `fe/authorize-failed-question` Where a question ends in the error screen before the sign-in it holds is sent, that sign-in is not sent either: report the failure through `onError`, which holds the sign-ins for a handler registered with `holdingSignIns` (`lib/stores/channelStore.ts`), so the app gets neither. An answer that takes a call to the canister, like signing details, is made between `waitForSignIn` and `settle`: once nothing else has to be asked, one at a time in the order of the questions, and before anything is sent. A question the user declines, and a request answered with an error to the app, are answered, and the sign-in still goes out.
- `fe/authorize-stores` Stores hold the requests and the user's decisions, and are the only thing handlers and views share.
- `fe/authorize-views` Views (`routes/(new-styling)/authorize/views/*`) read stores and write the user's decisions back to them. They never touch the channel.
- `fe/authorize-view-precedence` `authorizeScreenStore` (`lib/stores/authorizeScreen.store.ts`) decides what the user sees, from the request stores and the screen shown last. `+page.svelte` renders its `type` and only picks between the sign-in screens itself. An open question stays until it is answered, and then the next one that is ready takes over: attribute consent, notification consent, the notification check. Never decide a screen from a flag in the page. Add a step as a store state, a view, a handler and a case in `nextAuthorizeScreen`.
- `fe/authorize-hold-screen` A request that needs time before it knows its screen calls `claimScreen()` when it is received, and releases once it knows it has nothing (more) to ask, on every path out. While a claim stands, the last screen stays up, whichever it is; without one, the redirect animation shows. Never release early to get rid of a wrong screen: the flow then jumps to the redirect animation and back.
- `fe/authorize-held-screen-is-busy` A held screen takes no input: its view gets `isHeld`, disables every control and shows progress on the button that was pressed. The header stays, with the identity switcher, if it has one, disabled.
- `fe/authorize-no-return` A screen the user is done with never comes back. Only an identity switch asks an open question again.
- `fe/authorize-identity-switch` The user can choose an identity or account only while there is a sign-in to choose it for (`isIdentitySwitchableStore`): not on a question asked after the sign-in was sent, until the app asks for another sign-in, and not in a window that only asks a question when it is known which identity the app is using (`appAccountStore`), also after the user signed in as another one at its provider. The header then has no identity switcher, and no other control may select another identity or account, except that "Show all options" lists the accounts of an identity the user signed in as there. A disabled switcher is no substitute for leaving it out.
- `fe/authorize-app-account` The app's `hint`, or the sign-in this tab answered the app before over the same transport, names an account, not only an identity (`appAccountStore`), set by `selectAppAccount`, which is called with a validated origin before the request makes the sign-in screens render. The sign-in screens open on that account, and whatever authorizes its identity without the user picking an account uses it: plain Continue, a 1-click sign-in, and a switch away and back. Read it with `refreshAppAccount`, which follows a primary account to the number it got with its name. An account it doesn't find is no usable hint: the window goes on as without one. What the user picks wins: an account they continue with is the one used for its identity from then on, with or without a hint (`pickAppAccount`), and a 1-click sign-in is for the identity its provider names. It proves nothing, so the user still signs in, and the app is never told whether it was known.
- `fe/authorize-switch-restarts` A switch withdraws the open question, drops everything minted and every answer given for the earlier identity, and asks again for the new one. Read who is authorized from `authorizedIdentityStore`: it is `undefined` between the switch and the new identity's authorization, so no question can be answered for the earlier identity. A question that shows that identity's details is replaced by a loading state (attributes); one that shows only the app may stay up, held (notifications). Start over at the switch, not once a read for the earlier identity ends, where the request holds the screen no more. Never send or keep credentials minted for an identity the user left. A 1-click window continues as a regular sign-in after a switch: read the flow with `waitForSettledFlow`, which waits until the switch is authorized.
- `fe/authorize-changed-identity` Once the user has authorized, whatever signs in as another identity also authorizes it, as `authorizeDefault` does, isn't offered then, or puts the authorized sign-in back when done, as Manage does: an open question is withdrawn on the change, and waits until the identity signed in is the one authorized.
- `fe/authorize-stale-reads` Use what was read for an identity only while it is still the current one: the user can switch again during any read. Check with `isSuperseded` (`lib/stores/authorizedIdentity.store.ts`), which compares the `identity` every sign-in has its own of, not the `identityNumber`: the user can also switch away and back. Check after the last `await`, and also before reporting a failure. A result or an error of an earlier identity is dropped, and the request starts again for the current one.
- `fe/authorize-failed-account` Where the account of the identity switched to can't be read, `authorizationStore.failAuthorization` puts an authorization there whose `accountNumberPromise` rejects: a handler that needs the account awaits it before it asks, and reports the failure through `onError`, so its wait ends.
- `fe/authorize-no-navigation` Avoid navigating away from the page: open a dialog or a popup instead (for example `redirectInPopup` in `lib/utils/openID.ts` for OpenID), so the channel to the app stays open. The 1-click OpenID resume and SSO redirect flows are the exceptions.

## Accessibility

Accessibility is a requirement, and e2e tests select through the accessibility tree.

- `fe/a11y-labels` Icon-only buttons get an `aria-label`; decorative icons and mockups get `aria-hidden`.
- `fe/a11y-dialogs` Dialogs have `aria-labelledby`; async status text has `role="status"`; popovers are not modals and close on Escape.
- `fe/native-controls` Prefer native controls (radio inputs in a labelled `fieldset`) over ARIA role emulation. Use the real `disabled` attribute, not `pointer-events-none`. Keep visible `focus-visible` styles.
- `fe/input-font-size` Inputs are at least 16px font size (iOS zooms otherwise), and dialogs handle the on-screen keyboard (see `Dialog.svelte`).

## Analytics

- `fe/no-sensitive-analytics-urls` Analytics reports the page URL with every pageview and event, so nothing sensitive may be in it (see Leaks in `security.md`).
- `fe/funnel-events` Fire funnel events from the flow, and check they still fire after a refactor. Never close a funnel on failure: an interrupted funnel is the signal.
