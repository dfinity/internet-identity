# Commits, pull requests and reviews

## Local checks

`pr/run-checks-locally` Run the checks CI runs yourself; hooks aren't installed in fresh clones, containers or CI. Run the fast ones before committing. Don't hold a push back for the test suites: push, run them locally while CI runs, and push a fix for anything either one catches.

- `pr/checks-before-commit` Before committing: `cargo fmt`, then `cargo clippy` with the flags in `backend.md`; `npm run format`, `npm run lint:eslint -- --fix`, `npm run lint`, `npm run check` (CI stops at the first failure, so fix all of them); `npm run generate` after a `.did` change (see `candid-api.md`); revert any `src/frontend/src/lib/locales/*.po` diff (see `i18n-and-copy.md`).
- `pr/tests-after-push` After pushing, in parallel with CI: the test suites the change touches, such as the PocketIC integration tests (see `backend.md`), the unit tests (`cargo test`, `npm run test`) and the Playwright e2e tests (see `e2e-testing.md`).

`pr/no-attribution` Never add "Generated with Claude" or similar attribution footers to commits, PR descriptions, review replies or code.

## Branches

`pr/branch-in-repo` Open PRs from a branch in `dfinity/internet-identity`, not from a fork, so maintainers can push to it.
`pr/keep-branch-current` Keep the branch current with `main`: an unrelated file in the diff usually means it is stale.

## Scope and size

- `pr/one-concern` One concern per PR. Refactors, renames, formatting, dependency bumps and CI changes go in separate PRs. Revert unrelated wording, default or behaviour changes; every line of the diff should be justifiable by the PR's purpose.
- `pr/small-prs` Keep PRs small enough to review in one sitting (roughly under 500 lines of implementation). Split larger work into a stack (see Stacked PRs).
- `pr/design-note-first` Settle design questions in a design note before the implementation PR.
- `pr/storage-cost-in-design` A design that stores new data includes its storage cost, worked out as in Storage cost in `stable-memory.md`, before the implementation starts.
- `pr/link-ported-code` When porting code from a library, link the exact upstream revision and list every change made.

## Titles

`pr/conventional-titles` PR titles follow conventional commits with a scope naming the product surface that changed, which decides the changelog the squashed commit lands in. It is not about the language: the frontend canister is Rust and candid but still `fe`.

- `feat(be)`: the backend II canister only: `src/internet_identity` and its candid.
- `feat(fe)`: the frontend: TS/JS/Svelte, and the frontend canister (`src/internet_identity_frontend`, its `.did` and `main.rs`) plus its init-args type `InternetIdentityFrontendArgs` in `src/internet_identity_interface`.
- `feat(be,fe)`: both surfaces.
- The same for `fix`, `chore`, `refactor`, `docs`, `test`. The type matches the change (`feat`, not `test`, for a feature with tests).

`src/internet_identity_interface` is shared, so scope a change there by the canister the type serves (`InternetIdentityFrontendArgs` is `fe`, `InternetIdentityInit` is `be`). The upgrade-proposal generator (`scripts/make-upgrade-proposal`) routes squashed commits to the backend or frontend proposal by this scope, sending unscoped `feat` commits to both. Release notes are split by changed paths instead. The scope must match the diff: a `feat(be)` PR has no Svelte changes beyond generated bindings. Commit titles inside a PR can use any scope, since PRs are squash-merged.

## Descriptions

- `pr/user-perspective` Write the title and description from the user's perspective: "Fix multiple accounts toggle staying on after switching identity", not "Reset continue screen state when switching identity".
- `pr/description-template` Follow the template: Motivation (no heading, just the text), `# Changes`, `# Tests`. Include Tests only for new or updated tests, and state what was actually tested ("manually exercised" when nothing automated covers it).
- `pr/explain-why` Explain why, not only what: the reason for a design choice or for any added, removed or changed dependency goes here, not in a code comment.
- `pr/concrete-change-list` `# Changes` is one numbered list. Each title says what changed, naming the method, record, screen or limit: "At most 1,000 choices are kept per identity", not "Limit what is stored".
- `pr/layer-labels` Start every change title with a label, also when the PR changes one layer only: "Storage: the choices are stored per account". Backend labels: API, Logic, Storage. Frontend labels: Screen (what the user sees), Flow (which screen comes when, and what happens after a press), Browser storage (what is kept in the browser), Components (shared building blocks added, moved or changed). Don't mention layers without changes.
- `pr/change-order` Put each change after the ones it builds on, so the list reads from top to bottom. Where the order could go either way: API for apps (`app_*`), other API, logic, storage, browser storage, components, flow, screen.
- `pr/show-each-change` Show a change in the form that fits it, with a few short points at most: a `diff` block for candid and stored types, a table for cases and calculations, a screenshot for UI, a Mermaid diagram for a flow that a list can't show.
- `pr/snippets-from-code` Copy snippets from the actual change. Shorten unchanged or irrelevant parts to `...`, and put explanations in the text, never in comments the code doesn't have.
- `pr/show-the-method` A candid snippet for a new or changed endpoint starts with its line in the `service` block, followed by the types it adds or changes. Leave the definition's comments out without a `...` in their place; `...` only marks left-out fields, methods or code.
- `pr/why-per-change` Give each change its reason next to it: why it is needed, or why it is done this way rather than the obvious alternative.
- `pr/abstractions-in-description` List the abstractions the PR adds and removes, in two sections: `# New abstractions`, one line each on why it is needed, and `# Removed abstractions`. An abstraction is anything a reviewer must learn to read the code: a type, trait, alias, generic, module, storage map or endpoint. Leave out plain functions and constants, and drop a section that would be empty.
- `pr/storage-cost-in-description` A PR that stores new data, or changes a limit on stored data, states its storage cost with the storage changes: the worst case per identity as a written-out multiplication with the constant behind each factor, the largest single record, a typical identity's cost, and what happens when the limit is reached (see Storage cost in `stable-memory.md`).
- `pr/screenshots` Add screenshots to every frontend change a user can see, or a video where the movement matters. Put them with the change they show, not in a separate section. Show the states that differ, and before and after for a changed screen. Take them in dark mode only, unless the change is about light mode. A frontend change nobody can see needs none.
- `pr/description-in-sync` Keep the description in sync with the code. After every push, compare it with the diff: snippets, names, limits, size calculations, tables, screenshots and the test list. Update what no longer matches with `gh pr edit`, without being asked. In a stack, also check the descriptions of the PRs above the changed one.
- `pr/call-out-breaking-changes` Call out any breaking change and any behaviour change outside the PR's stated purpose.

## Stacked PRs

- `pr/fix-in-introducing-layer` Put each change in the layer that introduces it. Don't add something in one PR and rename or remove it in a later one; fix it in the layer where it first appears.
- `pr/layers-stand-alone` Every layer must build and pass CI on its own, so a symbol is defined in the same PR as its first use.
- `pr/no-e2e-breaking-layers` Don't ship a change that breaks e2e ahead of the PR that consumes it.
- `pr/gh-stack` Create and maintain stacks with the `gh stack` CLI extension (`gh extension install github/gh-stack`) through the `gh-stack` skill: create, push, rebase, sync and submit with it, never with raw `git rebase` or `gh pr create --base`. `gh stack submit` links the PRs with its own footer, so don't add Previous/Next footers by hand.

## CI

`pr/watch-ci` After pushing, watch the PR's checks alongside the local checks and fix failures proactively. Read a failure's logs before rerunning it, and land a fix together with its regression test; never leave `main` red.

## Reviews

- `pr/copilot-review` Copilot is auto-assigned on PRs targeting `main`. For a PR in a stack, request it through GraphQL (the REST `requested_reviewers` endpoint returns 200 but adds nobody):
  ```bash
  pr=$(gh pr view <NUMBER> --json id --jq .id)
  gh api graphql -f query='mutation($pr:ID!,$bot:ID!){
    requestReviews(input:{pullRequestId:$pr, botIds:[$bot], union:true}){ clientMutationId } }' \
    -f pr="$pr" -f bot="BOT_kgDOCnlnWA"
  ```
- `pr/verify-bot-findings` Treat bot findings (Copilot, CodeQL, ZeroPath) as claims to verify against the code and framework docs; they are often wrong here (Tailwind v4 syntax, Svelte 5 semantics, invented config). Fix real ones, and reply to false positives with the concrete reason (`@ZeroPath false-positive because ...`). Never present an unverified claim as fact.
- `pr/sweep-flagged-patterns` When a reviewer says "ditto elsewhere" or flags a pattern, sweep the whole PR for every instance, not only the commented line.
- `pr/reply-and-resolve` Reply in every thread you address, naming the commit, then resolve it.
- `pr/rerequest-review` After pushing changes that address a reviewer's feedback, re-request their review: GitHub doesn't do it once they've commented or requested changes, and the PR stalls.
- `pr/no-merge-with-open-threads` Don't merge while any review thread is open, even with approvals. Wait for an explicit approval from every reviewer who engaged.
- `pr/stage-risky-changes` Test risky changes (storage formats, auth flows, verifier changes) on a staging deployment before merging.

## Writing

- `pr/sentence-punctuation` Bullet points that are complete sentences end with punctuation.
- `pr/https-urls` Always include `https://` in URLs so they render as links.
