---
paths:
  - "src/internet_identity/src/storage.rs"
  - "src/internet_identity/src/storage/**"
  - "src/internet_identity/src/state.rs"
  - "src/internet_identity/src/state/**"
  - "src/internet_identity/src/stats/**"
  - "src/internet_identity/src/archive.rs"
  - "src/internet_identity_interface/src/archive/types.rs"
  - "src/internet_identity_interface/src/internet_identity/types.rs"
  - "src/internet_identity/src/main.rs"
  - "src/internet_identity/tests/integration/upgrade.rs"
  - "src/internet_identity/tests/integration/rollback.rs"
  - "src/internet_identity/stable_memory/**"
---

# Stable memory and upgrades

A decoding mistake here traps every read of the affected records and can take sign-in down for every user. Treat storage changes as the riskiest code in the repo.

## Record formats

- `mem/name-keyed-formats` Some stored records key fields and enum variants by name: Candid (`fixed_anchor.rs`, `storable_persistent_state.rs` with the types it embeds from the interface crate, `BufferedEntryWrapper` in `storage.rs`), serde CBOR (`EventData`, `AggregationKey` in `stats/`) and JSON (`StorableJwks`). Never rename a field or variant in them, and make new fields optional (`opt` in Candid, `Option` in serde). The rest of this section is about minicbor, where the keys are numbers.
- `mem/minicbor-encoding` Stored records are minicbor with numeric keys (`#[n(k)]`). Pick the encoding that fits the shape (see the minicbor docs): `#[cbor(map)]` for records that may grow, `#[cbor(array)]` for a small fixed tuple, `#[cbor(transparent)]` for a newtype over a single field. In an array the key is the position, so a new field can only be added at the end. Rust field names can be renamed freely; the keys cannot.
- `mem/new-fields-option` A new field on a stored type must be an `Option`. Existing records don't have the key, and a required field traps every read of them. `#[cbor(default)]` alone is not enough: use it only after checking the minicbor docs and adding everything it needs. This took staging down once (#4481).
- `mem/check-storable-bound` A bounded `Storable` (`Bound::Bounded { max_size }`) can't grow past its bound, and `StorableAccountKey` and `StorableSessionHandle` already fill theirs. Before adding a field to a bounded type, compare its largest encoding with `max_size`. If it no longer fits, the change needs a new layout and a rebuild or migration of the map, not just an `Option`.
- `mem/retire-keys` Retire a key with a `// #[n(k)] RETIRED, never reuse` comment. Never reuse a retired key for a new shape.

## Storage cost

Work this out before writing the code: the answer often moves a limit or changes the record.

- `mem/worst-case-cost` For all newly stored data, calculate the most bytes one identity can make II store. Start from one entry at its largest: every field and key at its longest accepted length, plus the encoding overhead. Multiply it by the limit at every level above it, up to the identity: entries per account × accounts per app × apps per identity. Where one limit spans several levels (`MAX_ANCHOR_ACCOUNTS` counts across all apps), use it in place of the product of those levels. For data not stored per identity, go up to the whole canister.
- `mem/name-every-limit` Take each factor from the constant that enforces it, and name that constant in the calculation. "Per X" in a limit says which level it covers and nothing about the levels above: 32 per account, with 1,500 accounts, is 48,000. A level no code limits makes the total unbounded: say so and add a limit, never fill in a typical number.
- `mem/limit-the-total` Put a limit at the level whose total matters, usually the identity. Limits on the levels below it multiply, so they don't replace it.
- `mem/largest-record` Calculate the largest single record too, since every write to any part of it decodes and encodes all of it.
- `mem/count-only-new-data` Count only what the change adds, and give a typical identity's cost next to the worst case. Mark each number as calculated or measured.

## Memory indices and ids

- `mem/memory-indices` Take the next unused memory index. Never reuse an abandoned one; leave it commented as abandoned (see the list in `storage.rs`).
- `mem/monotonic-ids` Ids that delegations or principals derive from come from a stored monotonic counter, never from a collection's length, and are never reissued.
- `mem/count-before-insert` Bump a counter before the insert it counts: a count that is too high is recoverable, a missing one is not.

## Range queries

- `mem/no-raw-ranges` A range query over a stable map goes through a named, documented helper (`Storage::anchor_application_configs`), never a raw `.range(...)` at the call site. Its doc comment states which bounds the range includes, so a reader never has to work out whether `..=` or `..` was meant.

## Upgrades

- `mem/heap-resets` Heap `thread_local!` state resets on every upgrade. Anything that must survive (sequence counters, queued work) lives in stable memory or is rebuilt from it.
- `mem/bounded-pre-upgrade` Do no large or unbounded work in `pre_upgrade`: a trap there blocks every future upgrade. A `post_upgrade` trap fails only that upgrade.
- `mem/batched-migrations` Migrate data in bounded batches on a timer (or lazily), not in one pass. Migrations are idempotent, count each item they actually changed, record skipped items and every error distinctly (without PII), and expose progress through a metric or query.
- `mem/temporary-migrations` Mark migration code `TEMPORARY` with the condition for removing it, and remove it and its state once it has run in production.
- `mem/clear-dependent-pointers` A migration or reset of security-relevant state clears every dependent pointer, and a reverse-index insert never overwrites a principal bound to another anchor.
- `mem/stage-storage-changes` Write a short design note before any `post_upgrade` migration, and deploy storage-format changes to a staging canister before merging. `main` must stay releasable after every PR, so a migration lands before the feature that needs it.

## Tests

- `mem/upgrade-persistence-test` New stable structures get an upgrade-persistence test: rebuild `Storage` over the same memory (or upgrade the canister) and read the data back.
- `mem/upgrade-rollback-tests` Format changes are covered by the upgrade and rollback tests against the previous release wasm (`tests/integration/upgrade.rs`, `rollback.rs`), with realistic data volume for migrations.
