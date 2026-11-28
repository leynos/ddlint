# Dependency warning qualification

This ledger qualifies the compiler diagnostics that package verification of
`ddlint` reports from Cargo registry sources. It exists because a successful
package build does not mean those diagnostics are resolved: Cargo passes
`--cap-lints warn` to dependency `rustc` invocations, which overrides the
`-D warnings` the consumer requested. Every row below therefore has an owner
and a disposition rather than an implied waiver.

The ticket is [issue 400][issue-400].

## Scope

In scope: qualifying the diagnostics that arise in resolved registry crates
when the packaged crate is verified.

Out of scope, and not part of this qualification:

- dependency upgrades beyond a caret-compatible resolution;
- vendored patches and `[patch]` overrides;
- lint suppression in `ddlint` sources;
- `--cap-lints` changes;
- compiler-date changes; and
- the separate missing package-metadata defect tracked in pull request 311,
  which is not one of the dependency diagnostics.

No file outside `docs/` changes for the qualification itself. See
[Consumer changes](#consumer-changes) for why no manifest edit was warranted.

## Validation route

The ticket's v6 route names ten commands and reports command and `tee` exit
`0/0` for all ten on content tree `da7bde9cc360dcd598b00eecbaae7740239dd283`.
Neither the ticket nor the owner supplied the command list; the issue names the
count and the result, not the commands. This ledger therefore records the nine
commands it can evidence, in order, and deliberately does not name a tenth: any
name would be a guess, and the historical `0/0` result belongs to the earlier
tree, not this candidate. The unidentified command is outside this
qualification. The nine steps run from the repository root in this order:

1. `make fmt`
2. `make check-fmt`
3. `make typecheck`
4. `make lint`
5. `make test`
6. `make markdownlint`
7. `make nixie`
8. resolved-graph capture (`cargo tree`)
9. non-development package verification

The run records do not each repeat all nine steps, and no single ordered run
covers the whole route on one tree. Steps 1-2, 3, 4, 6, and 7 were run locally
with exit `0`; step 5 was interrupted locally and is evidenced by the CI `Test`
step on the same content; step 8 is evidenced by the resolved-graph record; and
step 9 by the package record. A run record covers the steps it names and claims
nothing about the others.

The gates keep the shared caches the `Makefile` sets (`UV_CACHE_DIR=.uv-cache`,
`UV_TOOL_DIR=.uv-tools`) and the existing `CARGO_HOME` and `target/` directory.

Package verification is explicit and non-development:

```plaintext
env -u CARGO_ENCODED_RUSTFLAGS RUSTFLAGS="-D warnings" \
  cargo package -p ddlint -vv
```

Assigning the `RUSTFLAGS` environment variable replaces the
`.cargo/config.toml` rustflags table, so the warning denial is stated in full
instead of being inherited. `CARGO_ENCODED_RUSTFLAGS` is cleared because Cargo
selects it ahead of `RUSTFLAGS` when both are present, which would otherwise
silently drop the denial. `-p ddlint` selects the package this ledger
qualifies; the workspace-wide form is blocked by the separate `cli`
package-metadata defect recorded below. `-vv` is required because dependency
`rustc` invocations and their `--cap-lints warn` diagnostics are only visible
in very verbose output.

Table 1. Toolchain and tool identity.

| Component         | Identity                                        |
| ----------------- | ----------------------------------------------- |
| Toolchain channel | `nightly-2026-11-09`                            |
| `rustc` version   | `1.102.0-nightly (5b7b37aef 2026-11-08)`        |
| `rustc` commit    | `5b7b37aefcb5b2fba3c2392bc9065b9e4602d494`      |
| `cargo` version   | `1.102.0-nightly (c07ac2c4d 2026-11-06)`        |
| Whitaker          | `cargo-dylint 6.3.0`, suite `0.3.0-9-g45a436bc` |

Whitaker is a rolling release taken from the default-branch tip. The identity
above is the local suite used for the recorded gates; a later run takes
whatever the tip then offers, so a Whitaker finding is not evidence about this
ledger's dependency inventory.

The toolchain pin, `.cargo/config.toml`, the `Makefile` warning flags, the
Whitaker invocation, and the `[lints]` table are unchanged. `make lint` and
`make test` still deny warnings on `ddlint`'s own sources, and Whitaker still
runs.

## Resolved dependency paths

`Cargo.lock` is ignored, so the graph resolves inside the caret ranges below.
The constraints named here are the edges that decide which version `ddlint`
actually builds.

Table 2. Resolved versions and the constraint edges that pin them.

| Crate            | Resolved | Constraint that admits it                                           | Dependency path                                                                         |
| ---------------- | -------- | ------------------------------------------------------------------- | --------------------------------------------------------------------------------------- |
| `allocator-api2` | `0.2.22` | `hashbrown 0.14.5` requires `0.2.9`                                 | `ddlint -> chumsky 0.9.3 -> hashbrown 0.14.5 -> allocator-api2`                         |
| `ahash`          | `0.8.15` | `hashbrown 0.14.5` requires `0.8.7`                                 | `ddlint -> chumsky 0.9.3 -> hashbrown 0.14.5 -> ahash` (via `hashbrown` defaults)       |
| `hashbrown`      | `0.14.5` | `chumsky 0.9.3` requires `0.14.2`; `rowan 0.17.0` requires `0.14.3` | `ddlint -> chumsky 0.9.3 / rowan 0.17.0 -> hashbrown`                                   |
| `memoffset`      | `0.9.1`  | `rowan 0.17.0` requires `0.9`                                       | `ddlint -> rowan 0.17.0 -> memoffset`                                                   |
| `regex-syntax`   | `0.6.29` | `logos-codegen 0.13.0` requires `0.6`                               | `ddlint -> logos 0.13.0 -> logos-derive 0.13.0 -> logos-codegen 0.13.0 -> regex-syntax` |
| `chumsky`        | `0.9.3`  | `ddlint` requires `0.9`                                             | `ddlint -> chumsky`                                                                     |
| `logos-codegen`  | `0.13.0` | `logos-derive 0.13.0` requires `0.13`                               | `ddlint -> logos 0.13.0 -> logos-derive 0.13.0 -> logos-codegen`                        |
| `thiserror-impl` | `1.0.69` | `thiserror 1.0.69` requires `1.0.69`                                | `ddlint -> thiserror 1.0.69 -> thiserror-impl`                                          |

Three observations follow from the constraint column. First, the fresh
resolution selects the newest release in every caret range. `allocator-api2`
resolves to `0.2.22`, published on 2026-11-26, whose one-line fix clears its
diagnostic. `ahash 0.8.15` (2026-11-28) still leaves all four `ahash`
diagnostics in place; `chumsky`, `logos`, `hashbrown 0.14`, `memoffset`,
`regex-syntax 0.6`, and `thiserror 1.x` are already at the newest release in
their lines. Second, several crates are pinned indirectly: `memoffset` and
`regex-syntax 0.6` cannot move without a `rowan` or `logos` change. Third,
`hashbrown 0.14.5` has two independent holders. `chumsky 0.9.3` is one, but
`rowan 0.17.0` requires `hashbrown ^0.14.3` on its own, so a Chumsky migration
alone does not remove that edge. This matters for the `hashbrown` and `ahash`
rows below.

## Diagnostics and dispositions

Each row is one diagnostic group. "Owner" names the upstream project that must
ship the fix; `@leynos` tracks every row from the `ddlint` side.

The disposition vocabulary is: "awaiting upstream release", "contribute
upstream fix", "resolved by separate major migration", and "fixed in-range".

The table is the current candidate's inventory. The ticket's 44-warning
inventory is preserved as the baseline in
[Differences from the baseline](#differences-from-the-baseline), because the
compiler change makes the two lists incomparable.

Table 3. Diagnostics, sites, owners, and dispositions.

| Crate            | Version  | Lint                                   | Count | Site (first of group)                                                     | Path and constraint                                   | Upstream owner                | Disposition                          |
| ---------------- | -------- | -------------------------------------- | ----- | ------------------------------------------------------------------------- | ----------------------------------------------------- | ----------------------------- | ------------------------------------ |
| `num-traits`     | `0.2.19` | `deprecated` (constants and modules)   | 365   | `src/bounds.rs:3`, `src/cast.rs:4`, `src/lib.rs:243`, `src/float.rs:803`  | direct dependency; `ddlint ^0.2`                      | `rust-num/num-traits`         | contribute upstream fix              |
| `rayon`          | `1.12.0` | `unused_imports`                       | 44    | `src/iter/blocks.rs:1`, `src/iter/chain.rs:1`, `src/iter/empty.rs:1`      | direct dependency; `ddlint ^1.10`                     | `rayon-rs/rayon`              | awaiting upstream release            |
| `rayon`          | `1.12.0` | `deprecated` (`fetch_update`)          | 4     | `src/iter/par_bridge.rs:113`, `src/iter/skip_any.rs:105`                  | direct dependency; `ddlint ^1.10`                     | `rayon-rs/rayon`              | contribute upstream fix              |
| `num-integer`    | `0.1.47` | `deprecated` (constants and functions) | 42    | `src/roots.rs:259`, `src/lib.rs:512`                                      | `num-bigint -> num-integer`; `num-bigint ^0.1`        | `rust-num/num-integer`        | contribute upstream fix              |
| `memoffset`      | `0.9.1`  | `unexpected_cfgs`[^memoffset-cfgs]     | 24    | `src/lib.rs:59`, `src/offset_of.rs:23`, `src/raw_field.rs:22`             | `rowan -> memoffset`; `rowan ^0.9`                    | `Gilnaa/memoffset`            | contribute upstream fix              |
| `regex-syntax`   | `0.6.29` | `deprecated`                           | 9     | `src/ast/mod.rs:236`, `src/ast/parse.rs:1537`, `src/hir/interval.rs:5`    | `logos-codegen -> regex-syntax`; `logos-codegen ^0.6` | `rust-lang/regex`             | resolved by separate major migration |
| `regex-syntax`   | `0.6.29` | `dead_code`, `noop_method_call`        | 2     | `src/hir/interval.rs:423`, `src/ast/parse.rs:379`                         | `logos-codegen -> regex-syntax`; `logos-codegen ^0.6` | `rust-lang/regex`             | resolved by separate major migration |
| `thiserror-impl` | `1.0.69` | `mismatched_lifetime_syntaxes`         | 9     | `src/attr.rs:48`, `src/prop.rs:7`                                         | `thiserror -> thiserror-impl`; `=1.0.69`              | `dtolnay/thiserror`           | resolved by separate major migration |
| `logos-codegen`  | `0.13.0` | `deprecated` (`usize::max_value`)      | 4     | `src/graph/meta.rs:85`, `src/graph/meta.rs:104`                           | `logos-derive -> logos-codegen`; `^0.13`              | `maciejhirsz/logos`           | resolved by separate major migration |
| `logos-codegen`  | `0.13.0` | `mismatched_lifetime_syntaxes`         | 1     | `src/generator/tables.rs:25`                                              | `logos-derive -> logos-codegen`; `^0.13`              | `maciejhirsz/logos`           | resolved by separate major migration |
| `ahash`          | `0.8.15` | `unexpected_cfgs`, `dead_code`         | 4     | `src/fallback_hash.rs:236`, `src/random_state.rs:53`, `src/convert.rs:68` | `chumsky -> hashbrown -> ahash`; `hashbrown ^0.8.7`   | `tkaitchuck/aHash`            | contribute upstream fix              |
| `hashbrown`      | `0.14.5` | `dead_code`                            | 2     | `src/raw/mod.rs:4442`, `src/raw/mod.rs:4447`                              | `chumsky` and `rowan -> hashbrown`; both must move    | `rust-lang/hashbrown`         | resolved by separate major migration |
| `allocator-api2` | `0.2.22` | `dangerous_implicit_autorefs`          | 0     | `src/stable/vec/mod.rs:1902` (fixed)                                      | `chumsky -> hashbrown -> allocator-api2`; `^0.2.9`    | `zakarumych/allocator-api2`   | fixed in-range                       |
| `text-size`      | `1.1.1`  | `deprecated` (`std::u32`)              | 1     | `src/size.rs:8`                                                           | `rowan -> text-size`; `rowan ^1.1`                    | `rust-analyzer/text-size`     | contribute upstream fix              |
| `chumsky`        | `0.9.3`  | `mismatched_lifetime_syntaxes`         | 1     | `src/recursive.rs:31`                                                     | direct dependency; `ddlint ^0.9`                      | `zesterer/chumsky` (Codeberg) | resolved by separate major migration |

The four largest groups are new since the ticket was written. They are
`deprecated` and `unused_imports` diagnostics that the newer compiler date
introduced, not sites that changed in the registry crates. Ranking by count:

Table 4. Groups that appeared with the newer compiler.

| Crate                 | Gained | Class            | Explanation                                                                     |
| --------------------- | ------ | ---------------- | ------------------------------------------------------------------------------- |
| `num-traits`          | 365    | `deprecated`     | `core::<int>::MAX`/`MIN` and `std::u32`-style paths that the compiler now flags |
| `rayon`               | 44     | `unused_imports` | `use super::plumbing::*` in files that no longer reference it                   |
| `rayon`               | 4      | `deprecated`     | `Atomic::fetch_update` renamed to `try_update`                                  |
| `num-integer`         | 42     | `deprecated`     | the same numeric-constant and `min_value` deprecations                          |
| `regex-syntax 0.6.29` | +9     | `deprecated`     | `std::u8`/`std::u32` module and constant paths                                  |
| `logos-codegen`       | +4     | `deprecated`     | `usize::max_value` replaced by the `MAX` associated constant                    |
| `text-size`           | +1     | `deprecated`     | `std::u32` module path                                                          |

None of these has an in-range fix: `num-traits 0.2.19`, `rayon 1.12.0`,
`num-integer 0.1.47`, and `text-size 1.1.1` are each the newest release in
their line. `num-traits`, `num-integer`, `text-size`, and the four `rayon`
`fetch_update` diagnostics carry "contribute upstream fix". The 44 `rayon`
unused imports are fixed by merged [PR 1306][rayon-1306], which postdates the
`1.12.0` release, so they carry "awaiting upstream release".

Neither the `rayon` nor the `num-traits` family is a `ddlint` defect: both are
direct dependencies whose registry sources use constructs the compiler
deprecates. The `rayon` unused imports are a genuine upstream cleanup, but they
cannot be fixed from this repository.

Cargo's lint cap is not treated as a waiver anywhere in this table.

[^memoffset-cfgs]: The 24 `memoffset` diagnostics are seven distinct
messages, counted per cfg name in the package log: `allow_clippy` (6),
`stable_offset_of` (6), `tuple_ty` (4), `stable_const` (2), `raw_ref_macros`
(2), `maybe_uninit` (2), and `doctests` (2).

### Verbatim diagnostic messages

The messages below are copied verbatim from `package.log` (Table 7); the counts
and sites are in Table 3. Type-specific variants repeat the wording with a
different type name.

<!-- markdownlint-disable MD013 --><!-- Diagnostic messages stay intact for
reviewability. -->

```text
num-traits: use of deprecated constant `core::usize::MAX`: replaced by the `MAX` associated constant on this type
num-traits: use of deprecated module `core::u32`: all constants in this module replaced by associated constants on the type
rayon: unused import: `super::plumbing::*`
rayon: unused import: `crate::iter::plumbing::*`
rayon: use of deprecated method `std::sync::atomic::Atomic::<usize>::fetch_update`: renamed to `try_update` for consistency
num-integer: use of deprecated constant `core::u64::MAX`: replaced by the `MAX` associated constant on this type
num-integer: use of deprecated associated function `core::num::<impl i8>::min_value`: replaced by the `MIN` associated constant on this type
memoffset: unexpected `cfg` condition name: `allow_clippy` (6)
memoffset: unexpected `cfg` condition name: `stable_offset_of` (6)
memoffset: unexpected `cfg` condition name: `tuple_ty` (4)
memoffset: unexpected `cfg` condition name: `stable_const` (2)
memoffset: unexpected `cfg` condition name: `raw_ref_macros` (2)
memoffset: unexpected `cfg` condition name: `maybe_uninit` (2)
memoffset: unexpected `cfg` condition name: `doctests` (2)
regex-syntax 0.6.29: use of deprecated module `std::u32`: all constants in this module replaced by associated constants on the type
regex-syntax 0.6.29: use of deprecated constant `std::u32::MAX`: replaced by the `MAX` associated constant on this type
regex-syntax 0.6.29: method `symmetric_difference` is never used
regex-syntax 0.6.29: call to `.borrow()` on a reference in this situation does nothing
thiserror-impl 1.0.69: hiding a lifetime that's elided elsewhere is confusing
logos-codegen 0.13.0: use of deprecated associated function `core::num::<impl usize>::max_value`: replaced by the `MAX` associated constant on this type
logos-codegen 0.13.0: hiding a lifetime that's elided elsewhere is confusing
ahash 0.8.15: unexpected `cfg` condition value: `128`
ahash 0.8.15: unexpected `cfg` condition name: `fuzzing`
ahash 0.8.15: methods `read_u128x2`, `read_u128x4`, `read_last_u16`, `read_last_u128x2`, and `read_last_u128x4` are never used
hashbrown 0.14.5: struct `RawIterHash` is never constructed
hashbrown 0.14.5: struct `RawIterHashInner` is never constructed
text-size 1.1.1: use of deprecated module `std::u32`: all constants in this module replaced by associated constants on the type
chumsky 0.9.3: hiding a lifetime that's elided elsewhere is confusing
allocator-api2 0.2.21: implicit autoref creates a reference to the dereference of a raw pointer (baseline; no longer emitted)
```

<!-- markdownlint-enable MD013 -->

The complete very verbose log is retained by the run owner and identified by
the SHA-256 in Table 7. The ledger records every distinct message shape so a
maintainer can match a diagnostic to a row without opening that file.

## Upstream ownership searches

The exact-owner searches were run on 2026-10-28, repeated on 2026-11-23, and
extended on 2026-11-28 for the four families the compiler date introduced.

- `dtolnay/thiserror`: `mismatched_lifetime_syntaxes` and `"hiding a lifetime"`
  returned no issue or pull request.
- `maciejhirsz/logos`: the same two queries returned no issue or pull
  request.
- `rust-lang/hashbrown`: `RawIterHash` returned related iterator work but
  nothing about the `raw` feature gating producing dead code;
  `"never constructed"` returned nothing. `0.14.5` is the last `0.14` release
  and its Unreleased section is empty, so no `0.14` patch will fix it. The site
  is gone in `0.15` and later. Clearing it needs both holders to move off
  `^0.14`: `chumsky 0.14` moves its own edge, but `rowan 0.17.0` and
  `0.18.0-alpha.2` still require `hashbrown ^0.14.3`, so the
  [rowan review][t-rowan] is the blocker.
- `rust-lang/regex`: `symmetric_difference "never used"` returned nothing.
- `Gilnaa/memoffset`: `rustc-check-cfg` over all issues and pull requests
  returned nothing. Issues were disabled when the ticket was written and are
  enabled again as of 2026-11-23.
- `tkaitchuck/aHash`: `fuzzing unexpected_cfgs` returned nothing;
  [PR 269][ahash-269] covers only the feature cfgs.
- `zesterer/chumsky`, now on Codeberg: `mismatched_lifetime_syntaxes`
  returned zero open, closed, or all results. The GitHub repository was
  archived on 2 April 2026.
- `zakarumych/allocator-api2`: [issue 41][a2-41] and [PR 42][a2-42] are the
  existing coverage. `0.2.22`, published 2026-11-26, carries the one-line fix.
- `rust-num/num-traits`: `deprecated` and `MAX MIN` found no report for these
  deprecations. Next action: contribute the associated-constant replacements;
  the owner action is not initiated by this qualification.
- `rayon-rs/rayon`: `unused import plumbing` found [PR 1306][rayon-1306],
  merged 2026-06-27, which fixes the 44 imports after the `1.12.0` release of
  2026-04-14; the diagnostic clears on the next release.
  `fetch_update deprecated` returned nothing, so those four need a contributed
  fix.
- `rust-num/num-integer`: `deprecated` and `min_value` found only the
  unrelated `Integer::divides` deprecation, so a contributed fix is the next
  action.
- `rust-analyzer/text-size`: `deprecated` and `std::u32` found no matching
  report, so a contributed fix is the next action.

A zero-result search is not proof that no owner exists; it records what was
searched and when.

## Migration tracking

Each major migration has its own review ticket. The three Cargo migrations
already have Dependabot change vehicles; the tickets are the review record, not
duplicate bumps.

Table 5. Migration tickets and their change vehicles.

| Migration                       | Ticket                   | Change vehicle                |
| ------------------------------- | ------------------------ | ----------------------------- |
| `thiserror 1.0 -> 2.0`          | [issue 468][t-thiserror] | [PR 155][pr-155] (Dependabot) |
| `logos 0.13 -> 0.16`            | [issue 469][t-logos]     | [PR 276][pr-276] (Dependabot) |
| `chumsky 0.9 -> 0.14`           | [issue 470][t-chumsky]   | [PR 465][pr-465] (Dependabot) |
| `rowan 0.17 -> a later release` | [issue 471][t-rowan]     | None; review only             |

## What a major migration would and would not buy

To keep the migration reviews evidence-based, the pinned toolchain was used to
compile two scratch consumers against candidate releases. The result is a mixed
picture, so no migration may be sold as a clean sweep.

Table 6. Measured effect of each candidate migration.

| Change                            | Measured effect on this inventory                                                                                                                                                                             |
| --------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `logos 0.13 -> 0.15.1`            | Removes both `regex-syntax 0.6.29` diagnostics and the `logos-codegen` lifetime diagnostic, but adds `lazy_static 1.5.1` with its own lifetime diagnostic.                                                    |
| `logos 0.13 -> 0.16.1`            | Same three removals, but pulls `regex-automata 0.4` and `aho-corasick 1.1.5`, adding 5 warnings across those two crates.                                                                                      |
| `thiserror 1.0.69 -> 2.0.21`      | Removes all nine `thiserror-impl` diagnostics.                                                                                                                                                                |
| `chumsky 0.9.3 -> 0.13.0`         | Removes the `chumsky` lifetime diagnostic but adds one `unused_import` warning. Moves `hashbrown` to `0.15.5`.                                                                                                |
| `chumsky 0.9.3 -> 0.14.2`         | Same one-for-one trade, with `hashbrown 0.16.1`.                                                                                                                                                              |
| `rowan 0.17 -> 0.18.0-alpha.2`    | No effect; `0.18.0-alpha.2` still declares `hashbrown 0.14.3` and `memoffset 0.9`.                                                                                                                            |
| `hashbrown 0.14.5 -> 0.17.2`      | The two `hashbrown` diagnostics clear only after both `chumsky` and `rowan` leave `0.14`; changing `hashbrown` alone cannot help while `rowan` pins `0.14.3`, and `allocator-api2 0.2.22` remains transitive. |
| `allocator-api2 0.2.21 -> 0.2.22` | Fixed in range: the one-line fix is published on the `0.2` line, so the caret resolution clears the diagnostic with no consumer change.                                                                       |
| `memoffset 0.9.1`                 | Unchanged; `0.9.1` is the newest release and `rowan 0.18.0-alpha.2` still requires `0.9`.                                                                                                                     |

A scratch consumer built from `chumsky 0.14.2`, `logos 0.16.1`,
`thiserror 2.0.21`, `rowan 0.18.0-alpha.2`, `hashbrown 0.17.2`,
`allocator-api2 0.4.0`, and `memoffset 0.9.1` reported 33 diagnostics across
six crates: fewer than 44, but with different owners, and still carrying
`allocator-api2 0.2.21` (the probe predates the `0.2.22` release),
`hashbrown 0.14.5`, and `memoffset 0.9.1` through `rowan`. That is a migration
problem to be reviewed on its own terms, not a warning-cleanup that can be
smuggled into this ticket.

## Consumer changes

No consumer change was applied, and the ledger therefore records "no consumer
change".

The reason is the constraint table above. A caret-compatible fix would have to
come from a newer release inside an existing range, and
`cargo update --dry-run` already resolves to the newest version of every
affected crate. The remaining options are major API migrations, which the
ticket requires to be reviewed separately.

## Upstream contacts

No upstream issue or pull request was opened by this qualification. One comment
was posted on the existing `allocator-api2` thread, and `0.2.22` then shipped
the fix; no further external contact was made. The dispositions are recorded
above with the contact that already exists for each:

- `allocator-api2`: resolved in range by `0.2.22` (2026-11-26), which carries
  the one-line fix from [PR 42][a2-42]. The request was recorded as a comment
  on [issue 41][a2-41] before the release; no further external contact was made.
- `ahash`: no existing owner, so a fix is to be contributed.
- `memoffset`: issues are enabled again as of 2026-11-23, but no fix or pull
  request exists and the repository has been dormant since 2024-03-26. An issue
  report, then a contributed `rustc-check-cfg` fix, is the available route.
- `chumsky`, `logos`, `hashbrown`, and `thiserror`: covered by the migration
  tickets in Table 5.

Record each new contact URL here once it exists.

## Run records

Each run is bound to the content tree it validated. A warning inventory is not
transferred validation for a later candidate.

### Historical evidence

The ticket's own inventory was captured on content tree
`da7bde9cc360dcd598b00eecbaae7740239dd283`, log `package.log`, SHA-256
`6d7dd56f51452c0c55830396ba8d79d5031ae5db06a4721d60709c0b73ac3b15`. It is
historical evidence only and does not validate any later tree.

### Package verification, tree `0e2c5ca8`

Table 7. Package verification record.

| Field                 | Value                                                                                |
| --------------------- | ------------------------------------------------------------------------------------ |
| Commit                | `1bf8c7590249ac0c12d5720c1758cddab1f19fea`                                           |
| Content tree          | `0e2c5ca8a8d64f541cd5c01b9bb861740157cd44`                                           |
| Package command       | `env -u CARGO_ENCODED_RUSTFLAGS RUSTFLAGS="-D warnings" cargo package -p ddlint -vv` |
| Command exit          | `0`                                                                                  |
| `tee` exit            | `0`                                                                                  |
| `package.log` SHA-256 | `f687d8eeacf26d7e712b8ae3b48ad9dce1c62f598d6c020058295e48e8290825`                   |
| Declared warnings     | `512`                                                                                |

`CARGO_ENCODED_RUSTFLAGS` was unset in the shell that produced this record; the
documented form clears it explicitly so the denial cannot be dropped by an
inherited value.

The workspace-wide `cargo package` form is blocked on this tree by the separate
`cli` package-metadata defect: its `ddlint` dependency declares a `path` with
no version, so Cargo refuses to verify that manifest (`command_exit=101`, log
SHA-256 `36177edfea33fef714a0332af917a04bdc220a009987a2cc44108e1eafed4a3b`). The
`-p ddlint` selector packages the crate this ledger qualifies and is otherwise
identical.

Per-crate counts, as the toolchain itself reports them:

Table 8. Warnings per crate.

| Crate            | Warnings |
| ---------------- | -------- |
| `num-traits`     | 365      |
| `rayon`          | 48       |
| `num-integer`    | 42       |
| `memoffset`      | 24       |
| `regex-syntax`   | 11       |
| `thiserror-impl` | 9        |
| `logos-codegen`  | 5        |
| `ahash`          | 4        |
| `hashbrown`      | 2        |
| `text-size`      | 1        |
| `chumsky`        | 1        |
| **Total**        | **512**  |

Attribution note: `cargo` builds crates in parallel and interleaves their
diagnostics. Attribution here comes from each diagnostic's own `-->` path,
which reconciles to the same 512 the toolchain declares.

Edits to this page after the recorded commit are documentation-only. The
package route is bound to the tree above; the later documentation gates are
recorded separately.

### Resolved graph, tree `0e2c5ca8`

`Cargo.lock` is ignored, so the graph is captured rather than committed. The
capture uses the pinned toolchain, the resolved lock, and the normal and build
edges:

```shell
cargo tree --locked --edges normal,build
```

Table 9. Resolved-graph capture record.

| Field          | Value                                                              |
| -------------- | ------------------------------------------------------------------ |
| Content tree   | `0e2c5ca8a8d64f541cd5c01b9bb861740157cd44`                         |
| Command exit   | `0`                                                                |
| `tee` exit     | `0`                                                                |
| Output lines   | `273`                                                              |
| SHA-256 digest | `33f666ef491e812c3417dabf277175f689d235f78fc4e25d8d490441517f5737` |

The capture resolves the eleven warning-producing crates in Table 8, plus
`allocator-api2 0.2.22`, which emits none. The set includes `ahash 0.8.15`,
`hashbrown 0.14.5`, `memoffset 0.9.1`, `regex-syntax 0.6.29`, `text-size 1.1.1`,
`chumsky 0.9.3`, `logos-codegen 0.13.0`, and `thiserror-impl 1.0.69`.

This is point-in-time evidence, not a reproducible guarantee. `Cargo.lock` is
ignored, so a later registry index could select a different caret-compatible
version while this tree stays unchanged. The digest therefore identifies what
was captured on that tree and day; it does not assert what a future resolution
will choose.

### Candidate scope

The candidate tree is the merged result of this branch and `main`, and pins
`nightly-2026-11-09`. That is later than the `nightly-2025-09-16` the ticket
names, because `main` moved the pin while this work was in progress. Merging
was unavoidable: the branch conflicted with `main`, and a conflicting pull
request runs no CI at all.

The compiler change is the reason the inventory grew from 44 to 512. The newer
compiler enables deprecation diagnostics the older one did not report, so the
two numbers measure different compilers rather than a regression in `ddlint` or
its dependencies. Table 4 separates the groups that appeared with the newer
compiler.

### Migration probes

Both probes are auxiliary evidence for Table 6, not package verification of
`ddlint`. Each is a scratch crate with a `[workspace]` table so it resolves
independently, built with the pinned toolchain under `RUSTFLAGS="-D warnings"`.

Table 10. Probe records.

| Probe                | Dependencies                                                                                                                                | Command exit | Warnings | Log SHA-256                                                        |
| -------------------- | ------------------------------------------------------------------------------------------------------------------------------------------- | ------------ | -------- | ------------------------------------------------------------------ |
| Newest-release probe | `chumsky 0.14.2`, `logos 0.16.1`, `thiserror 2.0.21`, `rowan 0.18.0-alpha.2`, `hashbrown 0.17.2`, `allocator-api2 0.4.0`, `memoffset 0.9.1` | `0`          | `33`     | `fac6be05eca777ade41c325b9ece9a57de4028ac068e740d757804d0fdd9c279` |
| Intermediate probe   | `chumsky 0.13.0`, `logos 0.15.1`                                                                                                            | `0`          | `3`      | `8797ba1da7c1c6d2fd75cb99d5c716936cf9f8020762dc925b04d36914c7fae2` |

In the newest-release probe, `ahash` is never compiled. `chumsky 0.14.2` uses
`hashbrown 0.16.1`, and `rowan 0.18.0-alpha.2` compiles `hashbrown 0.14.5` with
default features off, so the `ahash` feature is never enabled. The probe log
contains `ahash` only inside `hashbrown`'s `--check-cfg` feature list, which is
why the four `ahash` diagnostics clear under the [chumsky migration][t-chumsky]
while the two `hashbrown 0.14.5` diagnostics remain under the
[rowan review][t-rowan].

### Sequential gates

No single ordered run executed all seven gates on one tree, so the evidence is
recorded per step.

- Step 1, `make fmt`: local run on content tree
  `65f1e6519cd2acb94ee1770f16a00b516aa4cf91`, exit `0`.
- Step 2, `make check-fmt`: local run on the same tree, exit `0`. The CI
  `Format` step also runs this target.
- Step 3, `make typecheck`: local run on content tree
  `65f1e6519cd2acb94ee1770f16a00b516aa4cf91`, exit `0`. That tree is
  code-identical to the package tree `0e2c5ca8`; only documentation differs.
- Step 4, `make lint`: local run on the same tree, exit `0`. The CI `Lint`
  step also runs this target, including the rolling Whitaker suite.
- Step 5, `make test`: the local run was stopped by the harness time limit
  while the trybuild user-interface suite was still running. The CI `Test` step
  runs `make test` on the same content and succeeded, and that is the recorded
  result. The interruption is not a test failure.
- Step 6, `make markdownlint`: local run on content tree
  `65f1e6519cd2acb94ee1770f16a00b516aa4cf91`, exit `0`, and re-run after each
  later documentation edit. The CI `Lint Markdown` step runs the markdownlint
  action directly rather than this target and re-validates each pushed commit.
- Step 7, `make nixie`: local run on the same tree, exit `0`, and re-run after
  each later documentation edit. No CI step runs this target.

The CI run below is the external, immutable reference for the steps CI runs.
Run [46193589555][ci-run] on commit `db4812abd02cad8ac87dee5d2dbf3774a0eb1fbc`
completed seven steps successfully. Later documentation-only commits are
re-validated by their own CI runs. The run does not cover `make nixie`, the
resolved-graph capture, or package verification; those rely on their own
records above.

Table 11. CI step results for run `46193589555`.

| Step                              | Conclusion |
| --------------------------------- | ---------- |
| Format                            | `success`  |
| Lint Markdown                     | `success`  |
| Install the Whitaker Dylint suite | `success`  |
| Lint                              | `success`  |
| Test                              | `success`  |
| Workflow contract tests           | `success`  |
| Generate coverage                 | `success`  |

## Differences from the baseline

The ticket's baseline is 44 warnings across eight crates on
`nightly-2025-09-16`. The current candidate reports 512 across eleven crates on
`nightly-2026-11-09`; a twelfth, `allocator-api2`, now emits none. The
difference is almost entirely the compiler date, which `main` moved while this
work was in progress.

Table 12. Baseline versus current candidate.

| Crate            | Baseline | Current | Change   | Cause                                   |
| ---------------- | -------- | ------- | -------- | --------------------------------------- |
| `num-traits`     | —        | 365     | +365     | newer compiler's `deprecated` lints     |
| `rayon`          | —        | 48      | +48      | newer compiler, plus `unused_imports`   |
| `num-integer`    | —        | 42      | +42      | newer compiler's `deprecated` lints     |
| `memoffset`      | 24       | 24      | 0        | unchanged                               |
| `regex-syntax`   | 2        | 11      | +9       | newer compiler's `deprecated` lints     |
| `thiserror-impl` | 9        | 9       | 0        | unchanged                               |
| `logos-codegen`  | 1        | 5       | +4       | newer compiler's `deprecated` lints     |
| `ahash`          | 4        | 4       | 0        | `0.8.15` moves the sites; no net change |
| `hashbrown`      | 2        | 2       | 0        | unchanged                               |
| `allocator-api2` | 1        | 0       | -1       | fixed in `0.2.22`                       |
| `text-size`      | —        | 1       | +1       | newer compiler's `deprecated` lint      |
| `chumsky`        | 1        | 1       | 0        | unchanged                               |
| **Total**        | **44**   | **512** | **+468** | compiler date and `0.2.22`              |

Every original group survives at the same count except `allocator-api2`, whose
single diagnostic is fixed in range. `ahash` resolves to `0.8.15` (2026-11-28),
which moves the sites but leaves the `128` condition value, the `fuzzing`
condition name, and the dead-code methods in place, so its four diagnostics are
unchanged in number.

The `+468` is not a dependency regression and must not be waived. It is the 469
diagnostics the compiler date introduced across six crates, less the one
`allocator-api2` diagnostic that `0.2.22` fixed. Four of the six (`num-traits`,
`rayon`, `num-integer`, and `text-size`) are each at their newest in-range
release and carry "contribute upstream fix", except the 44 `rayon` unused
imports, which await the release carrying [PR 1306][rayon-1306]. The other two
are the 9 `regex-syntax` and 4 `logos-codegen` additions, already covered by
their separate major migrations. A compiler-date rollback would hide all of
them again; that would be exactly the kind of suppression the ticket forbids.

[ci-run]: https://github.com/leynos/ddlint/actions/runs/46193589555
[issue-400]: https://github.com/leynos/ddlint/issues/400
[a2-41]: https://github.com/zakarumych/allocator-api2/issues/41
[a2-42]: https://github.com/zakarumych/allocator-api2/pull/42
[ahash-269]: https://github.com/tkaitchuck/aHash/pull/269
[rayon-1306]: https://github.com/rayon-rs/rayon/pull/1306
[t-thiserror]: https://github.com/leynos/ddlint/issues/468
[t-logos]: https://github.com/leynos/ddlint/issues/469
[t-chumsky]: https://github.com/leynos/ddlint/issues/470
[t-rowan]: https://github.com/leynos/ddlint/issues/471
[pr-155]: https://github.com/leynos/ddlint/pull/155
[pr-276]: https://github.com/leynos/ddlint/pull/276
[pr-465]: https://github.com/leynos/ddlint/pull/465
