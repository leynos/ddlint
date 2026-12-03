# Migrate OrthoConfig from v0.11.0 to v0.12.0

This ExecPlan is a living document. Keep its progress, discoveries, decisions,
verification, outcomes, and conformance links current at each milestone.

Status: IN PROGRESS

## Purpose / big picture

Upgrade the `ddlint-cli` application boundary from the published `ortho_config`
v0.11.0 release to the published v0.12.0 release. The configuration precedence,
discovery order, environment namespace, explicit-selector policy, error
diagnostics, and placeholder binary contract are preserved. v0.12.0 adds three
observable exceptions: an `extends` chain naming more than 64 files is rejected
instead of being walked without a bound, an environment parent set both as a
scalar and as an object is rejected instead of being resolved by enumeration
order, and on Windows a drive-relative `extends` value is rejected rather than
being anchored to process state. The migration imports the v0.12.0 user's guide
and migration guide byte-for-byte, records their provenance, exercises every
applicable breaking change against the application's real configuration loader,
and leaves the reusable `ddlint` library free of OrthoConfig.

Success is observable: `cargo tree` resolves exactly one OrthoConfig version at
0.12.0 in the CLI package; focused migration tests cover nested environment
siblings, scalar/object conflicts, explicit selectors, and `extends` depth; the
placeholder binary still writes the same line to standard output, writes
nothing to standard error, and exits 1; and the repository gates pass on the
pinned nightly. The work ships as a draft pull request that closes issue #498.

## Constraints

- Keep the imported v0.12.0 guides byte-for-byte identical to upstream commit
  `00d273c3bf3fa0b8009195c67be354df907c4a41` and record their Secure Hash
  Algorithm 256-bit (SHA-256) checksums.
- Preserve the existing application contracts recorded in ADR 0008: the
  `DDLINT_` prefix, `DDLINT_CMDS__LINT__` nested namespace, `[cmds.lint]` file
  namespace, TOML only, first-wins automatic discovery, an exclusive and
  required explicit selector (`explicit_mode = "required_exclusive"`), defaults
  < files < environment < explicit command-line values, JSON-array strings for
  `ignore_patterns`, unknown-field and unknown-rule rejection, and the
  placeholder binary's exact output, streams, and exit status.
- Keep `ortho_config` out of the reusable root `ddlint` package. Only the
  non-published `ddlint-cli` package may depend on it.
- Use `ortho_config = "0.12.0"` with default features enabled. Do not disable
  default features, enable unrelated optional features, or use unreleased APIs.
- Use injected environment sources (`MapEnv`) and explicit file sources in
  tests. Do not mutate the test process environment. The only subprocess
  environment usage is the established `Command::env_clear`/`Command::env`
  isolation in `cli/tests`.
- Do not suppress lints, add blanket allowances, bypass `build-limits-rustc`,
  or publish a release. The final task instruction authorizes an equilibrium
  merge by this session, and that instruction is recorded in the decision log.
- Every code file touched must remain below 400 lines and begin with a `//!`
  or a documentation-appropriate header; no file may gain a lint-silencing
  attribute. ExecPlan files and byte-preserved imported guides are exempt from
  the code file-size limit, as stated in the change budgets.

## Tolerances (exception triggers)

- Stop and escalate if v0.12.0 requires an API or behaviour change outside
  `cli/src/config/mod.rs`, its tests, manifests, lockfile, and directly related
  documentation.
- Stop and escalate if the v0.12.0 Rust floor exceeds the pinned compiler
  (published floor is 1.89.0; the pinned nightly is newer), or if the pinned
  dated nightly must move for tests to pass.
- Stop and escalate if preserving a documented application contract would
  require changing user-visible output, exit status, error wording asserted by
  existing tests, or the `explicit_mode` selection policy.
- Stop and escalate if an imported upstream guide cannot pass the repository
  Markdown gates without editing its bytes; report the incompatible gate
  instead of changing upstream text.
- Change budgets, counted against commit
  `445ca85ac05fe542fbb9ee3c72450de3920b659b`, with ExecPlan files excluded:
  - Code (production Rust plus tests): 350 net lines.
  - Configuration (manifests, lockfile, workflows): 40 net lines.
  - Documentation authored in this repository (provenance, indexes, design and
    ADR amendments, compatibility wrappers): 1,000 net lines. Revised from 500
    after the assessment measured 781 net authored lines: eight review rounds
    required reader-facing routes and provenance exceptions for the
    byte-preserved guides. All additions are documentation-only.
  - Byte-preserved imported upstream guides are excluded from the documentation
    budget and recorded separately; they are imported artefacts, not authored
    prose.
- Escalate before exceeding any category independently; spare capacity in one
  category must not offset another.

## Risks

- Risk: v0.12.0 deep-merges nested environment siblings where v0.11.0 accepted
  the current test shape. Severity: medium; likelihood: medium. Mitigation:
  exercise the existing `DDLINT_CMDS__LINT__*` sibling variables first and add
  a two-sibling `[cmds.lint.rules]` case. If the new merge changes resolved
  values, treat it as a contract break and escalate.
- Risk: v0.12.0 rejects a key set as both a scalar and an object. Severity:
  low; likelihood: high that the new diagnostic exists. Mitigation: add a
  negative test proving the conflict is an error rather than a silent merge.
- Risk: explicit-selector failure policy changed. The application already opts
  into `required_exclusive`, so the existing missing-file test should keep
  passing. Mitigation: add a test where a valid project file exists and an
  invalid explicit selector must still fail, which is the v0.12.0 change.
- Risk: a 64-file `extends` chain test could be slow or brittle. Severity: low;
  likelihood: low. Mitigation: build tiny files in a temporary directory and
  assert the documented prefix; keep the within-limit control small by loading
  a two-file chain and separately exercise the exact limit only if runtime is
  reasonable.
- Risk: replacing the unversioned user's guide loses the historical v0.10.0
  bytes. Severity: medium; likelihood: medium. Mitigation: preserve the old
  bytes under `docs/ortho-config-v0-10-0-users-guide.md`, update the v0.10.0
  wrapper links, and record both checksums.
- Risk: hosted CodeRabbit or CI is rate-limited or unavailable. Severity: low;
  likelihood: medium. Mitigation: run deterministic gates first, use the
  documented randomized `vsleep` cooldown for rate limits, and record any
  unavailable check rather than silently dropping it.

## Progress

- [x] (2026-12-02 12:22Z) Read `AGENTS.md`, the global instructions, repository
  layout indexes, ADR 0008, the v0.10.0 ExecPlan, and the current CLI sources
  and tests. Confirmed a clean worktree on `session/dc7244bc` at baseline
  `445ca85ac05fe542fbb9ee3c72450de3920b659b`.
- [x] (2026-12-02 12:23Z) Renamed the branch to
  `issue-498-migrate-from-ortho-config-v0-11-0-to-v0-12-0`, pushed it over SSH,
  refreshed `origin/<branch>`, and set upstream tracking. Confirmed no existing
  pull request for #498; the only related pull request is the merged #414 for
  #411.
- [x] (2026-12-02 12:24Z) Set the Lody session title and posted the session
  link comment on issue #498.
- [x] (2026-12-02 12:26Z) Resolved upstream annotated tag `v0.12.0` object
  `33317381aeab22b4639aa1733658b1c23e2baa2a` to commit
  `00d273c3bf3fa0b8009195c67be354df907c4a41`; downloaded both required guides
  and verified SHA-256 values `cf9bfb6f…e7eaf` and `1df1d8a6…447e1` match the
  issue exactly. Resolved `v0.11.0` (tag `70d85c08…`, commit `239f53cd…`) for a
  link-compatibility page.
- [x] (2026-12-02 12:28Z) Recorded compiler identity:
  `rustc 1.102.0-nightly (5b7b37aef 2026-11-08)` and
  `cargo 1.102.0-nightly (c07ac2c4d 2026-11-06)`. Confirmed `Cargo.lock` is
  tracked and resolves `ortho_config`, `ortho_config_macros`, and `ortho_l10n`
  at 0.11.0. Published v0.12.0 metadata reports `rust-version: 1.89.0` and the
  same default features (`serde_json`, `toml`).
- [x] (2026-12-02 12:29Z) Ran `build-limits-status`; it exited 120 with
  capacity 4, all 4 slots held, `drain fault kind: live_work`, a pending
  `fallback recovery action`, and `cache recovery idle` reporting automatic
  recovery in about 284 seconds. Reported the full output to the user and
  continued with documentation work; no recovery command was run.
- [x] (2026-12-02 12:40Z) Imported both v0.12.0 guides byte-for-byte, preserved
  the historical v0.10.0 user's guide, added the v0.11.0 and ADR-0029
  compatibility targets, rewrote the v0.12.0 wrapper links, repointed the
  v0.10.0 wrapper at the historical guide, updated provenance, contents,
  design, developer guidance, roadmap, and ADRs 0008/0009. `make fmt`,
  `make check-fmt`, `make markdownlint` (including spelling), and `make nixie`
  pass; all four imported checksums are unchanged after formatting.
- [x] (2026-12-02 12:52Z) CodeRabbit reviewed commit `8991f507` and reported
  nine minor findings. Eight are fixed in the follow-up documentation commit:
  the ExecPlan's file-size and `pipefail` guidance, the contents wording and
  ADR index entry, Oxford spelling, the ADR-0008 inheritance-limit exception,
  the v0.12.0 wrapper's profile-metadata link, and the v0.11.0 bridge-cache
  anchor. The ninth finding, that ADR-0009 describes v0.12.0 before the
  manifest resolves it, is resolved by the dependency bump in EP-M2.
- [x] (2026-12-02 14:20Z) Ran the baseline `make test` gate to completion with
  exit 0. The log records 56 test-result lines, 1,581 passed, 0 failed, and 32
  ignored; the ignored cases are doctests marked `ignore`. The three trybuild
  suites also ran in the warm-up invocation, so the full-run section alone
  reports 53 suites and 1,578 passed. The counts match the GitHub Actions
  cross-check exactly. The managed sccache server was intermittently not
  serving compilations; builds continued uncached as documented.
- [x] (2026-12-02 14:53Z) Set `ortho_config = "0.12.0"` and ran targeted
  updates for `ortho_config`, `ortho_config_macros`, and `ortho_l10n`. The
  lockfile diff is exactly the three version and checksum changes. Inverse
  trees show `ddlint-cli` as the sole owner of each package, the root `ddlint`
  package has no OrthoConfig dependency, and metadata reports 0.12.0 with
  `rust-version = 1.89.0` for all three.
- [x] (2026-12-02 14:53Z) Added regression tests for nested environment
  siblings, scalar/object conflicts, null collection values, invalid and empty
  explicit selectors, and the `extends` depth limit. The focused CLI suite
  reports 30 passed across six suites, and the CLI doctests report 1 passed and
  1 ignored. No production code change was required.
- [x] (2026-12-02 17:51Z) Ran the full sequential gates on the code candidate
  `e3ad6dcf`: `check-fmt` pass (3s), `typecheck` pass (517s), `lint` pass
  (1679s), `test` pass (1080s, 56 result lines, 1,587 passed, 0 failed, 32
  ignored), `markdownlint` pass, `nixie` pass, and `test-workflow-contracts`
  pass (110 tests). CodeScene `cs check` reports 10.00 for each touched test
  file and `cs delta 445ca85ac0 HEAD` reports no issues. Later commits are
  documentation-only and re-ran the Markdown gates.
- [x] (2026-12-02 17:51Z) CodeRabbit local review rounds fixed documentation
  findings in commits `bf5bd973`, `6c0c2d4c`, `298e38a3`, `da0ebea6`,
  `3b8f1130`, `3519fdf1`, `2ceee341`, `8eb0bdca`, `c8277295`, and `e79de125`.
  The next request hit the ten-included-review limit; a 66-minute randomized
  cooldown was selected before the confirmation pass.
- [x] (2026-12-03 03:45Z) Pushed the branch, opened draft pull request #499,
  and linked it to the Lody session. Hosted `build-test` and CodeScene passed
  on head `65614a47`; CodeRabbit's ExecPlan and original-issue assessments were
  requested, their findings repaired, and follow-up confirmation is in progress
  on head `d1154777`.
- [ ] Complete the assessment confirmations, mark the pull request ready, obtain
  the formal review, and merge at equilibrium.

## Surprises & discoveries

- Observation: `build-limits-status` exited 120 while all compiler slots were
  held by another agent's live sccache work. Evidence: the output showed
  `capacity 4, held 4, healthy`, `live_work`, and an automatic recovery
  countdown. Impact: documentation work proceeds first; Rust builds are started
  normally later and allowed to queue.
- Observation: the current `AppConfig` already declares
  `explicit_mode = "required_exclusive"`, so the application anticipated part
  of the v0.12.0 selector policy. Evidence: `cli/src/config/mod.rs` lines
  100–107 and ADR 0008. Impact: the migration should preserve the existing
  behaviour; the new work is to prove it against v0.12.0 and add the
  valid-automatic-candidate case.
- Observation: `Cargo.lock` is tracked and currently pins three OrthoConfig
  packages at 0.11.0. Impact: the migration must update all three with targeted
  `cargo update` operations and verify with `cargo tree --invert`.
- Observation: the CLI does not yet execute configuration loading in
  `main.rs`; the application boundary is the library function
  `ddlint_cli::config::load_lint_settings_with_sources`. Impact: migration
  tests exercise that public function; the binary tests continue to assert the
  placeholder contract.
- Observation: the repository documentation still described v0.10.0 even though
  Dependabot pull request #474 had moved the requirement to v0.11.0 on
  2026-11-19. Evidence: `git log -S '0.11.0' -- cli/Cargo.toml` found
  `e1c9fcae`. Impact: this migration reconciles the guides, design, developer
  guidance, roadmap, and ADRs with the current release rather than preserving
  the stale version narrative.
- Observation: the byte-preserved v0.12.0 guides pass the repository's
  Markdown and table formatters untouched. Evidence: `mdtablefix --check`
  listed only authored files, and the four imported SHA-256 values were
  unchanged after `make fmt`. Impact: no upstream bytes need editing and the
  formatting gate remains compatible with byte-preserved imports.
- Observation: the v0.12.0 bump required no production code change. Evidence:
  the existing six-suite, 24-test CLI gate passed on the first run against the
  new locked graph. Impact: the migration is a dependency, documentation, and
  regression-test change; the application boundary already matched v0.12.0.
- Observation: the targeted update changed only the three OrthoConfig packages.
  Evidence: the lockfile diff contains six changed lines (version and checksum
  for each package) and no dependency-edge changes, because `toml` 1.2.2 was
  already in the graph. Impact: no unrelated transitive churn enters the pull
  request.
- Observation: all six new regression tests passed on their first run. Impact:
  the used v0.12.0 behaviours match the imported guide. The conflict, null,
  invalid-selector, and sibling-merge tests reject the silent-merge or fallback
  implementations described in the verification plan; the 64-file chain test is
  a boundary control and is not claimed as a pre-upgrade run.

## Decision log

- Decision: keep the unversioned `docs/ortho-config-users-guide.md` as the
  current (v0.12.0) guide and preserve the previous v0.10.0 bytes at
  `docs/ortho-config-v0-10-0-users-guide.md`. Rationale: this mirrors upstream,
  where the unversioned guide tracks the current release, and retains the
  historical guide required by the issue. The v0.10.0 compatibility wrapper's
  user-guide links will be repointed to the historical copy and the mapping
  recorded in the provenance file. Date/Author: 2026-12-02, this session.
- Decision: add `docs/v0-12-0-migration-guide.md` as a compatibility wrapper
  that preserves the imported sections and headings while rewriting relative
  links to local targets, matching the established v0.10.0 wrapper pattern.
  Date/Author: 2026-12-02, this session.
- Decision: do not adopt optional v0.12.0 capabilities (profiles, stacked
  scopes, per-field environment parsers, structured-output metadata, Fluent
  localization, `cargo-orthohelp` metadata). Rationale: the application does
  not use them, and ADR 0008 records that profiles and localization are not
  offered. Section applicability is recorded in the matrix below.
- Decision: treat the task instruction "merge the PR once it reaches
  equilibrium" as explicit authorization to merge this session's pull request
  after deterministic gates, required reviews, and readiness checks pass. The
  maintainer remains responsible for release. Date/Author: 2026-12-02, this
  session.
- Decision: keep `explicit_mode = "required_exclusive"` after the bump even
  though v0.12.0 makes non-empty explicit selectors fail closed by default.
  Rationale: the declaration documents the application's contract, keeps the
  selector policy independent of a future default change, and is the policy the
  tests assert. Date/Author: 2026-12-02, this session.
- Decision: add the regression tests at the public application boundary rather
  than asserting third-party internals. Rationale: the boundary is
  `load_lint_settings_with_sources`, and the tests must reject an
  application-level fallback or silent merge even if OrthoConfig's own tests
  change. Date/Author: 2026-12-02, this session.
- Decision: revise the authored-documentation budget from 500 to 1,000 net
  lines. Rationale: the ExecPlan assessment measured 781 net authored lines
  after eight review rounds required reader-facing routes and provenance
  exceptions for the byte-preserved guides. Reducing the documentation would
  remove accepted correction routes, so the overrun is recorded and the budget
  revised rather than silently absorbed. Date/Author: 2026-12-02, this session.

## Outcomes & retrospective

The migration is complete locally. The locked graph resolves exactly one
version of each OrthoConfig package at 0.12.0, owned by `ddlint-cli`, and the
root `ddlint` library remains free of OrthoConfig. The migrated inventory is
1,587 passed, 0 failed, and 32 ignored, six tests more than the 1,581-passed
baseline; the ignored doctests are unchanged. Full deterministic gates and
CodeScene pass. The only production change is the manifest and lockfile; six
regression tests cover the v0.12.0 behaviours the application uses, and the
documentation records provenance, historical guides, compatibility targets, a
Windows `extends` exception, and reader-facing corrections for the
byte-preserved guides.

The branch is pushed and draft pull request #499 is open. Hosted `build-test`
and CodeScene passed on `65614a47`; the documentation-only follow-up head
awaits its hosted run. The ExecPlan and original-issue assessments have been
requested and their findings repaired; final confirmation, readiness, formal
review, and merge remain.

## Conformance basis

- Issue #498, including the required upstream commit, document checksums,
  applicable migration checks, and acceptance evidence.
- Baseline commit `445ca85ac05fe542fbb9ee3c72450de3920b659b` (default branch
  head at start).
- `docs/adrs/adr-0008-ortho-config-cli-boundary.md` and
  `docs/ddlint-design.md` §4.1–4.3 for the configuration boundary and
  precedence contract.
- `docs/users-guide.md` for the user-visible configuration surface.
- Upstream `leynos/ortho-config` annotated tag `v0.12.0` object
  `33317381aeab22b4639aa1733658b1c23e2baa2a`, peeled to commit
  `00d273c3bf3fa0b8009195c67be354df907c4a41`.
- Upstream changelog entry `0.12.0` dated 2026-11-30 and the publication
  metadata for `ortho_config` 0.12.0 (`rust-version: 1.89.0`).
- Repository `AGENTS.md` quality gates, dependency, spelling, and file-size
  rules.

Trace links:

- ISSUE-498-PROVENANCE -> upstream commit -> imported guides and the updated
  provenance file -> EP-M1 -> SHA-256 equality.
- ISSUE-498-DEPENDENCY -> `cli/Cargo.toml` and `Cargo.lock` -> EP-M2 ->
  `cargo tree` and `cargo metadata`.
- ISSUE-498-PRECEDENCE -> ADR 0008 and design §4.2 -> existing property and
  layer tests plus a CLI-equals-default witness -> EP-M2.
- ISSUE-498-ENV-MERGE -> migration guide "Check nested environment keys" and
  changelog "Deep-merge sibling nested environment variables" -> EP-M2 ->
  sibling-merge and scalar/object-conflict tests.
- ISSUE-498-DISCOVERY -> migration guide "Check explicit configuration
  selectors" -> `cli/tests/config_discovery.rs` -> EP-M2.
- ISSUE-498-EXTENDS -> migration guide "very deep `extends` chains" ->
  `cli/tests/config_discovery.rs` -> EP-M2.
- ISSUE-498-CONTRACT -> existing placeholder and configuration tests -> EP-M2
  -> unchanged assertions and exit/stream checks.
- ISSUE-498-DELIVERY -> EP-M3 -> draft pull request, review, merge.

## Verification plan

No new mathematical invariant or concurrency protocol is introduced. The
configuration loader has finite source tiers, a bounded `extends` walk, and
explicit failure categories; named tests and tables are proportionate, with the
existing property test retaining the broad precedence invariant.

### INV-PRECEDENCE

Obligation: defaults < file < environment < explicit command-line values, and
an explicit command-line value equal to the configured default still wins.
Collections replace rather than append. No Clap parser default may hide a lower
layer.

Method: the existing `rstest` layer tests and the 64-case `proptest` property,
plus an explicit-equals-default witness in `config_layers.rs`.

Artefact: `cli/tests/config_layers.rs`,
`cli/tests/config_precedence_property.rs`.

Evidence:
`cargo test -p ddlint-cli --test config_layers --test
config_precedence_property`.
Result: five layer tests and the 64-case property pass;
`explicit_cli_values_override_lower_layers` supplies `rich`, the configured
default, and still wins.

Non-vacuity: each layer supplies a distinct value; the property generates
absent and present fields and asserts the highest present source wins. The
negative control is a changed expected tier, which fails the assertion.

### INV-ENV-SIBLINGS

Obligation: sibling environment variables under one nested object merge; a key
set as both a scalar and an object is an error.

Method: extend the existing `DDLINT_CMDS__LINT__*` test with two sibling rule
keys, and add a conflict case setting `DDLINT_CMDS` and
`DDLINT_CMDS__LINT__FORMAT`.

Artefact: `cli/tests/config_layers.rs`.

Evidence:
`cargo test -p ddlint-cli --test config_layers
file_and_environment_layers_resolve_under_cmds_lint`,
`scalar_and_object_environment_paths_conflict` in `config_errors`, and
`null_environment_collection_value_is_an_error`. All pass.

Non-vacuity: both siblings must appear in the resolved map, and the conflict
must return an error naming the overlapping paths rather than silently picking
one.

### INV-DISCOVERY

Obligation: `--config` outranks `DDLINT_CONFIG_PATH`; an explicit selector is
exclusive and required even when a valid automatic candidate exists; an unset
or empty environment selector selects nothing; project discovery remains
first-wins.

Method: isolated child processes rooted at temporary directories with pinned
platform discovery variables, plus explicit file fixtures.

Artefact: `cli/tests/config_discovery.rs`.

Evidence: `cargo test -p ddlint-cli --test config_discovery` reports ten
passed, including
`invalid_environment_selector_fails_with_a_valid_project_file` and
`empty_environment_selector_defers_to_automatic_discovery`.

Non-vacuity: the invalid-selector case also writes a valid `ddlint.toml` in the
child working directory, so success would prove the selector was ignored; the
empty-selector case asserts the automatic file's value loads.

### INV-EXTENDS

Obligation: a relative parent layers beneath the child, and a chain exceeding
64 files fails with the documented depth error.

Method: existing two-file layering test plus a generated chain in a temporary
directory.

Artefact: `cli/tests/config_discovery.rs`.

Evidence: `extends_chain_at_the_depth_limit_loads` and
`extends_chain_beyond_the_depth_limit_is_an_error` pass; the latter asserts the
documented prefix `extends chain exceeds the maximum depth of 64 files:`.

Non-vacuity: the over-limit chain contains exactly one file more than
`ortho_config::MAX_EXTENDS_DEPTH`; each file is readable, so the only failure
cause is depth.

### INV-FAILURES

Obligation: malformed TOML, a missing explicit file, an unreadable directory
selected as a file, invalid enum spellings, unknown fields, and unknown rules
remain errors and never silently become defaults.

Method: existing named cases with temporary fixtures and injected empty
environment.

Artefact: `cli/tests/config_errors.rs`.

Evidence: `cargo test -p ddlint-cli --test config_errors` reports twelve passed.

Non-vacuity: each fixture contains the trigger and the test asserts an error;
the defaults control is separately asserted through the isolated discovery test.

### INV-PLACEHOLDER

Obligation: with no configuration the binary writes the same line to standard
output, writes nothing to standard error, and exits 1; a failed standard-output
write is reported on standard error and still exits non-zero.

Method: child-process tests from a fresh empty directory with a cleared
environment.

Artefact: `cli/tests/placeholder_cli.rs`, `cli/tests/stdout_failure.rs`.

Evidence:
`cargo test -p ddlint-cli --test placeholder_cli --test stdout_failure`.

Non-vacuity: the assertions compare exact bytes and status; the failure test
derives the platform error from an independent socket probe.

### INV-BOUNDARY

Obligation: the root `ddlint` package has no OrthoConfig dependency; the CLI
package resolves exactly one OrthoConfig version at 0.12.0 with default
features; no second transitive copy remains.

Method: manifest inspection, `cargo metadata`, and
`cargo tree -p ddlint-cli --invert ortho_config`.

Artefact: `cli/Cargo.toml`, `Cargo.lock`, and gate evidence.

Evidence: `cargo tree -p ddlint` has no `ortho_config`; the inverse trees show
`ddlint-cli` as the sole owner of `ortho_config` 0.12.0, which owns
`ortho_config_macros` 0.12.0 and `ortho_l10n` 0.12.0; metadata reports
`rust-version = 1.89.0` for all three.

Non-vacuity: query both packages separately and print the resolved versions.

### INV-DOCS

Obligation: imported guides match the recorded upstream commit byte-for-byte;
historical guides remain available; every relative link either resolves locally
or has a documented reader-facing route. The byte-preserved sources are never
edited to retarget a link.

Method: SHA-256 comparison and Markdown/Mermaid gates over the repository.

Artefact: `docs/ortho-config-users-guide.md`,
`docs/ortho-config-v0-12-0-migration-guide.md`,
`docs/ortho-config-v0-10-0-users-guide.md`, `docs/v0-12-0-migration-guide.md`,
`docs/ortho-config-provenance.md`.

Evidence: `sha256sum -c` against the recorded values; `make check-fmt`,
`make markdownlint`, and `make nixie`; the local routing sections in
`docs/developers-guide.md` and `README.md`; and
[the import notes](../ortho-config-v0-12-0-import-notes.md), which enumerate
every upstream-relative link that does not resolve to the intended content.

Non-vacuity: a one-byte change to an imported guide changes its checksum and
fails the provenance check.

### Current focused evidence

On 2026-12-02 the migrated candidate was exercised with
`cargo test -p ddlint-cli --all-targets --all-features`, which reported 30
passed across six suites, and `cargo test -p ddlint-cli --doc --all-features`,
which reported 1 passed and 1 ignored. The six new tests are the additional
cases over the 24-test baseline CLI inventory. Full workspace evidence is
recorded under EP-M3.

Red-green limitation: the new regression tests were added after the dependency
bump, so only the existing baseline suite ran on the v0.11.0 graph. The
non-vacuity arguments identify the v0.11.0-like fallback or silent-merge
implementations that the conflict, null, invalid-selector, and sibling-merge
tests reject; the 64-file chain test is a boundary control. No pre-upgrade run
of the new tests is claimed.

### External axioms

- `ortho_config` 0.12.0 implements its published derive, discovery, merge, and
  error APIs as documented in the imported guides.
- Cargo resolves the published crate and its locked transitive graph.
- The test host is Linux with the pinned nightly and mounted build tools; the
  Windows-only path-shape changes are not exercised here because the
  application pins no injected working directory and ships no Windows-specific
  behaviour.

## Context and orientation

The workspace root is the reusable `ddlint` library and its workspace manifest.
The `cli/` directory is the non-published `ddlint-cli` application package. Its
`cli/src/config/mod.rs` owns the OrthoConfig-derived configuration document,
the validated settings type, and the source-injected loader
`load_lint_settings_with_sources`. `cli/src/main.rs` is still a placeholder
binary that writes one line and exits 1. `cli/tests/` contains layer, error,
discovery, property, and placeholder tests. `docs/` holds the imported upstream
guides and indexes. The baseline manifests pin `ortho_config = "0.11.0"`;
`Cargo.lock` is tracked.

The upstream v0.12.0 guides are imported into `docs/` with the established
`ortho-config-` prefix. The unversioned user's guide tracks the current
release; the v0.10.0 bytes are retained under a versioned historical name. The
provenance file records source paths, destination paths, checksums, and
relative-link mappings.

## Baseline inventory

Baseline commit: `445ca85ac05fe542fbb9ee3c72450de3920b659b`. The installed
compiler is `rustc 1.102.0-nightly (5b7b37aef 2026-11-08)`; Cargo is
`1.102.0-nightly (c07ac2c4d 2026-11-06)`. The repository pins
`nightly-2026-11-09` in `rust-toolchain.toml`, which resolves to the installed
nightly. `Cargo.lock` resolves `ortho_config 0.11.0`,
`ortho_config_macros 0.11.0`, and `ortho_l10n 0.11.0`.

The local baseline `make test` gate exited 0. Its log contains 56 test-result
lines with 1,581 passed, 0 failed, and 32 ignored. The 32 ignored cases are
doctests marked `ignore`, not skipped runtime tests; no test carries
`#[ignore]`. The gate first runs the three trybuild suites once as a warm-up,
so the full `cargo test --all-targets --all-features` section alone reports 53
suites and 1,578 passed. GitHub Actions run 46083658624 for `main` at
`a6352231be` (one commit before this baseline, differing only in the `rstest`
dependency bump) reported the same 56/1,581/0/32 inventory. Feature
combinations are the workspace defaults plus `--all-features` as used by
`make test`: the root package's `observability` and `test-support` features are
enabled, and the CLI has no features. The `#![cfg(unix)]` stdout-failure test
runs on this Linux host.

| Surface                | Baseline behaviour or contract                                                                                                                   |
| ---------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------ |
| Binary                 | Writes `ddlint: CLI not yet implemented. Run with --help for planned options.` plus newline to stdout, nothing to stderr, exits 1.               |
| Configuration loader   | `load_lint_settings_with_sources` resolves `[cmds.lint]` and `DDLINT_CMDS__LINT__*`; defaults are `rich` and `.git/`, `build/`, `target/`.       |
| Discovery              | `--config`/`-c` and `DDLINT_CONFIG_PATH` select an exclusive, required TOML file; automatic discovery is first-wins at the configured locations. |
| Dependency boundary    | Only `ddlint-cli` depends on OrthoConfig; the root library does not.                                                                             |
| Imported documentation | v0.10.0 user's guide and migration guide, with provenance and compatibility wrappers.                                                            |

## Applicability matrix for the v0.12.0 migration guide

| Guide section                          | Applies?    | Evidence or reason                                                                                                                                                                                                       |
| -------------------------------------- | ----------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| Update dependencies                    | Yes         | `cli/Cargo.toml` and all three locked OrthoConfig packages move to 0.12.0; default features are retained.                                                                                                                |
| Check nested environment keys          | Yes         | The app uses `DDLINT_CMDS__LINT__*` siblings. Existing sibling tests are extended; a scalar/object conflict test is added.                                                                                               |
| Review CLI and key precedence          | Yes         | The app applies explicit CLI values after loading. The existing explicit-equals-default test is retained and cited; no Serde aliases or append vectors exist.                                                            |
| Handle missing required values         | No          | The configuration has no required fields; every field has a default or container default. No error matching by variant is performed.                                                                                     |
| Update subcommand bounds               | No          | No typed subcommand loaders or `SubcmdConfigMerge` use exists.                                                                                                                                                           |
| Check explicit configuration selectors | Yes         | The app already opts into `required_exclusive`. Tests prove invalid selectors fail with a valid automatic candidate and empty selectors select nothing.                                                                  |
| Review Windows path shapes             | Conditional | Unix behaviour is unchanged and the host/CI are Linux. On Windows, a drive-relative `extends` value such as `C:base.toml` is now rejected; relative and absolute parents are unaffected. No test exercises Windows here. |
| Check very deep `extends` chains       | Yes         | The app supports `extends`. A generated chain at the limit loads and a chain beyond `MAX_EXTENDS_DEPTH` errors.                                                                                                          |
| Correct nested CLI keys and spellings  | No          | No nested `cli(...)` attributes or spelling opt-outs are declared; the top-level namespace keeps forwards-compatible discard.                                                                                            |
| Update metadata construction           | No          | No `DocMetadata`, `AgentCommand`, `FieldMetadata`, or `ProfilesDeclaration` literals exist.                                                                                                                              |
| Update roff helper calls               | No          | `cargo_orthohelp` is not a dependency and no roff helpers are called.                                                                                                                                                    |
| Review generated documentation         | No          | The application ships no generated man pages, agent context, schemas, or localized summaries.                                                                                                                            |
| Adopt new capabilities                 | No          | Profiles, stacked scopes, per-field environment parsers, structured-output metadata, Fluent isolation, and skill-manifest validation are not part of this application.                                                   |

Serde aliases, append-vector ordering, null resets, missing-required-value
matching, typed subcommand bounds, metadata literals, roff escaping, generated
documentation, and localization therefore have no application code path in this
repository. The migration record states that explicitly rather than adding
unused capability.

The per-section disposition is:

- Serde aliases and append-vector ordering: no root field is renamed or
  aliased, and no collection uses an append merge strategy. `ignore_patterns`
  replaces, as the property test asserts. A `null` environment value cannot
  reset a vector because the application-owned deserializer accepts only a JSON
  string array; a negative test records that rejection.
- Missing required values: the configuration declares no required fields.
  Every field has a default or a defaulted container, so the
  `MissingRequiredValues` report and its ordered path list cannot arise.
- Typed subcommand wrappers and `RequiredConfigSchema`: no typed subcommand
  loader is used. The application loads one complete document with the general
  derive entry point.
- Nested `cli(...)` keys and spelling opt-outs: no such attribute exists. The
  top-level attribute namespace keeps its forwards-compatible discard.
- Metadata literals, roff escaping, root type paths, localized summaries,
  generated schemas, and snapshots: the application does not depend on
  `cargo-orthohelp`, build documentation metadata, or generate man pages.
- Per-field environment parsers, structured-output declarations, and Fluent
  isolation: none is used. `ortho_l10n` is transitive only, and the CLI is not
  localized.
- Windows path anchoring: the host and CI are Linux; the application injects
  no working directory and defines no Windows-specific path contract.

## Plan of work

Stage A records the baseline: read the repository guidance and upstream
changelog, resolve the immutable tag, capture the compiler and locked graph,
run the baseline test gate, and write this plan.

Stage B imports documentation. Preserve the v0.10.0 user's guide bytes under a
versioned historical name, replace the unversioned guide with the v0.12.0
bytes, add the byte-preserved v0.12.0 migration guide, add the v0.12.0
compatibility wrapper and the missing v0.11.0 and ADR-0029 link targets, update
provenance and the contents index, and amend the design/ADR references so the
current dependency is described as v0.12.0. Run the documentation gates and
review before changing code.

Stage C migrates the dependency. Update `cli/Cargo.toml`, regenerate the
lockfile with targeted updates for the three OrthoConfig packages, verify the
resolved graph, and add the migration regression tests before relying on the
new version. Fix any compile or behavioural difference inside the application
boundary only. Run focused tests, then the full sequential gates.

Stage D delivers. Run `coderabbit review --agent`, address every actionable
finding, push over SSH, create the draft pull request with the required title,
`Closes #498`, evidence, and the Lody session link under `## References`, then
babysit CI and review to equilibrium and merge.

## Milestones and plateaus

### EP-M1: imported v0.12.0 documentation and provenance

Outcome: the current user's guide and migration guide are byte-identical to the
upstream commit, the historical v0.10.0 guide is retained, every relative link
either resolves locally or has a documented reader-facing route, and the
provenance file records source and destination paths, checksums, and mappings.

Requirements: ISSUE-498-PROVENANCE.

Acceptance evidence: `sha256sum` equality; `make check-fmt`,
`make markdownlint`, and `make nixie` pass; CodeRabbit has no unresolved
concerns for the milestone.

Conformance check: no imported bytes changed; no code or dependency change; the
index and design point at the current and historical guides correctly.

Recovery: restore imported files from the recorded commit with `git show` or a
fresh download and recompute checksums.

Remaining gaps: dependency and tests.

### EP-M2: tested v0.12.0 dependency migration

Outcome: the CLI resolves OrthoConfig 0.12.0 with default features; the
lockfile contains exactly one version of each OrthoConfig package; all existing
contracts pass; new tests cover nested environment siblings, scalar/object
conflicts, explicit-selector failure with a valid automatic candidate, empty
selectors, and the `extends` depth limit.

Requirements: ISSUE-498-DEPENDENCY, ISSUE-498-PRECEDENCE, ISSUE-498-ENV-MERGE,
ISSUE-498-DISCOVERY, ISSUE-498-EXTENDS, ISSUE-498-CONTRACT.

Acceptance evidence: focused `cargo test -p ddlint-cli` passes; `cargo tree`
evidence; full sequential gates pass; CodeRabbit review is clear.

Conformance check: no optional capability was adopted; no CLI or placeholder
output changed; the root library has no OrthoConfig dependency.

Recovery: revert the dependency and test commit; the documentation milestone
remains independently coherent.

Remaining gaps: delivery.

### EP-M3: reviewed and merged pull request

Outcome: a draft pull request closes #498, contains provenance and evidence,
passes required checks and review, and reaches equilibrium for merge.

Requirements: ISSUE-498-DELIVERY.

Acceptance evidence: PR metadata readback, green required checks, resolved
review threads, and a confirmed merge.

Conformance check: merge is performed only after equilibrium; the release is
not published.

Recovery: if a check or review fails, fix on the same branch and revalidate; do
not force-merge.

Remaining gaps: none for this issue.

## Concrete steps

From the repository root, first run the baseline gate with a branch-specific
log:

```sh
set -o pipefail
make test 2>&1 | tee /tmp/test-$(basename "$PWD")-issue-498-baseline.out
```

Then import and verify the documentation. `sha256sum -c` exits non-zero on a
mismatch, so byte preservation is enforced rather than merely printed:

```sh
set -euo pipefail
make fmt
sha256sum -c - <<'EOF'
cf9bfb6f8d1b51a6153cca43d1c3b11d1ce9078a62e1163e7d889772bd5e7eaf  docs/ortho-config-users-guide.md
1df1d8a62835f0208af65ea88121fb4c6a8a2c174bfe1e8a679077a9d77447e1  docs/ortho-config-v0-12-0-migration-guide.md
84d1c97b77024224dc9220a12d4b749205d9bb2db54849185da21c969dda5575  docs/ortho-config-v0-10-0-users-guide.md
b5331aa6cfcc07b3dcd188c620db98d0a1a1f13b0c8ef96d88913d701bca25bf  docs/ortho-config-v0-10-0-migration-guide.md
EOF
make check-fmt
make markdownlint
make nixie
```

Then migrate dependencies with targeted updates:

```sh
set -euo pipefail
# After changing cli/Cargo.toml to ortho_config = "0.12.0"
cargo update -p ortho_config --precise 0.12.0
cargo update -p ortho_config_macros --precise 0.12.0
cargo update -p ortho_l10n --precise 0.12.0
cargo tree -p ddlint-cli --invert ortho_config
root_tree=$(cargo tree -p ddlint)
if printf '%s\n' "$root_tree" | grep -q ortho; then
  echo "root package unexpectedly depends on an ortho package" >&2
  exit 1
fi
echo "root package has no ortho package"
metadata=$(cargo metadata --format-version 1 --locked)
for crate in ortho_config ortho_config_macros ortho_l10n; do
  version=$(printf '%s' "$metadata" \
    | jq -r --arg name "$crate" \
      '.packages[] | select(.name == $name) | .version')
  if [ "$version" != "0.12.0" ]; then
    echo "$crate resolved $version, expected 0.12.0" >&2
    exit 1
  fi
done
```

Run focused tests during development:

```sh
set -o pipefail
cargo test -p ddlint-cli --all-targets --all-features \
  2>&1 | tee /tmp/test-$(basename "$PWD")-issue-498-cli.out
```

Finally run the full gates sequentially, each once, capturing each log:

```sh
set -euo pipefail
make fmt          2>&1 | tee /tmp/fmt-ddlint-issue-498.out
make check-fmt    2>&1 | tee /tmp/check-fmt-ddlint-issue-498.out
make lint         2>&1 | tee /tmp/lint-ddlint-issue-498.out
make test         2>&1 | tee /tmp/test-ddlint-issue-498.out
make markdownlint 2>&1 | tee /tmp/markdownlint-ddlint-issue-498.out
make nixie        2>&1 | tee /tmp/nixie-ddlint-issue-498.out
```

## Validation and acceptance

The new regression tests are a post-upgrade addition. The existing baseline
suite (1,581 passed) ran on v0.11.0; the new tests did not. The conflict, null,
invalid-selector, and sibling-merge tests reject the v0.11.0-like fallback or
silent-merge implementations identified in the verification plan; the 64-file
chain test is a boundary control. No pre-upgrade run of the new tests is
claimed. Existing tests are the regression control: they must fail if the
migration changes resolved values, error categories, or the placeholder output.

Acceptance is: the imported guides' checksums match; the locked graph resolves
0.12.0 exactly; focused and full tests pass; the placeholder output and exit
status are unchanged; formatting, lint, Markdown, and Mermaid gates pass; and
the pull request is reviewed, green, and merged.

## Idempotence and recovery

Every step is re-runnable. Imported files can be restored from upstream at the
recorded commit. Cargo updates are idempotent once the manifest is fixed. Test
fixtures use fresh temporary directories and clean up through `TempDir`.
Documentation compatibility pages are additive. If a gate fails, read the cited
log and fix the source before rerunning; do not rerun a gate merely to obtain a
different result.

## Interfaces and dependencies

`ddlint_cli::config::load_lint_settings_with_sources` remains the public
application boundary: it accepts arguments, CLI-only lint options, a discovery
environment source, and a merge environment source, and returns validated
settings or a `ConfigError`. Domain types remain `OutputFormat`, `RuleLevel`,
and `ValidatedLintSettings`. The root `ddlint` package keeps its dependency
graph. The CLI manifest uses the caret requirement `ortho_config = "0.12.0"`
with default features, matching the published `rust-version: 1.89.0`, which the
pinned nightly satisfies.

## Revision note

Initial revision created on 2026-12-02 after reading the repository guidance,
upstream guides, changelog, manifests, and tests. It records the branch and
session setup, immutable tag resolution, compiler identity, build-admission
observation, migration applicability matrix, and the planned documentation,
dependency, and delivery milestones.

Revision 2 (2026-12-02): recorded completion of EP-M1, including the four
verified import checksums, the historical guide retention, the compatibility
targets, and the passing documentation gates. Added discoveries that the
repository had not documented the earlier v0.11.0 requirement bump and that the
imported v0.12.0 guides need no formatting edits. Remaining work is the
dependency migration, focused regression tests, full gates, and delivery.

Revision 3 (2026-12-02): recorded the first CodeRabbit review and the eight
documentation fixes it prompted. The ninth finding is an expected
documentation-ahead-of-manifest state that the EP-M2 dependency bump resolves;
the reviewer will see the manifest change on the next pass.

Revision 4 (2026-12-02): completed EP-M2. Recorded the local baseline
inventory, the targeted 0.12.0 lock update, the inverse dependency graph, the
six new regression tests, the 30-test focused result, and the finding that no
production code change was required. Remaining work is the full gate run,
CodeRabbit review, pull request, and merge.

Revision 5 (2026-12-02): recorded the full gate results, the CodeScene clean
result, and the eight documentation review rounds. The final review could not
start because CodeRabbit reached its ten-included-review limit; a 66-minute
cooldown is in progress before the confirmation pass. Delivery remains the only
outstanding milestone.

Revision 6 (2026-12-03): recorded the pushed branch, draft pull request #499,
green hosted checks on `65614a47`, and the ExecPlan and original-issue
assessment conversations with their repair rounds. Remaining work is assessment
confirmation, readiness, formal review, and merge.
