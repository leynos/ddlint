# Developer guide

This guide records maintainer-facing conventions for the parser introduced by
issue `#223`. File-by-file ownership and placement live in the
[repository layout](repository-layout.md#parser-module-ownership); this guide
records the conventions those modules share across the wider codebase.

## Parser module ownership

File-by-file ownership, including the entries for `block.rs` and
`rules_assign.rs`, lives in the repository layout's
[parser module ownership](repository-layout.md#parser-module-ownership)
section. The conventions those modules share are recorded below.

## Boundary rules

- Keep formatting helpers in `sexpr.rs` rather than mixing them into the core
  expression parser.
- `BlockExpr::items()` and `into_items()` are the only permitted traversal
  order for blocks. `sema` and rule-body classification must handle
  `Expr::Block` and `Expr::Group` in dedicated arms rather than unwrapping
  either variant generically, because only the block carries statements.
- Block items parse at `parse_expr(0)`; `;` is a block-item separator only,
  never an operator. Block state is entered through `with_block_item_scope` and
  restored through `with_nested_delimiter_scope`; every new delimiter context
  must use the latter rather than reading the ambient `;` flag. An expression
  `for` takes no guard; `with_guard_expression_scope` is used only to consume
  and report a forbidden guard in `parse_for_expression`
  (`src/parser/expression/control_flow.rs`).
- `test_util::block` mirrors `BlockExpr` construction for tests. Keep it in
  step with the AST rather than reimplementing block construction in a test.
- Parse a rule-body literal with `parse_rule_body_expression`, never
  `parse_expression`; only the former rejects `return`. Clear the rule-body
  context for a closure body through `with_closure_body_scope` rather than
  assigning `in_rule_body` directly, so the surrounding literal resumes the
  restriction afterwards.
- Keep rule-body classification in `classification.rs` rather than adding
  helper-stage logic to `rule.rs`.
- Prefer `Relation::role()` and `Relation::kind()` for new relation-aware
  logic. Use `is_input()` and `is_output()` only as predicate conveniences.
- Top-level statements own their tree and extents. `parse_top_level_statements`
  in `src/parser/expression/statement/prescan.rs` runs before the span scanners
  and records each `TopLevelStatement`; `collect_rule_spans` consumes those
  extents rather than rescanning statement bodies. `StatementBoundary` in
  `src/parser/span_scanners/rules_boundary.rs` reports the recorded end and
  whether the statement produced a tree, so a malformed statement's recovery
  span is skipped rather than rescanned as a declaration.
  `ScopeKind::ForStatement` and `ScopeOrigin::TopLevelForStatement` in
  `src/sema/scope_origin.rs`, created by the collector in
  `src/sema/semantic_rules.rs`, give every rule of one statement a shared
  binder scope.
- The expression Pratt's `in_block_item` flag makes a depth-zero `;` end the
  current item, and its statement-mode flag leaves a terminating dot for the
  statement parser; neither flag may be replaced by a token rescan.
- `parse_tokens_full` and `TokenScan` in `src/parser/span_scanner.rs` produce
  the diagnostic span set, while `RuleScan` in
  `src/parser/span_scanners/rules.rs` carries rule spans, expression spans, and
  diagnostics. `test_util::semantic` owns the shared semantic-rule renderers,
  `render_semantic_rule` and `render_semantic_term`, which print lowered rules
  and their terms as s-expressions. They are distinct from the property model's
  source renderer and from any diagnostic renderer; reuse them rather than
  adding a second s-expression printer.
- Prefer `Relation::body()` over combining `columns()` and `element_type()`
  when code must branch on relation body shape.
- Keep postfix dispatch in `postfix.rs`; add new postfix behaviour there only
  when it needs shared chain state.
- Keep diff-marker state and delay parsing in their dedicated submodules so
  `pratt.rs` remains the central parser entry point.
- Keep scanner grammar and recovery decisions — candidate discovery, body
  parsing, and span collection — in `relations/mod.rs`; keep primary-key suffix
  parsing in `relations/suffix.rs`.
- Keep cursor movement and balanced-block mechanics in `relations/cursor.rs`.
- Keep role/kind preamble parsing and its ordering/duplication diagnostics
  (`D-REL-001` through `D-REL-003`) in `relations/preamble.rs`.
- Keep typed consumer-facing relation metadata in `ast/relation.rs`, and
  inspection-only CST traversal in `ast/relation/inspect.rs`.
- Route reserved-token diagnostics through `src/parser/reserved_tokens.rs`.
- `Pratt::parse_term` and `starts_term` in
  `src/parser/expression/prefix.rs` own upstream's term grammar. The `elhs`
  probe checkpoints the token stream, rewinds when no `=`, and reuses the
  parsed prefix rather than parsing a group twice.
- `is_access_follower` in `src/parser/delimiter.rs` is the single access-dot
  rule shared by the statement extent scanners, Pratt's postfix loop, and the
  rule scanner's atom grammar; a dot followed by a number or a
  lower-case/underscore name is an access, and every other following token
  makes it a terminator. The rule scanner's atom grammar accepts only
  identifiers after a dot, so `x.0` is left rather than consumed as a numeric
  tuple index.
- `collect_relation_spans_with_boundaries` in
  `src/parser/span_scanners/relations/mod.rs` owns the statement-boundary
  contract for relation scanning: scanner work stops at each recorded statement
  boundary and never treats a statement body as a declaration.
- `walk_for_loop_scope` in `src/sema/loop_scope.rs` walks expression loops;
  the statement-scope collector in `src/sema/semantic_rules.rs` declares a
  statement's binders once and links each lowered rule to that scope.
- `TokenStream::checkpoint` and `rewind` in
  `src/parser/expression/token_stream.rs` must restore tokens, diagnostics, and
  `last_end` together; `retain_errors_from` keeps the first `len` diagnostics
  and applies the caller's predicate only to later ones, so a speculative parse
  cannot leave stale errors. `src/parser/reserved_tokens.rs` exclusively owns
  `rejection_for` and the reserved-token compatibility diagnostics, while
  `src/parser/error_messages.rs` owns the parser-internal message constants.
  The canonical public policy table lives in
  `docs/differential-datalog-parser-syntax-spec-updated.md` section `9.1`;
  avoid duplicating it in code comments or local scanner modules.
- Keep expected-token types private to parser test fixtures:
  `ExpectedReservedToken` pairs lexemes with diagnostic constants, and
  `ReservedTokenScenario` owns `SourceText` plus that expectation;
  `DeclarationPosition` is a separate typed source builder. `SourceText`
  carries source input only, and tests must not call production `rejection_for`
  to derive expectations. Follow `SpannedErrorCase` for typed
  source-and-diagnostic-span fixtures.

## Parser observability

`parse` uses a no-op observer and remains independent of telemetry runtimes.
Applications that need parser-attempt and diagnostic callbacks can call
`parse_with_observer` with a `ParseObserver` implementation. The observer is a
read-only integration boundary: callbacks cannot affect parsing, and its
diagnostic context separates stable codes, categories, severity, spans, and
message text. Message text and spans must not become metric labels.

Top-level `Parser` completion includes every final `Parsed::errors()` entry,
including reserved-token diagnostics appended after child phases. Report only
that newly appended suffix through the existing
`observability::report_diagnostics` before the completion callback. Diagnostics
already reported by child phases are not emitted again. This reuses the current
reporter and adds no separate observability abstraction.

The optional `observability` feature exposes `TelemetryObserver`. It forwards
events to the `tracing` and `metrics` facades without installing a global
subscriber or recorder. Only host applications initialize exporters. See the
[parser observability guide](parser-observability.md) for the stable taxonomy,
adapter usage, and export/alert guidance.

The private `NonRuleScanResults` and `SpanBuildInput` types are single-call
pipeline carriers in `span_scanner.rs`. Keep them local to one parse so scanner
outputs and error order cannot be reused across parser calls.

## Lint execution

`Runner::new` records whether `Parsed::errors()` is non-empty. When parsing
reports errors, `Runner::run` skips registered rules and returns no lint
diagnostics; recovery CST nodes are not linted. Callers must report parser
errors separately from the returned lint diagnostics.

## Lint baseline

The workspace lint baseline is authoritative in two files:

- `Cargo.toml` holds the `[workspace.lints.rust]`,
  `[workspace.lints.rustdoc]`, and `[workspace.lints.clippy]` tables. Every
  member opts in with `[lints] workspace = true`, so a rule added once applies
  to the whole estate.
- `clippy.toml` holds the numeric thresholds: too many arguments 4, too many
  lines 70, and excessive nesting 4. They match CodeScene's ceilings so the
  local and hosted gates agree about the same function.
- Cognitive complexity is not gated by Clippy, which scores after macro
  expansion and so counts branching a macro generated. Whitaker's experimental
  `macro_aware_cognitive_complexity` gates it at `max_complexity = 9`,
  CodeScene's ceiling; `dylint.toml` opts in with
  `[whitaker] experimental = ["macro_aware_cognitive_complexity"]`. Fix a
  finding by extracting named helpers, never by raising the threshold.

The baseline denies the restriction lints it names. Fix a finding at its
source: rename a shadowed binding, group related parameters in a struct, or
extract a helper. A reasoned `#[expect(lint, reason = "...")]` is the only
accepted exception, and it must be tightly scoped; `#[allow]` is not a backlog
mechanism. An `#[expect]` for a lint that is still allow-by-default is itself
an error under `-D warnings`, so a lint and its fixes land together.

Environment-dependent behaviour is injected rather than read from the process
environment: use the `mockable` crate, or a shared guard and mutex in a test
helper crate. Direct environment mutation in tests is forbidden.

The gate needs the pinned nightly toolchain with `rustfmt`, `clippy`, and
`rust-analyzer` (see `rust-toolchain.toml`), plus `mold` on Linux. Run
`make check-build-tools` to verify them and `make install-build-tools` to
provision them.

## Contributor workflow

Run these gates in order before committing:

1. `make fmt`
2. `make check-fmt`
3. `make lint`
4. `make test`
5. `make markdownlint`
6. `make nixie`

This is the required pre-commit sequence, matching `AGENTS.md`.

`make lint` first runs `make interrogate`, which needs `uv` and requires a
docstring on every Python definition under `tests` (it fails on any `MISSED`
row, because interrogate rounds its percentage to one decimal). It then runs
Clippy, a Rustdoc build with `RUSTDOC_FLAGS` (`--cfg docsrs -D warnings` by
default), the Clippy policy script, Whitaker, and the spelling gate.
`make test` first runs `cargo fetch --locked`, so nested builds that tests
start find the package cache warm, and then runs the workspace tests and the
doctests, both with warnings denied. `Cargo.lock` is tracked because ddlint
ships a binary. `make lint` runs Clippy and the Rustdoc build with `--locked`
too, so a stale lockfile fails lint instead of being rewritten silently, and
`make test` fails at the fetch before any test runs. The fix is to refresh the
lockfile (`cargo update -w` or a plain build) and commit it with the manifest
change. Workspace crates take `RUSTFLAGS`, while rustdoc compiles each doctest
snippet separately and takes `RUSTDOCFLAGS`; the recipe forwards `-Dwarnings`
to those compilations through `--doctest-build-arg`. `make markdownlint` also
invokes the spelling gate for tracked Markdown. `make markdownlint` lints every
Markdown source, and `make nixie` validates the Mermaid diagrams within them.

`make spelling` regenerates the `typos` configuration and checks tracked
Markdown for en-GB-oxendict spelling. See `AGENTS.md` for the underlying
command implementations; this guide does not duplicate them.

## CLI configuration boundary

The planned CLI application package is `cli/` (`ddlint-cli`). Its
application-owned `AppConfig` derives `OrthoConfig` and contains the
`cmds.lint` configuration namespace. A separate Clap data transfer object (DTO)
carries CLI-only and explicit command-line values. The application loads
defaults, files, and environment through source-aware OrthoConfig entry points,
then applies only explicit CLI values. The root `ddlint` library remains free
of OrthoConfig and CLI dependencies, and does not print or terminate on
configuration errors.

OrthoConfig v0.12.0 has a Rust 1.89 floor, which the pinned nightly exceeds; no
package declares a `rust-version`. Keep the Clap `--format` value optional with
no parser default; the configuration model supplies `rich`, so a file or
environment value is not masked. Tests use injected `_with_sources` loaders,
`MapEnv`, and explicit file sources without mutating the process environment.
Validate settings before passing domain values such as
`ddlint::linter::RuleLevel` into library operations. Keep the placeholder
binary's current output and exit status until the command-line roadmap items
replace it.

Sibling nested environment variables such as `DDLINT_CMDS__LINT__FORMAT` and
`DDLINT_CMDS__LINT__IGNORE_PATTERNS` merge under their shared object. v0.12.0
rejects a path set as both a scalar and an object, so a regression test keeps
that conflict an error rather than a silent winner. Environment values for
`ignore_patterns` use a JSON string array because process environment variables
carry scalar strings. The generated `config_path` selector is internal to the
OrthoConfig merge and is excluded from user-facing configuration keys.

The derive declares `explicit_mode = "required_exclusive"`. v0.12.0 makes a
non-empty explicit selector fail closed even when an automatic candidate loads,
and the application's declaration states that exclusive-and-required contract
explicitly. Automatic discovery keeps the first-wins order.

### The manual requirement-schema contract

The imported OrthoConfig v0.12.0 user's guide links here when implementing
`RequiredConfigSchema` by hand. This repository does not define that trait. The
upstream contract is in OrthoConfig's developer's guide at the immutable
[v0.12.0 requirement-schema contract][ortho-config-requirement-schema-contract].
This local section exists so the byte-preserved guide's relative link resolves
to a reader-facing route rather than to an unrelated section.

## Module layout

A module with child files uses a directory entrypoint, such as
`src/parser/ast/rule/mod.rs`. Explicit test paths are relative to that
entrypoint, so a move must preserve the file each path selects.

Rule-body behavioural tests use `tests/rule_behaviour/main.rs`, with private
for-loop and delimiter case modules in the same directory. These modules belong
only to that integration target; the four existing assertion and parsing
helpers remain at its root. The extracted tests retain their leaf names and
bodies, while their harness names gain the child module prefix. Cargo discovers
no additional integration targets from these child files.

## Parser test helpers

A test asserts; a helper arranges. Arrangement can fail, so the arrangement
helpers in `src/parser/tests/helpers.rs` return `Option` and the calling test
body owns the unwrap. `parse_single_item` and its six wrappers,
`parse_relation`, `parse_index`, `parse_function`, `parse_transformer`,
`parse_import` and `parse_apply`, follow this shape, as does
`parse_single_rule`, which reaches the same result through `parse_ok` rather
than through `parse_single_item`.

The Whitaker lint `no_expect_outside_tests` enforces it, and it is stricter
than it looks. Proc-macro attributes are erased before the lint sees the code,
so a helper is indistinguishable from production code no matter where it lives.
A panicking helper also reports the wrong location: the failure points at the
helper and says `item missing`, with nothing about which test wanted what.

Two consequences follow.

- `clippy::expect_used` remains denied in production code. `clippy.toml` sets
  `allow-expect-in-tests = true`, which permits reasoned `.expect("reason")`
  calls in test code. Since `nightly-2026-10-30` Clippy treats every item in a
  test crate as test code, so it no longer rejects an `expect` in a fixture,
  setup helper or behaviour-driven development (BDD) step there (it used to);
  `make test-clippy-policy` pins that. The restriction on those items now rests
  on Whitaker's `no_expect_outside_tests` lint alone: keep them fallible.
  Module-wide lint allowances or expectations remain forbidden because they
  mask code beyond the test body.
- Shared rule assertions are macros, not functions. `assert_body_assignment`,
  `assert_body_terms_error` and `assert_multiple_aggregation_error` expand at
  the call site, so a failure names the calling test rather than the helper,
  and the arrangement's unwrap lands inside a test body. A function that wraps
  an assertion macro puts that unwrap back outside a test body, and the lint
  reports it again.

`make test-clippy-policy` measures this boundary with the repository's pinned
Clippy and existing `rstest` dependency. It runs separately from `cargo test`
to avoid a nested Cargo lock. `make lint`, and therefore CI's lint step, runs
it sequentially. The integration target `tests/clippy_expect_policy.rs` owns
the positive test bodies and the helper and fixture specimens, which the pinned
Clippy accepts as test code. Only this contract activates
`clippy_policy_negative`; ordinary test runs leave that module disabled. The
Python runner under `scripts/` checks lint codes and primary source locations,
refuses unrelated compiler errors, and removes the permission in a temporary
configuration as a negative control, which rejects all of them. These specimens
test the local invocation contract, rather than providing reusable setup
helpers.

The runner's private `_expect_locations` helper validates primary diagnostic
spans only for its Cargo JSON reader. Keep that boundary local to this policy
contract; other validation commands should use their own supported diagnostic
formats rather than depend on its specimen-specific checks.

`take_token_visits` in `src/parser/expression/test_support.rs` exposes the
test-only counter that the statement-scaling property drains; the module is
gated by `#[cfg(test)]`, so no production build carries the counter.

### Documented example ownership

`tests/support/doc_examples.rs` is the single loader for marked examples in
published documents. Each consumer includes that file through Cargo's `#[path]`
attribute, so the integration test, the CLI test, and the behaviour-driven
scenario read one implementation rather than a copy.

Every fence in a published guide needs a
`<!-- tested-example: <identifier> -->` marker on the line immediately before
it, as required by the
[documentation style guide](documentation-style-guide.md#users-guide). The
loader rejects an unmarked fence, an unterminated fence, a marker without an
identifier, and a repeated identifier.

`check_ddlog_examples` checks each `ddlog` fence line by line. Blank lines and
comment-only lines are skipped; a line containing `// error:` must be rejected,
and every other line must parse. An example identifier containing `expression`
or `control-flow` is parsed as an expression, and every other identifier is
parsed as a declaration in a program. The consumers are
`tests/users_guide_examples.rs`, `cli/tests/users_guide_examples.rs`, and the
published-guide scenario in `tests/top_level_for_statements_bdd.rs`.

### Rule-behaviour setup ownership

The rule-behaviour integration target owns its fallible rule extractor and
mixed-rule fixture under `tests/support/rule_behaviour.rs`. The extractor
reports parse and missing-rule failures; the fixture supplies the pre-loop,
loop, and post-loop clauses of the mixed-body tests. Only those tests consume
the fixture and retain their own assertions. Neither setup boundary asserts or
panics. Other test families keep their existing fixtures; wider reuse requires
an explicit ownership decision rather than extending this file-local setup
implicitly.

Rule-body `for` classification is expression-clause classification: there is no
separate flattening helper, and no test helper unwraps a loop into terms. A
test inspects the `Expr::ForLoop` inside `RuleBodyTerm::Expression` directly,
so a regression that re-introduces relational flattening cannot pass by
matching an intermediate representation.

### Statement parsing and lowering

A top-level `for` statement is parsed by `src/parser/expression/statement/` and
lowered by `src/parser/top_level_for/lowering.rs`. The statement tree is
private and transient, matching upstream's `Statement`.
`parse_top_level_statements` in `statement/prescan.rs` calls
`parse_top_level_statement`; `parse_tokens_full` runs the pre-scan before the
span scanners, and the rules scanner consumes the recorded extents. A
successfully parsed statement ends at its last token, so a declaration after it
on the same line stays scannable. A malformed statement instead recovers to the
next line-start declaration or the end of input, so a declaration inside that
recovery span is skipped rather than misread as a separate declaration.

`parse_tokens_full` in `src/parser/span_scanner.rs` fixes the order, and each
step feeds the next:

1. Rejected-range discovery: an unobserved relation scan records the ranges the
   relation scanner cannot parse.
2. The statement prescan, given those ranges, so it steps over text it cannot
   read rather than nesting its delimiters.
3. A second relation scan with the statements as boundaries, so a declaration
   after a same-line statement is still found.
4. The rule scan, over the tokens left once accepted spans, skipped ranges, and
   statement extents are masked out.

The first two scans share one observer attempt, and only the second scan's
diagnostics are reported, so a parse event is emitted once.

- `RelationScan` in `span_scanners/relations/mod.rs` is the carrier that
  relation scanning returns: the accepted spans, the skipped ranges later
  scanners must not reinterpret, and the diagnostics.
- `span_scanners::parse_import` (re-exported from
  `src/parser/span_scanners/imports.rs`) is the shared import-end function. The
  import scanner and the statement prescan both call it, the prescan to decide
  whether a `for` follows a completed import on the same line. No other module
  may duplicate import-end logic; a second copy would drift from the alias and
  newline rules the scanner enforces.

A new statement form must extend three things together, in one change:

1. the structural parser: the dispatch arm in `statement/dispatch.rs` (or the
   block form in `statement/block.rs`), its header or delimiter scans, and its
   diagnostics constants in `src/parser/error_messages.rs`;
2. the lowering equation in `top_level_for/lowering.rs`, as a per-form helper
   following upstream's `convertStatement`;
3. the generated model in
   `src/parser/tests/rules/top_level_for_props/model.rs` and its specification
   in `spec.rs`, so the `L-LOWER` property and the parent/child pair table
   exercise the new form. Also add a row to the equation table in
   `src/parser/tests/rules/top_level_for.rs` and an extent row to
   `top_level_for_extent.rs`.

Lowering must stay a pure structural recursion with no depth-dependent state;
that invariant is why the model generator may bound its depth.

### Relation matrix case ownership

The private `RelationFormCase` record belongs only to the 17 cases of
`parses_relation_form_matrix` in `src/parser/tests/relations/mod.rs`. It groups
source text with the relation metadata compared by that test; parsing and
assertions remain in the test body. It is not a shared parser expectation type.
Wider reuse requires a separate ownership decision.

### Basic relation case ownership

The private `ExpectedRelation<'a>` record belongs only to the `input`,
`output`, and `internal` cases of `parses_relations` in
`src/parser/tests/relations/mod.rs`. Direct named-field literals group the five
expected outputs; each case supplies its source separately through the existing
fixture. Parsing and comparisons remain in the test. The record has no
constructor or parser API and is not shared with `RelationFormCase` or other
test families; wider reuse requires a separate ownership decision.

### Property-test ownership

Primary-key property generators live in
`src/parser/tests/relation_primary_key_strategies.rs` and the properties that
consume them in `src/parser/tests/relation_primary_key_props.rs`. Generated
cases carry a coverage class, so the fixed-seed test can assert that every
class each strategy promises was actually produced. Property helpers return
`Result<_, TestCaseError>` and propagate with `?`: a panic inside a proptest
closure bypasses shrinking and hides which generated case failed.

`src/parser/tests/relation_primary_key_clause_props.rs` checks the shared
clause rules for agreement. Each generated clause carries an expected label,
the scanner is checked through `parse`, and the accessor is checked on a
hand-built CST. Comparing the scanner with the accessor directly would be
vacuous because both call `binder_group` and `expression_start`; the label is
the independent oracle. The fixed-seed run asserts that every label occurs.

### Shared parser policy modules

Two crate-private modules own policy that more than one parser layer reads:

- `src/parser/ident_case.rs` owns `is_lc_name` and `is_uc_name`. Callers pass
  the text of one identifier-shaped token, which the lexer restricts to
  `[A-Za-z_][A-Za-z0-9_]*`. Pattern parsing and qualified-call classification
  use these predicates; do not add another first-character case check. The
  transformer scanner keeps its own helper until roadmap item `2.6.16` deletes
  it.
- `src/parser/primary_key_clause/mod.rs` owns `binder_group` and
  `expression_start`. Only the relation span scanner and
  `Relation::primary_key()` may call them. Do not duplicate primary-key
  acceptance in a scanner or accessor: a second copy can drift and break
  `INV-AGREE`.

Both modules are internal to the parser. They are not re-exported, and adding a
new caller outside the parser requires an architecture note rather than a wider
visibility change.

### Uncompiled test files

`src/parser/tests/parser.rs`, `src/parser/tests/programs.rs`, and
`src/parser/tests/specs.rs` are present in the tree but never compiled:
`parser.rs` declares the other two, and no module declares `parser.rs`. Their
fixtures predate the single-binder primary-key contract. Do not revive, edit,
or delete them as part of unrelated work; reviving them would bring in failures
unrelated to the task at hand.

### googletest and rstest attributes

Where a test uses both frameworks, `#[gtest]` sits above `#[rstest]` and the
body returns `googletest::Result<()>`. The googletest matchers then report the
observed values in the failure message, while `rstest` still supplies the table
rows.

### Behaviour-driven scenarios

Feature files live in `tests/features/` and are bound by an integration test
under `tests/` through
`#[scenario(path = "tests/features/<name>.feature", name = "<scenario>")]`.
Steps return `rstest_bdd::StepResult` and use `?`; a step that cannot fail
returns `()`. String placeholders use the `:string` hint so the step takes
`&str`, which matches quoted Gherkin values and leaves ownership with the
feature text. Every `rstest` fixture carries `#[allow_fixture_expansion_lints]`.

A feature that needs a multi-line source inside a single quoted string writes
`\n` and translates it in the `Given` step; see
`tests/primary_key_contract_bdd.rs`. Keeping the translation in the harness
lets the scenario state the source on one line without a doc-string binding.

## Fixture expansion lint policy

`crates/fixture-lints` owns `#[allow_fixture_expansion_lints]`, the only
sanctioned helper for suppressing `unused_braces` in `rstest` fixture
expansions. Apply it immediately above `#[fixture]`:

```ignore
#[allow_fixture_expansion_lints]
#[fixture]
fn source() -> &'static str { "input relation R(x: u32);" }
```

Permitted call-sites are `rstest` fixture items only. Do not apply the
attribute to ordinary functions, modules, or non-fixture test helpers.

`unused_braces` is a rustc lint, not a Clippy lint. A single-expression fixture
written on one line — whether by hand or by a formatter configured with
`fn_single_line` — is re-emitted by `rstest` as `{ { body } }`, and rustc
reports the fixture's own braces as redundant. The diagnostic is a formatting
artefact, so the helper emits
`#[allow(unused_braces, reason = "rstest fixture expansion")]` for the
annotated item.

The suppression is narrowed to single-expression bodies, but it is item-wide
for the items it qualifies. The helper parses the item as a function and emits
the `allow` only when the body is exactly one expression statement without a
trailing semicolon. That shape includes a semicolon-free `return { value }`,
which is `syn::Stmt::Expr(_, None)`, so the item-wide `allow` can also suppress
a genuine `unused_braces` finding in such a body. Multi-statement fixtures,
fixtures whose single expression ends in a trailing semicolon, and items that
do not parse as functions pass through unchanged. From nightly-2026-12-31
(recorded 31 December 2026) rustc no longer reports `unused_braces` in `rstest`
fixtures; the helper stays while Whitaker compiles with an older nightly.

The helper uses `allow` rather than `expect` because `rstest` drops user-written
`#[expect]` attributes, and a macro-emitted expectation is silently unchecked:
`report_in_external_macro` is false. The reasoned `allow` also satisfies the
repository's `allow_attributes` and `allow_attributes_without_reason` policy.

The helper is independent of formatter configuration: it triggers on a function
whose body is a single expression statement without a trailing semicolon, and
is correct whether or not `fn_single_line` is enabled. Multi-statement bodies
and items that do not parse as functions pass through unchanged, `#[expect]` is
unusable for the reason above, and the helper neither inspects nor enforces the
repository's formatter settings. The 2026-11-06 addendum in
[ADR 005](adrs/adr-0005-fixture-expansion-lint-helper.md) records the scope and
limitations.

`tests/fixture_expansion_compile.rs` is the compile-test contract. Its pass
cases cover a single-line, single-expression fixture with a literal and with a
call body, and show that the attribute is transparent for an item that is not a
function; its compile-fail case shows that a non-function item keeps its own
`unused_braces` diagnostic.

### Build and dependency boundaries

`crates/fixture-lints` is a workspace member and a default member, so a
workspace-wide build compiles it alongside the root package and `cli`. The root
package takes a path-only development dependency on it; with no registry
version, `cargo package -p ddlint` does not try to resolve the unpublished
helper from crates.io, so the publishable root crate stays packageable. The
crate sets `publish = false` because it exists only for this repository's tests
and has no external contract to maintain.

The crate declares edition 2024 and no `rust-version`; the reference compiler
for new syntax is the nightly pinned in `rust-toolchain.toml`. It denies
`missing_docs`, `allow_attributes`, `allow_attributes_without_reason`,
`unwrap_used` and `expect_used`, and enables the `pedantic` Clippy group at
warning level, matching the repository lint baseline. Every public item carries
Rustdoc covering its purpose, parameters, return value and an example.

### Maintaining fixtures

When adding an `rstest` fixture, place `#[allow_fixture_expansion_lints]`
immediately above `#[fixture]` in the same change. A fixture that omits the
attribute fails Whitaker's compile once the formatter collapses a
single-expression body, because warnings are denied and `unused_braces` then
reports the `rstest` expansion. Update the compile-test contract when the
qualification rule changes: a newly suppressed shape needs a matching pass
case, and a newly rejected shape needs a compile-fail case with its `.stderr`
baseline.

The proc-macro boundary and its rationale are recorded in
[ADR 005](adrs/adr-0005-fixture-expansion-lint-helper.md).

## Spelling policy

Run the spelling gate with `make spelling`. It enforces British English with
Oxford `-ize` conventions over tracked Markdown prose, and it also enforces
exact phrase corrections that Typos cannot match because it splits hyphenated
phrases into separate words.

`TYPOS_CONFIG_BUILDER_VERSION` in the `Makefile` pins the
`typos-config-builder` release the gate runs (currently `v0.1.3`). Raise it
together with the regenerated `typos.toml`, never on its own. The builder
requires Python 3.14 or newer, so the target passes `--python 3.14` and `uv`
fetches that interpreter when the host lacks one.

The gate regenerates the tracked `typos.toml` on every run from the live shared
dictionary and the repository-specific `typos.local.toml` overlay. Because the
dictionary is live, `typos.toml` must never be drift checked in continuous
integration. The builder refreshes the estate dictionary into the untracked
`.typos-oxendict-base.toml` cache only when the authoritative copy is newer,
records refresh metadata in `.typos-oxendict-base.json`, and reuses a valid
cache when the network is unavailable.

Add repository-only proper names or quoted upstream terms to
`typos.local.toml`; never edit generated entries in `typos.toml` by hand.

## Workflow pins and Dependabot

Dependabot owns the upgrade of GitHub Actions and reusable workflows, including
calls into `leynos/shared-actions`. For Dependabot-managed reusable-workflow
callers, contract tests that assert an exact commit SHA create a lockstep
dependency: every time Dependabot opens a bump PR, the test fails until a human
edits the pinned constant to match. That defeats the purpose of automated
dependency updates and turns a routine bump into a manual chore.

Contract tests may still verify the *shape* of a reusable-workflow caller. They
must not verify the specific SHA value.

- Do assert the workflow references the correct reusable workflow path.
- Do assert the ref is pinned to a full 40-character commit SHA, not a
  mutable branch such as `main` or `rolling`.
- Do assert the expected `on:` triggers, least-privilege `permissions:`, and
  the inputs the caller relies on.
- Do not hard-code the current SHA value as an expected string. Match it
  with a pattern instead.
- Do not fail a test purely because Dependabot bumped the pinned SHA.

```python
import re

SHA_RE = re.compile(r"^[0-9a-f]{40}$")

def test_uses_pinned_full_sha(caller_step):
    ref = caller_step["uses"].split("@")[-1]
    assert SHA_RE.match(ref), f"expected a 40-hex commit SHA, got {ref!r}"
```

For these reusable-workflow callers, a dependency on a feature introduced in a
particular commit belongs in a comment or changelog note rather than an exact
SHA assertion.

### Direct Setup uv cache inputs

The direct Setup uv action keeps caching enabled and hashes the repository's
inline Python tool inputs: `Makefile`, `.github/workflows/ci.yml`,
`tests/workflow_contracts/**/*.py`, and `scripts/**/*.py`. Its default
dependency manifest patterns do not match this Rust repository's tracked files.

`make test-workflow-contracts` checks that every configured pattern matches
tracked repository files and that the inputs cover the dependency definitions
and owned Python contracts. It also checks the direct action's verified
immutable revision. Updating this consumer pin requires verifying that the new
revision supports `cache-dependency-glob` and updating the contract's checked
reference together. This interface check is separate from the reusable-workflow
pin convention above.

## Coverage publication

Pull-request continuous integration (CI) generates LCOV coverage and ratchets
it against the baseline written by `coverage-main.yml`. The pull-request lane
publishes no coverage artefact, never contacts CodeScene, and never receives
`CS_ACCESS_TOKEN`, so a change in CodeScene's application programming interface
(API) cannot hold a pull request.

The ratchet holds its stored reference within one percentage point: it fails
only when measured coverage is more than one point below the reference, and
advances the value only when measurement is more than one point above it. A new
cache generation can save the same numeric value. The restore `cache-hit` flag
records an exact-key hit, so a `restore=miss` metric can accompany a successful
fallback restore.

`coverage-main.yml` is the only publisher. On each push to `main` it refreshes
the ratchet baseline and uploads the report to CodeScene. It also runs on
demand through `workflow_dispatch`, for merges that fire no push event: a
dispatch on `main` uploads a fresh report, but the shared action advances the
baseline only on a push, so the ratchet catches up at the next push to `main`.
No `env` binds `CS_ACCESS_TOKEN`: a check step writes whether the secret is
set, from an expression evaluated before its shell runs, and the upload step
receives the token only as its `access-token` input, because the uploader is a
composite action that would pass its step's `env` to its nested steps. The
upload runs only when the token is present and the ref is `refs/heads/main`.
The job declares the protected `codescene` environment, whose deployment branch
policy admits `main` only, and administrative bypass is enabled. The token is
provisioned in that environment; it is absent from the repository's Actions
secrets. Branch dispatches remain subject to the job's environment protection,
and the upload step retains its independent main-ref guard.

The publisher's concurrency group is keyed on the workflow and ref and never
cancels a run in progress, so runs on `main` never overlap, and a newer trigger
replaces an older pending run rather than queueing behind it. GitHub does not
promise to start runs in trigger order, so this does not guarantee commit
order: an older run that starts late can publish its commit's coverage after a
newer one, and the next push supersedes it. A manual re-run of an older run
keeps its SHA and its run id: it republishes that commit's coverage to
CodeScene, but replaces no ratchet baseline while the original run's cache
entry survives, because the shared action saves each baseline under a key that
includes the run id. If that entry was never saved or has since been evicted, a
re-run of a push saves the older commit's baseline again, the shared action
restores the newest entry under the key prefix, and later ratchets read the
older baseline until the next push saves a newer one. That stale-order risk is
accepted. A re-run of a dispatch saves no baseline, since the shared action
saves one only on a push.

Two gaps are known and accepted, and both are tracked in
[shared-actions issue 518](https://github.com/leynos/shared-actions/issues/518):

- Merges made by the Dependabot automerge workflow use `GITHUB_TOKEN` and fire
  no push event, so they are measured only at the next push to `main` or a
  manual dispatch.
- A dispatch that replaces a pending push writes no baseline, since the shared
  action saves one only on a push, so the ratchet baseline stays behind until
  the next push. A dispatch made before a push can also reach the concurrency
  group after it, replace it and upload the older commit; that is part of the
  stale-order risk accepted above.

No other workflow a push starts, directly or through a local call, may generate
coverage outside the pull-request guard, and none, the publisher included, may
run a local action, whose `action.yml` the contract does not read, so the
publisher is the only baseline writer. Both coverage steps select the same
inputs at the same `shared-actions` pin because the pull-request ratchet is
only meaningful against a baseline measured the same way.

`make test-workflow-contracts` holds this shape by running
`cv005-contracts check`, the shared contract library in `leynos/shared-actions`
(`packages/cv005-contracts`), from a full commit named by `CV005_CONTRACTS_REF`
in the Makefile, and CI runs it as its own step. A fix to the rules is
therefore a pin bump. The target needs `uv`, which fetches the Python 3.13 the
library runs under. The repository's parameters are in `.github/cv005.toml`: its
`repository` name and the `[selection]` inputs the baseline measures, which
the publisher's generator must carry and every pull-request lane must match.
The target also runs consumer-specific regressions, including
`tests/workflow_contracts/coverage_publisher_test.py`. Its private strict YAML
reader checks only the publisher's exact workflow/ref concurrency and canonical
token-step contract; it is test-local support, not a reusable baseline auditor.
The shared library owns the transitive pull-request workflow closure,
secret-route, and baseline-writer rules. Those rules read every workflow a pull
request can start, from its own events, reviews and comments, a merge queue, or
a push not confined to `main` or tags, following local reusable-workflow calls,
`workflow_run` chains and local composite actions, and refuse any mention of
the CodeScene host, uploader, client, or token there. They also refuse
`continue-on-error` wherever it would turn a failed ratchet or upload green,
and they read workflows strictly, so a duplicate key is refused rather than
silently resolved.

## Formatting standard

`.rustfmt.toml` is the single source of truth for Rust formatting. Do not
restate its settings elsewhere; describe intent here and let the file define
the exact values.

The profile sets `unstable_features = true`, so it requires the pinned nightly
toolchain in `rust-toolchain.toml`; stable `rustfmt` cannot apply these options.

`make fmt` applies Rust and Markdown formatting. `make check-fmt` validates
without modifying files: it runs `cargo fmt --all -- --check` and also runs
`mdtablefix` in check mode over Markdown. `make fmt` additionally runs
`markdownlint-cli2 --fix`.

The unstable settings that change code shape group as follows:

- Imports use a vertical layout with crate granularity, grouped as standard
  library, external crates, then crate-local imports.
- Comments wrap at 100 columns.
- Code inside doc comments is formatted.
- String literals and macro matchers are formatted.
- `fn_single_line` collapses single-expression functions onto one line.
- `hex_literal_case = "Lower"` keeps hexadecimal literal digits lower case.
- Shorthand and wildcard condensation apply: `?` replaces `try!`, field init
  shorthand is used, and wildcard suffixes are condensed.

`tests/ui` is excluded. Those files are trybuild compile-fail fixtures, and
their `.stderr` goldens are byte-exact; reformatting a fixture would shift the
spans the goldens assert.

`format_strings = true` can wrap a long literal with a backslash continuation.
`AGENTS.md` requires `concat!()` instead, so when a statement or expression
needs a long literal, split it into `concat!` pieces that each fit the width.
Three positions cannot use `concat!()`. The format string of a `thiserror`
`#[error(...)]` attribute and the `reason` value of `#[expect(...)]` both
require a literal, so keep those short enough to fit one line rather than
adding a continuation. A `format!` or `format_args!` format string that uses
inline captures (`{name}`) is rejected by the compiler when macro-expanded, so
pass those values as explicit named arguments after the `concat!()` pieces.

For the interaction between `fn_single_line` and `rstest` fixtures, see
[Fixture expansion lint policy](#fixture-expansion-lint-policy).

## Development build standard

The imported OrthoConfig v0.12.0 user's guide links here for its
source-checkout prerequisites. This repository's own build standard is
described in [The build standard](#the-build-standard). OrthoConfig's
source-checkout prerequisites are in its developer's guide at the immutable
[v0.12.0 build standard][ortho-config-development-build-standard].

## The build standard

The local tool-provisioning checks belong in
`tests/build_standard_support/provisioning.rs` and are called only by
`tests/build_standard_contract.rs`; the Makefile-target cases belong in
`tests/build_standard_support/make_contract_tests.rs`. That Rust test helper
uses fallible, capability-rooted `cap_std::fs_utf8::Dir` staging for fake
executables and an offline archive, so tests can observe installer ordering
without network access or installation. It uses `camino` at process boundaries
and adds no production API or dependency. Preflight, pinned-data and lint
assertions live in `provisioning.rs`; the four installer assertions and their
trace-position helper live in its private `provisioning_installation_tests.rs`
child module. The shared `provisioning_fixtures.rs` module is private to these
build-contract tests, not a reusable filesystem abstraction. The Python
workflow consumer contract belongs to the
`tests/workflow_contracts/build_provisioning*.py` family, with
`build_provisioning.py` as its import surface. Its callers are the sibling
`build_provisioning*_test.py` modules, and each implementation module stays
below the 400-line file limit: `build_provisioning_common.py` holds the shared
model and pinned values, `build_provisioning_matrix.py` resolves runner
matrices, `build_provisioning_runners.py` classifies runner labels,
`build_provisioning_cargo.py` classifies Cargo commands,
`build_provisioning_make.py` evaluates Make, `build_provisioning_workflows.py`
scans a job's steps, `build_provisioning_topology.py` walks the workflow
topology and `build_provisioning_checks.py` asserts provisioning. That private
helper follows Rust suite references through evaluated root-Make metadata and
local workflow calls, then checks provisioning at those consumer edges. It
accepts simple root `make` goal lists and finite single-axis runner matrices;
Make options, variable overrides, multiple matrix axes and matrix
`include`/`exclude` fail closed. It reuses the pinned public
`cv005_contracts.loading` reader and leaves canonical workflow, secret, and
coverage-publisher policy with the existing CV-005 package. It is not a general
workflow or Make parser. Existing mutation and coverage helpers are
policy-specific; this is the sole local suite-consumer reachability helper.

Run `make` or `make build` for a debug build and `make release` for a release
build. These are phony entrypoints: each request invokes Cargo, which decides
whether compilation is needed. A direct `cargo build` also uses the repository
configuration, but it bypasses Make's prerequisite checks.

Development, test, lint and typecheck builds use the parallel `rustc` frontend
(`-Zthreads=8`) and, on Linux, the `mold` linker (`-Clink-arg=-fuse-ld=mold`).
Cargo discovers these defaults in `.cargo/config.toml`. Cargo selects one
`rustflags` source rather than merging them, and an assigned `RUSTFLAGS`
replaces every configuration source. Make's development recipes compose those
defaults after inherited `RUSTFLAGS`, including values exported by CI's
`setup-rust` action. Caller-supplied flags remain the caller's responsibility.
Coverage and release builds assign flags explicitly and do not add the
development defaults. A direct `cargo build --release` uses the configuration
unless `RUSTFLAGS` is assigned.

The `build`, `test`, `typecheck`, `test-clippy-policy`, `lint-clippy` and
`lint-whitaker` targets verify the selected Rust toolchain before invoking
Cargo and, on Linux, check that `mold` has the pinned version. `lint` runs
`interrogate` first, then the two Rust gates. `check-fmt` does not require
linker preflight. `make check-build-tools` runs the tool check directly.
`make install-build-tools` installs the selected pinned nightly if it is
missing and ensures `rustfmt`, `clippy` and `rust-analyzer` are installed. It
also prepares the supported linker. The installer downloads the trusted `mold`
2.41.0 binary release for Linux x86-64 and 64-bit ARM, then checks its pinned
digest before extraction. It installs the binary under
`$HOME/.local/share/ddlint/build-tools/mold-2.41.0` and places its `bin`
directory ahead of `PATH`. An already available `mold` is reused when it
reports the pinned version. The installer does not build `mold` from source.
Unsupported Linux architectures receive an actionable error. On macOS and
Windows, the linker check leaves the platform linker in use. The CI workflows
already provision the same `mold` version before their suites.

`make check` runs `check-fmt`, `typecheck`, `lint` and `test` in order.
`lint: interrogate lint-clippy lint-whitaker spelling` is a serial composite:
`.NOTPARALLEL` keeps the prerequisites in that order even under `-j`, so a
failing Clippy run stops Whitaker from starting and the first real failure is
the one reported. `lint-clippy` runs Clippy, Rustdoc and the Clippy policy
contract; `lint-whitaker` runs the Dylint suite over `$(WHITAKER_PACKAGES)`
(`--workspace` by default). Both gates can be run, and proven to fail, on their
own. CI also runs the full `make test` suite separately from coverage
generation, which retains its measurement-specific feature selection and flag
assignment.

### Development build footprint

The development profile sets `incremental = false` and `debug = 0` in
`Cargo.toml`, so a dev build keeps no incremental state or debug information.
To debug, set `CARGO_PROFILE_DEV_DEBUG=true`; to rebuild incrementally, set
`CARGO_INCREMENTAL=1` (unset any `sccache` wrapper first, which refuses
incremental builds). `.cargo/config.toml` also sets
`[unstable] embed-metadata = false`, the native Cargo key for nightlies from
2026-07-31, so Cargo coordinates metadata output itself. No raw rustc metadata
flags are used, and the pin is not moved to suit the key.
`tests/build_footprint_contract.rs` holds all three settings and reads them by
parsing the repository's own configuration. It starts no Cargo process.

### Whitaker isolation

`make lint-whitaker`, and therefore `make lint`, runs Whitaker with the literal
`RUSTFLAGS="-D warnings"`, after clearing an inherited
`CARGO_ENCODED_RUSTFLAGS`, which Cargo ranks above `RUSTFLAGS`. Whitaker runs
under the toolchain its installer manages, so it takes none of the development
standard (no parallel frontend, no `mold` linker flag and no inherited
`RUSTFLAGS`). The build-standard contract reads that isolated command as exempt
from the restatement clauses, and ADR 003 records the exception. The command
also selects the LLVM backend (`CARGO_PROFILE_DEV_CODEGEN_BACKEND=llvm`),
because the installer-managed toolchain does not take a Cranelift opt-in, and
puts `~/.local/bin` first on `PATH`. `tests/whitaker_gate_contract.rs` runs the
gate and the aggregate with a controlled failing Whitaker, so neither can
succeed while the suite fails. `tests/workflow_contracts/whitaker_gate_test.py`
holds the splitting, ordering, packages variable and CI installer pin.

Because a successful package build hides dependency diagnostics, the owners and
dispositions of the warnings that package verification reports are qualified
separately in the
[dependency warning qualification](dependency-warning-qualification.md) ledger.
That ledger also indexes the review ticket for each major dependency migration.
A ticket tracks the review; it does not qualify the new graph. Any dependency
change that alters the resolved set requires a fresh inventory in the same
form, because a migration can introduce warnings that the recorded inventory
does not cover.

### Cranelift

The estate standard is LLVM, so LLVM is the default backend here. The Cranelift
selection in `.cargo/config.toml` is commented out; the
`[unstable] codegen-backend` key and the `rustc-codegen-cranelift-preview`
component stay for an opt-in. See the
[concordat decision record](https://github.com/leynos/concordat/blob/main/docs/adrs/adr-0004-cranelift-is-not-part-of-the-rust-build-standard.md),
with review due 14 May 2027. An inherited `CARGO_PROFILE_*_CODEGEN_BACKEND`
variable can still select Cranelift, and Cranelift does not run destructors
while unwinding, so under an opt-in no test may rely on a caught panic
releasing a guard. The release workflow builds on the pinned nightly. The
pinned coverage action clears the inherited dev and test backend variables
(`CARGO_PROFILE_DEV_CODEGEN_BACKEND` and `CARGO_PROFILE_TEST_CODEGEN_BACKEND`)
and keeps LLVM, selecting it explicitly when it detects an active Cranelift
configuration, since Cranelift cannot instrument coverage. `make lint-whitaker`
selects LLVM explicitly, because Whitaker's installer-managed toolchain does
not take a Cranelift opt-in.

The Rust build contract in `tests/build_standard_contract.rs` checks target
routing, preflight ordering and installation behaviour. Its Makefile-target
cases live in `tests/build_standard_support/make_contract_tests.rs`, which the
contract root registers as a child module. The split moves those cases without
changing them, so the existing Makefile-target assertions still run, and it
keeps each module within the size budget. The workflow consumer contract in the
`tests/workflow_contracts/build_provisioning*_test.py` modules verifies that CI
suites are reached only after their required provisioning step. The development
build flags and their rationale are recorded in
[ADR 003](adrs/adr-0003-rust-build-standard.md).

### Code-generation backend evidence

The development profile no longer selects Cranelift, as recorded above. The
measurement below was taken on the former `nightly-2025-09-16` pin, before the
toolchain moved, and is kept as history.

In a bounded Linux x86-64 GNU scratch comparison using `nightly-2025-09-16`,
Cranelift passed the unwind `should_panic` case, failed the `catch_unwind`
case, and aborted on the spawned-thread panic case. The matched LLVM run passed
all three while retaining the development thread and linker flags. These
results cover neither the full repository nor instrumented coverage or other
hosts.

## Formal verification

Verus proofs live under `verus/` and stay outside the Cargo workspace: Verus
compiles its own files, so a proof file cannot `use` a production module
directly. Run the proofs with:

```sh
make install-verus   # once per machine: installs the pinned Verus release
make verus
```

These commands target Linux x86-64. The pins name only the `x86-linux` Verus
archive, and Z3 is resolved for the same target, so on another host or
architecture `make install-verus` downloads a binary that cannot run and the Z3
installer refuses outright. Supporting another host means adding target
selection and matching checksums upstream, in `rust-prover-tools`, not here.

`make verus` invokes `prover-tools verus run` from
[`leynos/rust-prover-tools`](https://github.com/leynos/rust-prover-tools)
through `uv tool run`. The revision is pinned once, in `PROVER_TOOLS_SOURCE` in
the `Makefile`, and that literal is the only `rust-prover-tools` revision the
repository names. Proof files are selected by `VERUS_FLAGS`, which names
`verus/smoke/main.rs` until the scope-resolution kernel's proof lands.

Verus needs an SMT solver. The pinned Verus release carries a matching Z3
beside the `verus` binary, and `prover-tools verus run` invokes that installed
prover, so a local `make verus` needs no further setup and no `prover-tools`
command on `PATH`. Continuous integration installs Z3 separately through the
pinned `install-prover-tools` action and passes its `z3-path` output as
`VERUS_Z3_PATH`, which points Verus at that solver instead of the bundled one.

The version and archive-digest pins live in `tools/verus/VERSION` and
`tools/verus/SHA256SUMS`; bump them together after confirming that the existing
proofs verify under the new release. Installation, download and checksum logic
belong to `rust-prover-tools` and the shared action. This repository therefore
carries no installer script and no test of prover installation: concordat's
`rust-prover-tooling` rule (PT-001 to PT-006) audits the pins and the workflow
wiring, and a test that pinned their text would break on a reformat instead of
proving behaviour.

`make verus` is deliberately outside `make test`, `make lint` and the
pull-request build gate. `.github/workflows/proofs.yml` runs it on a change to
`verus/`, `tools/verus/`, the `Makefile` or the workflow, on a weekly schedule,
and on demand. When the scope-resolution kernel's proof lands, the workflow's
path filters must also name the kernel's source so a change to it triggers the
proof.

## YAML lint

`make lint` runs `make yamllint` and `make actionlint` as prerequisites.
`make yamllint` runs `yamllint --strict` over every tracked `.yml` and `.yaml`
file, reading `.yamllint.yml`, which extends the estate base
`.yamllint-estate.yml` (a verbatim copy of the estate canon; do not edit it).
The base ignores Helm chart templates (`**/charts/**/templates/`), so a tracked
file there is passed to yamllint but not checked, and a local `ignore` in
`.yamllint.yml` replaces that entry rather than adding to it. Run it from the
repository root, because yamllint resolves `extends` against the current
directory. `make actionlint` checks the GitHub Actions workflows, accepting the
runner labels in `.github/actionlint.yaml`, and runs ShellCheck over their Bash
and `sh` `run:` scripts when it is on `PATH` (it skips PowerShell steps).

Install the tools locally at the versions CI uses:
`uv tool install yamllint==1.38.0`, and the `actionlint` 1.7.12 and
`shellcheck` 0.11.0 release binaries (a package manager's builds can differ and
change what the lint reports). CI installs the same pinned versions with the
`install-yaml-lint` action of `leynos/shared-actions` before it runs
`make lint`. The `YAMLLINT` and `ACTIONLINT` variables name the commands when
they are not on `PATH`.

[ortho-config-development-build-standard]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#development-build-standard
[ortho-config-requirement-schema-contract]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#the-manual-requirement-schema-contract
