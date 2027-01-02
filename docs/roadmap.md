# Project roadmap: `ddlint`

This roadmap groups work into phases, steps, and measurable tasks, from parser
foundation through lint engine delivery and editor integration.

Terminology: references to the Abstract Syntax Tree (AST) describe the typed
tree produced after parsing, while the Concrete Syntax Tree (CST) captures the
lossless token-level structure built during parsing.

## 1. Foundational components (largely complete)

This phase covers the core infrastructure required to turn source text into a
navigable CST and typed AST.

### 1.1. Project scaffolding and continuous integration

- [x] 1.1.1. Set up the Cargo project with library and binary targets.
  See docs/parser-implementation-notes.md.
- [x] 1.1.2. Configure strict Clippy lints in `clippy.toml` and
  `Cargo.toml`. See docs/ddlint-design.md §6.
- [x] 1.1.3. Establish a Continuous Integration (CI) pipeline for formatting,
  linting, and tests (`.github/workflows/ci.yml`). See docs/ddlint-design.md §6.
- [x] 1.1.4. Define project documentation standards and agent guidance
  (`AGENTS.md`, `docs/documentation-style-guide.md`). See
  docs/documentation-style-guide.md §Documentation style guide.

### 1.2. Lexical analysis (tokenizer)

- [x] 1.2.1. Define DDlog tokens for keywords, operators, literals, and trivia
  with `logos` (`src/tokenizer.rs`). See docs/parser-implementation-notes.md
  and docs/differential-datalog-parser-syntax-spec-updated.md §2.
- [x] 1.2.2. Implement keyword mapping with `phf` for efficient
  identifier-to-keyword conversion. See docs/parser-implementation-notes.md.
- [x] 1.2.3. Add tokenizer tests that validate token kinds, spans, and values,
  including trivia and error cases (`tests/tokenizer.rs`). See
  docs/parser-implementation-notes.md.

### 1.3. Core CST representation

- [x] 1.3.1. Define the complete `SyntaxKind` enum for tokens and grammar
  nodes (`src/language.rs`). See docs/ddlint-design.md §2.1 and
  docs/parser-implementation-notes.md.
- [x] 1.3.2. Implement `rowan::Language` for `DdlogLanguage` to bridge custom
  syntax kinds into the CST. See docs/ddlint-design.md §1.3.

### 1.4. Parsing pipeline and CST construction

- [x] 1.4.1. Implement token-stream cursor utilities for safe parser
  navigation (`src/parser/token_stream.rs`). See docs/ddlint-design.md §2.2.
- [x] 1.4.2. Implement span scanning for top-level DDlog statements
  (`src/parser/span_scanner.rs`). See docs/parser-implementation-notes.md.
- [x] 1.4.3. Implement a `GreenNode` builder that consumes tokens and statement
  spans to produce a full-fidelity CST (`src/parser/cst_builder/tree.rs`). See
  docs/ddlint-design.md §2.
- [x] 1.4.4. Expose a unified `parse()` entrypoint that orchestrates tokenizing
  and CST construction (`src/parser/mod.rs`). See docs/ddlint-design.md §2.

### 1.5. Typed AST layer

- [x] 1.5.1. Create a `Root` AST node for semantic analysis entry
  (`src/parser/ast/root.rs`). See docs/parser-implementation-notes.md.
- [x] 1.5.2. Implement typed AST wrappers for parsed top-level statements.
  See docs/parser-implementation-notes.md.
  - [x] 1.5.2.1. Implement `Import` (`src/parser/ast/import.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.2.
  - [x] 1.5.2.2. Implement `TypeDef` (`src/parser/ast/type_def.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.2.
  - [x] 1.5.2.3. Implement `Relation` (`src/parser/ast/relation/mod.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.5.
  - [x] 1.5.2.4. Implement `Index` (`src/parser/ast/index.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.6.
  - [x] 1.5.2.5. Implement `Function` (`src/parser/ast/function.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.3.
  - [x] 1.5.2.6. Implement `Transformer` (`src/parser/ast/transformer.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.4.
  - [x] 1.5.2.7. Implement `Rule` (`src/parser/ast/rule/mod.rs`).
    See docs/differential-datalog-parser-syntax-spec-updated.md §5.8.
- [x] 1.5.3. Add and test parsing utilities for nested structures such as
  parameter and type lists (`src/parser/ast/parse_utils/`). See
  docs/parser-implementation-notes.md.

## 2. Parser completion, conformance, and crate extraction

The parser now identifies top-level statements, but this phase completes
expression parsing, resolves remaining syntax-spec deltas, and prepares the
split parser library surfaces defined in
`docs/adrs/adr-0001-parser-crate-split.md`.

### 2.1. Detailed expression parsing

- [x] 2.1.1. Implement a Pratt parser with correct operator precedence and
  associativity. See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §4.
- [x] 2.1.2. Parse all literal forms in expressions (strings, numbers,
  booleans). See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §3.
- [x] 2.1.3. Parse variable references (`e_var`) and function calls (`e_func`).
  See docs/parser-implementation-notes.md.
- [x] 2.1.4. Parse struct literals, tuple literals, and closures (`e_struct`,
  `e_tuple`, `e_closure`). See docs/parser-implementation-notes.md.

### 2.2. Control-flow parsing

- [x] 2.2.1. Parse `if` and `else` expressions (`e_ite`).
  See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §5.13.
- [x] 2.2.2. Parse `for` loops inside rules, including optional `if` guards.
  See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §5.10.
- [x] 2.2.3. Parse `match` expressions (`e_match`).
  See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §5.13.
- [x] 2.2.4. Parse imperative statements (`break`, `continue`, `return`).
  See docs/differential-datalog-parser-syntax-spec-updated.md §5.10.

### 2.3. Rule body parsing integration

- [x] 2.3.1. Refactor `rule.rs` and `span_scanner.rs` to use expression and
  control-flow parsers instead of the simple atom parser. See
  docs/parser-implementation-notes.md.
- [x] 2.3.2. Parse aggregation and FlatMap constructs in rule bodies.
  See docs/differential-datalog-parser-syntax-spec-updated.md §5.12 and
  docs/differential-datalog-parser-syntax-spec-updated.md §6.1.
- [x] 2.3.3. Refactor oversized parser modules to satisfy the 400-line
  maintainability guideline (issue `#223`). Split `rule.rs`, `expr.rs`,
  `pratt.rs`, and the expression test module into focused submodules:
  `src/parser/ast/rule/classification.rs`, `src/parser/ast/expr/sexpr.rs`,
  `src/parser/expression/pratt/delay.rs`, `src/parser/expression/pratt/diff.rs`,
  `src/parser/expression/pratt/postfix.rs`, and
  `src/parser/tests/expression/fixtures/`. See PR `#259`.

### 2.4. Syntax-spec lexical and expression conformance

- [x] 2.4.1. Support raw and interpolated string forms, including interned
  variants, and reject interpolated strings in patterns. See
  docs/differential-datalog-parser-syntax-spec-updated.md §3.2 and
  docs/differential-datalog-parser-syntax-spec-updated.md §5.12.
- [x] 2.4.2. Parse width-qualified numeric literals (signed and unsigned
  integers, floats) with range validation and shaped AST literals. See
  docs/differential-datalog-parser-syntax-spec-updated.md §3.1.
- [x] 2.4.3. Complete the operator table for `++`, `^`, and `=>`, including
  precedence tests against existing operators. See
  docs/differential-datalog-parser-syntax-spec-updated.md §4 and
  docs/parser-implementation-notes.md.
- [x] 2.4.4. Parse vector and map literals as raw AST (`Expr::VecLit`,
  `Expr::MapLit`) while deferring builder-call desugaring. See
  docs/differential-datalog-parser-syntax-spec-updated.md §3.3 and
  docs/differential-datalog-parser-syntax-spec-updated.md §6.4.
- [x] 2.4.5. Enforce the qualified-call rule so only fully scoped identifiers
  parse as function calls. See docs/parser-implementation-notes.md and
  docs/differential-datalog-parser-syntax-spec-updated.md §2.2.
  - [x] 2.4.5.1. Parser accepts only fully qualified call syntax (for example,
    `foo.bar()` and `pkg::foo()`), and parses bare `bar(...)` as a deferred
    name-application form.
    See docs/parser-implementation-notes.md.
  - [x] 2.4.5.2. Unit tests include at least two explicit cases: one qualified
    call accepted, and one bare call not parsed as a function call.
    See docs/ddlint-design.md §6.1.
  - [x] 2.4.5.3. Integration tests include at least two end-to-end cases proving
    the same distinction through parser entrypoints.
    See docs/ddlint-design.md §6.3.
  - [x] 2.4.5.4. Add at least one dedicated regression case and keep CI green.
    See docs/ddlint-design.md §6.
  - [x] 2.4.5.5. Update documentation and changelog entries for qualified-call
    parsing and deferred name resolution.
    See docs/parser-implementation-notes.md.

### 2.5. Syntax-spec structural and semantic conformance

- [x] 2.5.1. Introduce a dedicated pattern parser for `match` arms, `for`
  bindings, and FlatMap constructs. See
  docs/differential-datalog-parser-syntax-spec-updated.md §5.12.
- [x] 2.5.2. Parse rule-head extensions: multi-head rules, head locations,
  delay markers (`-<N>`), diff adornments (`'`), and by-reference head lowering
  to `ref_new`. See docs/differential-datalog-parser-syntax-spec-updated.md §7
  and docs/differential-datalog-parser-syntax-spec-updated.md §6.3.
- [x] 2.5.3. Extract `group_by` and legacy `Aggregate` constructs during
  rule-body semantic extraction into normalized representation, while `parse()`
  preserves the original CST literals. See
  docs/differential-datalog-parser-syntax-spec-updated.md §6.1,
  docs/differential-datalog-parser-syntax-spec-updated.md §6.2, and
  docs/parser-conformance-register.md item 9.
- [x] 2.5.4. Resolve top-level `for` contract and implementation status.
  Implement top-level `for` desugaring into semantic rules and document
  unsupported terminal statement forms with deterministic diagnostics. See
  docs/differential-datalog-parser-syntax-spec-updated.md §6.5 and
  docs/parser-conformance-register.md item 8.
- [x] 2.5.5. Parse `apply` items and enforce that non-`extern` transformers
  produce diagnostics. See
  docs/differential-datalog-parser-syntax-spec-updated.md §5.7 and
  docs/differential-datalog-parser-syntax-spec-updated.md §5.4.
- [x] 2.5.6. Validate attribute placement and top-level name uniqueness.
  See docs/differential-datalog-parser-syntax-spec-updated.md §8 and
  docs/differential-datalog-parser-syntax-spec-updated.md §9.
  - [x] 2.5.6.1. `#[cold]\ntypedef T = u32` parses without errors, while
    `#[cold]\nindex I(x: u32) on R[x]` yields exactly one attribute-placement
    error.
    See docs/differential-datalog-parser-syntax-spec-updated.md §9.
  - [x] 2.5.6.2. Duplicate top-level typedef names yield exactly one duplicate
    error that includes the duplicated identifier.
    See docs/differential-datalog-parser-syntax-spec-updated.md §8.
  - [x] 2.5.6.3. Function overloading by arity is accepted without duplicate
    errors.
    See docs/differential-datalog-parser-syntax-spec-updated.md §8.
  - [x] 2.5.6.4. Unit, parser-level, and integration tests cover permitted and
    forbidden attribute targets, plus all duplicate-name categories.
    See docs/ddlint-design.md §6.
  - [x] 2.5.6.5. `make test`, `make check-fmt`, and `make lint` pass.
    See docs/ddlint-design.md §6.

### 2.6. Parser conformance decisions before crate extraction

Upstream DDlog is authoritative (see the specification's "Upstream authority"
section). Items 2.6.10, 2.6.11, 2.6.14, and 2.6.15 ask whether to align; that
is decided in favour of upstream, and only how to align remains open.

- [x] 2.6.1. Close the top-level `for` decision and align scanner behaviour,
  tests, and spec language around the desugaring contract. See
  docs/parser-conformance-register.md item 8.
- [x] 2.6.2. Decide the aggregation extraction boundary (parse stage versus
  semantic stage), then align parser pipeline guarantees and docs. See
  docs/parser-conformance-register.md item 9.
- [x] 2.6.3. Decide collection literal lowering stage ownership (parser,
  semantic pass, or later lowering), then align docs and tests. See
  docs/parser-conformance-register.md item 10.
- [x] 2.6.4. Align index declaration grammar between scanner implementation and
  syntax specification. See docs/parser-conformance-register.md item 11.
- [x] 2.6.5. Align transformer declaration grammar, including output signature
  requirements. See docs/parser-conformance-register.md item 12.
- [x] 2.6.6. Resolve relation form coverage (role/kind/bracket variants) and
  document supported forms explicitly. See docs/parser-conformance-register.md
  item 13.
  - [x] 2.6.6.1. Add typed AST access for spec-form relation primary-key
    expressions through `PrimaryKey`, `PrimaryKeyBinder`, and
    `PrimaryKeyExpression`, including lazy expression parsing with
    source-absolute error spans. See docs/parser-conformance-register.md item 13.
- [x] 2.6.7. Finalize legacy token compatibility policy (`typedef`, `as`,
  legacy type names, `#`, `<=>`) with deterministic diagnostics. See
  docs/parser-conformance-register.md item 14.
- [x] 2.6.8. Codify `{ … }` as upstream block expressions and replace brace map
  literals with upstream `[k -> v, …]` map literals, rejecting `[]` in favour of
  `vec_empty()`. Done: braces parse as `Expr::Block(BlockExpr)` with `;` item
  separators, an optional trailing separator, and `{}` as the empty block;
  brace groups, brace maps, and the colon-terminating map-key mode are gone;
  bracket map literals are the only map form and `[]` is rejected. See
  docs/parser-conformance-register.md items 10 and 15 and
  docs/execplans/2-6-8-decide-brace-group-extension-policy.md.
- [x] 2.6.9. Align primary-key clauses and import aliases with upstream: a
  clause is one parenthesized `LcName` binder followed by a required expression
  (`key_expr`), so `primary key (Foo)`, compound binders, and a missing
  expression report `D-REL-007`; an import alias is an any-case, optionally
  scoped module name. Done: the scanner and the `PrimaryKey` accessor share
  `ident_case` and `primary_key_clause`; a rejected clause reports one
  `D-REL-007` and exposes no relation, while a well-formed clause on an output
  or bracket body keeps `D-REL-006` or `D-REL-004`; the import scanner consumes
  scoped paths and aliases across newlines, and `Import::alias()` returns the
  whole path. See docs/parser-conformance-register.md item 13, the section 5.2
  import-alias note, and
  docs/execplans/2-6-9-enforce-lc-name-case-restriction-on-primary-key-binders.md.
- [x] 2.6.10. Decide how `;` sequencing and rule-level `for` align with
  upstream: `;` appears only inside block expressions upstream, a top-level
  `for` header is an atom with an optional `v in` binder, and a rule-body `for`
  is an expression loop over a collection. Done: `;` is a block-item separator
  only and a stray `;` reports once; the top-level header is upstream's atom,
  the body is any statement, and lowering follows `convertStatement`; a
  rule-body `for` is an expression clause; expression `for` has no guard and no
  postfix form; `if` and `for` tails are terms. The grammar accepts
  `for (a in A(a))`; the upstream validator, not the grammar, rejects its
  duplicate declaration, and that scope check is owned by roadmap item 4.1.5.
  See docs/parser-conformance-register.md items 8 and 16,
  docs/adrs/adr-0010-semicolon-sequencing-and-for-statements.md, and
  docs/execplans/2-6-8-decide-brace-group-extension-policy.md Appendix A.
- [ ] 2.6.11. Decide whether to adopt upstream struct-literal and struct-pattern
  syntax (`C{.f = e}` and positional `C{e}`) in place of `C { f: e }`,
  including the struct-literal guard's `{ ident :` heuristic. See
  docs/parser-conformance-register.md item 17.
- [ ] 2.6.12. Parse the expression forms that upstream scoping depends on:
  `var` expressions, `function(…)` closures with typed and `mut` parameters and
  optional return types, `${…}` interpolation segments on a dedicated
  expression node, a type grammar for ascriptions and parameters, and
  source-absolute spans on identifier-bearing nodes. Requires 2.6.8. See
  docs/parser-conformance-register.md item 18 and
  docs/execplans/2-6-8-decide-brace-group-extension-policy.md Appendix A.
- [ ] 2.6.13. Parse function bodies (`{ … }` and `= expr`) through a lazy typed
  accessor with source-absolute spans, fixing the function scanner for
  `function(…)` closures and `= expr` bodies, gated by a vendored upstream
  conformance corpus normalized to the specification's dialect. Requires
  2.6.12. See docs/parser-conformance-register.md item 19.
- [ ] 2.6.14. Decide the remaining upstream expression forms: `x @ pat`
  bindings, `v in R(…)` atom binders, the `?` operator, `e[h:l]` bit slices
  (ddlint uses `e[h, l]`), and adjacent string-literal concatenation. See
  docs/parser-conformance-register.md item 20.
- [ ] 2.6.15. Decide whether to align type syntax with upstream (`typedef`,
  `bit<N>`, `signed<N>`, `bigint`, `double`, `float`), which the 2.6.7 policy
  rejects in favour of `type`, sized integers, and `f32`/`f64`. See
  docs/parser-conformance-register.md items 14 and 22.
- [ ] 2.6.16. Align transformer declarations with upstream `transformer`:
  `extern`-only, `UcName` (optionally scoped) names, any-case parameter names
  typed `relation[T]` or `function(args): T`, and a parenthesized, typed `->`
  output list; both lists may be empty or end in a comma. Replace the
  lowercase-name rule and the `:` output list. See
  docs/parser-conformance-register.md item 12.
- [ ] 2.6.17. Align primary-key placement with upstream: accept keys on
  bracket-bodied relations (retiring `D-REL-004`), and reject keys on streams
  and multisets. Requires 2.6.9. See docs/parser-conformance-register.md item
  13.
- [ ] 2.6.18. Replace the interim primary-key expression heuristic from 2.6.9
  (decision `D5` in
  docs/execplans/2-6-9-enforce-lc-name-case-restriction-on-primary-key-binders.md)
  with grammar-driven extent: parse the key expression with upstream's `expr`
  grammar, so that it ends where the expression ends rather than at a newline,
  a newline-bearing comment, or a leading-token rule. Done when each `D5`
  defect matches upstream: an expression starting on a later line with `&`,
  `for`, `function`, `index`, an uppercase constructor, or `x in`; an
  undelimited expression continued across lines (`x.a +` then `x.b`); and an
  expression after a multi-line block comment. Remove the `D5` register entry.
  Requires 2.6.9.
- [ ] 2.6.19. Align the reserved-word set with upstream: release `index` and
  `on`, reserve `string`, and correct specification section 2.3.
- [ ] 2.6.20. Require a relation kind keyword, as upstream does, so a bare
  `R(id: u32)` is not a relation declaration.
- [ ] 2.6.21. Align the expression operator table with upstream `etable`:
  comparison operators non-associative, `=` lowest and non-associative, `=>`
  left-associative, `:` and `as` as tightest postfix operators, `++` in its own
  row below the shifts, bitwise operators below the comparisons, and one row
  per prefix operator. See docs/parser-conformance-register.md item 23 and
  docs/adrs/adr-0010-semicolon-sequencing-and-for-statements.md.
- [ ] 2.6.22. Extract `group_by` from nested rule-clause expressions as
  upstream `extractGroupBy` does, rejecting a second occurrence in the same
  expression. See docs/parser-conformance-register.md item 24 and
  docs/adrs/adr-0010-semicolon-sequencing-and-for-statements.md.

### 2.7. Split parser crate foundation

These tasks execute ADR-001 once the remaining conformance decisions in `2.6`
that shape public contracts are closed or explicitly bounded.

- [ ] 2.7.1. Create workspace crates `ddlog-syntax`, `ddlog-sema`, and
  `ddlog-parser` with explicit acyclic dependencies, crate READMEs, and
  `CODEOWNERS` coverage for each public surface. See
  docs/adrs/adr-0001-parser-crate-split.md §Decision outcome / proposed
  direction, docs/adrs/adr-0001-parser-crate-split.md §Ownership and
  cross-crate coordination, and docs/ddlint-design.md §2.4.
  - [ ] Move tokenizer, `SyntaxKind`, token-stream helpers, CST construction,
    and span-scanning modules into `ddlog-syntax`.
  - [ ] Document each crate's owning maintainers, supported consumers, and
    non-goals in its README.
- [ ] 2.7.2. Introduce a `ddlog-parser` compatibility facade that preserves
  current top-level parse entrypoints and keeps parser unit and integration
  suites green with no skipped tests. Requires 2.7.1. See
  docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 1 and
  docs/parser-implementation-notes.md §ADR-001 split-crate migration mapping.
  - [ ] Route existing `parse()` and `Parsed`-style entrypoints through
    `ddlog-parser`.
  - [ ] Keep compatibility shims outwith `ddlog-parser` at zero.

### 2.8. Stable parser contracts

- [ ] 2.8.1. Define stable public diagnostic types covering `code`, `message`,
  `span`, `severity`, and `stage`, and document the compatibility policy for
  those fields. Requires 2.7.1. See docs/adrs/adr-0001-parser-crate-split.md
  §Requirements, docs/adrs/adr-0001-parser-crate-split.md §Migration plan /
  Phase 2, and docs/ddlint-design.md §2.5.
  - [ ] Distinguish parse-stage and semantic-stage diagnostics without leaking
    internal error enums into the public contract.
  - [ ] Freeze diagnostic code naming, deprecation, and approval rules.
- [ ] 2.8.2. Add parser contract tests that assert diagnostic stage, span, and
  severity behaviour across parser unit and integration scopes. Requires 2.8.1.
  See docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 2 and
  docs/parser-implementation-notes.md §Migration invariants.
  - [ ] Cover both parse-stage and semantic-stage diagnostics.
  - [ ] Assert span provenance for at least one rule-head, one body-term, and
    one declaration diagnostic per suite.

### 2.9. Semantic model and planner handoff

- [ ] 2.9.1. Introduce an owned `ddlog-sema` program model covering rules, head
  adornments, body terms, aggregations, attributes, and provenance needed by
  compiler consumers. Requires 2.7.1 and 2.8.1. See
  docs/adrs/adr-0001-parser-crate-split.md §Requirements,
  docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 3, and
  docs/ddlint-design.md §2.5.
  - [ ] Expose typed semantic fields instead of CST-string reparsing.
  - [ ] Preserve deterministic traversal order for planner-relevant
    collections.
- [ ] 2.9.2. Add semantic validation and dependency extraction entrypoints that
  replace compiler-facing reparsing paths with typed reads. Requires 2.9.1. See
  docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 3 and
  docs/parser-implementation-notes.md §Migration invariants.
  - [ ] Add at least 12 categorized fixture programs under
    `tests/fixtures/phase3/`: 4 non-recursive, 4 single-strongly connected
    component (SCC) recursive, and 4 multi-SCC stratified programs.
  - [ ] Add deterministic export tests for planner-input and cache-key
    stability.
- [ ] 2.9.3. Publish the planner-handoff interface note with invariants,
  provenance rules, ordering guarantees, and at least one worked rule-lowering
  example. Requires 2.9.1. See docs/adrs/adr-0001-parser-crate-split.md
  §Forward compatibility for pliron and egg adoption and docs/ddlint-design.md
  §2.5.

### 2.10. Consumer migration and cleanup

- [ ] 2.10.1. Migrate `ddlint` to `ddlog-syntax` and `ddlog-parser`, removing
  direct imports from legacy in-crate parser modules. Requires 2.7.2 and 2.8.2.
  See docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 4 and
  docs/ddlint-design.md §2.4.
  - [ ] Keep CST-facing lint and autofix flows on lossless syntax APIs.
- [ ] 2.10.2. Migrate `telephone` to `ddlog-sema` and `ddlog-parser`,
  eliminating compiler dependence on CST-string reparsing. Requires 2.9.2 and
  2.9.3. See docs/adrs/adr-0001-parser-crate-split.md §Migration plan / Phase 4
  and docs/ddlint-design.md §2.5.
  - [ ] Limit compatibility shims to `ddlog-parser`, each with a deprecation
    target release and tracked removal issue.
- [ ] 2.10.3. Remove or formally mark deprecated shims as exceptions, finalize
  versioning and change-management policy, and update crate READMEs plus
  architecture documentation with long-term ownership expectations. Requires
  2.10.1 and 2.10.2. See docs/adrs/adr-0001-parser-crate-split.md §Migration
  plan / Phase 5, docs/adrs/adr-0001-parser-crate-split.md §Outstanding
  decisions, and docs/ddlint-design.md §2.5.

## 3. Linter engine and semantic analysis

This phase builds the execution engine and semantic context used by rule
implementations.

### 3.1. Linter engine core

- [x] 3.1.1. Define the core `Rule` and `CstRule` traits.
  See docs/ddlint-design.md §3.1.
- [x] 3.1.2. Implement `RuleCtx` to provide source text, configuration, and AST
  context to rules. See docs/ddlint-design.md §1.2 and docs/ddlint-design.md
  §3.1.
- [x] 3.1.3. Create `CstRuleStore` to register and resolve rule handlers by
  syntax kind. See docs/ddlint-design.md §1.2.
- [x] 3.1.4. Build a visitor-based parallel rule runner (using `rayon`) to walk
  the CST and invoke applicable rules. See docs/ddlint-design.md §1.2.

### 3.2. Rule-authoring ergonomics

- [x] 3.2.1. Implement the `declare_lint!` macro to reduce boilerplate when
  defining rule metadata and behaviour. See docs/ddlint-design.md §3.2.
- [x] 3.2.2. Ensure macro output integrates with rule registration and runtime
  dispatch in `CstRuleStore`. Requires 3.1.3. See docs/ddlint-design.md §3.2.

### 3.3. Semantic analysis infrastructure

- [x] 3.3.1. Implement symbol-table and scope-resolution passes.
  Done: `src/sema/` now builds owned scopes, symbols, and resolved use sites.
- [x] 3.3.2. Record declarations for relations, functions, and types.
  Done: program-scope declaration collection records top-level items in source
  order.
- [x] 3.3.3. Record per-rule scope bindings for head variables and
  literal-derived variables. Done: rule heads, assignment patterns, and
  `for`-pattern bindings now participate in ordered scope visibility.
- [x] 3.3.4. Record usage sites for variables and relations.
  Done: relation and variable uses are recorded for AST rules and parse-time
  semantic rules, ready for phase 4 lint queries.
- [ ] 3.3.5. Model upstream DDlog lexical scope in the semantic layer: body
  clauses declare and heads use; implicit declaration in positive atoms;
  `var`-only declaration in assignments; `group_by` barriers; sequence, match,
  `for`, closure, and function scopes; implicit `Inspect`, primary-key, and
  index variables. Re-base `unused-variable` on body declarations. Requires
  2.6.12 and 2.6.13. See
  docs/differential-datalog-parser-syntax-spec-updated.md §8.1,
  docs/parser-conformance-register.md item 21, and
  docs/execplans/2-6-8-decide-brace-group-extension-policy.md Appendix A.
- [ ] 3.3.6. Prove the scope-resolution kernel in Verus against a declarative
  specification, add the pinned Verus toolchain and the `make verus` proof
  lane, and bridge the proved and production kernel texts. Requires 3.3.5. See
  docs/execplans/2-6-8-decide-brace-group-extension-policy.md Appendix A.
- [ ] 3.3.7. Prove the top-level `for` statement-lowering kernel (`L-LOWER`,
  `L-COUNT`, `L-PREFIX`, and `L-EXCL`) in Verus against the declarative
  path-enumeration specification, bridging through the lane added by 3.3.6 once
  the lowering kernel is reshaped as an index arena. Requires 3.3.6. See
  docs/ddlint-design.md §2.6 and
  docs/execplans/2-6-10-decide-semicolon-sequencing.md.

## 4. Lint rule implementation

With the rule runner and semantic analysis in place, implement the initial lint
catalogue.

### 4.1. Correctness rules

- [x] 4.1.1. Implement `unused-relation` diagnostics for declared relations with
  no resolved read-like uses (rule-head writes do not count as reads). Requires
  3.3.2 and 3.3.4. See docs/ddlint-design.md §3.3.
- [x] 4.1.2. Implement `unused-variable` diagnostics for variables defined but
  not used within a rule, treating `_` as explicit ignore. Requires 3.3.3 and
  3.3.4. See docs/ddlint-design.md §3.3.
- [ ] 4.1.3. Implement `shadowed-variable` diagnostics for nested-scope
  shadowing (match arms, `for` loops, closures, and block sequences shadowing
  an outer binding). Requires 3.3.5. See docs/ddlint-design.md §3.3.
- [ ] 4.1.4. Implement `recursive-negation` detection via relation dependency
  graphs that track negated edges and reject cycles containing negation. See
  docs/ddlint-design.md §3.3.
- [ ] 4.1.5. Report upstream scope errors: unknown variables, redeclarations the
  upstream compiler rejects (rule conditions, FlatMap patterns, `@` bindings),
  and variables declared and used in one atom. Requires 3.3.5. See
  docs/differential-datalog-parser-syntax-spec-updated.md §8.1.

### 4.2. Performance rules

- [ ] 4.2.1. Implement `inefficient-join-order` hints using literal selectivity
  heuristics or a simple cost model. See docs/ddlint-design.md §3.3.
- [ ] 4.2.2. Implement `superfluous-group-by` detection when grouped variables
  equal the atom variable set. Requires parser support from 2.5.3. See
  docs/ddlint-design.md §3.3.

### 4.3. Style rules

- [ ] 4.3.1. Implement `consistent-casing` checks for identifier nodes using
  rule configuration (`relation_style`, and related settings). See
  docs/ddlint-design.md §3.3 and docs/ddlint-design.md §4.3.
- [ ] 4.3.2. Make `consistent-casing` autofixable.
  Requires 6.1.1. See docs/ddlint-design.md §3.3 and docs/ddlint-design.md §5.2.
- [ ] 4.3.3. Implement `no-magic-numbers` checks for numeric literals in rule
  bodies outside `const` definitions, with configurable exceptions. See
  docs/ddlint-design.md §3.3.

## 5. User interface and experience

This phase delivers the end-user command-line interface and diagnostic output.

### 5.1. Command-line interface

- [ ] 5.1.1. Replace placeholder `main.rs` with a `clap`-based CLI.
  See docs/ddlint-design.md §4.1.
- [ ] 5.1.2. Implement default lint command: `ddlint <FILES...>`.
  See docs/ddlint-design.md §4.1.
- [ ] 5.1.3. Implement `ddlint rules` to list available rules.
  See docs/ddlint-design.md §4.1.
- [ ] 5.1.4. Implement `ddlint explain <RULE_NAME>`.
  See docs/ddlint-design.md §4.1.
- [x] 5.1.5. Implement the OrthoConfig v0.10.0 settings model and
  source-aware `ddlint.toml` loader in the application-owned `ddlint-cli`
  package. Keep command parsing and execution in 5.1.1–5.1.4. See
  docs/ddlint-design.md §4.1–4.3 and
  [ADR 0008](adrs/adr-0008-ortho-config-cli-boundary.md).
- [x] 5.1.6. Migrate the OrthoConfig settings model from v0.11.0 to v0.12.0
  while preserving the configuration, CLI, localization, and generated-output
  contracts. Reconcile the imported guides and provenance with the current
  release. See docs/ddlint-design.md §4.1–4.3, issue #498, and
  [ADR 0009](adrs/adr-0009-ortho-config-v0-12-0-migration.md).

### 5.2. Rich diagnostics

- [ ] 5.2.1. Integrate `miette` for diagnostic rendering.
  See docs/ddlint-design.md §5.1.
- [ ] 5.2.2. Refactor rule outputs to emit `miette`-compatible diagnostic
  structures. See docs/ddlint-design.md §5.1.
- [ ] 5.2.3. Ensure diagnostics include stable error codes and documentation
  links. See docs/ddlint-design.md §5.1.

## 6. Advanced features and future work

### 6.1. Autofixing

- [ ] 6.1.1. Implement autofix collection and conflict resolution in the rule
  runner, applying non-overlapping edits in reverse order. See
  docs/ddlint-design.md §5.2.
- [ ] 6.1.2. Implement the `--fix` CLI flag.
  Requires 6.1.1 and 5.1.1. See docs/ddlint-design.md §4.1 and
  docs/ddlint-design.md §5.2.
- [ ] 6.1.3. Add dual-snapshot tests with `insta` for each autofixable rule,
  covering both diagnostics and transformed output. Requires 6.1.1. See
  docs/ddlint-design.md §5.3 and docs/ddlint-design.md §6.2.

### 6.2. Integrated development environment (IDE) integration

- [ ] 6.2.1. Create a dedicated Language Server Protocol (LSP) binary crate
  that reuses the `ddlint` core library. See docs/ddlint-design.md §7.
- [ ] 6.2.2. Integrate an LSP framework (`tower-lsp`) and protocol types
  (`lsp-types`) for transport and message contracts. Requires 6.2.1. See
  docs/ddlint-design.md §7.
- [ ] 6.2.3. Implement on-the-fly diagnostics publication (`didOpen`,
  `didChange`) backed by the existing lint engine. Requires 6.2.1 and 5.2.1.
  See docs/ddlint-design.md §7.
