# Documentation contents

- [Documentation contents](./contents.md): Index for the current documentation
  set and the recommended starting point for repository orientation.

## Core project documents

- [Changelog](../CHANGELOG.md): User-facing release notes and migration
  highlights.
- [v0.2.0 migration guide](./v0-2-0-migration-guide.md): Replacing the
  `Vec<String>` primary-key binder list with the typed `PrimaryKey` API.
- [Repository layout](./repository-layout.md): Map of the repository tree,
  path responsibilities, and placement rules for contributors.
- [Users' guide](./users-guide.md): User-visible syntax support and parser
  diagnostics for accepted DDlog source.
- [Documentation style guide](./documentation-style-guide.md): Authoring
  conventions for Markdown structure, spelling, formatting, diagrams, roadmaps,
  Request for Comments (RFCs), and Architectural Decision Records (ADRs).
- [Developer's guide](./developers-guide.md): Maintainer-facing workflow and
  implementation guidance for the current codebase.
- [ddlint design](./ddlint-design.md): Primary design document for the `ddlint`
  parser, semantic analysis, and linter architecture.
- [Roadmap](./roadmap.md): Phase-based delivery plan and task sequencing for
  parser foundations, linting, and editor integration.
- [Dependency warning qualification](./dependency-warning-qualification.md):
  Owners, dispositions, migration tickets, and run records for the compiler
  diagnostics that package verification reports from Cargo registry sources.
- [OrthoConfig documentation provenance](./ortho-config-provenance.md): Source
  identity and checksums for the imported v0.12.0 guides and retained v0.10.0
  history.

## External tool references

- [OrthoConfig user's guide, v0.12.0](./ortho-config-users-guide.md): Imported
  application guide for the exact dependency version used by the planned CLI.
  The byte-preserved guide's `developers-guide.md` links resolve to local
  routing sections in this repository's developer's guide; those sections link
  to OrthoConfig's
  [source-checkout prerequisites][ortho-config-source-checkout-guide] and
  [manual requirement-schema contract][ortho-config-requirement-schema-guide].
  Links to `../CHANGELOG.md` and `../README.md` resolve to this repository's
  files; OrthoConfig's are at [the upstream changelog][ortho-config-changelog]
  and [the upstream README][ortho-config-readme].
- [OrthoConfig v0.12.0 migration guide][ortho-config-migration-guide]:
  Compatibility wrapper for the byte-preserved v0.12.0 migration guide.
- [OrthoConfig v0.12.0 migration guide
  (byte-preserved)](./ortho-config-v0-12-0-migration-guide.md): Imported
  source; use the compatibility wrapper above for locally resolved user-guide
  links.
- [OrthoConfig v0.12.0 import notes](./ortho-config-v0-12-0-import-notes.md):
  Corrections and upstream routes for relative links and examples in the
  byte-preserved guides.
- [OrthoConfig v0.10.0 user's guide
  (historical)](./ortho-config-v0-10-0-users-guide.md): Retained byte-preserved
  guide from the last fully documented release; the intervening v0.11.0
  requirement bump did not update the guides.
- [OrthoConfig v0.10.0 migration guide
  (historical)](./v0-10-0-migration-guide.md): Retained compatibility wrapper
  from the last fully documented release.

## Parser and linter references

- [Differential Datalog parser syntax specification](./differential-datalog-parser-syntax-spec-updated.md):
  Normative reference for Differential Datalog (DDlog) syntax, lexer rules,
  operator precedence, and parser desugarings.
- [Parser implementation notes](./parser-implementation-notes.md):
  Non-normative parser implementation invariants, architecture details, and
  cross-module utility notes.
- [Parser conformance register](./parser-conformance-register.md): Tracker for
  specification and implementation deltas, resolved contradictions, and open
  parser design decisions.
- [Parser observability](./parser-observability.md): How to export parser
  attempt and diagnostic events to downstream logging and metrics backends.
- [Haskell parser analysis](./haskell-parser-analysis.md): Reference analysis
  of the upstream DDlog parser behaviour used when validating parser
  compatibility.

## Testing and implementation guides

- [Building an error-recovering parser with Chumsky](./building-an-error-recovering-parser-with-chumsky.md):
  Practical guidance for resilient Chumsky parsers, recovery patterns, and
  common pitfalls.
- [Complexity antipatterns and refactoring strategies](./complexity-antipatterns-and-refactoring-strategies.md):
  Reference on identifying complexity smells and applying maintainable
  refactoring approaches.
- [Reliable testing in Rust via dependency injection](./reliable-testing-in-rust-via-dependency-injection.md):
  Testing patterns that use dependency injection for deterministic and
  parallel-safe tests.
- [Rust doctest DRY guide](./rust-doctest-dry-guide.md): Guidance on reusable
  Rust doctests and `rustdoc` execution behaviour.
- [Rust parser testing comprehensive guide](./rust-parser-testing-comprehensive-guide.md):
  End-to-end strategy for Rust parser testing with `logos`, `chumsky`, and
  `rowan`.
- [Rust testing with rstest fixtures](./rust-testing-with-rstest-fixtures.md):
  Practical guide to structuring Rust tests with `rstest` fixtures and
  parameterized cases.
- [Scripting standards](./scripting-standards.md): Standards for project
  scripts covering tooling defaults, structure, and reproducibility.

## Decision records

- [Architectural decision record 001: parser crate split for multi-consumer use](./adrs/adr-0001-parser-crate-split.md):
  Proposed decision record for parser crate boundaries and implementation
  structure.
- [Architectural decision record 002: relation role and kind modelling](./adrs/adr-0002-relation-role-kind-modelling.md):
  Decision record for typed relation role, kind, ref, and body accessors.
- [Architectural decision record 0008: OrthoConfig CLI
  boundary][ortho-config-cli-adr]: Decision record for the application-owned
  configuration layer and library boundary.
- [Architectural decision record 0009: OrthoConfig v0.12.0
  migration](./adrs/adr-0009-ortho-config-v0-12-0-migration.md): Decision
  record for the dependency migration and the preserved configuration contract.
- [Architectural decision record 005: fixture expansion lint
  helper](./adrs/adr-0005-fixture-expansion-lint-helper.md): Decision record
  for the `fixture-lints` proc-macro boundary and its `unused_braces`
  suppression.
- [Architectural decision record 006: block expressions and collection
  syntax](./adrs/adr-0006-block-expressions-and-collection-syntax.md): Decision
  record for `{ … }` block expressions, `[k -> v]` map literals, the rejection
  of `[]`, and the scoped block-separator parser state.
- [Architectural decision record 010: semicolon sequencing and `for`
  statements](./adrs/adr-0010-semicolon-sequencing-and-for-statements.md):
  Decision record for `;` as a block-item separator only, upstream top-level
  `for` statements and lowering, expression-clause rule-body `for`, and
  term-only `if` and `for` tails.

## Execution plans

- [Execution plans](./execplans/): Directory of living plans for non-trivial
  implementation work.
- [2.5.4 top-level `for` desugaring](./execplans/2-5-4-top-level-for-desugaring.md):
  Plan for closing top-level `for` desugaring behaviour.
- [2.6.1 close the top-level `for` decision and align scanner](./execplans/2-6-1-close-the-top-level-for-decision-and-align-scanner.md):
  Plan for scanner alignment after the top-level `for` decision.
- [2.6.2 decide the aggregation extraction boundary](./execplans/2-6-2-decide-the-aggregation-extraction-boundary.md):
  Plan for aggregation extraction ownership.
- [2.6.3 decide collection literal lowering stage ownership](./execplans/2-6-3-decide-collection-literal-lowering-stage-ownership.md):
  Plan for collection literal lowering ownership.
- [2.6.4 align index declaration grammar](./execplans/2-6-4-align-index-declaration-grammar.md):
  Plan for index declaration grammar alignment.
- [2.6.5 align transformer declaration grammar](./execplans/2-6-5-align-transformer-declaration-grammar.md):
  Plan for transformer declaration grammar alignment.
- [2.6.6 resolve relation form coverage](./execplans/2-6-6-resolve-relation-form-coverage.md):
  Plan for relation form coverage and modelling alignment.
- [2.6.6.1 typed AST access for spec-form primary-key expressions](./execplans/2-6-6-1-ast-access-for-spec-form-primary-key-exprs.md):
  Plan for typed primary-key clause and expression access.
- [2.6.7 finalize legacy token compatibility policy](./execplans/2-6-7-finalize-legacy-token-compatibility-policy.md):
  Plan for closing the legacy-token compatibility policy.
- [2.6.7 legacy token policy diagnostic follow-up](./execplans/2-6-7-finalize-legacy-token-compatibility-policy-replacement.md):
  Continuation for diagnostic-path acceptance and validation follow-up.
- [2.6.8 decide the brace-group extension policy](./execplans/2-6-8-decide-brace-group-extension-policy.md):
  Plan for upstream block expressions, bracket map literals, and the scheduled
  lexical-scope alignment.
- [2.6.9 align primary-key clauses and import aliases with
  upstream][plan-2-6-9]: Plan for the upstream primary-key clause and
  import-alias grammar.
- [Issue 411 OrthoConfig CLI configuration
  spine][issue-411-ortho-config-plan]: Plan for the v0.10.0 configuration
  package, source-aware tests, and draft pull request (PR).
- [Issue 498 OrthoConfig migration][issue-498-ortho-config-plan]: Plan for the
  v0.12.0 dependency migration, regression tests, and delivery.
- [3.1.1 core rule and CST rule traits](./execplans/3-1-1-core-rule-and-cst-rule-traits.md):
  Plan for lint rule trait foundations.
- [3.1.2 rule context struct](./execplans/3-1-2-rule-context-struct.md):
  Plan for lint rule context modelling.
- [3.1.3 CST rule store](./execplans/3-1-3-cst-rule-store.md): Plan for the
  concrete syntax tree (CST) rule registry.
- [3.1.4 visitor-based parallel rule runner](./execplans/3-1-4-visitor-based-parallel-rule-runner.md):
  Plan for parallel lint rule execution.
- [3.2.1 declare lint macro](./execplans/3-2-1-declare-lint-macro.md): Plan for
  declarative lint rule registration.
- [3.3.1 symbol table and scope resolution](./execplans/3-3-1-symbol-table-and-scope-resolution.md):
  Plan for semantic scope and symbol table support.
- [4.1.1 implement unused relation diagnostics](./execplans/4-1-1-implement-unused-relation-diagnostics.md):
  Plan for unused relation lint diagnostics.
- [4.1.2 implement unused variable diagnostics](./execplans/4-1-2-implement-unused-variable-diagnostics.md):
  Plan for unused variable lint diagnostics.
- [Phase 2: attribute placement validators](./execplans/phase-2-attribute-placement-validators.md):
  Plan for validating attribute placement.
- [Phase 2: enforce qualified call rule](./execplans/phase-2-enforce-qualified-call-rule.md):
  Plan for enforcing qualified call syntax rules.
- [Phase 2: parse apply items](./execplans/phase-2-parse-apply-items.md): Plan
  for apply item parsing.

## Archived parser history

- [Parser gap analysis](./archive/parser-gap-analysis.md): Historical gap
  analysis retained for traceability.
- [Parser syntax specification migration plan](./archive/differential-datalog-parser-syntax-spec-migration-plan.md):
  Historical migration plan for the parser syntax specification.
- [Pratt parser design](./archive/pratt-parser-for-ddlog-expressions.md):
  Historical Pratt parser design note.
- [Function parsing design](./archive/function-parsing-design.md): Historical
  function parsing design note.
- [Parser porting plan](./archive/parser-plan.md): Historical parser porting
  plan.
- [Parser documentation analysis](./archive/documentation-analysis-parser-design.md):
  Historical analysis of parser documentation structure.

[ortho-config-migration-guide]: ./v0-12-0-migration-guide.md
[ortho-config-source-checkout-guide]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#development-build-standard
[ortho-config-requirement-schema-guide]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/docs/developers-guide.md#the-manual-requirement-schema-contract
[ortho-config-changelog]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/CHANGELOG.md
[ortho-config-readme]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/README.md
[ortho-config-cli-adr]: ./adrs/adr-0008-ortho-config-cli-boundary.md
[issue-411-ortho-config-plan]:
  ./execplans/issue-411-adopt-ortho-config-v0-10-0-for-the-ddlint-cli.md
[issue-498-ortho-config-plan]:
  ./execplans/issue-498-migrate-from-ortho-config-v0-11-0-to-v0-12-0.md
[plan-2-6-9]:
  ./execplans/2-6-9-enforce-lc-name-case-restriction-on-primary-key-binders.md
