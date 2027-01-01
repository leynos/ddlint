# Parser conformance register

This register tracks parser behaviour against the syntax specification.

- Normative syntax contract:
  `docs/differential-datalog-parser-syntax-spec-updated.md`
- Implementation detail companion: `docs/parser-implementation-notes.md`
- Scheduling and ownership: `docs/roadmap.md`

## Status legend

- `implemented`: code and tests align with the intended contract.
- `decision needed`: code/spec mismatch or ambiguous contract.
- `scheduled`: decision exists and is planned in `docs/roadmap.md`.

## Register

### 1. Qualified calls versus unresolved application

- Topic: parse-time call classification.
- Current behaviour (code): bare or non-qualified callees parse as
  `Expr::Apply`; only qualified lower-case terminal forms parse as `Expr::Call`
  (`src/parser/expression/pratt/mod.rs`, `src/parser/expression/qualified.rs`).
- Spec/target behaviour: this matches the current spec in section 2.2.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.4.5`.

### 2. String families, interning, and pattern restrictions

- Topic: literal coverage and pattern interpolation rejection.
- Current behaviour (code): tokenizer and literal parsing support standard,
  raw, and raw-interpolated strings, including interned forms; interpolated
  strings are rejected in patterns (`src/tokenizer.rs`,
  `src/parser/ast/string_literal.rs`, `src/parser/pattern/mod.rs`).
- Spec/target behaviour: matches sections 3.2 and 5.12.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.4.1`.

### 3. Numeric widths and fit checks

- Topic: shaped integer/float literal parsing.
- Current behaviour (code): numeric parsing records width/base/sign metadata and
  validates fit constraints (`src/parser/expression/numeric.rs`,
  `src/parser/ast/number.rs`).
- Spec/target behaviour: matches section 3.1.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.4.2`.

### 4. `apply` items

- Topic: top-level apply declaration support.
- Current behaviour (code): apply scanner and AST wrapper are implemented and
  tested (`src/parser/span_scanners/apply.rs`, `src/parser/ast/apply.rs`,
  `src/parser/tests/apply.rs`).
- Spec/target behaviour: matches section 5.7.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.5.5`.

### 5. Transformer extern-only validation

- Topic: rejecting non-extern transformer declarations.
- Current behaviour (code): diagnostics emitted for non-extern transformers
  (`src/parser/span_scanners/transformers.rs`,
  `src/parser/tests/transformers.rs`).
- Spec/target behaviour: matches section 5.4.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.5.5`.

### 6. Head by-reference lowering

- Topic: `&Rel{...}` in rule heads.
- Current behaviour (code): lowered to `ref_new(...)` in head context
  (`src/parser/ast/rule_head/mod.rs`).
- Spec/target behaviour: matches section 6.3.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.5.2`.

### 7. Legacy migration-plan omissions now covered by the spec

- Topic: host keyword reservation, control-flow statements, entrypoint docs.
- Current behaviour (code): lexer keyword policy and parser support align with
  spec sections 1.1.1, 2.3.1, and 5.10.
- Spec/target behaviour: migration gaps are closed.
- Decision status: `implemented`.
- Roadmap item: closed under phase 2 conformance tasks.

### 8. Top-level `for` desugaring

- Topic: spec requires top-level `for` to be desugared into rules.
- Current behaviour (code): parser-level lowering emits semantic rules for
  top-level `for` statements via `Parsed::semantic_rules()`, using upstream's
  atom header with an optional `v in` binder and guard, a seven-form statement
  body with no terminating `.`, and `convertStatement` lowering that emits
  rules in insert-statement order (`src/parser/expression/statement/`,
  `src/parser/top_level_for/lowering.rs`). Rule-body `for` loops are expression
  clauses in explicit rules, and a rule-body `for` on its own line is not
  mistaken for a top-level statement.
- Spec/target behaviour: sections 5.10 and 6.5 document the statement
  grammar and the lowering into semantic rules with deterministic term ordering.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` items `2.5.4`, `2.6.1`, and `2.6.10`.

### 9. Aggregation extraction stage boundary

- Topic: parse stage versus semantic stage for aggregation enforcement.
- Current behaviour (code): aggregation classification and validation are
  available via `Rule::body_terms()`, while `parse()` and `Parsed::errors()` do
  not enforce aggregation misuse as a global parse pipeline contract
  (`src/parser/ast/rule/mod.rs`, `src/parser/mod.rs`).
- Spec/target behaviour: sections 1, 6.1, 6.2, and 13 now describe
  aggregation handling as rule-body semantic extraction layered on top of the
  CST-backed parse result.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.2`.

### 10. Collection literal lowering stage boundary

- Topic: when vec/map literal lowering occurs.
- Current behaviour (code): `parse()` and `parse_expression()` preserve vector
  and map literals as raw `Expr::VecLit` and `Expr::MapLit` nodes in the CST
  (`src/parser/expression/data_structures.rs`, `src/parser/ast/expr/mod.rs`).
  Bracket map literals `[k -> v, …]` are `implemented`; the empty vector literal
  `[]` is rejected; mixed element/entry literals are rejected. Brace map
  literals are withdrawn: a prefix `{` forms a block expression (item 15), so
  `{k: v, …}` no longer parses as a collection. A `{` after an identifier in a
  struct-literal context still opens a struct, as before.
  `Parsed::semantic_rules()` remains limited to top-level `for` desugaring and
  does not lower collection literals.
- Spec/target behaviour: section 6.4 describes collection literal lowering as
  scheduled work owned by later lowering stages rather than the parser or
  current rule-analysis helpers. The literal surface itself is aligned with
  upstream under roadmap item `2.6.8`: the brace map literal is withdrawn, the
  empty vector literal `[]` is withdrawn, and `[k -> v, …]` becomes the map
  literal form.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.3`.

### 11. Index declaration grammar

- Topic: index grammar shape.
- Current behaviour (code): parser accepts
  `index Name(field: Type, ...) on Atom`, exposes typed fields via
  `Index::fields()`, and exposes the normalized `on` target via
  `Index::on_target()` (`src/parser/span_scanners/indexes.rs`,
  `src/parser/ast/index.rs`).
- Spec/target behaviour: matches section 5.6. The legacy shorthand
  `index Name on Relation(columns)` is rejected with a deterministic diagnostic
  requiring the typed field list before `on`.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.4`.

### 12. Transformer declaration grammar

- Topic: output signature requirements and transformer-name token class.
- Current behaviour (code): parser requires an output list after `:` and emits
  a deterministic diagnostic when the signature is missing or empty.
  Transformer names must start with a lowercase letter or underscore; the
  parser rejects capitalized names (e.g., `Foo`) with a targeted diagnostic
  (`src/parser/span_scanners/transformers.rs`,
  `src/parser/tests/transformers.rs`). Malformed declarations recover by
  skipping to the next newline boundary through shared scanner utilities.
- Spec/target behaviour: upstream transformer names are uppercase, and their
  outputs are typed and follow `->` (`Parse.hs`). The specification records
  that upstream form. The current lowercase-only names and untyped `:` output
  list are therefore a conformance gap, not an intended superset or subset.
  Aligning both directions is scheduled as roadmap item `2.6.16`.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` items `2.6.5` and `2.6.16`.

### 13. Relation forms and role/kind grammar

- Topic: relation declaration variants.
- Current behaviour (code): scanner accepts optional role, optional kind,
  optional `&`, record bodies, bracket element-type bodies, and primary-key
  suffixes (`src/parser/span_scanners/relations/mod.rs`). The typed AST exposes
  `RelationRole`, `RelationKind`, `RelationBody`, keyword-presence flags,
  `is_ref()`, and typed primary-key access through `PrimaryKey`,
  `PrimaryKeyBinder`, and `PrimaryKeyExpression`
  (`src/parser/ast/relation/mod.rs`,
  `src/parser/ast/relation/primary_key/mod.rs`). The scanner and the accessor
  share `binder_group` and `expression_start`
  (`src/parser/primary_key_clause/mod.rs`), so they accept exactly the same
  clauses. A malformed clause is rejected with `D-REL-007` and yields no
  relation; its tokens are excluded from rule and top-level `for` scanning.
  Regression coverage includes the relation form matrix and property tests
  (`src/parser/tests/relations/mod.rs`,
  `src/parser/tests/relation_proptest.rs`), the primary-key unit tests
  (`src/parser/ast/relation/primary_key/tests.rs`), the primary-key properties
  and strategies (`src/parser/tests/relation_primary_key_props.rs`,
  `src/parser/tests/relation_primary_key_strategies.rs`), and the behavioural
  features (`tests/relation_primary_key_bdd.rs`,
  `tests/primary_key_contract_bdd.rs`).
- Spec/target behaviour: matches section 5.5. Absence of a role means internal;
  `internal` is not reserved. Absence of a kind means `relation`. Primary keys
  are accepted only on `input` record relations with exactly one `LcName`
  binder and a required expression; bracket-wrapped primary-key clauses are
  rejected with a deterministic diagnostic. Typed access to the expression is
  implemented by `PrimaryKeyExpression`: the binder is independent of
  expression validity, and `parse()` reports source-absolute error spans.
- Known limitation: whether a token after the key starts an expression on a
  later line is decided by a token-level heuristic (`D5`). It can reject a
  valid later-line expression that starts with an excluded token, truncate an
  undelimited expression that continues across a newline, cut an expression
  short when a block comment contains a newline, and treat an undelimited
  lowercase rule head on the next line as the key expression. These mismatches
  are not an intended superset or subset; they are scheduled for repair in
  roadmap item `2.6.18`.
- Known limitation: ddlint's lexer accepts ASCII identifiers only, while
  upstream `lower` and `letter` are Unicode-aware. This is a lexer deviation,
  recorded here rather than treated as a syntax decision.
- Known limitation: keyword binders diverge from upstream. Upstream treats
  `index` and `on` as identifiers, so `(index)` and `(on)` are valid binders;
  ddlint rejects them. ddlint accepts `(string)`, which upstream reserves.
  Aligning the keyword and identifier sets is scheduled as roadmap item
  `2.6.19`.
- Known limitation: a declaration without a kind keyword, such as
  `R(x: u32) primary key (x) x.id`, is treated as an internal relation and
  reports `D-REL-006`. Upstream does not recognize it as a relation declaration
  at all. Requiring or modelling the relation kind is scheduled as roadmap item
  `2.6.20`.
- Known limitation: ddlint rejects a primary-key clause on a bracket-bodied
  relation with `D-REL-004`. Upstream accepts that placement. Aligning key
  placement is scheduled as roadmap item `2.6.17`.
- Known limitation: `PrimaryKeyExpression::parse()` returns
  `chumsky::error::Simple` values, so an internal parser type appears in the
  public API. Replacing it with a domain-owned error type is assigned to the
  ADR-001 crate split, as recorded in the ADR-002 amendment and plan decision
  `D3`. Issue #267 tracks the public `chumsky` diagnostic exposure, including
  this API and its source-absolute spans.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` items `2.6.6`, `2.6.6.1`, and `2.6.9`.

### 14. Legacy token compatibility policy

- Topic: `typedef`, `as`, legacy type names, `#`, `<=>` policy completion.
- Current behaviour (code): tokenizer recognizes these tokens, and
  `src/parser/reserved_tokens.rs` single-sources parser diagnostics for
  unsupported uses. `type`, `import X as Y`, and `#[...]` remain accepted.
- Spec/target behaviour: section 9.1 records the closed policy matrix.
  `typedef`, legacy type names, bare `#`, and `<=>` are rejected with
  deterministic diagnostics; `as` and attribute `#` keep their supported
  grammar roles.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.7`.

### 15. Braces as block expressions

- Topic: policy for braced expression forms.
- Current behaviour (code): a prefix `{` parses as a block expression
  `Expr::Block(BlockExpr)` (`src/parser/expression/block.rs`,
  `src/parser/ast/expr/block.rs`); a `{` after an identifier in a
  struct-literal context still parses as `Expr::Struct`. Items are separated by
  `;`; a trailing `;` discards the value; `{}` is the empty block. Brace
  groups, brace map literals, and the colon-terminating map-key mode are gone.
  A scoped `;`-terminating state keeps a control-flow tail from swallowing the
  next separator, and the struct-literal guard no longer treats `{ ident :` as
  a map key.
- Spec/target behaviour: matches section 3.4. Braces are upstream block
  expressions, `{ … }` with `;` as the item separator and an optional final
  value, so `{}` is the empty block and `{ e }` is a block whose value is `e`.
  Decision record:
  [ADR 006](./adrs/adr-0006-block-expressions-and-collection-syntax.md).
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.8`.

### 16. Sequencing and rule-level `for`

- Topic: the `;` operator outside braces and rule-level `for` forms.
- Current behaviour (code): `;` is a block-item separator only. Outside a
  block item, one `SEMICOLON_OUTSIDE_BLOCK_ERROR` is reported at the
  separator's own span and the following item is consumed for recovery;
  `BinaryOp::Seq` is deleted (`src/parser/expression/infix.rs`,
  `src/parser/ast/precedence.rs`). A top-level `for` is parsed as upstream's
  statement and lowered with `convertStatement`
  (`src/parser/expression/statement/`, `src/parser/top_level_for/lowering.rs`).
  A rule-body `for` is an expression clause: it classifies as
  `RuleBodyTerm::Expression(Expr::ForLoop { .. })`, declares nothing for later
  clauses, and treats its iterable as an expression rather than a relation read
  (`src/parser/ast/rule/classification.rs`, `src/sema/loop_scope.rs`). A
  rule-body `for (x in xs) y = f(x)` reports `ASSIGNMENT_TARGET_ERROR`. The
  `if` condition, both branches, and the `for` body parse as terms; an
  expression `for` takes no guard and rejects every postfix form
  (`src/parser/expression/control_flow.rs`, `src/parser/expression/prefix.rs`,
  `src/parser/expression/pratt/postfix.rs`).
- Spec/target behaviour: upstream DDlog has `;` only inside block expressions,
  parses a top-level `for` header as an atom with an optional `v in` binder,
  and treats a rule-body `for` as an expression loop over a collection. Upstream
  `if`/`for` branches are terms, so `{ if c { a } else { b } ++ x }` also
  differs. The target, decided in
  [ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md), is to
  align all five: `;` only as a block separator, upstream's atom header and
  statement body with `convertStatement` lowering (`for (a in A(a))` parses;
  the duplicate declaration is a scope error owned by roadmap 4.1.5),
  expression-clause rule-body `for`, no expression `for` guard, no postfix on a
  `for`, and terms for `if` and `for` tails. Sections 3.4, 4, 5.8, 5.10, 5.13,
  6.5, and 10 record the target grammar.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` item `2.6.10`.

### 23. Operator table versus upstream `etable`

- Topic: binding powers, associativity, and operator positions that still
  differ from upstream.
- Current behaviour (code): `<`, `<=`, `>`, `>=` are left-associative; `=` is
  above `=>` and right-associative; `=>` is right-associative; `:` and `as` are
  infix at the type level; `++` shares the additive row; bitwise operators sit
  above the comparisons; and the prefix operators share one binding power
  (`src/parser/ast/precedence.rs`).
- Spec/target behaviour: upstream's `etable` makes the comparisons
  non-associative; puts `=` lowest and non-associative; makes `=>`
  left-associative; has `:` and `as` as tightest postfix operators; places `++`
  in its own row below the shifts; places the bitwise operators below the
  comparisons; and gives each prefix operator its own row (`&`, then `-`, `~`,
  `not`). The `;` divergence is not part of this item; item 16 owns it.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` item `2.6.21`.

### 24. `group_by` extraction from nested rule-clause expressions

- Topic: where an aggregation may appear in a rule clause.
- Current behaviour (code): aggregation classification recognizes a top-level
  `group_by`/`Aggregate` call and calls inside a rule-body `for` body only
  (`src/parser/ast/rule/classification.rs`).
- Spec/target behaviour: upstream extracts a `group_by` subexpression anywhere
  inside a rule clause (`exprFoldM extractGroupBy`, `Parse.hs` lines 429-448),
  rewrites it to a fresh variable, and rejects a second occurrence in the same
  expression.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` item `2.6.22`.

### 17. Struct-literal and struct-pattern syntax

- Topic: constructor syntax.
- Current behaviour (code): struct literals and patterns use `C { f: e }`
  (`src/parser/expression/data_structures.rs`, `src/parser/pattern/`). The
  struct-literal guard's `{ ident :` heuristic rejects the valid upstream
  `if ready { x: T }`.
- Spec/target behaviour: upstream uses `C{.f = e}` for named fields and
  `C{e}` for positional fields, in both expressions and patterns.
- Decision status: `decision needed`.
- Roadmap item: `docs/roadmap.md` item `2.6.11`.

### 18. Expression forms for variable scoping

- Topic: parser support that upstream scoping depends on.
- Current behaviour (code): `var x` is rejected as an expression
  (`unexpected token: K_VAR`); `function(…)` closures are unsupported; pipe
  closures take untyped parameters; `${…}` interpolation segments are not parsed
  (`src/parser/ast/string_literal.rs` records only a flag); ascription types
  are parsed as expressions (`parse_type`), so `x: Vec<u32>` misparses and
  `{a: 1}` parses as a block containing a nonsensical ascription; `Expr` nodes
  carry no source spans.
- Spec/target behaviour: upstream `evardcl`, `eclosure`, interpolated
  strings, and `typeSpecSimple`; identifier-bearing nodes carry source-absolute
  spans so semantic analysis can identify each occurrence.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` item `2.6.12`.

### 19. Function bodies

- Topic: parsing function bodies.
- Current behaviour (code): the function scanner records bodies as balanced
  brace spans that are never parsed (`src/parser/span_scanners/functions.rs`,
  `src/parser/ast/function.rs`); `function f(): T = expr` bodies are absorbed
  into the return-type scan; the scanner treats `function(…)` closures as
  malformed declarations.
- Spec/target behaviour: upstream bodies are `{ eseq }` or `= expr`, parsed as
  expressions, with no terminator after a declaration.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` item `2.6.13`.

### 20. Remaining upstream expression forms

- Topic: upstream forms missing from the specification.
- Current behaviour (code): `x @ pat` bindings, `v in R(…)` atom binders
  outside top-level `for`, and the `?` operator are not parsed; bit slices use
  `e[h, l]` (`src/parser/expression/pratt/postfix.rs`); adjacent string
  literals are not concatenated.
- Spec/target behaviour: upstream `ebinding`, atom binders, `ETry`,
  `e[h:l]` slices, and `many1 stringLit` concatenation.
- Decision status: `decision needed`.
- Roadmap item: `docs/roadmap.md` item `2.6.14`.

### 21. Variable scoping in the semantic model

- Topic: lexical scope semantics.
- Current behaviour (code): `src/sema/` declares rule-head variables and
  treats body occurrences as uses; it opens no scope for blocks, match arms, or
  functions, ignores match and expression-level `for` patterns, and cannot see
  `var` declarations inside expressions.
- Spec/target behaviour: section 8.1 of
  `docs/differential-datalog-parser-syntax-spec-updated.md` records upstream
  DDlog's scoping rules: body clauses declare and heads use, positive atoms
  declare implicitly, assignments declare only through `var`, `group_by` hides
  ungrouped variables, and sequence, match, `for`, closure, and function scopes
  nest.
- Decision status: `scheduled`.
- Roadmap item: `docs/roadmap.md` items `3.3.5` and `3.3.6`.

### 22. Type syntax versus upstream

- Topic: type keywords and primitive type names.
- Current behaviour (code): `typedef`, `bit<N>`, `signed<N>`, `bigint`,
  `double`, and `float` are rejected with deterministic diagnostics in favour of
  `type`, sized integers such as `u32`, and `f32`/`f64`
  (`src/parser/reserved_tokens.rs`; item 14).
- Spec/target behaviour: upstream DDlog's grammar uses `typedef` and the
  `bit`, `signed`, `bigint`, `double`, and `float` types. Whether ddlint's
  specification keeps its policy or aligns with upstream is undecided.
- Decision status: `decision needed`.
- Roadmap item: `docs/roadmap.md` item `2.6.15`.

### 25. Import paths and aliases

- Topic: `import` declaration paths and aliases.
- Current behaviour (code): the import scanner consumes a `::`-separated path
  and an optional `as` alias, each of which may use any identifier case and may
  itself be scoped (`src/parser/span_scanners/imports.rs`). `Import::alias()`
  returns the whole alias path (`src/parser/ast/import.rs`). A trailing `::`, a
  bare `as`, and a keyword alias report one error and expose no import; the
  next declaration survives. Imports follow upstream whitespace-insensitive
  syntax, so a path or alias may continue on the next line. A trailing `;` is
  accepted as a statement terminator.
- Spec/target behaviour: matches section 5.2 and upstream `imprt`/`modname`
  (`Parse.hs` lines 287 to 289), where a module name is an identifier sequence
  separated by `::`. Every alias segment may use either case. The specification
  no longer restricts the alias to `LcName` and no longer includes a mandatory
  trailing `;`.
- Known limitation: ddlint still treats a trailing `;` as part of the import
  declaration. Removing or redefining statement-level `;` semantics is tracked
  as roadmap item `2.6.10`.
- Decision status: `implemented`.
- Roadmap item: `docs/roadmap.md` items `2.6.9` and `2.6.10`.

## Stable diagnostic compatibility surface

Issue `#304` establishes a backend-neutral observability precursor to Phase 2 of
[Architectural Decision Record 001 (ADR-001)](./adrs/adr-0001-parser-crate-split.md).
`DiagnosticCode` freezes `D-REL-001` through `D-REL-008` as stable identifiers,
while `DiagnosticCategory` classifies every current scanner and parser
orchestration merge point. Existing code meanings do not change; adding a code
is additive. Consumers must not treat human-facing message text as an
identifier.

`parse_with_observer()` reports attempt and diagnostic records without changing
the `Parsed` result. `parse()` uses the no-op observer and remains independent
of any logging or metrics runtime. This does not complete roadmap item `2.8.1`,
which still requires the post-split public diagnostic contract and stage
modelling.

## Maintenance rules

When parser behaviour changes, update this register in the same change:

1. Update the matching topic entry.
2. Update `docs/roadmap.md` status for any affected scheduled item.
3. Update the syntax spec if the behavioural contract changed.
