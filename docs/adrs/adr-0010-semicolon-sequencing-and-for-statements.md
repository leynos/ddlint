# Architectural decision record (ADR) 0010: `;` sequencing and `for` statements

Renumbered from 0009 on 2026-12-05 (duplicate number: `main` assigned 0009 to
the OrthoConfig v0.12.0 migration record).

## Status

Accepted on 1 December 2026. `;` separates block items only, rule-level `for`
takes upstream's atom header and statement body, a rule-body `for` is an
expression clause, and `if`/`for` tails are terms.

Implementation status: every decision in this record is implemented: `SF-D1`
(`;`), `SF-D2` (term tails), `SF-D3` (expression-clause rule-body `for`),
`SF-D4` (assignment target), `SF-D5` to `SF-D8` (statement header, forms,
lowering, and diagnostics), `SF-D12` (no statement node), `SF-D14` (no
expression guard), and `SF-D16` (no postfix on a `for`).

## Date

2026-12-01.

## Context and problem statement

ddlint's parser follows the normative syntax specification
(`docs/differential-datalog-parser-syntax-spec-updated.md`), which in turn
follows the upstream Differential Datalog (DDlog) compiler. Reading the
upstream parser (`vmware-archive/differential-datalog` at commit
`ca5ded823dc2c01bc33aac44e526c12d2fed03a6`) during the planning of roadmap item
2.6.10 exposed five divergences:

1. **`;` outside braces.** ddlint parses `;` as the infix operator
   `BinaryOp::Seq` in every expression position, so `(a; b)`, `f(a; b)`, and
   the rule-body literal `A(x); B(x)` parse. Upstream has no `;` operator: the
   operator-table row is commented out (`Parse.hs` line 885), and `;` exists
   only as the item separator of a brace block (`eseq`, lines 600-611).
2. **Control-flow tails.** ddlint parses an `if` condition, both `if`
   branches, and a `for` body as full expressions, so in
   `if (c) { a } else { b } ++ x` the `++ x` attaches to the `else` branch.
   Upstream parses each of them as a *term*, a primary expression without unary
   operators, calls, field access, or infix operators (`eite` and `efor`, lines
   799-813), so `++ x` applies to the whole `if`.
3. **Guards on expression `for`.** ddlint accepts `for (x in xs if g) e` as an
   expression. Upstream's expression `for` has no guard (`efor`, line 813);
   only the top-level statement takes one (`parseForStatement`, line 367).
4. **Rule-body `for`.** ddlint classifies
   `R(x) :- for (y in Items(y)) Out(y).` as a relational loop,
   `RuleBodyTerm::ForLoop`, and `Rule::flattened_body_terms()` turns it into
   the join `Items(y), Out(y)`. Upstream has no such construct: a `for` in a
   rule body is an ordinary expression clause over a collection
   (`rhsCondition`, lines 429-437) that declares nothing for later clauses and
   that type inference rejects as a filter, because a `for` has type `()`
   (`TypeInference.hs` lines 579 and 853).
5. **Top-level `for`.** ddlint accepts `for (a in A(a) if g) Head(a).` with a
   pattern before `in`, an arbitrary iterable, a terminating `.`, and an
   atom-only body. Upstream parses a *statement* (`parseForStatement` and
   `statement`, lines 364-397): the header is a relation atom with an optional
   `v in` binder (`atom`, lines 480-499), there is no terminating `.`, and the
   body is one of seven statement forms. `convertStatement` (`Statement.hs`
   lines 139-169) lowers a statement into zero or more rules. Upstream's
   grammar accepts `for (a in A(a)) …`; its validator then rejects it because
   `a` is declared twice in one atom (`Validate.hs` lines 401-402).

The specification's source-of-truth policy (`SPEC-POLICY`) requires the
normative contract and the implementation to agree, and the compatibility policy
(`SPEC-13-COMPAT`) forbids silently accepting constructs that are not in the
specification. ddlint is unreleased, so no compatibility with earlier ddlint
behaviour is owed. The user directed fidelity to upstream for every divergence,
as recorded for roadmap item 2.6.8 in
[ADR 006](adr-0006-block-expressions-and-collection-syntax.md).

## Decision drivers

- A linter must report what the upstream compiler reports: a construct ddlint
  accepts but upstream rejects is a specification bug, not an extension to
  preserve.
- `;` must remain a block-item separator; block expressions (`BG-D1` to
  `BG-D5`) depend on the separator being owned by the block parser.
- The parser is a pure core: the decision must not add input/output (I/O),
  logging, metrics, or global state, and lowering stays a pure function.
- The concrete syntax tree (CST) must stay lossless: every source token still
  appears in the green tree.
- Rule statements must lower to rules without duplicating or losing bindings,
  so semantic analysis reports `unused-variable` once per binder.
- No new dependency may be introduced, and no public `DiagnosticCode` may
  change meaning.
- Every remaining divergence found during this work is recorded and scheduled
  rather than changed here.

## Requirements

### Functional requirements

- `REQ-SEQ`: `;` appears only as a block-item separator.
- `REQ-TERM`: the `if` condition, both `if` branches, and the `for` body are
  terms; a trailing operator applies to the whole control-flow expression.
- `REQ-FOR-EXPR`: an expression `for` takes no guard and is never the target
  of a postfix form.
- `REQ-RBFOR`: a rule-body `for` is an expression clause that declares
  nothing for later clauses.
- `REQ-FTL-HEADER`: a top-level `for` header is an atom with an optional
  `v in` binder and an optional guard.
- `REQ-FTL-STMT`: the top-level body is an upstream statement with no
  terminating `.`.
- `REQ-FTL-LOWER`: lowering matches upstream's `convertStatement`.
- `REQ-DOC`: the specification, register, roadmap, ADRs, and guides agree
  with the implementation.

### Technical requirements

- No operator's binding power or associativity changes other than deleting
  `;`.
- New production code does not panic, including on deeply nested input.
- Statement nesting is capped with a diagnostic rather than a stack overflow.
- The lowering is a pure function written as plain structural recursion with
  no depth-dependent state.

## Options considered

### Option A: keep the ddlint forms as documented extensions

Retain `BinaryOp::Seq`, relational rule-body `for` flattening, and the
pattern-plus-expression top-level header, and record them as an intentional
superset.

Rejected. The compatibility policy forbids silent extensions, nothing depends
on the extensions, and the user directed upstream fidelity. A linter that
accepts a program the compiler rejects cannot be trusted for conformance.

### Option B: align only the surface syntax

Delete `BinaryOp::Seq` and change the headers, but keep relational rule-body
`for` flattening and the old lowering.

Rejected. A rule-body `for` would then parse as an expression and still be
flattened into a join, which is a second, contradictory meaning. The top-level
statement grammar also cannot be expressed by the old longest-prefix search
once the terminating `.` is gone.

### Option C: align with upstream, with a private statement tree

Parse upstream's statement grammar into a private tree, lower it with
upstream's equations, expose only the lowered rules, and keep the statement
tokens as children of their program node.

Chosen. It reproduces upstream's grammar and lowering, keeps the CST lossless,
and gives semantic analysis typed, spanned body terms instead of re-parsing
source text.

| Topic                     | Option A (extensions) | Option B (surface only) | Option C (upstream) |
| ------------------------- | --------------------- | ----------------------- | ------------------- |
| `;` only in braces        | no                    | yes                     | yes                 |
| Rule-body `for` meaning   | relational join       | contradictory           | expression clause   |
| Header grammar            | pattern plus expr     | pattern plus expr       | upstream atom       |
| Statement forms supported | atom body only        | atom body only          | all seven           |
| Lowering matches upstream | no                    | no                      | yes                 |

*Table 1: Comparison of sequencing and `for` alignment options.*

## Decision outcome / proposed direction

The following decisions are adopted, and are referred to as `SF-Dn` in
`docs/execplans/2-6-10-decide-semicolon-sequencing.md`.

- `SF-D1` (`;` only in blocks): `;` appears only as a block-item separator.
  `BinaryOp::Seq` is deleted together with its `SYMBOLS` entry, precedence row,
  and s-expression arm. When the infix loop meets `;` outside a block item it
  reports `SEMICOLON_OUTSIDE_BLOCK_ERROR` at the `;` span, consumes the `;`,
  parses and discards the following item at the same minimum binding power, and
  returns the left operand. One diagnostic is reported per stray `;`, with no
  follow-on delimiter error. The scoped flag is named `in_block_item`; its set
  and clear points from `BG-D11` are unchanged.
- `SF-D2` (term tails): the `if` condition, the `then` and `else` branches,
  and the `for` body parse as terms through a new `Pratt::parse_term`, matching
  upstream's `term`: literals, variables, qualified names, `_`, constructors
  and struct literals, parenthesized groups and tuples, blocks, vector and map
  literals, `match`, `if`, `for`, `break`, `continue`, `return`, and closures.
  Unary operators, postfix forms, and infix operators are not part of a term;
  after the control-flow expression they apply to the whole expression. A bare
  term condition such as `if c { a }` stays legal. `match` arms, closure
  bodies, and `return` values stay full expressions. `parse_term` counts towards
  `MAX_EXPR_DEPTH`. Upstream's `elhs` rule is reproduced: `term` first tries
  an lvalue followed by `=`, and if one is found the lvalue is the term, so
  `for (x in xs) acc.f = x` reads as `(for (x in xs) acc.f) = x` as upstream.
  An operator where a term is expected after `if` reports
  `IF_TERM_EXPECTED_ERROR`; an `else` that does not directly follow the `then`
  term reports `DANGLING_ELSE_ERROR`.
- `SF-D3` (rule-body `for` is an expression): `RuleBodyTerm::ForLoop`,
  `RuleForLoop`, and `Rule::flattened_body_terms()` are deleted. A `for`
  literal classifies as `RuleBodyTerm::Expression(Expr::ForLoop { .. })` and
  `var v = for (…) …` as an assignment. Aggregation counting still descends into
  `for` bodies. Semantic analysis opens a `ScopeKind::ForLoop` scope for every
  `Expr::ForLoop` wherever it appears: the iterable is a use in the enclosing
  scope, and the pattern declares into the body only. A relation name inside a
  `for` iterable is an expression, not a relation read;
  `UseOrigin::ForIterable` and `UseOrigin::ForGuard` are removed.
- `SF-D4` (assignment target): rule-level `=` stays the assignment split. With
  term bodies, `for (x in xs) y = f(x)` assigns to a loop expression, which
  upstream's `checkLExpr` rejects. ddlint reports `ASSIGNMENT_TARGET_ERROR`
  instead of a raw pattern-parse error.
- `SF-D5` (header): the top-level header is
  `for ( (LcName 'in')? HeaderAtom ('if' Expr)? )`, where `HeaderAtom` is
  upstream's `atom False`: an optional `&`, a relation name (plain or
  qualified), an optional delay `-<n>`, an optional diff mark `'`, and either a
  parenthesized argument list or nothing. The bracket form `R[e]` follows the
  bit-slice decision in roadmap item 2.6.14, and named arguments (`R(.f = e)`)
  follow roadmap item 2.6.11; both report `TOP_LEVEL_FOR_ATOM_ERROR` until then.
  `for (a in A(a))` parses, because upstream's grammar accepts it; the double
  declaration is a scope error assigned to roadmap item 4.1.5. A binder that is
  not a single lower-case name reports `TOP_LEVEL_FOR_BINDER_ERROR`. An
  attribute before a top-level `for` is rejected, as upstream does.
- `SF-D6` (statement body): the body is an upstream statement, with no
  terminating `.`, parsed by ordered choice with upstream's commit points:
  `for`, `skip`, `if`, `match`, assignment (backtracking), insert, and block. A
  missing `if` parenthesis reports `STATEMENT_IF_PAREN_ERROR`; a trailing `;`
  inside a statement block reports `STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR`;
  `{}` yields no rules. A `.` directly after a statement reports
  `TOP_LEVEL_FOR_TERMINATOR_ERROR` and is consumed for recovery. Statement
  nesting is capped at `MAX_STATEMENT_DEPTH` (256) with
  `STATEMENT_DEPTH_ERROR`. The statement parser is called once, from the
  `K_FOR` arm of the rules scanner, which already knows whether a `for` sits
  inside a rule body. It returns the extent (the end of the last consumed
  token), the tree, and diagnostics. The end of a statement is a line-start
  boundary, so a declaration on the same line after it is scanned normally.
  Recovery resynchronizes at the first column-0 token that can start a
  declaration and never crosses the next claimed span.
- `SF-D7` (lowering): lowering follows `convertStatement` and yields rules in
  the source order of their insert statements. `SemanticRule` exposes ordered,
  spanned `SemanticBodyTerm`s:
  `Literal(SemanticLiteral { binder, atom, span })` for a header atom;
  `Condition { expr, span }` for a guard, an `if` condition (with
  `Unary(Not, c)` for `else`, no added group), a `match` arm filter, or an
  `expr in` statement without a depth-0 `=`; and
  `Assignment { assignment: RuleAssignment, span }` for `pat = e in …`. Each
  rule carries `statement_index`, `source_span`, `head`, `head_span`, and an
  optional `@` location. Lowering produces no aggregation terms. Semantic
  analysis opens one statement scope per top-level statement, declaring each
  binder once with `SymbolOrigin::ForStatementBinder`; each lowered rule's
  scope is a child of it.
- `SF-D8` (diagnostics): no new `DiagnosticCode`. Statement messages use
  `DiagnosticCategory::TopLevelFor` inside the existing top-level attempt, so
  observer event order is unchanged, and expression messages keep their
  existing categories. `UNSUPPORTED_TOP_LEVEL_FOR_BODY`,
  `UNSUPPORTED_TOP_LEVEL_FOR_HEAD`, and `UNTERMINATED_TOP_LEVEL_FOR` are
  deleted.
- `SF-D12` (no statement node): upstream keeps no statement node; `decl` maps
  a parsed `ForStatement` straight through `convertStatement` and keeps only
  the resulting rules. ddlint therefore adds no `N_FOR_STATEMENT` node kind.
  The statement tree stays a private, transient value of the statement parser.
  The program exposes only the lowered `SemanticRule`s, which carry the
  statement span and per-term spans, and the statement's tokens remain children
  of `N_DATALOG_PROGRAM`.
- `SF-D14` (no expression guard): an expression `for` has no guard. The
  `guard` field of `Expr::ForLoop` is removed; `for (x in xs if g) e` in an
  expression reports `FOR_GUARD_ERROR`. The top-level statement keeps its guard.
- `SF-D16` (no postfix on `for`): a postfix form applied to a `for` expression
  reports `FOR_POSTFIX_ERROR` at parse time, because a `for` has type `()` and
  upstream type inference rejects every such program. This narrows what ddlint
  accepts to what upstream accepts, so it is not an extension.

`SF-D9` records that no Verus proof is attached: the lowering lemmas are
recorded in `docs/ddlint-design.md` as a contract checked by tests and
unproved, and as a deferred Verus candidate if the lowering kernel is later
reshaped as an index arena suitable for the bridge planned in roadmap item
3.3.6.

`SF-D10` records this ADR: it is referenced from `docs/ddlint-design.md` and
indexed in `docs/contents.md`. `BG-D3` of ADR-0006 named `BinaryOp::Seq`, and
`BG-D11`'s propagation through `if` and `for` tails becomes moot; ADR-0006 is
amended accordingly.

### Architectural rationale

The statement tree is private because upstream keeps no statement in its syntax
tree either: the parser lowers during `decl` and the compiler never sees a
statement. Exposing a `N_FOR_STATEMENT` node would invent a public syntax
category upstream does not have, and roadmap items 2.6.14 and 2.9.1 may reshape
the `v in R(…)` binder form. The lowered rules carry the statement span and
per-term spans instead, so diagnostics and semantic analysis lose nothing.

`SemanticBodyTerm` is typed and spanned so semantic analysis never re-parses
source text and diagnostics point at the term that produced them. The
`Assignment` variant is ddlint's representation of upstream's `RHSCondition`;
erasing `Assignment(p, v)` to `Condition(p = v)` reproduces upstream's term
exactly. One statement scope per top-level statement is what prevents a
multi-rule statement from declaring the same binder once per rule and reporting
spurious `unused-variable` diagnostics.

The statement parser lives in the rules scanner because that scanner already
owns statement extents and knows whether a `for` sits inside a rule body. A
single owner for extents removes the quadratic longest-prefix search and the
duplicate line-start helper.

## Goals and non-goals

Goals: `REQ-SEQ`, `REQ-TERM`, `REQ-FOR-EXPR`, `REQ-RBFOR`, `REQ-FTL-HEADER`,
`REQ-FTL-STMT`, `REQ-FTL-LOWER`, and `REQ-DOC`.

Non-goals, each recorded in `docs/parser-conformance-register.md` and scheduled
in `docs/roadmap.md`:

- `SF-D11`: the remaining upstream operator-table differences (roadmap item
  2.6.16, register item 23) and `group_by` extraction from nested rule-clause
  expressions (roadmap item 2.6.17, register item 24).
- The bracket-form atom `R[e]` and named arguments `R(.f = e)` in statement
  headers (roadmap items 2.6.14 and 2.6.11).
- `x @ pat`, general `v in R(…)` expression binders, and bit-slice syntax
  (roadmap item 2.6.14).
- `var` expressions, `function(…)` closures, interpolation, and the type
  grammar (roadmap item 2.6.12).
- Function bodies (roadmap item 2.6.13).
- Struct-literal and struct-pattern syntax, and the struct-literal guard in
  `if` conditions (roadmap item 2.6.11).
- The lexical-scope model beyond what `SF-D3` and `SF-D7` require (roadmap
  item 3.3.5).

## Consequences

- `BinaryOp`, `RuleBodyTerm`, `Expr::ForLoop`, `SemanticRule`, and `UseOrigin`
  change shape. Every caller changes in the same milestone; ddlint is
  unreleased, so no migration guidance or compatibility shim is added.
- A relation named only in a rule-body `for` iterable is no longer a relation
  read, so `unused-relation` outcomes change deliberately, with a named
  regression test and a users' guide paragraph.
- The shipped example `examples/imperative_syntax.dl` is already written in
  upstream statement syntax and parses with lowered rules.
- The specification, register, roadmap, ADRs, and guides are updated in the
  same commits as the behaviour they describe.
- `make lint`'s macro-aware cognitive-complexity gate forces the statement
  dispatcher and lowering into small per-form functions.
- Rule-body and statement fixtures are rewritten once into upstream form, so
  no fixture passes through an intermediate ddlint-only spelling.

## Known risks and limitations

- A top-level statement's extent is the highest risk: the terminating `.` no
  longer delimits it. Line-start statement ends, column-0 recovery, and the
  extent and coverage invariants mitigate it.
- Lowering one statement into several rules can duplicate binder warnings. The
  statement scope and the statement-index-carrying rules prevent it.
- Term tails break many fixtures. They land last, after every fixture touched
  by earlier work is already in final form.
- Aggregation checks inside rule-body `for` bodies are retained explicitly;
  the existing multiple-aggregation tests stay green.
- Deeply nested statements are capped with a diagnostic rather than relying on
  the stack.
- Removal of `RuleBodyTerm::ForLoop` changes `unused-relation` outcomes; this
  is the upstream meaning and is called out in the users' guide.

## Alternatives considered

- **Keep `;` as an operator outside blocks.** Not upstream; the operator row
  is commented out and no caller depends on the extension.
- **Parse `if` and `for` tails as expressions and post-process.** A
  post-processing pass would have to re-associate already-built trees and
  cannot recover the `elhs` reading without re-parsing.
- **Expose an `N_FOR_STATEMENT` CST node.** Upstream keeps no statement node,
  and the form is still moving under roadmap item 2.6.14.
- **Keep relational rule-body `for` flattening.** It contradicts the
  expression meaning the same syntax must have, and upstream type inference
  rejects the expression it would become.

## Addendum 2027-01-01: roadmap renumbering for `SF-D11`

The [non-goals](#goals-and-non-goals) text keeps the roadmap numbers it was
accepted with. Roadmap item 2.6.9 (primary-key clauses and import aliases)
inserted items 2.6.16 through 2.6.20 ahead of the two `SF-D11` entries, so the
operator-table work is now roadmap item 2.6.21 and `group_by` extraction is
2.6.22. Register items 23 and 24, and the decision itself, are unchanged; only
the roadmap numbers moved.
