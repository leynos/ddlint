# Migration guide: v0.1.0 to v0.2.0

Version 0.2.0 replaces the string binder list returned by
`Relation::primary_key()` with a typed primary-key clause. This guide moves
callers from the old `Vec<String>` shape to the new accessors.

The crate manifests still report `0.1.0` until the release is cut; the changes
described here are the breaking changes recorded under `Unreleased` in the
[changelog](../CHANGELOG.md).

## Who should read this

Read this guide before upgrading code that calls `Relation::primary_key()`, or
that slices the source text following a `primary key (...)` clause. The
primary-key change described here needs no action from code that only uses the
linter or the command line, but 0.2.0 carries other breaking changes that do
apply to those users. In particular, the legacy `DDlog` tokens that 0.2.0
rejects — `typedef`, `bigint`, `bit`, `double`, `float`, `signed`, bare `#`, and
`<=>` — must be migrated before `Runner::run` returns lint diagnostics again.
Read the [changelog](../CHANGELOG.md) for the full list before upgrading.

## What changed

- `Relation::primary_key()` returns
  `Result<Option<PrimaryKey>, RelationParseErrors>` rather than
  `Result<Option<Vec<String>>, RelationParseErrors>`.
- `PrimaryKey` exposes `binder()`, `span()`, and a non-optional `expression()`.
- `PrimaryKeyBinder` exposes `name()` and a source-absolute `span()`.
- `PrimaryKeyExpression` exposes `text()`, `span()`, and a lazy `parse()`.
- A clause now requires exactly one lowercase binder and an expression, matching
  upstream `key_expr`.

`PrimaryKey` owns the binder, the expression text, and every span. It does not
borrow the relation node, so it may outlive the parsed tree. The name returned
by `binder()` borrows from the `PrimaryKey`, not from the relation node; copy
it when the `PrimaryKey` itself is dropped.

## Replace the binder list

A clause now has one binder instead of a binder list. Comparisons against owned
vectors become a comparison against the borrowed binder name.

Before:

<!-- tested-example: migration-example-00 -->
```rust,compile_fail
use ddlint::parse;

let parsed = parse("input relation User(id: u32) primary key (id) id");
let relation = parsed.root().relations().into_iter().next().expect("relation");
let names: Option<Vec<String>> = relation.primary_key().expect("primary key should parse");
if let Some(names) = names {
    assert_eq!(names, vec!["id".to_owned()]);
}
```

After:

<!-- tested-example: migration-example-01 -->
```rust
use ddlint::parse;

let parsed = parse("input relation User(id: u32) primary key (id) id");
let relation = parsed.root().relations().into_iter().next().expect("relation");
if let Some(key) = relation.primary_key().expect("primary key should parse") {
    assert_eq!(key.binder().name(), "id");
}
```

Callers that need an owned name, such as a value stored in a struct, copy it
from the binder:

<!-- tested-example: migration-example-02 -->
```rust
use ddlint::parse;

let parsed = parse("input relation User(id: u32) primary key (id) id");
let relation = parsed.root().relations().into_iter().next().expect("relation");
let key = relation
    .primary_key()
    .expect("primary key should parse")
    .expect("primary key clause");
let owned: String = key.binder().name().to_owned();
assert_eq!(owned, "id");
```

## Read binder and clause spans

Previously a caller had to search the source for the name. With a `PrimaryKey`
in hand, the binder and the clause itself carry source-absolute spans:

<!-- tested-example: migration-example-03 -->
```rust
use ddlint::parse;

let src = "input relation User(id: u32) primary key (id) id";
let parsed = parse(src);
let relation = parsed.root().relations().into_iter().next().expect("relation");
let key = relation
    .primary_key()
    .expect("primary key should parse")
    .expect("primary key clause");
let binder = key.binder();
assert_eq!(src.get(binder.span()), Some(binder.name()));
assert!(src.get(key.span()).is_some_and(|text: &str| text.starts_with("primary key (")));
```

## Capture the expression

Every accepted clause carries an expression after the binder group, as in
`primary key (row) (row.author, row.title)`. The scanner preserves it as CST
text, so no caller needs to re-scan for it.

<!-- tested-example: migration-example-04 -->
```rust
use ddlint::parse;

let src = "input relation Book(row: BookRow) primary key (row) (row.author, row.title)";
let parsed = parse(src);
let relation = parsed.root().relations().into_iter().next().expect("relation");
let key = relation
    .primary_key()
    .expect("primary key should parse")
    .expect("clause");
assert_eq!(key.binder().name(), "row");
let expression = key.expression();
assert_eq!(expression.text(), "(row.author, row.title)");
assert_eq!(src.get(expression.span()), Some(expression.text()));
```

Parsing the expression is a separate, lazy step. `parse()` reports errors at
source-absolute spans and never hides the binder, so a caller can report a
malformed expression while still using the binder:

<!-- tested-example: migration-example-05 -->
```rust
use ddlint::parse;

let src = "input relation Book(row: BookRow) primary key (row) (row.author, row.title)";
let parsed = parse(src);
let relation = parsed.root().relations().into_iter().next().expect("relation");
let key = relation
    .primary_key()
    .expect("primary key should parse")
    .expect("clause");
let expression = key.expression();
match expression.parse() {
    Ok(expr) => println!("{expr:?}"),
    Err(errors) => {
        for error in errors {
            eprintln!("{error:?} at {:?}", error.span());
        }
    }
}
```

## Sequencing and control-flow grammar

The semicolon is no longer an expression operator. It separates items only
inside a block.

<!-- tested-example: migration-expression-block -->
```ddlog
{ a; b; c }                       // a block sequences its items
```

A semicolon outside braces reports `SEMICOLON_OUTSIDE_BLOCK_ERROR` once per
separator and is consumed for recovery. `BinaryOp::Seq` is removed, so matches
on `BinaryOp` lose that variant, and `Expr::Group` now carries only
parenthesized groups.

An expression `for` takes no guard, and both control-flow forms take a single
term as their body:

<!-- tested-example: migration-expression-guard -->
```ddlog
for (x in xs if x > 0) { f(x) }   // error: an expression `for` takes no `if` guard; test the condition in the body
for (x in xs) { if (x > 0) { f(x) } else { 0 } }
for (x in xs) f(x)                // error: a `for` body is a single term
for (x in xs) { f(x) }
```

The `if` condition, both `if` branches, and the `for` body are terms. A
trailing operator therefore applies to the whole expression:
`if (c) { a } else { b } ++ x` is `(if (c) { a } else { b }) ++ x`.
Parenthesize a non-term condition and brace a non-term branch or body.

A relational loop is now a top-level `for` statement, which lowers by
`convertStatement`:

<!-- tested-example: migration-sequencing-relational-loop -->
```ddlog
Output(x) :- Source(x), for (y in Items(x)) Inner(y).   // error: brace the loop body
for (Source(x)) for (y in Items(x)) for (Inner(y)) Output(x)
```

The rewritten statement keeps the same relations and arity. The rule-body `for`
becomes a top-level `for` header, its binder `y` becomes that header's `in`
binder over the same `Items(x)` iterable, the loop body `Inner(y)` becomes the
next header atom, and the insert `Output(x)` stays the innermost statement.
Lowering yields `Output(x) :- Source(x), y in Items(x), Inner(y)`.

`RuleBodyTerm::ForLoop`, `RuleForLoop`, `Rule::flattened_body_terms`,
`SemanticRule::patterns`, the guard field on `Expr::ForLoop`,
`UseOrigin::ForIterable`, and `UseOrigin::ForGuard` are removed. A rule-body
`for` is an ordinary expression clause: inspect it through `Rule::body_terms()`
and its `RuleBodyTerm::Expression` variant. Its bindings record
`UseOrigin::Variable` uses, and its iterable is walked as variable uses rather
than a relation read. `lower_top_level_for` and its replacement,
`lower_top_level_statements`, are crate-internal (`pub(crate)`), so downstream
crates need no change there. `test_util::for_loop` takes
`(pattern, iterable, body)` without a guard.

## Semantic rule accessors

`SemanticRule::body()` returns structured body terms rather than bare
expressions. Match on `SemanticBodyTerm` to recover the parts of the old view.

Before:

<!-- tested-example: migration-semantic-rule-body -->
```rust,compile_fail
use ddlint::parser::ast::{Expr, SemanticRule};

fn body_expressions(rule: &SemanticRule) -> &[Expr] {
    rule.body()
}
```

After:

<!-- tested-example: migration-semantic-rule-body-after -->
```rust
use ddlint::parse;
use ddlint::parser::ast::{Expr, SemanticBodyTerm};

let parsed = parse("for (A(a)) B(a)");
let rule = parsed.semantic_rules().first().expect("one lowered rule");
let first_atom: Option<&Expr> = rule.body().iter().find_map(|term| match term {
    SemanticBodyTerm::Literal(literal) => Some(literal.atom()),
    SemanticBodyTerm::Condition { expr, .. } => Some(expr),
    SemanticBodyTerm::Assignment { .. } => None,
});
assert_eq!(first_atom.map(Expr::to_sexpr), Some("(call A a)".to_owned()));
```

`SemanticLiteral` exposes `binder()`, `atom()`, and `span()`;
`SemanticBodyTerm::span()` returns a term's source span, and
`test_util::render_semantic_term` prints one term in the s-expression style.
The renderer is available only with the `test-support` feature.

`SemanticRuleSpec` and `SemanticRule::new` are no longer public. Downstream
code must not construct `SemanticRule` values directly; read the accessors on
the rules returned by `Parsed::semantic_rules()`. Calls to
`SemanticRule::new(...)` and imports of `SemanticRuleSpec` stop compiling.

## Scanner behaviour changes

Four observable changes accompany the API:

- A primary-key clause requires exactly one lowercase binder and an
  expression. `(Foo)`, `(a, b)`, `(x,)`, `(x.y)`, `(type)`, and `(x)` all report
  `D-REL-007` and expose no relation. Each rejected clause produces exactly
  one error; its tokens are skipped, so they cannot reappear as a phantom rule
  or declaration.
- An expression may begin on a later line when the next token can start an
  expression. A `;` at depth zero terminates the clause instead of being
  absorbed into the expression, so a declaration that follows on the same line
  is still scanned, whether or not that declaration declares a primary key of
  its own. A semicolon inside nested delimiters is not a statement boundary and
  stays part of the expression.
- A keyed relation node owns the same trailing trivia as its keyless twin, so
  the two relation spans differ only by the length of the removed clause.
  Slicing the source with `Relation::span()` therefore returns the same
  trailing text for both forms. Code that measured a relation span from the end
  of the key expression must use the relation span instead.
- Import aliases now match upstream `modname`: every segment may use either
  case and the alias may be scoped. `Import::alias()` returns the whole path. A
  trailing `::`, a bare `as`, and a keyword alias report one error and expose
  no import.

Recovery from unbalanced delimiters has not changed. A clause such as
`primary key (x) (` reports `D-REL-007`, and recovery skips the line. No
relation is recorded for that source, so `primary_key()` has no clause to
return. That behaviour predates 0.2.0.

No diagnostic code or message changed; only the inputs that reach `D-REL-007`
did. See the [users' guide](./users-guide.md#relation-diagnostics) for the full
table.

## What has not changed

- `RelationRole`, `RelationKind`, `RelationBody`, and the keyword-presence
  accessors keep their signatures and behaviour.
- No CST node is added. The expression remains the non-trivia hull of the
  existing `N_RELATION_DECL` tokens after the binder list.
- The syntax layer still does not decide whether a binder names a row or a
  column; that remains semantic-layer work.
