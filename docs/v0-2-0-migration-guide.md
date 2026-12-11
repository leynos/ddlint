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

```rust,no_run
let names: Option<Vec<String>> = relation.primary_key()?;
if let Some(names) = names {
    assert_eq!(names, vec!["row".to_owned()]);
}
```

After:

```rust,no_run
if let Some(key) = relation.primary_key()? {
    assert_eq!(key.binder().name(), "row");
}
```

Callers that need an owned name, such as a value stored in a struct, copy it
from the binder:

```rust,no_run
let key = relation.primary_key()?.expect("primary key clause");
let owned: String = key.binder().name().to_owned();
```

## Read binder and clause spans

Previously a caller had to search the source for the name. With a `PrimaryKey`
in hand, the binder and the clause itself carry source-absolute spans:

```rust,no_run
let binder = key.binder();
assert_eq!(src.get(binder.span()), Some(binder.name()));
assert!(src.get(key.span()).is_some_and(|text| text.starts_with("primary key (")));
```

## Capture the expression

Every accepted clause carries an expression after the binder group, as in
`primary key (row) (row.author, row.title)`. The scanner preserves it as CST
text, so no caller needs to re-scan for it.

```rust,no_run
let key = relation.primary_key()?.expect("clause");
assert_eq!(key.binder().name(), "row");
let expression = key.expression();
assert_eq!(expression.text(), "(row.author, row.title)");
assert_eq!(src.get(expression.span()), Some(expression.text()));
```

Parsing the expression is a separate, lazy step. `parse()` reports errors at
source-absolute spans and never hides the binder, so a caller can report a
malformed expression while still using the binder:

```rust,no_run
match expression.parse() {
    Ok(expr) => println!("{expr:?}"),
    Err(errors) => {
        for error in errors {
            eprintln!("{error:?} at {:?}", error.span());
        }
    }
}
```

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
