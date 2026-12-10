# Changelog

> **Imported OrthoConfig documentation.** The byte-preserved OrthoConfig guides
> under `docs/` link to `../CHANGELOG.md` when they mean OrthoConfig's
> changelog. This file is ddlint's changelog; OrthoConfig's is at
> [the immutable v0.12.0 changelog][ortho-config-changelog]. The `renderer`
> field named there is the v0.11 documentation-IR and `AgentCommand` metadata
> field.

## Unreleased

### Breaking changes

- Align `;` sequencing and rule-level `for` with upstream DDlog. `;` is a
  block-item separator only; a stray separator reports
  `SEMICOLON_OUTSIDE_BLOCK_ERROR` and is consumed. The `if` condition, both
  branches, and the `for` body are terms; an expression `for` takes no guard
  and rejects every postfix form. `BinaryOp::Seq`, `RuleBodyTerm::ForLoop`,
  `RuleForLoop`, `Rule::flattened_body_terms`, `SemanticRule::patterns`, the
  guard field on `Expr::ForLoop`, and `UseOrigin::ForIterable`/`ForGuard` are
  removed; `Expr::Group` covers only parentheses. Rule-body loops are
  expression clauses, and relational loops use the new top-level `for`
  statement. `test_util::for_loop` takes `(pattern, iterable, body)`. The
  [v0.2.0 migration guide](docs/v0-2-0-migration-guide.md) shows the
  before-and-after shapes.

- Change semantic rule accessors. `SemanticRule::body()` returns
  `&[SemanticBodyTerm]` instead of `&[Expr]`; match on
  `SemanticBodyTerm::Literal`, `Condition`, and `Assignment` to recover the
  former expression terms. `SemanticRuleSpec` and `SemanticRule::new` are no
  longer public, so downstream code reads rules through
  `Parsed::semantic_rules()` accessors instead of constructing them.
  `BLOCK_ITEM_MIN_BP` is no longer re-exported from the AST façade; block items
  parse at `parse_expr(0)`. The
  [v0.2.0 migration guide](docs/v0-2-0-migration-guide.md#semantic-rule-accessors)
  shows the before-and-after shapes.

- Change `Relation::primary_key()` to return
  `Result<Option<PrimaryKey>, RelationParseErrors>` instead of
  `Result<Option<Vec<String>>, RelationParseErrors>`. `PrimaryKey` exposes
  `binders()`, `binder_names()`, `span()`, and `expression()`;
  `PrimaryKeyBinder` adds `name()` and a source-absolute span, and
  `PrimaryKeyExpression` adds `text()`, `span()`, and a lazy `parse()` that
  reports source-absolute error spans. Replace comparisons against
  `Vec<String>` with `binder_names()`.
- Correct two primary-key scanner boundaries. A `;` now terminates the key
  clause instead of being absorbed into its expression, and a following
  declaration on the same line is scanned again. Binder lists that are not a
  comma-separated list of identifiers, such as `(x.y)` or `(x,)`, now report
  D-REL-007 instead of being accepted by the scanner.

  The [v0.2.0 migration guide](docs/v0-2-0-migration-guide.md) shows the
  before-and-after call shapes.
- Reject legacy DDlog tokens that previously had inconsistent parser treatment:
  `typedef`, `bigint`, `bit`, `double`, `float`, `signed`, bare `#`, and `<=>`.
  Use `type`, sized integer types such as `u32`/`i64`, `f32`/`f64`, and
  `#[...]` attributes instead.

  Sources containing these forms now receive parser errors, and `Runner::run`
  returns no lint diagnostics until the syntax is migrated.

  For example, `typedef Foo = u32;` is rejected with:

  ```text
  `typedef` is a legacy DDlog keyword; use `type` instead
  ```

### Changed

- Braces in expression-prefix position now parse as block expressions.
  `{ a; b }` is a block with `a` as a statement and `b` as its value; a trailing
  `;` discards the value, and `{}` is the empty block. A struct literal such as
  `C { f: 1 }` is unaffected. Brace groups, brace map literals, and the
  colon-terminating map-key mode are removed.
- A block item that is followed by a comma or by another item without `;`
  reports `expected ';' or '}' after a block item`; an empty item reports
  `empty statement in block: remove the extra ';'`; an unterminated block
  reports `expected '}' to close block`.
- Map literals use brackets: `[k -> v]`. An empty vector literal `[]` is
  rejected, and a literal that mixes vector elements and map entries is
  rejected.

### Added

- `Expr::Block(BlockExpr)` for brace-delimited expressions. `BlockExpr` exposes
  `statements`, `value`, `items()`, `into_items()`, and `ends_with_semicolon()`.

[ortho-config-changelog]:
  https://github.com/leynos/ortho-config/blob/00d273c3bf3fa0b8009195c67be354df907c4a41/CHANGELOG.md
