# User guide

`ddlint` provides a parser, semantic model, and linting primitives for
Differential Datalog (`DDlog`) sources. This guide documents the current
user-facing behaviour.

## What is available now

- `parse` converts source text into a lossless CST-backed parse result and
  returns parser diagnostics.
- The linter runner executes registered CST rules and produces
  `LintDiagnostic` values.
- The built-in command-line entrypoint currently only prints a placeholder
  message and exits with a non-zero status. When the message cannot be written
  to standard output, the command reports the failure on standard error and
  still exits non-zero.

### Const-capable APIs

The following public methods can be called in a `const` item or other
compile-time context:

- `RuleConfigValue::as_bool`
- `UseOrigin::is_relation_read`
- `SymbolOrigin::is_warning_eligible_rule_binding`
- `StringLiteral::is_interpolated`

The compile fixture `tests/ui/const_api_pass.rs` guards these qualifications
against regression.

### Unreleased behaviour changes

These library changes are not yet in a release. Some remove or change public
items, so code that names them must change, and results observed through the
previous release can also change:

- Public methods listed under [Const-capable APIs](#const-capable-apis) can now
  be evaluated in `const` items. Existing calls are unaffected.
- The `unused-variable` rule treats grouping parentheses and unary operators as
  transparent when it resolves uses. A binding used only under a wrapper is now
  counted as used, so a source that previously reported such a binding no
  longer does. See [Unused-variable rule](#unused-variable-rule).
- `Function::return_type` now returns the declared return type for parameter
  lists containing nested parenthesized types. It previously stopped at the
  first closing parenthesis and could return a truncated type. See
  [Function signatures](#function-signatures).
- A rule-body `for` is now an expression clause, so it declares nothing for
  later clauses and a relation named only in its iterable is not a relation
  read. Programs that relied on the old relational flattening change their
  `unused-relation` and `unused-variable` results. See
  [Rule-body `for` loops](#rule-body-for-loops).
- An `if` condition, both `if` branches, and a `for` body are now single terms,
  so `if (c) { a } else { b } ++ x` applies `++` to the whole `if`. An
  expression `for` no longer accepts an `if` guard, and a postfix form applied
  to a `for` is rejected. Parenthesize a non-term condition and brace a
  non-term branch or body. See
  [Control-flow expressions](#control-flow-expressions).

This list covers library behaviour only and is not a complete inventory of
unreleased changes. The block and bracket literal rules in
[Block expressions and collection literals](#block-expressions-and-collection-literals)
describe the syntax this guide documents, including that `{k: v}` is a block
ascription rather than a map literal.

Braces in expression-prefix position now parse as `Expr::Block`, which adds an
`Expr` variant and so affects code that matches `Expr` exhaustively. `Expr` has
no `#[non_exhaustive]` attribute, so such a match must gain a `Block` arm to
compile. `BinaryOp::Seq` is removed, so `Expr::Group` now carries only
parenthesized groups; `Expr::MapLit` still carries bracket maps. The rule-body
`for` API is also removed: `RuleBodyTerm::ForLoop`, `RuleForLoop`,
`Rule::flattened_body_terms`, `SemanticRule::patterns`, the guard field on
`Expr::ForLoop`, `lower_top_level_for`, and `UseOrigin::ForIterable` and
`UseOrigin::ForGuard` no longer exist. Rule-body loops are expressions, and
top-level `for` statements provide the relational form. The
[v0.2.0 migration guide](./v0-2-0-migration-guide.md#sequencing-and-control-flow-grammar)
shows the before-and-after call shapes.

## Planned CLI configuration

The CLI remains a placeholder. Roadmap item 5.1.5 defines the configuration
contract for the planned lint command; it becomes active when the command
surface is implemented.

The planned file is `ddlint.toml`, with TOML as the only enabled format. Lint
settings live under `[cmds.lint]`, the configuration namespace for the default
`ddlint <FILES...>` invocation:

<!-- tested-example: users-guide-config-lint -->
```toml
[cmds.lint]
format = "json"
ignore_patterns = [".git/", "target/", "generated/"]

[cmds.lint.rules]
"unused-relation" = "warn"
"unused-variable" = "error"
```

The default format is `rich`; the accepted formats are `rich`, `json`, and
`compact`. The default ignore patterns are `.git/`, `build/`, and `target/`.
Rule severities are `allow`, `hint`, `warn`, and `error`, and only the
`unused-relation` and `unused-variable` rules accept overrides. `format`,
ignore patterns, and rule severities can be supplied by the file and matching
`DDLINT_*` environment variables; `--format` is the explicit command-line
override. The precedence order is:

<!-- tested-example: users-guide-config-precedence -->
```text
defaults < files < environment < command line
```

An explicit command-line value wins even when it equals the configured default;
omit the option to let a file or environment value take effect.

Nested environment names use double underscores between configuration keys. For
example, `DDLINT_CMDS__LINT__FORMAT=json` sets the lint format, while
`DDLINT_CONFIG_PATH=/path/to/ddlint.toml` selects one required configuration
file. Sibling variables under one parent merge, so the format and rule
variables can be supplied together. Setting a parent path both as a scalar and
as a nested object is an error. An unset or empty `DDLINT_CONFIG_PATH` selects
nothing; automatic discovery remains in effect only when no `--config` or `-c`
selector is supplied.

The ignore-pattern setting is a list in TOML. Its environment value must be a
JSON array of strings, for example
`DDLINT_CMDS__LINT__IGNORE_PATTERNS='["target/", "build/"]'`.

Automatic discovery checks the user and system directories from the XDG Base
Directory Specification (XDG) and the platform's native configuration
directories for `ddlint/ddlint.toml` and `.ddlint.toml`, then the home
configuration locations, including `~/.ddlint.toml`, and finally `ddlint.toml`
in the current working directory. Project discovery does not check
`.ddlint.toml`, and discovery does not search parent directories. The
`DDLINT_CONFIG_PATH` variable, `--config <PATH>`, or `-c <PATH>` selects one
required file and suppresses automatic discovery. An absent automatic file
leaves defaults in place; a missing selected file is an error.

### Extend a configuration file

A configuration file may name one parent file with a top-level `extends` key:

<!-- tested-example: users-guide-config-extends -->
```toml
# ddlint.toml
extends = "shared/base.toml"

[cmds.lint]
ignore_patterns = ["generated/"]
```

Relative paths resolve from the file that declares them. The parent is merged
beneath the child, so the child overrides only the keys it restates. A
`[cmds.lint.rules]` entry that only the parent declares survives, while a child
`ignore_patterns` array replaces the parent array instead of extending it. A
single chain may name at most 64 files; a longer chain is an error. On Windows,
a drive-relative parent such as `C:base.toml` is rejected; name the parent
relative to the declaring file or as an absolute path. A missing parent is an
error that names the parent's absolute path and the file that referenced it.

`--no-ignore` and file operands remain command-line-only. Unknown configuration
fields and unknown rule names are rejected. The `rules` and `explain` commands
have no settings and do not load configuration. Named profiles are not offered.
These are planned interfaces, not current binary behaviour.

## Parse a program

`parse` performs tokenization, CST construction, top-level `for` rule
extraction, and parser-level validation before returning `Parsed`.

<!-- tested-example: users-guide-parse-relation -->
```rust
use ddlint::parse;

let source = "input relation R(x: u32);";
let parsed = parse(source);

assert!(parsed.errors().is_empty());
assert_eq!(parsed.root().relations().len(), 1);
```

`Parsed` also exposes parse-time semantic rules and the recovered parse-tree
root so downstream stages can work with structured syntax data.

### Function signatures

`Function::return_type` returns the declared return type, and
`Function::parameters` returns the declared parameter names and types. Both
handle parameter lists that contain nested parenthesized types: the scan tracks
parenthesis depth, so the closing parenthesis of a nested type does not end the
parameter list early.

<!-- tested-example: users-guide-parse-function -->
```rust
use ddlint::parse;

let source = "function f(pair: ((u32,bool),string)): u32 { }";
let parsed = parse(source);
let function = parsed.root().functions().into_iter().next().expect("one function");

assert_eq!(function.return_type().as_deref(), Some("u32"));
assert_eq!(function.parameters().len(), 1);
```

## Block expressions and collection literals

Outside a struct literal such as `Name { field: 1 }`, braces form a block
expression; they are not a collection literal and not a parenthesized group.
Items are separated by `;`. The last item is the block's value unless it is
followed by `;`, and `{}` is the empty block.

<!-- tested-example: users-guide-block-expression -->
```rust
use ddlint::parser::expression::parse_expression;

let block = parse_expression("{ a; b }").expect("block parses");
assert!(block.to_sexpr().starts_with("(block"));
```

`;` has no other meaning. Upstream `DDlog` has no sequencing operator, so a
separator outside a block item is rejected rather than folded into the
surrounding expression. Exactly one diagnostic is reported at the separator,
and the item after it is consumed for recovery, so `(a; b)` and
`R(x) :- A(x); B(x).` each report
`` `;` separates items only inside a block; wrap the sequence in `{ … }` ``
once instead of also reporting an unclosed delimiter. Write the sequence as a
block instead: `{ a; b }`.

### Inspecting a block

`parse` keeps a block as `Expr::Block` wrapping a `BlockExpr`. The `statements`
and `value` fields are public, and three helpers apply the block rules:

- `BlockExpr::items()` and `BlockExpr::into_items()` yield the statements
  followed by the value. This is the only traversal order consumers should use.
- `BlockExpr::from_items(items, ends_with_semicolon)` applies the
  trailing-separator rule. It returns `None` for the one unrepresentable input,
  an empty item list with a trailing `;`.
- `BlockExpr::ends_with_semicolon()` reports whether a non-empty block ends
  with `;`, and therefore whether its value is unit.

<!-- tested-example: users-guide-block-value -->
```rust
use ddlint::parser::ast::Expr;
use ddlint::parser::expression::parse_expression;

let parsed = parse_expression("{ x; y + 1 }").expect("block parses");
let Expr::Block(block) = parsed else {
    panic!("braces must yield a block");
};
assert_eq!(block.statements.len(), 1, "`x;` is a statement");
assert!(block.value.is_some(), "the final item is the block value");
```

Map and vector literals use brackets and must be non-empty:

- `[a, b]` is a vector literal; `[]` is rejected with
  `empty vector literals are not DDlog syntax; use vec_empty() instead`.
- `[k -> v]` is a map literal; `->` separates an entry's key from its value.
- A literal that mixes vector elements and map entries is rejected with
  `cannot mix vector elements and map entries in one literal`.
- A map entry cut short by end of input, as in `[a -> 1, b`, reports
  `expected '->' in map entry`; the literal is an unfinished map, not a mixed
  one.
- `{k: v}` is not a map literal; it is a block whose single item is the
  ascription `k : v`. Adding a second comma-separated entry, as in
  `{a: 1, b: 2}`, reports `expected ';' or '}' after a block item`.

A rule body is not a function body, so `return` is rejected anywhere inside
one, including within a block: `y = { return x; x }` reports
`return is not valid in a rule body; use a function or closure body`. `return`
remains valid in a function body and in a closure body, including a closure
nested in a rule body.

## Run lint rules

The linter flow is:

1. Register rules in `CstRuleStore`.
2. Build a `Runner` with the source, parsed result, and rule config.
3. Call `run` to obtain diagnostics.

<!-- tested-example: users-guide-linter-runner -->
```rust
use ddlint::{linter::{CstRuleStore, RuleConfig, Runner}, parse};

let source = "input relation R(x: u32);";
let parsed = parse(source);
let store = CstRuleStore::new();
let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
let diagnostics = runner.run();

assert!(diagnostics.is_empty());
```

When parsing produces errors, `Runner::run` returns no lint diagnostics and
does not run rules against the recovered parse tree. Inspect and report the
parser errors separately.

### Unused-variable rule

The `unused-variable` rule treats wrapper expressions as transparent when it
resolves uses. A binding used only inside parentheses or under a unary operator
still counts as used, so neither rule below reports `head_x`:

<!-- tested-example: users-guide-unused-variable -->
```ddlog
Output(head_x) :- Source((head_x)).
Output(head_x) :- Source(-head_x).
```

Only a binding with no resolved use is reported.

### Rule-body `for` loops

A `for` in a rule body is an ordinary expression clause over a collection, not
a relational join. It declares nothing for the clauses that follow it: the
pattern's names are visible only inside the loop body.

<!-- tested-example: users-guide-rule-body-for -->
```ddlog
Output(x) :- Source(x), for (y in Items(x)) { Inner(y) }.
```

Consequences for the shipped rules:

- A relation named only in the loop's iterable is an expression, not a relation
  read, so `unused-relation` reports it when nothing else reads it.
- The loop's binder is reported by `unused-variable` when the body does not use
  it, exactly like any other binding.
- `for (x in xs) y = f(x)` reports
  `` the left-hand side of `=` must be a pattern; wrap a loop body in `{ … }` ``,
  because `=` splits the literal at the loop rather than inside its body.

### Control-flow expressions

The `if` condition, both `if` branches, and the `for` body are single terms: a
primary expression without unary operators, calls, field access, or infix
operators. A trailing operator therefore applies to the whole control-flow
expression.

<!-- tested-example: users-guide-control-flow-expressions -->
```ddlog
if (c) { a } else { b } ++ x      // (if (c) { a } else { b }) ++ x
if c { a }                        // a bare term condition is legal
if (x > 1) { a }                  // a non-term condition needs parentheses
if (c) { f(x) } else { g(x) }     // a call needs a braced branch
```

An expression `for` takes no `if` guard and takes no postfix form:

<!-- tested-example: users-guide-expression-for -->
```ddlog
for (x in xs) { f(x) }            // the body is a term
for (x in xs if g) { f(x) }       // error: test the condition inside the body
for (x in xs) f(x)                // error: brace the body
```

The top-level statement form still takes a guard in its header; see
[Top-level `for` statements](#top-level-for-statements).

### Top-level `for` statements

A top-level `for` is parsed as a statement and lowered into rules during
parsing, following upstream's `convertStatement`. Its header is a relation atom
with an optional `v in` binder and an optional `if` guard, and its body is one
statement: `for`, `skip`, `if`, `match`, an assignment, an insert, or a block.
No terminating `.` is written.

The example uses `test_util`, which is compiled only under `cfg(test)` or with
the `test-support` feature, so its dependency needs
`ddlint = { path = "../ddlint", features = ["test-support"] }`.

<!-- tested-example: users-guide-top-level-for-lowering -->
```rust
use ddlint::{parse, test_util::render_semantic_rule};

let parsed = parse("for (r in A(a) if a > 0) if (ok(r)) B(a) else C(a)");
assert!(parsed.errors().is_empty());
let rules: Vec<String> = parsed
    .semantic_rules()
    .iter()
    .map(render_semantic_rule)
    .collect();
assert_eq!(
    rules,
    [
        "(call B a) :- r in (call A a), (> a 0), (call ok r)",
        "(call C a) :- r in (call A a), (> a 0), not ((call ok r))",
    ]
);
```

Lowering rules:

- Each insert statement becomes one rule; a block, `if`, or `match` can
  therefore produce several rules from one statement.
- A `match` statement lowers each arm to a boolean `match` filter, so an arm's
  pattern variables are not visible in that arm's rules.
- `SemanticRule::statement_index()` and `source_span()` identify the statement
  that produced a rule, and each body term carries its own span.
- The statement tree itself is private: upstream keeps no statement node, and
  the CST leaves the statement's tokens under the program node.

## Rule authorship (high level)

- Implement `Rule` for metadata (`name`, `group`, `docs`) and `CstRule` for CST
  targeting.
- Register one rule per implementation with `CstRuleStore`.
- Rule execution is deterministic regardless of parallel scheduling.

## Logging and diagnostics output

Legacy parser warnings use the `log` API. Initialize a logger in the host
binary and use `RUST_LOG` to control verbosity (for example `RUST_LOG=warn`).
For structured parser-attempt and diagnostic events, pass a `ParseObserver` to
`parse_with_observer`; this is opt-in and does not require a telemetry runtime.
Applications can implement and pass their own `ParseObserver` without enabling
`observability`; that feature is needed only for the supplied
`TelemetryObserver` adapter. The optional `observability` Cargo feature
supplies a `tracing` and `metrics` adapter. See the
[parser observability guide](parser-observability.md) for export and alerting
guidance. The library never initializes host subscribers or recorders.

To enable and initialize the supplied adapter, see the
[observability adapter guide](users-guide-observability.md).

## Legacy DDlog tokens

### Unreleased migration

Sources using the rejected legacy syntax below now produce parser errors and no
lint diagnostics from `Runner::run`. Migrate the syntax before relying on lint
results.

The parser keeps legacy token kinds in the lexer so diagnostics can point to
the exact source span, but unsupported legacy syntax is rejected during parsing.

- Use `type Foo = ...` instead of `typedef Foo = ...`.
- Use sized integer types such as `i64`, `u64`, and `u32` instead of `bigint`
  or `bit<N>`.
- Use `f64` instead of `double`.
- Use `f32` instead of `float`.
- Use signed sized integer types such as `i32` instead of `signed<N>`.
- Remove `<=>`; it was reserved upstream but has no DDlog semantics in
  `ddlint`.
- Use `#[...]` for attributes. A bare `#` is rejected.

`as` remains valid in supported grammar positions, including import aliases
such as `import foo::bar as baz`. An import alias matches upstream `modname`:
every segment may use either case, and the alias may itself be scoped, as in
`import tinyset as TS` or `import foo as a::b`. A trailing `::`, a bare `as`,
and a keyword alias report one error and expose no import. The declaration on
the next line survives.

## Relation declarations

Relation declarations may combine an optional role, optional kind, optional
reference marker, and one body form:

<!-- tested-example: users-guide-relation-shapes -->
```ddlog
R(id: u32)
input relation User(id: u32) primary key (id) id
output stream Events[Event]
multiset & Bag(item: Item)
```

The accepted shape is:

<!-- tested-example: users-guide-relation-grammar -->
```text
RelationDecl ::= Role? Kind? '&'? UcName Body PrimaryKey?
```

`Role` may be `input` or `output`. When no role is present, the relation is
internal. `internal` is not a keyword.

`Kind` may be `relation`, `stream`, or `multiset`. When no kind is present,
`relation` is assumed.

`Body` is either a record field list, such as `(id: u32, name: string)`, or a
bracketed element type, such as `[Event]`.

Primary-key clauses are accepted only on `input` relations with record bodies.
The parser preserves spec-form clauses such as:

<!-- tested-example: users-guide-primary-key -->
```ddlog
input relation Book(row: BookRow) primary key (row) (row.author, row.title)
```

A clause follows upstream `key_expr`: exactly one lowercase binder and a
required expression. The typed AST exposes it through `primary_key()`.
`binder()` returns the single binder, the binder and the whole clause carry
spans, and `expression()` returns the required expression text. Parsing the
expression is lazy: `PrimaryKeyExpression::parse()` reports errors at
source-absolute spans, and a failed parse never hides the binder.

A capitalized binder, an empty or otherwise malformed group, more than one
binder, and a missing expression all report `D-REL-007` and expose no relation.
The diagnostic anchors at the binder for a wrong-case single identifier, at the
group's `(` for another malformed group, and at the group's `)` when the
expression is missing. The rejected clause is skipped as a whole, so it
produces exactly one error and cannot leak tokens into the rule scanner as a
phantom rule or declaration.

The expression normally follows the group on the same line, but it may begin on
a later line when the next token can start an expression. A `;` at depth zero
ends a primary-key clause instead of being absorbed into it, so a following
declaration on the same line is still scanned, whether or not that declaration
declares a primary key of its own; a semicolon inside nested delimiters stays
part of the expression.

Relation spans are unaffected by a key clause. A keyed relation node owns the
same trailing trivia as its keyless twin, so the two relation spans differ only
by the length of the removed clause, and slicing the source with
`Relation::span()` returns the same trailing text in both cases.

The [v0.2.0 migration guide](./v0-2-0-migration-guide.md) shows the
before-and-after call shapes for code that used the retired `Vec<String>`
binder list.

## Relation diagnostics

The parser emits deterministic diagnostics for invalid relation forms:

<!-- markdownlint-disable MD013 --><!-- Diagnostic table messages stay intact
for reviewability. -->

Codes beginning with `D-REL` identify relation diagnostics.

Table 1. Relation diagnostics.

| Code        | Cause                                        | Message                                                                                            |
| ----------- | -------------------------------------------- | -------------------------------------------------------------------------------------------------- |
| `D-REL-001` | Kind keyword before role keyword             | `D-REL-001: relation role keyword (input/output) must precede the kind keyword`                    |
| `D-REL-002` | More than one role keyword                   | `D-REL-002: at most one role keyword (input, output) is permitted`                                 |
| `D-REL-003` | More than one kind keyword                   | `D-REL-003: at most one kind keyword (relation, stream, multiset) is permitted`                    |
| `D-REL-004` | Bracket body with a primary-key clause       | `D-REL-004: bracket-form relations cannot declare a primary key clause`                            |
| `D-REL-005` | Empty bracket body                           | `D-REL-005: bracket-form relations require a single element type between '[' and ']'`              |
| `D-REL-006` | Primary-key clause on a non-`input` relation | `D-REL-006: primary key clauses are only valid on input relations`                                 |
| `D-REL-007` | Stray or malformed `primary key` clause      | `D-REL-007: unexpected or malformed primary key clause`                                            |
| `D-REL-008` | Bracket-wrapped primary-key clause           | `D-REL-008: bracket-wrapped primary key clauses are not supported; remove the surrounding '['/']'` |

<!-- markdownlint-enable MD013 -->

### Build standard

Use `make` or `make build` for a debug build and `make release` for a release
build. Each Make build entrypoint invokes Cargo, which decides whether work is
already up to date. `build`, `test`, `typecheck` and `test-clippy-policy`
preflight the selected Rust toolchain and required Linux linker. `lint` checks
tools after `interrogate`. Formatting via `check-fmt` does not require linker
preflight. If setup is missing, run `make install-build-tools` to install the
pinned `mold` 2.41.0 release for supported Linux x86-64 and 64-bit ARM hosts.
The installer does not support other Linux architectures. macOS and Windows
keep their platform linker.

Development and test builds use the parallel `rustc` frontend (`-Zthreads=8`)
and, on Linux, the `mold` linker. Make appends these standard flags after
inherited `RUSTFLAGS`; any caller-supplied flags remain the caller's
responsibility. Release and coverage builds assign flags explicitly and do not
add these development defaults. Direct Cargo commands use the configuration in
`.cargo/config.toml` unless an assigned `RUSTFLAGS` replaces it. Maintainers
can find the full command and prerequisite contract in the
[developer's guide](developers-guide.md#the-build-standard).
