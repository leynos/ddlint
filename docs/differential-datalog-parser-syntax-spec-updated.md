# Differential Datalog parser and syntax specification (updated)

**Audience:** Implementing engineers porting or extending the frontend;
linter/IDE authors.

**Scope:** A precise, self‑contained reference for the concrete syntax, lexical
rules, operator table, and early semantic transformations (aka “desugarings”).
This document resolves prior ambiguities and defines the intended parser
contract, including validation/error cases.

## Status and source-of-truth policy

### Current implementation contract

- Behaviour implemented in code and tests is tracked in
  `docs/parser-conformance-register.md`.
- `docs/parser-implementation-notes.md` documents non-normative implementation
  details and invariants.

### Upstream authority

ddlint is a linter for the existing VMware implementation of DDlog
(`vmware/differential-datalog`); it does not define a dialect. For the mainline
profile, a construct this document accepts and upstream rejects, or rejects and
upstream accepts, is a bug in this document. Such a difference is corrected,
not recorded as an intentional superset or subset. Upstream behaviour is
established from the upstream source, cited by full commit hash.

### Target and compatibility contract

- This document transcribes upstream syntax for ddlint. Where it and upstream
  disagree, upstream wins.
- If the current implementation diverges from this spec, record the delta in
  `docs/parser-conformance-register.md` and schedule resolution in
  `docs/roadmap.md`.
- Do not silently update either spec or code in isolation; keep both aligned
  through an explicit conformance change.

______________________________________________________________________

## 1. Overview

A Differential Datalog (DDlog) program consists of imports, type definitions,
functions, (extern) transformers, relation declarations, index declarations,
rules, and applies. The current parser generation constructs a lossless
Concrete Syntax Tree (CST) and typed accessors for these elements, performs a
limited set of semantic helper transforms (for example top-level `for`
desugaring into semantic rules and rule-head `&` lowering when heads are
requested), enforces name‑uniqueness invariants, and records source provenance.
Aggregation classification for `group_by` and legacy `Aggregate` belongs to
rule-body semantic extraction, not to the base `parse()` pipeline.

### 1.1 Entry points and products

- **Input:** a UTF‑8 source string (tabs are treated as spaces for positioning).
- **Output:** a `DatalogProgram` comprising:
  - `imports`, `typedefs`, `functions` (grouped by name; overload by arity
    permitted), `transformers`, `relations`, `indexes`, `rules`, `applys`.
- **Base parse pipeline guarantees:** CST construction, top-level `for`
  semantic-rule lowering, top-level name-uniqueness validation, and the raw
  rule-body literals needed for later semantic extraction.
- **Helper-stage semantic transforms:** `group_by` and `Aggregate`
  classification when rule-body terms are requested, and `&` in rule heads →
  `ref_new`. Collection literal lowering (`Expr::VecLit` and `Expr::MapLit` to
  builder sequences) is planned for the later semantic/lowering layer expected
  by ADR-001, not the helper stage (see section 6.4,
  `docs/parser-conformance-register.md` item 10, and `docs/roadmap.md` item
  `2.6.3`).

#### 1.1.1 Expression‑only parsing

- Implementations may also expose an expression‑only parser entry point that
  accepts a single expression and returns an `Expr` AST. This entry point uses
  the same lexer and operator table as full‑program parsing and is intended for
  tests and interactive tooling.

______________________________________________________________________

## 2. Lexical structure

### 2.1 Whitespace and comments

- Whitespace separates tokens; newlines are not syntactically significant.
- `//` to end‑of‑line and `/* … */` block comments are supported; nested block
  comments are **not** required.
- Tabs are normalized to single spaces for position tracking.

### 2.2 Identifiers and case classes

- **Scoped identifiers** use Rust‑like `module::path::Name`.
- **Case constraints on final segment:**
  - **`UcScopedIdentifier`**: `^[A-Z][A-Za-z0-9_]*$` (constructors, relations,
    transformers, types that begin with capital).
  - **`LcScopedIdentifier`**: `^(_|[a-z])[A-Za-z0-9_]*$` (variables, fields,
    local functions if unqualified).
  - **`LcGlobalIdentifier`**: as above but **must** include at least one `::`
    segment (that is, fully qualified).

**Resolution rule:** Only **fully qualified** `module::func` names parse as
function calls at parse time. A bare `name(…)` parses as a variable application
and is disambiguated later during name resolution.

These case classes describe the intended naming categories. The parser uses the
generic `T_IDENT` token for identifiers and does not yet enforce the
initial-case distinction in every context. Primary-key binders are enforced as
`LcName` (§5.5); transformer names already use the same restriction.

### 2.3 Reserved words and symbols

The following **keywords** and **reserved operators** cannot be used as
identifiers (final list should be kept 1:1 with the lexer):

- **Keywords:** `type`, `function`, `extern`, `transformer`, `input`, `output`,
  `relation`, `stream`, `multiset`, `index`, `on`, `primary`, `key`, `apply`,
  `match`, `if`, `else`, `for`, `in`, `then`, `skip`, `true`, `false`, `var`,
  `mut`, `return`, `break`, `continue`, and `as`.
- **Special tokens:** `@`, `:-`, `,`, `;`, `:`, `::`, `.`, `&`, `'` (diff
  marker), `-<` (delay introducer), `=>` (implies), brackets and braces
  `()[]{}`, and `#` when it starts an attribute prefix `#[...]`.

Reserved but not part of the grammar: `<=>` and bare `#` tokens not followed by
`[` as an attribute prefix. Implementations must reject their use with a clear
diagnostic.

#### 2.3.1 Host‑language keyword reservation

In addition to DDlog keywords and operators above, implementations must reserve
Rust keywords as identifiers to avoid conflicts with code generation and
embedding. The complete reserved set is defined in the lexer; this spec
requires that using any host keyword as an identifier be rejected with a
diagnostic. Keep the lexer table as the source of truth.

______________________________________________________________________

## 3. Literals

### 3.1 Numeric literals

- **Integers with explicit width:** `'<w><base>digits` where `<w>` is a
  positive decimal width (bits), `<base>` is one of `b` (bin), `o` (oct), `d`
  (dec), `h` (hex). Signed variants use `sb`, `so`, `sd`, `sh`. Examples:
  `8'hFF`, `16'sd-1`, `1'b0`.
- **Floats with explicit width:** decimal floats suffixed with `'f32` or
  `'f64`. Only 32‑ and 64‑bit are supported.
- **Validation:** width > 0; for integers, value must fit width; for floats,
  only 32/64 allowed.

### 3.2 String literals and interning

Three families are supported:

1. **Standard strings**: `"…"` with backslash escapes and **`${expr}`
   interpolation**.
2. **Raw strings**: `[| … |]` (no escapes; no interpolation).
3. **Interpolated raw strings**: `$[| … ${expr} … |]`.

Prefixing any string form with `i` yields an **interned string**, desugared to
`intern("…")` (or `intern([|…|])`).

**Pattern restriction:** only constant (non‑interpolated) strings may appear in
**patterns**.

### 3.3 Collections

Upstream Differential Datalog (DDlog) has exactly two collection literal forms,
both bracket-delimited and both non-empty. Braces are never collection syntax;
they introduce a block expression (section 3.4).

- **Vector literals:** `[e1, e2, …]` with at least one element and an optional
  trailing comma. The empty spelling `[]` is not DDlog syntax; `vec_empty()`
  from the standard library is the upstream way to build an empty vector. The
  parser reports a deterministic diagnostic for `[]`. Vector literals are
  preserved as `Expr::VecLit` today; builder-sequence lowering such as
  `vec_with_capacity(n); push(e)…` is scheduled work. See
  `docs/parser-conformance-register.md` item 10 and `docs/roadmap.md` item
  `2.6.3`.
- **Map literals:** `[k1 -> v1, k2 -> v2, …]` with at least one entry and an
  optional trailing comma. `->` is not an operator, so it separates an entry's
  key from its value only. A literal that mixes vector elements and map entries
  is rejected. Map literals are preserved as `Expr::MapLit` today; lowering to
  forms such as `map_empty(); insert(k, v)…` is likewise scheduled work. See
  `docs/parser-conformance-register.md` item 10 and `docs/roadmap.md` item
  `2.6.3`.
- **No brace map literals:** the earlier ddlint extension `{k: v, …}` is
  withdrawn with no compatibility path. See
  [ADR 006](adrs/adr-0006-block-expressions-and-collection-syntax.md).

### 3.4 Block expressions

In expression-prefix position, braces introduce a block expression, never a
collection literal and never a parenthesized group. A `{` directly after an
identifier in a context that permits struct literals still opens a struct
literal, so `C { f: 1 }` remains a struct expression; register item 17 covers
the remaining struct syntax work. A block is a `;`-separated sequence of items.
The final item is the block's value unless it is followed by `;`, and `{}` is
the empty block, whose value is unit.

```ebnf
BlockExpr  ::= '{' BlockBody? '}'
BlockBody  ::= Expr (';' Expr)* ';'?
```

- `;` separates items only inside braces. Commas are not block separators; a
  comma between items reports `expected ';' or '}' after a block item`.
- A doubled separator (`{ a;; b }`) and a block whose first token is `;`
  (`{ ; }`) report `empty statement in block: remove the extra ';'`.
- An unterminated block reports `expected '}' to close block`.
- A block item is parsed above the sequencing binding power, so a control-flow
  tail cannot swallow the following `;`. Outside braces, `;` is not an
  operator: a stray `;` reports `SEMICOLON_OUTSIDE_BLOCK_ERROR` once and is
  consumed for recovery, so one diagnostic is reported per stray separator.
- Implementation status: `implemented` for the `;` rule (roadmap item
  `2.6.10`, register item 16,
  [ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md)).
- The block is represented as `Expr::Block(BlockExpr)`. `statements` holds the
  items followed by `;`, and `value` holds the final item when it is not.
  Consequently `{ e }` is a block whose value is `e`, while `( e )` remains the
  parenthesized group.
- The earlier ddlint brace map literals `{k: v, …}` and brace type syntax are
  withdrawn; maps are bracket-delimited (section 3.3).
- Implementation status: `implemented`. See
  `docs/parser-conformance-register.md` item 15 and
  [ADR 006](adrs/adr-0006-block-expressions-and-collection-syntax.md).

______________________________________________________________________

## 4. Operator precedence and associativity

Higher rows bind tighter. All binary operators are left‑associative unless
noted.

<!-- markdownlint-disable MD013 --><!-- Operator table alignment is
intentional. -->

| Precedence | Operators / Forms                                    | Associativity |
| ---------- | ---------------------------------------------------- | ------------- |
| 14         | Postfix call `f(…)`, index `e[expr]`, field `e.name` | left          |
| 13         | Unary prefix: `- e`, `! e`, `~ e`, `& e`             | right         |
| 12         | `*`, `/`, `%`                                        | left          |
| 11         | `+`, `-`, `++` (concatenation)                       | left          |
| 10         | Shifts `<<`, `>>`                                    | left          |
| 9          | Bitwise `&`                                          | left          |
| 8          | Bitwise `^`                                          | left          |
| 7          | Bitwise or (`&#124;`)                                | left          |
| 6          | Comparisons: `==`, `!=`, `<`, `<=`, `>`, `>=`        | non‑assoc     |
| 5          | Logical `and`                                        | left          |
| 4          | Logical `or`                                         | left          |
| 3          | Implication `=>`                                     | right         |
| 2          | Conditional expression `if … then … else …`          | n/a           |
| 1          | Assignment forms inside statements (see §6)          | right         |

<!-- markdownlint-enable MD013 -->

**Note:** `++` (concatenation) and `^` (bit‑xor) are part of the operator table
and are recognized as operators. `&` in row 13 is expression-only; head
semantics are described in §7.3. `:` is the implemented expression
type-ascription operator, and `as` is the implemented expression cast operator;
both use the type-operator binding level between shifts and bitwise operators.
`as` is also the import alias keyword.

`;` is not an operator in the table and has no binding power. Inside braces it
separates block items (section 3.4); anywhere else it is rejected. The
remaining differences between this table and upstream's `etable` (comparison
associativity, the position of `++`, `=` and `=>`, and the `:`/`as` forms) are
tracked by register item 23 and roadmap item `2.6.21`.

Implementation status: the deletion of `;` is `implemented`; the remaining
operator-table alignment is `scheduled` (roadmap item `2.6.21`, register item
23). See roadmap item `2.6.10` and register item 16 for the sequencing work, and
[ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md).

______________________________________________________________________

## 5. Grammar (mini‑Extended Backus–Naur Form (EBNF))

Notation: `A?` optional, `A*` zero or more, `A+` one or more, alternatives with
`|`. Terminals in `'single quotes'`.

### 5.1 Program

```ebnf
Program       ::= Item*
Item          ::= Import | Typedef | Function | Transformer | RelationDecl
               | IndexDecl | Rule | Apply | Attributed(Item)
Attributed(X) ::= Attribute+ X
Attribute     ::= '#[' AttrBody ']'
```

**Attribute placement:** Attributes are permitted **only** on `Typedef`,
`Function`, and `RelationDecl`. Any other placement is an error.

### 5.2 Imports and types

```ebnf
Import   ::= 'import' ScopedPath ('as' ScopedPath)?
Typedef  ::= 'type' UcName TypeParams? '=' Type ';'
Type     ::= UcName TypeArgs? | TupleType | MapType | VecType | Primitive

TupleType ::= '(' (Type (',' Type)*)? ')'
MapType   ::= 'Map' '<' Type ',' Type '>'
VecType   ::= 'Vec' '<' Type '>'
Primitive ::= 'bool' | 'i8' | 'u8' | 'i16' | … | 'u128'
            | 'f32' | 'f64' | 'string' | 'interned'
```

An import alias is a full `ScopedPath`, matching upstream `modname`, a
`::`-separated module path: every segment may use either case, and the alias
may be scoped (`import tinyset as TS::set`). The whole import is consumed; a
trailing `::`, a bare `as`, and a keyword alias are errors. Imports follow the
upstream whitespace-insensitive form, so a path or alias may continue on the
next line. A trailing `;` is accepted as a statement terminator; statement-level
`;` semantics are tracked as roadmap item `2.6.10`.

`Map<K, V>` and `Vec<T>` are the upstream standard-library type constructors;
the brace and bracket type syntaxes of earlier ddlint drafts are withdrawn (see
[ADR 006](adrs/adr-0006-block-expressions-and-collection-syntax.md)).
ddlint stores type text without analysing it, so this decision changes the
specification rather than parser behaviour.

### 5.3 Functions and closures

```ebnf
Function  ::= 'function' LcName '(' Params? ')' RetType? Block
Params    ::= Param (',' Param)*
Param     ::= Mut? LcName (':' Type)?
Mut       ::= 'mut'
RetType   ::= ':' Type

Closure   ::= 'function' '(' Params? ')' RetType? Block
            | '|' Params? '|' RetType? Expr   // pipe form, expression body
```

### 5.4 Transformers (extern‑only)

```ebnf
Transformer ::= 'extern' 'transformer' LcName '(' Params? ')' ':' TransformerOutputs
TransformerOutputs ::= Ident (',' Ident)*
```

Notes:

- The output signature after `:` is mandatory and must contain at least one
  identifier.
- Zero-input transformers remain valid (`extern transformer t(): Out`).
- Output identifiers are preserved in order and exposed through the parser AST.
- A non‑extern `transformer` is rejected.
- Transformer declarations are expected to remain on one physical line.
  Recovery for malformed declarations is line-oriented: once parsing fails, the
  scanner discards tokens through the next newline boundary before resuming.

### 5.5 Relations

Relation declarations may specify an optional role, optional relation kind,
optional reference marker, and either a record-style field list or a bracketed
element type.

```ebnf
RelationDecl ::= Role? Kind? '&'? UcName Body PrimaryKey?
Body         ::= '(' Fields? ')' | '[' Type ']'
Role         ::= 'input' | 'output'
Kind         ::= 'relation' | 'stream' | 'multiset'
Fields       ::= Field (',' Field)* ','?
Field        ::= LcName ':' Type
PrimaryKey   ::= 'primary' 'key' '(' LcName ')' Expr
```

Notes:

- The record body synthesizes a record type for `UcName` with the listed
  fields.
- The bracket body declares a relation over an existing element type.
- Absence of `Role` means an internal relation. `internal` is not a reserved
  keyword.
- Absence of `Kind` means `relation`.
- `PrimaryKey` is valid only on `input` relations with record bodies.
- The `PrimaryKey` binder is exactly one `LcName` (section 2.2), matching
  upstream `key_expr = parens varIdent <*> expr`. A capitalized binder, an
  empty group, any other group that is not a single identifier, and a missing
  expression are all rejected with `D-REL-007`. The diagnostic anchors at the
  binder when the group holds one identifier of the wrong case, at the group's
  `(` for any other malformed group, and at the group's `)` when the expression
  is missing. A malformed clause reports `D-REL-007` whatever the relation's
  role or body; `D-REL-004` and `D-REL-006` apply only to well-formed clauses.
- The key expression is required. It is preserved as CST text;
  `PrimaryKeyExpression` bounds the non-trivia hull after the binder group and
  parses it lazily with source-absolute error spans. The binder never depends
  on whether the expression parses.
- An expression may begin on the same line as the group or, when the next token
  can start an expression, on a later line. After the group, whitespace and
  comments are skipped; a newline in any skipped token makes the next token a
  later-line token. On a later line, a token that can also begin a declaration
  or rule (`&`, `for`, `function`, `index`, an identifier followed by `in`, or
  a capitalized identifier or `::` path) is not treated as an expression. This
  token-level decision approximates the upstream expression grammar; its known
  mismatches are tracked in the conformance register and roadmap item `2.6.18`.
- A `;` at the declaring nesting level ends the primary-key clause, so text
  after it is scanned as a new statement.
- Bracket-wrapped primary-key clauses (`[primary key ...]`) are rejected.
- `&UcName` in declarations marks a reference relation. `&UcName` in rule
  **heads** triggers special semantics (see §7.3).
- `Role`/`Kind` affect runtime semantics but not parse shape.

### 5.6 Indexes

```ebnf
IndexDecl ::= 'index' UcName '(' IndexFieldList ')' 'on' Atom ';'
IndexFieldList ::= IndexField (',' IndexField)*
IndexField     ::= LcName ':' Type
```

`on` targets an `Atom` (see §5.9) that may include delay/diff/ref/constructor
forms.

### 5.7 Apply items

```ebnf
Apply        ::= 'apply' UcName '(' ApplyArgs? ')' '->' '(' ApplyOutputs? ')'
ApplyArgs    ::= ApplyArg (',' ApplyArg)*
ApplyArg     ::= UcName | LcName
ApplyOutputs ::= UcName (',' UcName)*
```

Notes:

- Inputs may name relations (uppercase) or functions (lowercase).
- Trailing commas are permitted to mirror the legacy DDlog parser.

### 5.8 Rules and bodies

```ebnf
Rule    ::= RuleLHS (',' RuleLHS)* ':-' RuleRHS '.'
RuleLHS ::= Atom Location? Delay?
Location::= '@' Expr

RuleRHS ::= RhsTerm (',' RhsTerm)*
RhsTerm ::= Atom Delay? | Condition | Assignment | StatementExpr
```

- **Multiple heads:** `RuleLHS` is a comma‑separated, non‑empty list.
- **Location:** D3log‑style location is permitted in **heads** as `@ Expr`.
- **Delay and diff:** permitted on atoms in heads and bodies (see §5.9).
- **Rule-body `for`:** a `for` in a rule body is an ordinary expression
  clause over a collection and is classified as a body expression, not as a
  relational loop. It declares nothing for later clauses, so a name its pattern
  binds is visible only inside the loop body, and a relation named in its
  iterable is read as an expression rather than as a relation read. Upstream
  type inference rejects a rule-body `for` used as a filter because a `for` has
  type `()`.
- Implementation status: `implemented` for the rule-body `for` clause
  (roadmap item `2.6.10`, register item 16,
  [ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md)).

### 5.9 Atoms

Two core shapes (constructor and bracket form), with optional adornments:

```ebnf
Atom      ::= RefMark? UcOrLc DiffMark? '(' ArgList? ')'
            | RefMark? UcOrLc DiffMark? '[' ArgList? ']'
RefMark   ::= '&'
Delay     ::= '-<' Unsigned32 '>'
DiffMark  ::= "'"  // single quote (after the name, before the arguments)
ArgList   ::= Expr (',' Expr)*
UcOrLc    ::= UcName | LcName | ScopedPath
```

### 5.10 Statements and desugaring

A top-level `for` carries one upstream statement as its body. The statement
grammar is upstream's `statement` (`Parse.hs`), not a ddlint invention:

```ebnf
Statement  ::= ForStmt | Skip | IfStmt | MatchStmt | AssignStmt
             | InsertStmt | Block
ForStmt    ::= 'for' '(' Header ')' Statement
Header     ::= (LcName 'in')? HeaderAtom ('if' Expr)?
HeaderAtom ::= RefMark? (UcName | ScopedPath) Delay? DiffMark?
               ('(' ArgList? ')')?
IfStmt     ::= 'if' '(' Expr ')' Statement ('else' Statement)?
MatchStmt  ::= 'match' '(' Expr ')' '{' MatchArm (',' MatchArm)* ','? '}'
MatchArm   ::= Pattern '->' Statement
AssignStmt ::= Expr 'in' Statement     // depth-0 '=' splits pattern from value
InsertStmt ::= HeaderAtom ('@' Expr)?
Block      ::= '{' (Statement (';' Statement)*)? '}'
Skip       ::= 'skip'
```

- No terminating `.` follows a top-level `for` statement. A `.` directly after
  one reports `TOP_LEVEL_FOR_TERMINATOR_ERROR` and is consumed for recovery.
- The header binds at most one lower-case variable before `in`. The binder is
  upstream's `varIdent <* "in"`; `for (a in A(a))` parses, and the double
  declaration it creates is a scope error owned by roadmap item 4.1.5, not a
  parse error.
- The body's ordered choice commits as upstream's does: `for`, `skip`, `if`,
  and `match` commit on their keyword; the assignment form is tried before the
  insert and block forms. A missing parenthesis after a statement `if` reports
  `STATEMENT_IF_PAREN_ERROR`.
- A statement block uses `semiSep`: items are separated by `;`, a trailing `;`
  reports `STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR`, and `{}` is valid. This
  differs from an expression block, which accepts a trailing `;` (section 3.4).
- A `match` statement lowers each arm to a Boolean `match` filter, so an arm's
  pattern variables are not visible in the arm's rules, and upstream validation
  rejects a non-exhaustive `match` statement.
- Statement nesting is capped at `MAX_STATEMENT_DEPTH` with
  `STATEMENT_DEPTH_ERROR` rather than overflowing the stack.
- `HeaderAtom` arguments are expressions. Upstream's named arguments
  (`R(.f = e)`) and bracket-form atoms (`R[e]`) report
  `TOP_LEVEL_FOR_ATOM_ERROR` until roadmap items 2.6.11 and 2.6.14 land. A
  binder that is not a single lower-case name reports
  `TOP_LEVEL_FOR_BINDER_ERROR`. An attribute before a top-level `for` is
  rejected, as upstream rejects it.

**Top‑level `for`:** A top‑level `for` statement is **converted into zero or
more rules** during parsing (desugaring). This affects scoping, and it governs
where variables may appear. The statement tree is private and transient; the
program exposes only the lowered rules.

**Break/Continue/Return:** these are expressions (section 5.13), not statement
forms.

- `break` and `continue` are permitted only inside loop bodies.
- `return` is permitted in function/closure bodies; it is not valid in rule
  bodies. Misuse must be reported with a clear diagnostic.

Implementation status: `implemented` (roadmap item `2.6.10`, register items 8
and 16, [ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md)).

### 5.11 Conditions and assignments in the rule right-hand side (RHS)

`Condition` is any expression in a boolean context. The parser accepts
assignment‑like forms (e.g., pattern `=` expression) inside RHS to support
**flatmap**‑like binds; these are represented distinctly in the AST.

### 5.12 Patterns

Patterns appear in three contexts with the same surface syntax but different
AST nodes:

- **Match patterns** (in `match` arms).
- **FlatMap patterns** (LHS of `=` in RHS assignments).
- **Loop patterns** (in `for (pat in expr)`).

```ebnf
Pattern     ::= '_' | VarPat | TuplePat | StructPat | TypedPat | LiteralPat
VarPat      ::= 'var'? LcName
TypedPat    ::= Pattern ':' Type
TuplePat    ::= '(' (Pattern (',' Pattern)*)? ')'
StructPat   ::= UcName '{' FieldPatList? '}'
FieldPatList::= FieldPat (',' FieldPat)*
FieldPat    ::= LcName ':' Pattern
LiteralPat  ::= Integer | StringConst | Bool
```

Only **constant** strings may appear in `LiteralPat` (no interpolation).

### 5.13 Conditional expressions

```ebnf
ExprIf  ::= 'if' Term Term ('else' Term)?
ExprFor ::= 'for' '(' LoopPattern 'in' Expr ')' Term
Term    ::= Literal | Variable | UcName StructBody? | 'var'? LcName
          | '(' Expr (',' Expr)* ','? ')' | Block | VecLit | MapLit
          | 'match' '(' Expr ')' '{' MatchExprArm (',' MatchExprArm)* ','? '}'
          | ExprIf | ExprFor | 'break' | 'continue' | 'return' Expr?
          | Closure | 'i' StringLit
```

Match expression arms hold full expressions:

```ebnf
MatchExprArm ::= Pattern '->' Expr
```

The `if` condition, both `if` branches, and the `for` body parse as **terms**
to avoid precedence pitfalls. A term is a primary expression: unary operators,
calls, field access, slices, and infix operators are not part of a term. After
a control-flow expression they apply to the whole expression, so
`if (c) { a } else { b } ++ x` parses as `(if (c) { a } else { b }) ++ x`. A
bare term condition such as `if c { a }` is legal; `if x > 1 { a }` is not, and
reports `IF_TERM_EXPECTED_ERROR`. An `else` that does not directly follow the
`then` term reports `DANGLING_ELSE_ERROR`.

An expression `for` takes no `if` guard; a guard there reports
`FOR_GUARD_ERROR`, and the top-level statement form (section 5.10) is the only
form that takes one. A `for` has type `()`, so a postfix form applied to it is
rejected with `FOR_POSTFIX_ERROR` rather than silently parsing as a call on the
loop. `match` arms, closure bodies, and `return` values remain full expressions.

Implementation status: `implemented` (roadmap item `2.6.10`, register item 16,
[ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md)).

______________________________________________________________________

## 6. Early semantic transformations (desugarings)

### 6.1 `group_by` extraction

- At most **one** `group_by(project, key)` call is permitted **per rule body**.
- Arity must be exactly **two**.
- The base `parse()` pipeline preserves the original literal in the CST.
- When rule-body semantic terms are requested, the parser classifies
  `group_by(project, key)` as an aggregation term with canonical
  `(project, key)` ordering.
- Multiple `group_by` occurrences, or the wrong arity, are reported when
  rule-body semantic terms are extracted.

### 6.2 Legacy `Aggregate(…)`

- The legacy `Aggregate((key), project)` form is still recognized during
  rule-body semantic extraction and normalized to the same canonical
  aggregation representation as `group_by(project, key)`.
- It is **deprecated**; future grammar may remove it. Linters may emit a
  warning, but the parser currently preserves the surface syntax in the CST.

### 6.3 Head by‑reference (`&Rel{…}`) → `ref_new`

- In a **rule head**, `&Rel{…}` (or bracket form) is rewritten to a call to
  **`ref_new(Rel{…})`**, so downstream stages can materialize reference values.
- In a **rule body** or expression context, `&expr` remains a standard
  **by‑reference** expression node.

### 6.4 Collection literal lowering ownership

- Vector and map literals `[e1, e2, ...]` and `[k -> v, ...]` are preserved as
  raw `Expr::VecLit` and `Expr::MapLit` nodes in the current parser generation.
  Braces are block expressions, not collection literals.
- `parse()` and `parse_expression()` do not lower collection literals into
  builder-call sequences.
- `Parsed::semantic_rules()` remains limited to top-level `for` desugaring and
  does not synthesize builder-call lowering for collection literals.
- If collection literal lowering is implemented in the future, it should live
  in the later semantic/lowering layer expected by ADR-001 rather than in the
  syntax-layer parser boundary.
- Builder-sequence forms such as
  `let v = vec_with_capacity(3); v.push(a); v.push(b); v.push(c); v` and
  `let m = map_empty(); m.insert(k, v); …; m` represent a future lowering
  responsibility, not current parser behaviour.
- See `docs/parser-conformance-register.md` item 10 and `docs/roadmap.md`
  item `2.6.3` for decision closure and implementation status.

### 6.5 Top‑level `for` desugaring

A top-level `for` statement lowers into zero or more rules by upstream's
`convertStatement` (`Statement.hs`). Each rule's body is the concatenation of
the terms contributed by the statements on the path from the `for` to the
insert statement that produced it, in source order:

- `for (binder? atom if guard?) inner` contributes `atom` as a literal term
  carrying the binder, followed by the guard when present, then the terms of
  `inner`.
- `if (c) then_stmt` contributes `c`; `if (c) then_stmt else else_stmt`
  contributes `c` to every rule of `then_stmt` and `not c` to every rule of
  `else_stmt`, with the then-rules emitted before the else-rules.
- `match (e) { … }` contributes to each arm a filter over the same scrutinee
  whose arms map to `false` except the producing arm, which maps to `true`. With
  `n` arms, arm `i` sees a filter holding exactly when arm `i` is the first
  match. An arm's pattern variables are therefore not visible in its rules, and
  first-match semantics are preserved.
- `expr in inner` contributes `expr` when it has no depth-0 `=`; with a
  depth-0 `=` it contributes the assignment `pattern = expr`.
- A block contributes its statements' terms in order; `skip` contributes
  nothing; an insert statement contributes the rule head and its optional `@`
  location and ends the path.

```ddlog
for (r in A(a) if a > 0) if (ok(r)) B(a) else C(a)
```

becomes

```ddlog
B(a) :- r in A(a), a > 0, ok(r).
C(a) :- r in A(a), a > 0, not ok(r).
```

Rules are emitted in the source order of their insert statements. A `&` head
lowers through `ref_new`, exactly as an explicit rule head does. Lowering is a
pure function from the parsed statement to semantic rules; it never re-parses
source and produces no aggregation terms, because upstream never extracts
`group_by` inside a statement. A statement that produces diagnostics yields no
rules.

Rule-body `for` loops are unaffected by top-level desugaring: they are
expression clauses (sections 5.8 and 5.10).

Implementation status: `implemented` (roadmap item `2.6.10`, register items 8
and 16, [ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md)).

______________________________________________________________________

## 7. Semantics of rule adornments

### 7.1 Multiple heads

A rule may specify **one or more heads** separated by commas. Each head is an
`Atom` and may carry its own location, delay, and diff marks. Multiple heads
are equivalent to emitting multiple single‑head rules sharing the body.

### 7.2 Location in heads

`@ Expr` after a head denotes a **D3log‑style location** for the produced
fact/collection. The expression must type‑check to a location type at later
stages.

### 7.3 Delay and diff marks

- **Delay:** `-<N>` applies a non‑negative 32‑bit unsigned delay to the atom
  (and in heads may appear after an optional location). Values outside the
  inclusive range `0..=2^32-1` are rejected.
- **Diff mark:** a single quote after the atom name (e.g., `Rel'(…)`) marks a
  **difference** atom.

______________________________________________________________________

## 8. Name‑uniqueness and scoping rules

- **Unique definitions** (per program/module): each **type**, **relation**,
  **index**, **transformer**, and **module import** name must be defined at
  most once.
- **Functions:** may be grouped and **overloaded by arity**. Each
  `(name, arity)` pair must be unique.
- **Attributes:** valid only on `type`, `function`, and `relation`; elsewhere,
  emit an error.
- **Keywords:** identifiers cannot be any reserved keyword or operator token.

### 8.1 Variable scoping (target)

This section is the normative target for variable scoping. The semantic layer
does not implement it yet; the gap is tracked as
`docs/parser-conformance-register.md` item 21 and scheduled as
`docs/roadmap.md` items `3.3.5` and `3.3.6`. The rules follow the upstream
DDlog compiler (`vmware-archive/differential-datalog`: `ctxVars'` in `NS.hs`,
`ruleRHSVars'` in `Rule.hs`, `exprVarDecls` in `Expr.hs`, and the pattern
grammars in `Parse.hs`). Where the upstream language reference and compiler
disagree, the compiler is followed.

**Rules.**

- **Clause order:** rule-body clauses are ordered. A clause sees the
  declarations of earlier clauses only. The head and its `@` location see every
  body declaration, after any `group_by` barrier. Heads declare nothing.
- **Positive atoms:** a positive atom declares every pattern-position
  occurrence of a name that is not visible before the clause. Pattern positions
  are the atom's value and, recursively, struct fields, tuple components, typed
  operands, `@` bindings, and `&` operands; parentheses are transparent.
  Occurrences in one atom do not see each other, so in `R(x, x)` with `x` fresh
  both occurrences declare (an error upstream), and in `R(x, x + 1)` the second
  `x` is unknown. A clause wrapped in parentheses, `(R(x))`, is a condition
  rather than an atom.
- **Other clauses:** negated atoms, conditions, and `Inspect` declare nothing.
  `Inspect` additionally sees `ddlog_weight` and `ddlog_timestamp`; primary-key
  and index expressions see their key and index variables.
- **Assignments:** an assignment clause declares only the `var` names on its
  left-hand side; a bare name there is a use. A FlatMap pattern declares only
  `var` names. Redeclaring a visible name in a rule condition, FlatMap pattern,
  or `@` binding is an error.
- **`group_by`:** a clause containing `group_by` (method or function form) or
  `Aggregate` splits into a group-by clause, whose project and key see earlier
  variables and which binds a hidden group variable, and the remainder. After
  the split, only the key's variables, the group variable, and later
  declarations are visible; hidden names may be declared again.
- **Sequences:** inside an expression, a declaration made by one `;`-separated
  item of a block is visible to the later items of that block only, and shadows
  outer names. Declarations propagate out of a sub-expression only through
  struct fields, tuple components, an assignment's left-hand side, `@`
  bindings, typed operands, and `&` operands. A single-item block `{ e }` and a
  group `( e )` behave as `e`. In rule bodies, only a top-level assignment's
  left-hand side declares for later clauses.
- **Nested scopes:** an `if` condition does not declare into its branches.
  Match patterns declare bare and `var` names, which shadow outer names in the
  arm. A `for` pattern declares into the loop body and shadows outer names; a
  rule-body `for` is an expression clause (section 5.8), so its binder is not
  visible to later clauses. The iterable is evaluated outside the loop scope.
  Closure parameters shadow captured variables. A function body sees only its
  parameters.
- **Shadowing:** shadowing by a `var` declaration is permitted inside
  expressions and never inside rule clauses.

______________________________________________________________________

## 9. Errors and diagnostics (normative samples)

Implementations **must** reject programs exhibiting any of the following with a
clear diagnostic that includes a span:

- **Misplaced attribute:** an attribute preceding any item other than
  `type`, `function`, or `relation`.
- **Non‑extern transformer:** `transformer` lacking the `extern` qualifier.
- **Duplicate definition:** repeated name for
  type/relation/index/transformer/import, or function with the same
  `(name, arity)`.
- **Aggregation misuse:** more than one `group_by(project, key)` or legacy
  `Aggregate((key), project)` in a rule body, or wrong arity (≠ 2). These
  diagnostics are detected during rule-body semantic extraction after parsing
  and therefore are not surfaced by the base `parse()` call or via
  `Parsed::errors()`.
- **String pattern interpolation:** an interpolated string in a pattern context.
- **Numeric width errors:** width ≤ 0; integer value does not fit width;
  floating‑point width not `32` or `64`.
- **Delay out of range:** delay not in `0..=2^32-1`.
- **Illegal placement of location:** `@` used outside a rule head.
- **Use of reserved words as identifiers.**
- **Malformed block:** an item followed by another item without `;` reports
  `expected ';' or '}' after a block item`; an empty item reports
  `empty statement in block: remove the extra ';'`; a block without its closing
  brace reports `expected '}' to close block`.
- **Malformed collection literal:** `[]` reports
  `empty vector literals are not DDlog syntax; use vec_empty() instead`; a
  literal mixing vector elements and map entries reports
  `cannot mix vector elements and map entries in one literal`.

______________________________________________________________________

## 9.1 Legacy and compatibility tokens

Implementations may encounter historical tokens from older DDlog parsers. This
spec defines their treatment to aid migration. The lexer keeps the token kinds
so diagnostics can point at the exact source span; unsupported uses are
rejected by the parser.

- `Aggregate(…)`: accepted and normalized during rule-body semantic
  extraction to the same canonical `(project, key)` aggregation contract used
  for `group_by(project, key)`; linters may emit a deprecation diagnostic.
- `FlatMap`/`Inspect`: retained as lexer compatibility tokens; neither is in the
  reserved-token rejection set. `FlatMap(…)` is accepted as an identifier-like
  RHS call, and both names are accepted in pattern positions. FlatMap-style
  binds use RHS patterns.
- `typedef`: rejected.

  ```plaintext
  `typedef` is a legacy DDlog keyword; use `type` instead
  ```

- `as`: accepted as the import alias keyword and the implemented expression
  cast operator; `:` is the implemented expression type-ascription operator.
- `bigint`: rejected.

  ```plaintext
  `bigint` is a legacy type name; use a sized integer such as `i64` or `u64`
  ```

- `bit`: rejected.

  ```plaintext
  `bit` is a legacy type name; use an unsigned sized integer such as `u32`
  ```

- `double`: rejected.

  ```plaintext
  `double` is a legacy type name; use `f64`
  ```

- `float`: rejected.

  ```plaintext
  `float` is a legacy type name; use `f32`
  ```

- `signed`: rejected.

  ```plaintext
  `signed` is a legacy type name; use a signed sized integer such as `i32`
  ```

- `#`: accepted only as `#[...]`; bare uses are rejected.

  ```plaintext
  `#` is reserved; only `#[...]` attribute syntax is accepted
  ```

- `<=>`: rejected.

  ```plaintext
  `<=>` was reserved upstream but has no semantics in DDlog; remove it
  ```

Rationale and resolution status for the aggregation boundary:

- The current parser generation preserves rule-body literals in the CST during
  `parse()` and defers aggregation classification plus validation to rule-body
  semantic extraction (`Rule::body_terms()`).
- As a result, canonical `(project, key)` ordering, the single-occurrence
  rule, and arity checks for both `group_by` and legacy `Aggregate` are
  enforced when semantic rule-body terms are requested, not by standalone
  expression parsing.
- Resolution status: implemented. See `docs/parser-conformance-register.md`
  item 9 and `docs/roadmap.md` item `2.6.2`.

______________________________________________________________________

## 10. AST crosswalk (informative)

This section maps grammar constructs to representative AST node names to aid
porting and testing.

<!-- markdownlint-disable MD013 --><!-- AST shape line stays intact for
copy/paste. -->

- **Program:**
  `DatalogProgram { imports, typedefs, functions, transformers, relations, indexes, rules, applys }`.

<!-- markdownlint-enable MD013 -->

- **Typedef:** `TypeDef { name, params, body }`.
- **Function:** `FuncDef { name, params, ret, body }`, collated into
  `FuncGroup` by name.
- **Transformer:** `TransformerDef { extern: true, name, params, outputs }`,
  where `outputs` is the ordered list of `Ident` values parsed from
  `TransformerOutputs`.
- **Apply:** `Apply { transformer, inputs, outputs }`.
- **RelationDecl:**
  `Relation { role, kind, ref?, name, body: Fields | ElementType, primaryKey? }`.
- **PrimaryKey:** `PrimaryKey { binders: [PrimaryKeyBinder], span, expr? }`,
  where `PrimaryKeyBinder { name, span }` and `expr` carries the preserved
  source text and a source-absolute span.
- **IndexDecl:** `Index { name, fields: [(name, type)], on: Atom }`.
- **Rule:** `Rule { heads: [RuleLHS], body: [RhsTerm] }`.
- **RuleLHS:** `RuleLHS { atom: Atom, location?: Expr }`.
- **Atom:** `Atom { ref?, delay?, diff?, name, args, bracketForm? }`.
- **Rule-body semantic helper term:**
  `RuleBodyTerm::{Expression, Assignment, Aggregation}`. A `for` is an
  `Expression(Expr::ForLoop { .. })`, never a relational term.
- **Semantic rule:** `SemanticRule` carries the rule origin, the index of the
  statement that produced it, that statement's span, the head and its span, an
  optional `location`, and the body terms:

  ```text
  SemanticRule     { origin, statement_index, source_span,
                     head, head_span, location?, body }
  SemanticBodyTerm ::= Literal(SemanticLiteral)
                     | Condition  { expr, span }
                     | Assignment { assignment, span }
  ```

- **Statement:** a private, transient `For`, `If`, `Match`, `Assign`,
  `Insert`, `Block`, or `Skip` tree. A top-level `For` lowers to rules and is
  not exposed as a CST node.
- **Pattern:** `PVar`, `PTuple`, `PStruct`, `PTyped`, `PLit`, `PWildcard`.
- **Expr:** `ECall`, `EIndex`, `EField`, `EUnary`, `EBinary`, `EIf`,
  `EBlock { statements: [Expr], value?: Expr }`, `EMapLit`, `EVecLit`, `ERef`,
  `EFunc` (fully qualified only). `EBlock`'s `statements` are the items
  followed by `;`; `value` is the final item when it is not.

______________________________________________________________________

## 11. Worked examples

### 11.1 Multi‑head with location, delay, and diff

```ddlog
// Two heads; first has a delay and location; second is a diff fact
A(a)@site(x) -<10>, B'(b) :-
    for (t in tasks()) if ready(t) {
        x = site_of(t);
        a = project_a(t);
        b = project_b(t);
    }.
```

Equivalent to two single‑head rules sharing the RHS.

### 11.2 `group_by` extraction

```ddlog
Totals(u, total) :-
    orders(u, amt),
    group_by(sum(amt), u),
    total = __group.
```

Only one `group_by` is allowed in the rule body. In the current parser
generation, `parse()` preserves the literal structure. Calling
`Rule::body_terms()` classifies the second literal as an aggregation term with
project `sum(amt)` and key `u`. The final assignment remains an ordinary
assignment term; the parser does not synthesize `__group`.

### 11.3 Head by‑ref

```ddlog
&RefOrder{ id, amt } :- incoming_order(id, amt).
```

Lowered to:

```ddlog
ref_new(RefOrder{ id, amt }) :- incoming_order(id, amt).
```

### 11.4 Strings and interning

```ddlog
let s1 = "hello ${name}";
let s2 = [| raw string with ${no_interp} |];
let k  = i"USER_${id}";        // interned
let r  = i[| bucket_${n} |];    // interned raw with interpolation
```

### 11.5 Numbers with widths

```ddlog
let z  = 8'hFF;      // 255 fits width 8
let m1 = 16'sd-1;    // signed decimal width 16
let f  = 3.14159'f64; // permitted widths: 32 or 64
```

### 11.6 Collections and blocks

```ddlog
let v = [a, b, c];        // parsed today; lowering is scheduled
let m = [k1 -> v1, k2 -> v2]; // parsed today; lowering is scheduled
let b = { a; b };         // parsed today as Expr::Block whose value is `b`
let c = { a + b };        // parsed today as Expr::Block whose value is `a + b`
let d = {};               // the empty block, whose value is unit
```

### 11.7 Index

```ddlog
index OrdersByUser (user: UserId, ts: Timestamp) on Orders[user, ts, amt].
```

______________________________________________________________________

## 12. Validation examples (should fail)

- **Multiple `group_by`:**

```ddlog
X(x) :- group_by(sum(x), k), group_by(count(x), k). // error: multiple group_by
```

- **Wrong arity:**

```ddlog
X(x) :- group_by(sum(x)). // error: expected 2 arguments
```

- **Non‑extern transformer:**

```ddlog
transformer foo(x: T): Out // error: transformer declarations must be extern
```

- **Missing transformer output signature:**

<!-- markdownlint-disable MD013 --><!-- Example keeps the diagnostic comment on
one line. -->

```ddlog
extern transformer foo(x: T): // error: transformer declarations require ':' followed by at least one output identifier
```

<!-- markdownlint-enable MD013 -->

- **Attribute on index:**

```ddlog
#[cold]
index Ix(a: T) on A[a]. // error: attributes not permitted here
```

- **Delay out of range:**

```ddlog
A() -<4294967296> :- B(). // error: delay must fit u32
```

- **Interpolated string in pattern:**

```ddlog
match s { i"X_${n}" -> skip } // error: patterns require constant strings
```

- **Comma inside a block:**

```ddlog
let b = { a, b }; // error: expected ';' or '}' after a block item
```

- **Empty block item:**

```ddlog
let b = { a;; b }; // error: empty statement in block: remove the extra ';'
```

- **Unclosed block:**

```ddlog
let b = { a; // error: expected '}' to close block
```

- **Empty vector literal and mixed collection literal:**

```ddlog
let v = [];          // error: empty vector literals are not DDlog syntax; use vec_empty() instead
let m = [a, b -> c]; // error: cannot mix vector elements and map entries in one literal
```

______________________________________________________________________

## 13. Portability notes for implementers

- **Operator table:** adopt the table in §4 verbatim; divergence between lexer
  reserved operators and the table causes hard‑to‑diagnose parse drift.
- **Function resolution:** treat unqualified calls as variables until name
  resolution; only `module::func` is parsed as a function call token.
- **Aggregation boundary:** classify `group_by` and `Aggregate` in rule-body
  semantic helpers immediately after CST parse if downstream code needs a
  uniform aggregation representation. Do not assume that `Parsed::errors()` or
  the base CST construction already performed that rewrite.
- **Tabs and positions:** perform any tab normalization before lexing and
  preserve a mapping for accurate diagnostics.
- **Compatibility policy:** legacy constructs accepted for compatibility must
  either be lowered to the canonical AST (e.g., `Aggregate`) or rejected with a
  precise diagnostic and fix hint. Implementations MUST NOT silently accept
  constructs that are not part of this specification.
- **Multiple heads:** either preserve the multi‑head form in the AST or expand
  into multiple single‑head rules consistently; this spec treats multi‑head as
  syntactic sugar for multiple rules with a shared body.

______________________________________________________________________

## 14. Change log (relative to previous draft)

- Corrected rule operator from `::-` to `:-`.
- Added authoritative operator table including `++` and `^` with precedence and
  associativity.
- Clarified attribute placement (types, functions, relations only).
- Specified extern‑only transformers.
- Fully specified index declaration shape
  (`index Name(field: Type, …) on Atom`).
- Documented both relation declaration forms and roles/kinds.
- Added explicit multi‑head LHS and location `@ Expr` semantics.
- Introduced formal grammar for statements, patterns, and atoms.
- Documented desugarings (`group_by`, legacy `Aggregate`, by‑ref head,
  scheduled literal lowering, top‑level `for`).
- Added numeric literal and string/interning details, including pattern
  restrictions.
- Added name‑uniqueness and scoping rules; clarified function vs variable
  parsing.
- Added validation/error section with concrete examples.
- Added AST crosswalk to guide ports and test fixture authorship.
- Added the upstream variable-scoping rules as a scheduled target (section
  8.1).
- Added section 3.4: braces are block expressions with `;`-separated items, an
  optional trailing separator, and `{}` as the empty block; brace groups, brace
  maps, and the colon-terminating map-key mode are withdrawn.
- Made bracket map literals `[k -> v, …]` the only map form, required both
  collection literal forms to be non-empty, and recorded their diagnostics.
- Replaced the statement grammar's `Block` production with `BlockExpr` and
  noted that `;` separates block items rather than acting as an operator.
- Added block, collection-literal, and malformed-collection examples to the
  error and validation sections, and `EBlock` to the AST crosswalk.

______________________________________________________________________

*End of specification.*
