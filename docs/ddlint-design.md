# A design document and implementation roadmap for the Differential Datalog linter

## Introduction

This document presents the comprehensive architectural design and
implementation roadmap for a new static analysis tool for the Differential
Datalog (DDlog) language, hereafter referred to as `ddlint`. The primary
mission of this project is to enhance developer productivity and code quality
within the DDlog ecosystem by providing a performant, configurable, and
user-friendly linter.

Developer Experience (DX) sits at the core of the design philosophy. The linter
must satisfy the end-users who will consume the diagnostics, and it must
empower the engineers who contribute to its development. This is achieved
through a carefully selected, modern technology stack, coupled with an
architecture that prioritizes clarity, modularity, and extensibility. Every
design choice, from the foundational data structures to the user-facing output,
is made with the goal of creating a tool that is both powerful in its analysis
and intuitive in its use. This document serves as the definitive technical
blueprint for the implementation team.

For clarity, this roadmap uses the following terminology consistently. A
*concrete syntax tree (CST)* represents the full source text, including
whitespace and comments, while an *abstract syntax tree (AST)* captures only
the semantic structure that downstream analyses consume. Together with a focus
on Developer Experience, these abstractions underpin every architectural
decision outlined below.

## 1. Architectural blueprint: a concrete syntax tree (CST)-first linter engine

The foundation of any modern static analysis tool is its internal
representation of source code. The choice of this representation dictates the
scope of possible features, influences performance, and defines the developer
experience for those building rules. For `ddlint`, the architecture will be
built upon a Concrete Syntax Tree (CST), a decision that enables a new class of
powerful, user-centric features.

### 1.1. The rationale for a concrete syntax tree (CST) architecture

The core of the linter will be a lossless Concrete Syntax Tree. Unlike a
traditional Abstract Syntax Tree (AST), which represents the semantic structure
of the code but discards non-semantic information, a CST is a perfect,
one-to-one representation of the source text. It retains every character,
including whitespace, comments, and even extraneous parentheses. This fidelity
is not a minor detail; it is the fundamental prerequisite for the advanced
features expected of a modern linter.

The primary benefits of this CST-first approach are twofold. First, it enables
highly accurate, context-rich diagnostics. When an issue is detected, the
linter has access to the exact byte offsets of the problematic code within the
original source file. This allows for precise highlighting, annotations, and
the rendering of source snippets that are faithful to what the user wrote.
Second, and critically, a CST is essential for reliable automated code fixing
(`autofix`). To rewrite a piece of code—for example, to correct a casing style,
or to remove a redundant clause—the tool must understand the source text
completely, including the whitespace, comments, and delimiters surrounding the
code to be changed, to avoid corrupting the file's formatting or structure.

To implement this CST, the project will utilize the `rowan` library.[^1]

`rowan` is a mature, generic, and battle-tested library for building lossless
syntax trees, and its adoption by major projects like `rust-analyzer` validates
its robustness and performance for production systems.[^1] The core innovation
of

`rowan` is its "Red/Green Tree" design.[^2] The "Green Tree" is the immutable,
untyped core data structure that stores the tree's topology efficiently. It is
composed of `GreenNode`s and `GreenToken`s and is cheap to clone and share
across threads. Layered on top of this is the "Red Tree," a typed, parent-aware
API that provides ergonomic, safe access to the syntax tree for analysis.[^2]
This separation provides the best of both worlds: the performance and memory
efficiency of a compact, immutable data structure and the safety and
convenience of a strongly typed API.

### 1.2. The linter core: adapting the `rslint_core` model

Rather than designing a linter engine from first principles, this project will
adapt the mature and performant model pioneered by `rslint_core`.[^2] The

`rslint` project demonstrates a highly effective architecture for a CST-based
linter, featuring parallelized rule execution, a clean separation of concerns,
and deliberate maintainability safeguards.[^2] Adopting this model allows the
team to leverage proven patterns and focus on implementing DDlog-specific logic.

The heart of this adapted engine will be a set of core traits that define the
structure and behaviour of every lint rule:

- `trait Rule`: This will be the base trait for all rules, containing shared
  metadata. It will expose methods such as `name()`, which returns a unique,
  kebab-case identifier (e.g., "unused-relation"); `group()`, which categorizes
  the rule (e.g., "correctness", "style"); and `docs()`, which provides
  detailed documentation for the rule.[^2] This metadata is not merely
  informational; it is functional, used by the CLI to generate help messages,
  by configuration systems to validate rule names, and by documentation
  generators.

- `trait CstRule`: This is the primary trait for the linter's logic. It is
  designed to operate directly on the `rowan` CST. It will define methods that
  the linter's runner can invoke for specific types of `SyntaxNode`s or
  `SyntaxToken`s. A crucial constraint is that all types implementing `CstRule`
  must be `Send + Sync`. This is because the runner will execute rules on
  different parts of the CST in parallel, and this constraint ensures thread
  safety.[^2]

- `struct RuleCtx`: To avoid global state and provide rules with the information
  they need, a `RuleCtx` (Rule Context) object will be passed to every rule
  invocation. This struct will act as a transient container for data relevant
  to the current linting operation, including a reference to the root of the
  CST, the full source text of the file, a unique identifier for the file being
  processed, and the user-provided configuration for the specific rule being
  executed.

The linter's engine, or **Rule Runner**, will be a visitor-based traversal
engine responsible for orchestrating the entire analysis. Its process will be
as follows:

1. Upon receiving a `rowan` CST for a file, the runner begins a traversal of the
   tree, visiting every node and token.

2. For each element, it queries a `CstRuleStore`—a central registry of all
   enabled lint rules—to identify which rules have registered an interest in
   the current element's `SyntaxKind`.

3. For each matching rule, the runner invokes the appropriate method (e.g.,
   `check_node`), passing it the node itself and the `RuleCtx`.

4. To maximize performance, these invocations will be dispatched to a thread
   pool (such as one managed by the `rayon` crate[^4]), allowing multiple rules
   to be checked against multiple nodes concurrently, a pattern proven
   effective by `rslint`.[^2]

### 1.3. The CST-centric toolchain

The selection of `rowan` and a CST-based architecture is not an isolated
decision but the cornerstone of a cohesive and deeply interconnected
development toolchain. This single choice creates a cascade of dependencies and
opportunities, shaping the selection of nearly every other major component in
the system.

The chain of architectural consequences begins with the project's highest-level
goals: to provide developers with rich, actionable diagnostics, and powerful,
automated fixing capabilities. This immediately makes a lossless representation
of the source code a non-negotiable requirement. A traditional abstract syntax
tree, by its nature, discards the very information (comments, whitespace, exact
formatting) needed for these features, rendering it insufficient. This leads
directly to the necessity of a CST. Within the Rust ecosystem, `rowan` is the
industry-standard, production-grade solution for this problem.[^1]

Once `rowan` is chosen, the next logical step is to select a linter engine
model that is designed to work with it. The `rslint_core` architecture, which
is explicitly built to run rules over a CST, becomes the ideal candidate,
providing a proven template for a performant, parallelized engine.[^2]

The choice of a CST has further downstream effects, particularly on
diagnostics, testing, and tooling. To display the kind of rich, annotated error
messages seen in modern compilers, the reporting library needs precise source
location information. The `rowan` CST, by preserving all byte offsets from the
original file, can provide the exact `SourceSpan` data required to render
`miette`'s beautiful, user-friendly error reports.[^5] This creates a powerful
synergy:

`rowan` provides the data, and `miette` provides the presentation.

Finally, this chain extends to the testing strategy. How can one reliably test
the complex, multi-line, formatting-rich textual output generated by `miette`?
Simple string comparisons with `assert_eq!` are brittle and difficult to
maintain. The solution is snapshot testing, and the `insta` crate is the
premier tool for this in Rust.[^6]

`insta` allows the test suite to capture the exact textual output of a
diagnostic and save it as a "snapshot." On subsequent test runs, any change to
this output, however minor, will cause the test to fail, immediately flagging a
regression. This allows developers to review and approve changes to diagnostic
output with confidence using the `cargo insta review` tool.[^6]

This creates a virtuous cycle: the need for advanced features mandates a CST
(`rowan`), which enables a specific engine design (`rslint_core`-style) and
rich diagnostics (`miette`), which in turn requires a specific testing
methodology (`insta`). This transforms the component list from a simple
"shopping list" of libraries into a coherent, interdependent architectural
strategy where each part reinforces the others.

## 2. The parsing pipeline: from source text to syntax tree

The first, and most critical, step in the linting process is the transformation
of raw DDlog source text into the structured `rowan` CST that the rest of the
system consumes. The quality and resilience of this parsing stage directly
determine the linter's ability to provide value, especially when evaluating
real‑world code that is often in a syntactically incomplete or incorrect state.

Short description: the following sequence diagram outlines the parsing pipeline
from source to syntax tree.

```mermaid
sequenceDiagram
    participant User
    participant Parser
    participant Tokenizer
    participant SyntaxTree

    User->>Parser: parse(source)
    Parser->>Tokenizer: tokenize_with_trivia(source)
    Tokenizer-->>Parser: tokens
    Parser->>Parser: build token stream
    Parser->>SyntaxTree: construct green tree from tokens
    SyntaxTree-->>Parser: green tree
    Parser->>Parser: construct typed root (red tree) from green tree
    Parser-->>User: Parsed { green, root }
```

*Figure 2: Parsing pipeline from tokenization to typed syntax trees.*

After tokenization the parser wraps the vector of tokens in a lightweight
`TokenStream`. This structure manages the current cursor and exposes helper
methods such as `line_end` or `skip_ws_inline`. Navigating tokens through this
abstraction avoids manual index arithmetic and reduces boundary errors. During
CST construction, the span cursor list uses a small, stack-backed buffer to
avoid heap allocations in the common case.[^16]

The current parser boundary deliberately separates CST construction from
rule-body semantic extraction. `parse()` returns a CST-backed `Parsed` value,
parse-time diagnostics, and parse-time semantic rules for top-level `for`
desugaring. Rule-body aggregation handling (`group_by` and legacy `Aggregate`)
happens later, when callers ask a `Rule` wrapper for semantic body terms.
Collection literal lowering, like aggregation handling, is not part of the base
`parse()` pipeline; `Expr::VecLit` and `Expr::MapLit` are preserved as raw AST
nodes, and any future builder-call desugaring should live in the semantic/
lowering layer expected by ADR-001 rather than the syntax-layer parser.
Downstream lint rules therefore must not assume that aggregation misuse or
collection literal builder sequences already appear in `Parsed::errors()` or
the parse-time AST. Index declarations follow the same principle of freezing
the syntax-layer contract before crate extraction: the parser now accepts only
the canonical spec-form `index Name(field: Type, ...) on Atom`, rejects the
older shorthand `index Name on Relation(columns)` with a targeted diagnostic,
and exposes the typed field list plus normalized `on` target directly from the
CST-backed `Index` wrapper. Legacy compatibility tokens follow the same
parser-contract rule: `src/parser/reserved_tokens.rs` single-sources
diagnostics for tokens that stay lexed for span precision but have no supported
grammar semantics.

Block and collection syntax follow the same source-of-truth rule. Upstream
Differential Datalog (DDlog) has no brace map literal and no brace group: a
braced form is a block expression, `[k -> v, …]` is a map literal, and `[e, …]`
is a vector literal, both requiring at least one element. ddlint therefore
retires its earlier brace-group extension rather than codifying it. A block
becomes the distinct node `Expr::Block(BlockExpr)`, whose `statements` and
optional `value` describe every braced form without an exposed invariant;
`Expr::Group` stays reserved for parentheses. Inside braces `;` is a block
separator handled by the block parser, and a scoped parser state keeps it from
escaping into a control-flow or closure tail. `[]` is rejected in favour of the
upstream library constructors `vec_empty()` and `map_empty()`, and the
specification's brace and bracket type syntax is replaced by the library types
`Map<K, V>` and `Vec<T>`.
[ADR 006](adrs/adr-0006-block-expressions-and-collection-syntax.md) records
these decisions, the representation alternatives, and the divergences that
remain scheduled. This is pre-release syntax work: the specification records
the change and no migration guidance is provided.

Sequencing and rule-level `for` continue that alignment.
[ADR 0010](adrs/adr-0010-semicolon-sequencing-and-for-statements.md) records
that `;` is a block-item separator and nothing else; that a top-level `for`
takes upstream's atom header and lowers upstream's statement grammar into
rules; that a rule-body `for` is an expression clause declaring nothing for
later clauses; that an expression `for` has no guard and takes no postfix form;
and that `if` and `for` tails parse as terms. The statement tree is private and
transient, as upstream's is, so no statement node is added to the CST. Lowering
is a pure structural recursion whose lemmas are checked by tests and recorded
as not proved (section 2.6).

Relation declarations use the same CST-backed boundary. The `Relation` wrapper
models the declaration preamble with `RelationRole` (`Input`, `Output`, or
defaulted `Internal`), `RelationKind` (`Relation`, `Stream`, or `Multiset`), and
`RelationBody` (`Fields` or `ElementType`). The `role()` and `kind()` methods
are the canonical typed accessors; `role_keyword_present()` and
`kind_keyword_present()` preserve explicit role and kind keyword presence.
Existing `is_input()` and `is_output()` helpers remain as derived ergonomics
for lint rules that only need role predicates. `Relation::primary_key()` adds
typed access to the single lowercase binder and the required expression through
`PrimaryKey`, `PrimaryKeyBinder`, and `PrimaryKeyExpression`, without adding a
CST node. The span scanner and the accessor share the acceptance rules in
`primary_key_clause` and the case policy in `ident_case`, so they accept
exactly the same clauses; a malformed clause reports `D-REL-007`, exposes no
relation, and cannot leak tokens to later scanners. Import declarations use the
upstream `modname` alias form: any case and an optional `::` scope, with
malformed imports rejected and their line skipped. ADR-002 records this
syntax-layer modelling decision, its amendment for primary-key expression
access, and its boundary with the semantic layer expected by ADR-001.

### 2.1. Defining the DDlog `SyntaxKind`

Following the established `rowan` pattern, the grammar of the DDlog language
must be encoded into a `SyntaxKind` enum.[^2] This enum serves as the set of
type tags for every possible element in the syntax tree. It will include
variants for all terminals (tokens like identifiers, keywords, and
punctuation), along with non-terminals (nodes representing language constructs
like relations, rules, and expressions).

A crucial aspect of this enum is its machine representation. It must be defined
with `#[repr(u16)]` and derive the `FromPrimitive` and `ToPrimitive` traits
from the `num-derive` crate[^7]. This is because `rowan`'s internal
`GreenNode`s are untyped and use a `rowan::SyntaxKind`, which is a newtype
wrapper around a `u16`, for their type tags. These derivations provide a safe
and efficient mechanism to convert between the strongly typed `SyntaxKind` enum
and `rowan`'s generic `u16` representation.[^2] A special

`N_ERROR` variant will also be included to represent locations in the tree
where the parser encountered a syntax error but was able to recover.

An example of this enum's definition would be:

```rust,no_run
use num_derive::{FromPrimitive, ToPrimitive};

#
#[repr(u16)]
enum SyntaxKind {
    // Tokens (terminals)
    T_COMMENT,          // A line or block comment
    T_WHITESPACE,       // One or more whitespace characters
    T_IDENT,            // An identifier, like a relation or variable name
    T_STRING_LIT,       // A string literal
    T_NUMBER,           // A numeric literal
                        // decimal, floating-point, hex, binary, or octal
    T_LPAREN,           // '('
    T_RPAREN,           // ')'
    T_LBRACE,           // '{'
    T_RBRACE,           // '}'
    T_COLON,            // ':'
    T_COMMA,            // ','
    T_DOT,              // '.'
    T_IMPLIES,          // ':-'
    K_INPUT,            // 'input' keyword
    K_OUTPUT,           // 'output' keyword
    K_RELATION,         // 'relation' keyword
    K_IMPORT,           // 'import' keyword

    // Nodes (non-terminals)
    N_ROOT,             // The root of the file
    N_IMPORT_STMT,      // An import statement
    N_TYPED_IDENT,      // An identifier with a type, e.g., `x: u32`
    N_RELATION_DECL,    // A full relation declaration
    N_ATOM,             // An atom, e.g., `MyRel(x, "foo")`
    N_RULE,             // A full rule, with a head and body
    N_RULE_BODY,        // The list of literals after ':-'

    // Special
    N_ERROR,            // A node representing a parsing error
}
```

To complete the integration with `rowan`, the `rowan::Language` trait must be
implemented for a newtype that wraps the project’s `SyntaxKind`. This trait
acts as the bridge, with its `kind_from_raw` and `kind_to_raw` methods using the
`FromPrimitive` and `ToPrimitive` implementations to connect the specific
DDlog grammar to the generic `rowan` machinery.[^2]

### 2.2. Parser implementation strategy: leveraging `chumsky`

Assuming a pre-existing, lossless, error-recovering DDlog parser is not readily
available, one will be implemented using the `chumsky` parser-combinator
library.[^8]

`chumsky` is an ideal choice for building a linter's parser for several
compelling reasons.

First, its use of expressive combinators allows for the definition of a grammar
in a declarative, readable, and highly maintainable way. Complex parsers are
built by composing smaller, simpler, and reusable parsers, a methodology
analogous to using Rust's `Iterator` trait to build complex data processing
pipelines.[^8] This makes the parser easier to reason about, debug, and evolve
as the DDlog language itself changes.

Second, and most importantly for a linter, `chumsky` provides first-class,
flexible error recovery strategies out of the box.[^8] A linter is most
valuable when providing feedback on code as it is being written, which means
the code is frequently in a syntactically invalid state. A traditional parser
would fail at the first error, rendering the linter useless.

`chumsky`'s recovery strategies, however, allow the parser to recognize an
error, encapsulate the invalid tokens into a special error node, and then
resynchronize its state by looking ahead for a known-good token (like a
semicolon, a closing brace, or the start of the next keyword). It can then
continue parsing the rest of the file. This resilience is `chumsky`'s most
critical feature for this project.

Finally, `chumsky` is designed for high performance. It includes an internal
optimizer that leverages Generic Associated Types (GATs) to fuse and optimize
the parser's structure, and it supports zero-copy parsing to minimize
allocations.[^8]

The output of the `chumsky`-based parser will not be a conventional abstract
syntax tree. Instead, it will be designed to directly construct a
`rowan::GreenNode`, which is the precise input required by the linter's core
engine. This direct-to-CST parsing avoids an intermediate allocation and
translation step, further improving performance.

### 2.3. The symbiotic relationship between parser and linter

The utility of a linter is directly proportional to the quality of its parser's
error recovery. This creates a powerful, symbiotic relationship between the
parsing pipeline and the end-user's experience. A parser that halts on the
first syntax error relegates the linter to a batch-mode tool, useful only on
complete, correct programs. In contrast, a parser with robust error recovery
transforms the linter into an interactive assistant, providing continuous value
in the most common use case: reviewing code as a developer is actively writing
it.

Consider the typical workflow of a developer using an IDE with an integrated
linter. The code is in a constant state of flux and is syntactically invalid
more often than not. If the developer introduces a typo in one rule, a
traditional, non-recovering parser would stop, report a single "syntax error"
message, and provide no further information. The linter would receive no syntax
tree to evaluate and would be silent about potential issues in other, perfectly
valid rules within the same file.

A parser built with `chumsky`'s recovery strategies fundamentally changes this
dynamic.[^8] When it encounters the same typo, it does not halt. Instead, it
performs a series of actions:

1. It recognizes that the current token stream does not match any valid grammar
   production.

2. It emits an `N_ERROR` node into the CST, wrapping the invalid tokens to
   signify that this part of the tree is broken.

3. It invokes a recovery strategy, such as skipping tokens until it finds the
   beginning of the next `relation` or `import` keyword.

4. Once resynchronized, it resumes parsing as normal.

The result is that the linter's engine receives a *complete* CST for the entire
file. This tree contains valid subtrees for all the correctly written code,
interspersed with `N_ERROR` nodes that mark the locations of syntax errors. The
linter's rule runner can then traverse this tree, examining all the valid nodes
and simply skipping over the `N_ERROR` nodes.

This elevates the user experience from frustrating to empowering. The developer
receives immediate feedback not only on the syntax error they just introduced
but also on all the correct code in the rest of the file. A typo in one rule no
longer blinds the linter to a logical error in another. This makes the choice of
`chumsky` not merely an implementation detail of the parser, but a strategic
investment in the core usability and value proposition of the entire linting
tool. It enables the linter to function as a helpful "co-pilot" during
development, rather than a rigid "gatekeeper" that only runs after the fact.

### 2.4. Split parser crate architecture

ADR-001 introduces a split parser library so the parser can serve both `ddlint`
and compiler-facing consumers such as `telephone` without forcing either
consumer through an ill-fitting API. The split keeps the CST-first architecture
intact while making the public contracts explicit.

The target crate boundaries are:

- `ddlog-syntax`: the lossless syntax layer. This crate owns tokenization,
  `SyntaxKind`, token-stream helpers, span scanners, CST construction, typed
  CST wrappers, and parse-stage diagnostics tied directly to source fidelity.
- `ddlog-sema`: the semantic layer. This crate owns the typed, owned program
  model, semantic validators, dependency extraction entrypoints, and
  compiler-facing semantic facts such as rule shapes, aggregations,
  stratification metadata, and provenance.
- `ddlog-parser`: the compatibility and orchestration layer. This crate owns
  high-level parse entrypoints that coordinate syntax and semantic phases while
  providing temporary migration shims for existing call sites.

The dependency rule must remain acyclic and explicit:

- `ddlog-syntax` must not depend on `ddlog-sema`, `ddlog-parser`, `ddlint`, or
  `telephone`.
- `ddlog-sema` may depend on `ddlog-syntax` for syntax-derived provenance and
  source mapping types, but not on consumer crates.
- `ddlog-parser` may depend on `ddlog-syntax` and `ddlog-sema`, but it must not
  absorb consumer-specific lint or compiler policy.
- `ddlint` should consume `ddlog-syntax` for CST-first lint and autofix work,
  using `ddlog-parser` only where orchestration helpers materially reduce
  migration cost.
- `telephone` should consume `ddlog-sema` and `ddlog-parser`, not raw
  `ddlog-syntax` internals, for compiler-facing workflows.

This structure preserves the linter's need for trivia-preserving syntax while
stopping compiler consumers from depending on CST-string extraction and
reparsing.

### 2.5. Cross-crate contracts and migration invariants

This document is the design-level source for the target crate boundaries and
public contracts. `docs/parser-implementation-notes.md` is the worked
implementation guide for mapping today's in-crate modules onto those targets
and recording migration-time non-regression constraints.

The split parser library succeeds only if the new public surfaces are treated
as contracts rather than incidental module boundaries.

The core contracts are:

- Stable diagnostics: all public diagnostics must expose `code`, `message`,
  `span`, `severity`, and `stage`, where `stage` distinguishes parse and
  semantic failures without leaking internal implementation types.
- Provenance: semantic nodes must retain source mappings back to the lossless
  syntax layer for rule heads, body terms, aggregations, attributes, and
  adornments, so diagnostics and later rewrites remain explainable. For symbol
  records specifically, coarse declaration or literal provenance must stay
  distinct from any precise identifier-token span used for diagnostics.
- Semantic model completeness: `ddlog-sema` must expose typed structures for
  constructs that downstream planners care about, including joins, filters,
  projections, aggregations, recursion boundaries, and semantic facts such as
  keys, relation kinds, and stratification.
- Determinism: semantic traversal, exported collections, and planner-handoff
  serialization must have stable ordering suitable for dependency analysis,
  canonical planning, and cache-key derivation.
- Compatibility facade discipline: migration shims belong only in
  `ddlog-parser`, and every shim must carry a deprecation target release and a
  tracked removal issue.
- Ownership and approval: `ddlog-syntax`, `ddlog-sema`, and `ddlog-parser`
  each need explicit maintainers, and changes to shared contracts require joint
  review as described in ADR-001.

Before the split is considered complete, the documentation set must also
include a planner-handoff note describing the exported semantic types,
invariants, deterministic ordering rules, provenance expectations, and at least
one worked example of lowering a parsed rule into planner-facing data.

Detailed execution sequencing for this work lives in `docs/roadmap.md` items
`2.7` through `2.10`.

### 2.6. Top-level `for` statements and their lowering

Upstream keeps no statement in its syntax tree: `decl` parses one statement and
passes it through `convertStatement`, keeping only the resulting rules. ddlint
follows that split. `src/parser/expression/statement/` parses one statement
into a private, transient tree; `src/parser/top_level_for/lowering.rs` lowers
it with the `convertStatement` equations; and the program exposes only the
lowered `SemanticRule`s, which carry the statement's index, its span, and one
spanned term per contributed clause. The statement's tokens remain children of
`N_DATALOG_PROGRAM`, so the CST stays lossless without inventing a node
upstream does not have.

Statements are located before the other span scanners run, because a statement
body may begin with a bare atom on its own line and a declaration may follow a
statement on the same line. The pre-scan accepts a `for` at delimiter depth
zero and at a line start; the relation scanner skips statement spans, and both
the relation scanner and the rules scanner treat a statement's end as a line
boundary.

The abstract model is a finite tree `S` of `For`, `If`, `Match`, `Assign`,
`Block`, `Skip`, and `Insert`. A rule is a head, an optional location, and a
term list of `Lit(binder?, atom)`, `Cond(e)`, and `Asg(p, v)`. The lowering is
a path enumeration: each insert leaf prepends the terms contributed by its
ancestors, in source order. The following lemmas are recorded as the contract:

- `L-LOWER`: `lower(S)` equals the declarative `spec(S)` for every well-formed
  `S`.
- `L-COUNT`: `|lower(S)|` equals the number of insert leaves; `Skip` and an
  empty block yield none, and an else-less `If` yields only its then-leaves.
- `L-PREFIX`: for a `for` node, every lowered rule begins with its literal and
  guard terms, and the remainders are exactly the lowering of its body.
- `L-EXCL`: every rule from an `if` then-branch carries its condition and every
  rule from the else-branch carries its negation; a `match` arm filter maps
  exactly one arm to `true`, preserving first-match semantics.

Erasing every `SemanticBodyTerm::Assignment` to `Condition(p = v)` reproduces
upstream's `RHSCondition` term for term. These lemmas are checked by
`src/parser/tests/rules/top_level_for_props/` (a 2048-case generated comparison
against an independent specification, a direct-lowering property with an
explicit-stack oracle, and a deterministic 2,048-draw sample that asserts every
form and every parent/child pair occurs at least ten times) and by the equation
table and snapshots. They are not proved in this item.

The design **recommends** a machine-checked proof of all four lemmas over the
abstract statement model, tracked as roadmap item 3.3.7 and bridged through the
proof lane added by roadmap item 3.3.6. The proof must establish the lowering
recursion itself rather than restate the property. Plan decision `SF-D9`
(accepted by the user) defers it because the production kernel works over
`Expr`, `String`, and `Box`, which Verus handles poorly, and hosting `verus!`
in production would add the `vstd` dependency the plan forbids; the proof
should be written once the lowering kernel is reshaped as an index arena
suitable for that bridge.

Known limitation: the statement scope declares each binder once, by name, as
`SF-D7` records. Two nested loops that bind the same name are therefore one
symbol, and a rule can resolve a binder from a loop that is not on its own
path. Upstream's full lexical-scope model, which distinguishes shadowed binders
and path visibility, is roadmap item 3.3.5; this item keeps the simpler model
so that one binder used by several lowered rules is reported once.

## 3. The rule ecosystem: definition, configuration, and management

The true power, and the resulting utility, of a linter are derived from its set
of rules. A well-designed rule ecosystem is one that is easy for contributors
to extend, simple for users to configure, and logically organized. This section
details the anatomy of a lint rule, the tools for its creation, and the initial
catalogue of rules to be implemented.

### 3.1. Anatomy of a lint rule

Each lint rule in `ddlint` will be a self-contained unit, implemented as a Rust
`struct`. This `struct` will be responsible for its own logic and metadata by
implementing the two core rule traits.

The `Rule` trait serves as the metadata provider. Every rule must implement it
to provide essential, self-describing information that the linter engine uses
for organization, configuration, and documentation. The required methods are
`name()`, `group()`, `docs()`, and `default_level()`.[^2] This ensures that
every rule is programmatically identifiable, its default severity is available
for configuration and rule listing, and its purpose is discoverable without
needing to read its source code.

The `CstRule` trait contains the analytical logic. Its methods, such as
`check_node(&self, node: &SyntaxNode, ctx: &RuleCtx, diagnostics: &mut Vec<LintDiagnostic>)`,
will be called by the runner during the CST traversal. Inside these methods,
the rule will inspect the provided `SyntaxNode`, use the `RuleCtx` to access
file-level information or configuration, and append any discovered issues to
the diagnostics sink. This design keeps the logic for each rule encapsulated
and testable in isolation.

The current implementation for roadmap items `3.1.1` and `3.1.2` lives in
`src/linter/rule/mod.rs` and defines the following public contracts:

```rust,no_run
pub enum RuleLevel {
    Allow,
    Hint,
    Warn,
    Error,
}

pub trait Rule {
    fn name(&self) -> &'static str;
    fn group(&self) -> &'static str;
    fn docs(&self) -> &'static str;
    fn default_level(&self) -> RuleLevel { RuleLevel::Warn }
}

pub trait CstRule: Rule + Send + Sync {
    fn target_kinds(&self) -> &'static [SyntaxKind];

    fn check_node(
        &self,
        node: &SyntaxNode<DdlogLanguage>,
        ctx: &RuleCtx,
        diagnostics: &mut Vec<LintDiagnostic>,
    ) { /* default no-op */ }

    fn check_token(
        &self,
        token: &SyntaxToken<DdlogLanguage>,
        ctx: &RuleCtx,
        diagnostics: &mut Vec<LintDiagnostic>,
    ) { /* default no-op */ }
}

pub enum RuleConfigValue {
    Bool(bool),
    Integer(i64),
    String(String),
}

pub type RuleConfig = BTreeMap<String, RuleConfigValue>;

pub struct RuleCtx {
    source_text: Arc<str>,
    ast_root: crate::parser::ast::Root,
    config: RuleConfig,
}

impl RuleCtx {
    pub fn new(
        source_text: impl Into<Arc<str>>,
        ast_root: crate::parser::ast::Root,
        config: RuleConfig,
    ) -> Self;

    pub fn from_parsed(
        source_text: impl Into<Arc<str>>,
        parsed: &crate::Parsed,
        config: RuleConfig,
    ) -> Self;

    pub fn source_text(&self) -> &str;
    pub fn ast_root(&self) -> &crate::parser::ast::Root;
    pub fn cst_root(&self) -> &SyntaxNode<DdlogLanguage>;
    pub fn config(&self) -> &RuleConfig;
    pub fn config_value(&self, key: &str) -> Option<&RuleConfigValue>;
    pub fn config_bool(&self, key: &str) -> Option<bool>;
    pub fn config_int(&self, key: &str) -> Option<i64>;
    pub fn config_string(&self, key: &str) -> Option<&str>;
}
```

`RuleCtx` now provides the three context channels required by roadmap item
`3.1.2`: full source text, typed AST/CST access, and per-rule configuration.
`LintDiagnostic` remains lightweight, so later milestones can extend reporting
behaviour without redefining the core trait boundaries.

`CstRuleStore` (roadmap item `3.1.3`) is the central registry that maps
`SyntaxKind` values to `CstRule` implementations.  Each registered rule is
wrapped in `Arc<dyn CstRule>` so that rules targeting multiple syntax kinds
share a single allocation rather than being duplicated.  During CST traversal,
the rule runner queries the store with the current element's `SyntaxKind` and
receives back only the interested rules, providing O(1) dispatch.  The
implementation lives in `src/linter/store.rs` and is re-exported from
`crate::linter`.

```rust,no_run
pub struct CstRuleStore {
    rules: Vec<Arc<dyn CstRule>>,
    by_kind: HashMap<SyntaxKind, Vec<Arc<dyn CstRule>>>,
}

impl CstRuleStore {
    pub fn new() -> Self;
    pub fn register(&mut self, rule: Box<dyn CstRule>) -> &mut Self;
    pub fn rules_for_kind(&self, kind: SyntaxKind) -> &[Arc<dyn CstRule>];
    pub fn all_rules(&self) -> &[Arc<dyn CstRule>];
    pub fn len(&self) -> usize;
    pub fn is_empty(&self) -> bool;
}
```

`Runner` (roadmap item `3.1.4`) is the visitor-based parallel rule runner that
connects the store, context, and rule traits into a functioning execution
pipeline.  It dispatches rule evaluations across a `rayon` thread pool for
concurrent execution.  Because `rowan`'s `SyntaxNode` and `SyntaxToken` are
`!Send + !Sync` (they use `Rc` and thread-local allocators), the runner employs
a per-rule parallelism strategy: each `rayon` task clones the shared `GreenNode`
(`Send + Sync + Clone`), constructs a thread-local red tree via
`Root::from_green()`, and walks it independently.  Diagnostics are sorted by
`(span.start, span.end, rule_name)` before being returned, ensuring
deterministic output regardless of thread scheduling.  The implementation lives
in `src/linter/runner.rs` and is re-exported from `crate::linter`.

```rust,no_run
pub struct Runner<'a> {
    store: &'a CstRuleStore,
    green: GreenNode,
    source_text: Arc<str>,
    config: RuleConfig,
}

impl<'a> Runner<'a> {
    pub fn new(
        store: &'a CstRuleStore,
        source_text: impl Into<Arc<str>>,
        parsed: &Parsed,
        config: RuleConfig,
    ) -> Self;

    pub fn run(&self) -> Vec<LintDiagnostic>;
}
```

### 3.2. A declarative macro for rule creation (`declare_lint!`)

To streamline the development of new rules, reduce boilerplate, and improve the
overall developer experience for linter contributors, the project will
implement a declarative macro named `declare_lint!`. This approach is heavily
inspired by the successful use of a similar macro in `rslint_core`.[^2]

The `declare_lint!` macro abstracts away the repetitive parts of rule
definition. A developer provides the rule documentation (written as standard
Rust doc comments), a `PascalCase` struct name, an explicit kebab-case rule
name, the rule group, the built-in severity level, the target `SyntaxKind`
values, and optional `check_node` and `check_token` handlers. The macro then
expands this concise definition into a zero-state rule struct plus complete
`impl Rule` and `impl CstRule` blocks.

Rule severity is now a first-class metadata concept exposed through
`Rule::default_level() -> RuleLevel`. The macro's
`level: allow | hint | warn | error` input maps directly onto that enum, which
keeps the metadata usable for future rule listing, explanation, and
configuration surfaces.

An example of how a developer would define a new rule using this macro is as
follows:

```rust,no_run
use ddlint::{SyntaxKind, declare_lint};
use ddlint::linter::LintDiagnostic;

declare_lint! {
    /// ## What it does
    /// Flags every relation declaration.
    pub RelationExample {
        name: "relation-example",
        group: "style",
        level: warn,
        target_kinds: [SyntaxKind::N_RELATION_DECL],
        fn check_node(&self, node, _ctx, diagnostics) {
            diagnostics.push(LintDiagnostic::new(
                self.name(),
                "relation declaration seen",
                node.text_range(),
            ));
        }
    }
}
```

The explicit `name` field is intentional. Stable declarative macros cannot
reliably convert a `PascalCase` Rust type name into the linter's required
kebab-case rule identifier, so the caller provides the canonical rule name
directly.

The handler syntax is also deliberate: the macro accepts identifier names for
the node or token, context, and diagnostics variables, then supplies the
concrete types in the generated method signature. This keeps invocations short
while still producing fully typed `impl CstRule` methods.

This macro dramatically lowers the barrier to entry for contributing new rules.
It lets developers focus on the analysis logic rather than the ceremony of
trait implementations. This encourages community involvement and accelerates
the growth of the linter's rule set.

### 3.2.1. Semantic model for symbol tables and scope resolution

The linter's CST traversal is not enough on its own for rules such as
`unused-relation`, `unused-variable`, or `shadowed-variable`. Those rules need
an owned semantic view of declarations, bindings, and uses that is stable
across worker threads and independent of `rowan`'s `!Send` syntax handles.

The implementation therefore builds a shared `SemanticModel` once per lint run
and passes it to rules through `RuleCtx`. The runner computes the model up
front, wraps it in `Arc`, and reuses that immutable value across all rule
executions.

The semantic model records:

- top-level declarations for relations, functions, and types;
- rule-local bindings introduced by rule heads, assignment patterns, and
  `for`-loop patterns;
- explicit scope records with parent links; and
- relation and variable use sites together with a final resolution result and
  use-site provenance.

Relation use-site provenance is part of the contract for correctness rules:

- rule-head relation atoms are recorded as write sites;
- rule-body atoms are recorded as read sites; and
- `for` iterable and guard relation atoms are recorded as read sites.

This distinction is what allows `unused-relation` to warn on head-only sink
relations while still treating resolved body, iterable, and guard references as
genuine reads.

`unused-variable` relies on the same semantic model. It evaluates every
`RuleBinding` symbol introduced by a rule head, assignment pattern, or
`for`-loop pattern, and it treats a binding as used only when semantic
resolution maps a `UseKind::Variable` site back to that exact symbol. The
wildcard `_` remains an explicit ignore and is never recorded as a
warning-eligible binding.

Each `Symbol` now carries two related provenance fields:

- `span` remains the existing coarse provenance used for debugging, maps, and
  ownership; it points at the enclosing declaration, rule, or body term that
  introduced the symbol.
- `name_span` is an additive optional field that points at the precise
  identifier token when semantic collection had CST access to capture it.

Rules such as `unused-variable` should prefer `name_span` for diagnostic
highlighting and fall back to `span` only when precise token provenance is not
available, such as parse-time `SemanticRule` values that retain only lowered
expressions plus a coarse source span. The semantic model deliberately stays on
the `Span` side of that boundary; conversion into diagnostic `rowan::TextRange`
values happens in the linter layer through one shared boundary helper in
`src/linter/span_utils.rs`. This keeps a single conversion point, rather than
per-rule glue, for correctness diagnostics.

Resolution is deliberately tri-state:

- `Resolved(symbol)` means the use mapped to one concrete symbol.
- `Unresolved` means no visible symbol matched the use.
- `Ignored` is reserved for names that should not participate in normal unused
  or shadowing checks, such as `_`.

The first implementation stage supports three scope shapes:

- the program scope;
- one scope per syntactic `Rule` or parse-time `SemanticRule`; and
- nested child scopes for `for`-loop bodies.

Rule-body ordering is part of the semantic contract. Head bindings are visible
from the start of a rule scope. Assignment bindings become visible only after
their introducing literal. `for`-loop bindings are visible only inside the loop
body scope and do not escape to later top-level literals.

This pass consumes both AST-backed rules and parse-time `SemanticRule` values
from top-level `for` desugaring, so the semantic view matches the parser's
existing rule surface. Provenance is retained through coarse source spans on
declarations and on the enclosing literal or rule site for rule-local facts,
with precise identifier-token spans captured additively when CST access exists.

#### Planned change: upstream lexical scopes

The model above treats rule-head bindings as visible from the start of the rule
scope, so a head occurrence counts as a declaration. A body assignment to the
same name declares a later binding that shadows the head: the assignment's own
right-hand side still resolves to the head, because the binding becomes visible
only after the literal that introduces it, while later uses resolve to the
assignment. Upstream DDlog instead declares variables in body clauses and
treats head occurrences as uses, which is why
`Out(x) :- In(z), var x = 1, Sink(x).` declares `x` in the second clause.
Aligning the model is scheduled as roadmap items 3.3.5 and 3.3.6, with the
upstream scoping rules recorded as a target in
[specification section 8.1](./differential-datalog-parser-syntax-spec-updated.md#81-variable-scoping-target),
and will be recorded in a separate decision record after the ADR-001 crate
split. Until then, rules must not rely on head-variable visibility as a settled
contract.

### 3.3. Initial lint rule catalogue

To provide clear scope for the initial implementation phases and to deliver
immediate value to users, the following catalogue of rules is proposed. This
list prioritizes correctness checks, followed by performance hints, and
stylistic suggestions, establishing a solid foundation of essential lints.

Table: DDLint rule catalogue and metadata.

<!-- markdownlint-disable MD013 --><!-- Table rows stay intact for
reviewability. -->

| Rule Name              | Group       | Default Level | Autofixable | Description                                                                                                                                                                                                                                       |
| ---------------------- | ----------- | ------------- | ----------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| unused-relation        | correctness | warn          | No          | Detects declared relations with no resolved read-like uses in rule bodies, `for` iterables, or `for` guards; rule heads count only as writes.                                                                                                     |
| unused-variable        | correctness | warn          | No          | Detects rule-local bindings from rule heads, assignment patterns, or `for` patterns that never receive a resolved variable use in the same rule; `_` is an explicit ignore, and diagnostics prefer precise identifier-token spans when available. |
| shadowed-variable      | correctness | warn          | No          | Detects when a variable binding in a literal shadows one from a preceding literal in the same rule body.                                                                                                                                          |
| recursive-negation     | correctness | error         | No          | Detects rules with recursion through negation, which leads to unsafe, non-monotonic programs.                                                                                                                                                     |
| inefficient-join-order | performance | hint          | No          | Evaluates rule bodies and suggests reordering atoms for a more efficient join plan, e.g., placing more restrictive literals first.                                                                                                                |
| superfluous-group-by   | performance | warn          | Yes         | Detects group_by clauses where the aggregation is trivial (e.g., grouping by all variables) and can be removed.                                                                                                                                   |
| consistent-casing      | style       | allow         | Yes         | Enforces a consistent casing style for relation and type identifiers (e.g., PascalCase) and variables (e.g., snake_case).                                                                                                                         |
| no-magic-numbers       | style       | allow         | No          | Flags the use of unnamed numeric literals in rule bodies where a named constant might be clearer.                                                                                                                                                 |

<!-- markdownlint-enable MD013 -->

This table serves as a concrete work breakdown for the engineering team and
clearly communicates the linter's initial capabilities and priorities to early
adopters.

## 4. User interface and configuration layer

The success of a developer tool depends heavily on its user interface. A
powerful analysis engine is of little use if it is difficult to configure, or
if its output is hard to understand. This section defines the command-line
interface (CLI) and configuration system for `ddlint`, designed to be intuitive
for new users while remaining powerful for advanced use cases.

### 4.1. CLI design

The primary user interaction with the linter will be through its command-line
binary, `ddlint`. The CLI will be built using the `clap` crate[^9], the
standard for robust argument parsing in the Rust ecosystem.

The current binary is still a placeholder. Roadmap items 5.1.1–5.1.4 own the
CLI parser and command execution; the configuration model and loader are
roadmap item 5.1.5. The application boundary belongs in the non-published
`ddlint-cli` package. It depends on the reusable `ddlint` library, while the
library remains free of CLI and configuration frameworks. ADR-0008 records this
boundary; ADR-0009 records the v0.12.0 dependency migration.

The core commands will be:

- `ddlint <FILES…>`: This is the default invocation. It will lint a list of
  specified files or directories, recursively searching for `.dl` files. It
  will respect ignore patterns and output diagnostics to standard error.

- `ddlint --fix <FILES…>`: This command performs the same linting process but
  will also apply any safe, automatic fixes suggested by the rules.

- `ddlint rules`: This utility command will list all available lint rules,
  printing their kebab-case name, the group they belong to, and their default
  severity level. This makes the linter's capabilities discoverable.

- `ddlint explain <RULE_NAME>`: This provides an integrated documentation
  system. It will print the detailed documentation for a specific rule, sourced
  directly from the doc comments in the `declare_lint!` macro.[^2] This allows
  users to understand a warning without leaving their terminal.

Key command-line arguments, and their flags, will include:

- `--format <compact|json|rich>`: Controls the output format. The `rich` format
  (default) will use `miette` for beautiful, annotated output. `json` will
  provide machine-readable output for integration with other tools, and
  `compact` will be a simpler, single-line format. The selected format is also
  configurable through the lint configuration namespace. The Clap argument is
  optional and declares no parser default; the configuration model supplies
  `rich` after lower-precedence sources have been loaded.

- `--config <PATH>` or `-c <PATH>`: Selects one configuration file,
  suppressing automatic discovery. A missing explicitly selected file is an
  error.

- `--no-ignore`: Disables the default ignore patterns (e.g., for `.git` or
  `target` directories), allowing all files to be processed. This and the file
  operands remain command-line-only.

`--fix` remains part of the planned CLI surface, but its implementation belongs
with the autofixing work in section 5.2. The CLI is not localized; help and
parse failures use clap's English messages. Named profiles are not offered. The
`rules` and `explain` commands have no configurable settings and will not load
configuration. The configuration namespace for the default lint command is
`[cmds.lint]` even though users invoke it as `ddlint <FILES...>`.

The behaviour of this CLI—including its arguments, exit codes, `stdout`, and
`stderr`—will be subject to rigorous integration testing. The `assert_cmd`
crate is purpose-built for this task, providing a fluent API to run the
compiled binary as a child process and assert on its results.[^10] Tests will
cover successful runs, failure on

`error`-level diagnostics, and the exact content of the output for various
scenarios.[^10]

### 4.2. The configuration file (`ddlint.toml`)

To provide persistent and project-specific configuration, `ddlint` will support
a TOML file named `ddlint.toml`. The application package uses the published
`ortho_config` v0.12.0 facade with its default features enabled.[^11] TOML is
the only file format enabled. JavaScript Object Notation 5 (JSON5) and YAML
remain optional features and are not enabled by the application. The root
library does not depend on OrthoConfig. The repository is an application that
builds on a pinned nightly, so no package declares a minimum supported Rust
version (MSRV); OrthoConfig's own floor is Rust 1.89.

The precedence order is defaults < files < environment < command line. The
application-owned `AppConfig` derives `OrthoConfig` and loads the nested
`[cmds.lint]` settings. A separate Clap DTO stores `--format` as an optional
value with no parser default, so it cannot mask file or environment values. The
configuration model supplies the effective `rich` default, and an explicit
`--format` value is applied last. No field uses `cli_default_as_absent`; a
future combined parser that declares a Clap default must use that attribute.
The application converts loaded values into validated settings before passing
domain values, such as `ddlint::linter::RuleLevel`, to library operations.

The environment prefix is `DDLINT_`. Nested keys use OrthoConfig's `__`
separator, so `DDLINT_CMDS__LINT__FORMAT=json` overrides the `format` setting
from a file. The `ignore_patterns` environment value uses a JSON array of
strings, for example `DDLINT_CMDS__LINT__IGNORE_PATTERNS='["target/"]'`.
Sibling variables under one parent deep-merge, including entries beneath
`[cmds.lint.rules]`; a parent path set both as a scalar and as an object is an
error rather than a silent winner. There are no legacy environment names or
configuration files to preserve. `extends` files use OrthoConfig's v0.12.0
single-parent TOML inheritance. A chain may name at most 64 files
(`MAX_EXTENDS_DEPTH`); a deeper chain is an error.

Automatic discovery uses OrthoConfig's first-wins policy in this order:

1. `--config` or `-c`, when explicitly supplied;
2. `DDLINT_CONFIG_PATH`, when non-empty;
3. the XDG Base Directory Specification (XDG) locations, including the user
   configuration home and configured system directories;
4. the platform's native application configuration directory, when available;
5. the home configuration locations; and
6. `ddlint.toml` in the current working directory.

The application-owned configuration type names `ddlint.toml` for application
configuration directories and the current project. OrthoConfig also checks
`.ddlint.toml` as a base-level dotfile in XDG, native, and home configuration
locations, including the home dotfile; it does not check `.ddlint.toml` in the
current project. Discovery does not walk parent directories. An absent
automatically discovered file is optional and leaves defaults in place. A
selected path is exclusive and required, so a missing or unreadable explicit
file is an actionable configuration error rather than a fallback to defaults.
The application therefore declares OrthoConfig's
`explicit_mode = "required_exclusive"` discovery policy: the legacy candidate
walk would treat an environment-selected path as just another optional
candidate, while the policy path applies the same required-and-exclusive rule to
`DDLINT_CONFIG_PATH` that the command-line selector already has. Automatic
discovery keeps the first-wins mode under either path.

Unknown configuration fields are rejected, except for the internal
`config_path` key emitted by OrthoConfig's generated configuration selector.
Configuration, file, environment, and merge errors are returned to the
application boundary; library code does not print or terminate the process.

### 4.3. Configuration file schema (`ddlint.toml`)

A clearly defined schema is essential for user documentation and for enabling
features like IDE autocompletion. The `ddlint.toml` file will be structured to
be simple and extensible. The following table specifies the initial schema.

<!-- markdownlint-disable MD013 --><!-- Table rows stay intact for
reviewability. -->

| Key                             | Type             | Default                        | Description                                                                        |
| ------------------------------- | ---------------- | ------------------------------ | ---------------------------------------------------------------------------------- |
| `extends`                       | String           | (none)                         | Parent file; child values override it.                                             |
| `[cmds.lint]`                   | Table            | (empty)                        | Settings for the default lint command.                                             |
| `[cmds.lint].format`            | String           | `"rich"`                       | Output mode: `"compact"`, `"json"`, or `"rich"`.                                   |
| `[cmds.lint].ignore_patterns`   | Array of Strings | `".git/", "build/", "target/"` | Glob patterns ignored unless `--no-ignore` is supplied.                            |
| `[cmds.lint.rules]`             | Table            | (empty)                        | Severity overrides indexed by kebab-case rule name.                                |
| `[cmds.lint.rules].<rule-name>` | String           | (rule default)                 | Severity: `"allow"`, `"hint"`, `"warn"`, or `"error"`; unknown names are rejected. |

<!-- markdownlint-enable MD013 -->

For example:

```toml
[cmds.lint]
format = "json"
ignore_patterns = [".git/", "target/", "generated/"]

[cmds.lint.rules]
"unused-relation" = "warn"
"unused-variable" = "error"
```

Rule-specific option tables may be added when a rule exposes configurable
options. Until then, unknown fields and rule names are rejected.

### 4.4. Logging

The parser emits warnings using the [`log`](https://docs.rs/log/) crate. No
logger is initialized by default. A consuming binary should call a logger setup
routine early in `main` to surface these messages. One convenient option is
[`env_logger`](https://docs.rs/env_logger/):

```rust,no_run
fn main() {
    // Cargo.toml: env_logger = "0.11"
    env_logger::init();
    // run ddlint or the application logic
}
```

Set the `RUST_LOG` environment variable to control verbosity. For example,
`RUST_LOG=warn` displays warnings while suppressing debug output.

## 5. Advanced features: diagnostics and automated fixes

The core value of a linter is delivered through its diagnostics and its ability
to help the user fix the identified problems. This section details the
implementation of a state-of-the-art diagnostic system and a safe, reliable
autofixing mechanism, which together form the linter's primary user-facing
features.

### 5.1. Implementing rich diagnostics with `miette`

All user-facing diagnostic output will be generated using the `miette`
library.[^5]

`miette` enables the transition from simple, single-line error messages to a
rich, contextual, and highly readable diagnostic experience, similar to that of
the Rust compiler itself.[^12]

The implementation will leverage several key `miette` features:

- **Annotated Snippets**: The most powerful feature of `miette` is its ability
  to display snippets of the user's source code with annotations. Using the
  `SourceSpan` and `SourceCode` types, the linter will pinpoint the exact
  location of an issue, highlighting the relevant code with contrastive
  underlines and labels.[^5] This is made possible by the

  `rowan` CST, which preserves the necessary byte-offset information.

- **Labels and Hints**: A single diagnostic can have multiple labels. This will
  be used to provide richer context. For example, a `shadowed-variable` warning
  can have one label on the new, shadowing variable and a second "note" label
  on the original variable's definition, showing the user exactly what is being
  shadowed and where it came from.

- **Error Codes and URLs**: Every rule will have a unique code (e.g.,
  `correctness::unused-relation`). This code will be included in the diagnostic
  output. Furthermore, `miette` supports embedding URLs in diagnostics, which
  become clickable links in modern terminals.[^5] This feature will be used to
  link each diagnostic directly to the rule's online documentation page,
  allowing a user to go from a warning in their terminal to a detailed
  explanation with a single click.

- **Custom Theming**: `miette`'s appearance is customizable via themes.[^5] This
  allows the linter's output to be styled with a distinctive theme palette,
  potentially matching the branding of DDlog or allowing users to select themes
  for accessibility.

To integrate this, the linter's internal `Diagnostic` struct will be designed
to be easily and losslessly convertible into a `miette::Diagnostic`. The
`RuleCtx` will provide the rule logic with all the necessary components: the
`SourceCode` (the full text of the file) and the `SourceSpan` for any node or
token in the CST.

### 5.2. The autofixing mechanism

For rules that are marked as `Autofixable` in the rule catalogue, the linter
will be able to not only report the problem but also apply a suggested fix
automatically when run with the `--fix` flag.

The implementation of this feature must be carefully designed to work with the
immutable `rowan` tree and the parallelized rule runner. The core data
structure for a fix, called a "suggestion," consists of a `TextRange` (the
slice of the original source text to be replaced) and a `String` (the new text
to insert).

The autofixing workflow will proceed as follows:

1. During the parallel linting phase, rules that can be autofixed will, in
   addition to generating a diagnostic, also generate an associated fix
   suggestion. These suggestions are collected by the runner alongside the
   diagnostics.

2. The runner does not modify the code during this phase. This is critical
   because applying a fix in-place would invalidate the text ranges for all
   other nodes, making parallel execution impossible.

3. After the parallel run is complete, and after all suggestions have been
   collected, the runner checks if the `--fix` flag was provided.

4. If it was, the runner first filters the suggestions to ensure there are no
   overlapping fixes, as applying two fixes to the same piece of code is
   ambiguous and unsafe. In case of conflicts, no fixes are applied for the
   conflicting range.

5. The runner then applies the safe, non-overlapping suggestions to the source
   text buffer. To ensure that applying one fix does not invalidate the
   position of the next, the fixes are applied in reverse order, from the end
   of the file to the beginning.

6. Finally, the modified text buffer is written back to the original file on
   disk.

### 5.3. The "trust, but verify" principle of autofixing

Autofixing is an immensely powerful feature, but it is also inherently
dangerous. A bug in the fixing logic can silently corrupt a user's source code,
leading to a catastrophic loss of trust in the tool. Therefore, testing
autofixable rules demands an exceptionally rigorous strategy, one that goes
beyond simply testing the diagnostic output. It must validate the correctness
of the code transformation itself.

This leads to a "dual snapshot" testing approach. For any autofixable rule, two
distinct types of tests are required. The first is the standard diagnostic
test: run the linter on a piece of incorrect code and use `insta` to create a
snapshot of the `miette` diagnostic message that is produced. This verifies
that the problem is reported correctly.

The second, more critical test verifies the fix itself. This test will be
structured as follows:

1. A test function defines an input DDlog program as a string.

2. It programmatically invokes the linter's core logic with the `--fix` flag
   enabled on this input string.

3. It captures the *modified* source code string that results from the
   autofixing process.

4. It uses `insta::assert_snapshot!` to assert this modified string against a
   stored snapshot.

Developers implementing a new fix follow an intentionally seamless workflow.
The first time they run this new test, it will fail because no snapshot exists.
`insta` will save the transformed code into a `.snap.new` file.[^6] The
developer then uses

`cargo insta review` to examine the proposed change. If the code transformation
is correct, they accept it, and it becomes the new, approved snapshot. From
that point forward, any future refactoring of the autofix logic that
accidentally changes the output of the transformation will cause the snapshot
test to fail, immediately catching the regression.

This dual-snapshot strategy—one for the diagnostic message and one for the
resulting code—creates a robust safety net. It allows developers to implement
and refactor complex code transformations with a high degree of confidence,
knowing that any deviation from the verified, correct output will be caught
automatically by the Continuous Integration (CI) system.

## 6. A comprehensive testing and validation strategy

A linter is a compiler-like tool, and its correctness, reliability, and
performance are paramount. A bug in a linter can lead to incorrect warnings,
missed errors, or, in the worst case, corruption of user code via faulty
autofixes. To ensure the highest level of quality, a multi-layered testing
strategy will be employed, covering every component of the system from
individual rule logic to the final command-line binary.

### 6.1. Unit testing individual rules

The foundation of the testing pyramid is the unit test. Each lint rule's logic
will be tested in isolation to verify its correctness. A testing harness will
be developed to facilitate this. This harness will consist of a helper function
that takes a string of DDlog code and the specific rule to be tested as input.
It will then execute the full parsing and linting pipeline but *only* for that
single rule, returning the list of diagnostics it produced.

Each rule will have test cases covering both positive and negative scenarios.
For example, for the `unused-relation` rule, there would be a
`test_unused_relation_positive` case with an unused relation that asserts a
diagnostic is produced, and a `test_unused_relation_negative` case where all
relations are used, which asserts that no diagnostics are produced. This
granular level of testing ensures that the core logic of each rule is sound
before it is integrated into the larger system.

### 6.2. Snapshot testing diagnostic output with `insta`

To ensure that the user-facing output of the linter is correct, consistent, and
does not degrade over time, snapshot testing will be used extensively. This is
particularly critical for validating the rich, multi-line output with `miette`
emphasis styling, as this output is difficult to test with traditional string
assertions.

The `insta` crate is the de-facto standard for snapshot testing in the Rust
ecosystem and will be the primary tool for this purpose.[^6] The testing
workflow will involve creating a suite of small DDlog code snippets. Each
snippet is designed to trigger one or more specific diagnostics. A test
function will run the linter on a snippet and capture the resulting diagnostic
string. This string is then asserted against a stored reference value (the
"snapshot") using a macro like

`insta::assert_snapshot!` or `insta::assert_debug_snapshot!`.[^6]

When a diagnostic's output is changed (for instance, to improve its wording),
the corresponding snapshot test will fail. The developer can then use the
`cargo insta review` command-line tool to interactively inspect the difference
between the old and new output. If the change is intentional and correct, they
can approve it with a single keystroke, updating the snapshot file for future
test runs.[^6] This workflow makes maintaining a large suite of complex
diagnostic tests manageable and robust.

### 6.3. Integration testing the CLI with `assert_cmd`

The final layer of testing involves treating the compiled `ddlint` binary as a
black box and testing its end-to-end behaviour from the command line. This
ensures that all components—argument parsing, configuration file loading, file
discovery, linting, and output formatting—work together correctly.

The `assert_cmd` crate is the ideal tool for this, providing a fluent and
expressive API for orchestrating and asserting on command-line processes.[^10]
Integration tests will be written in the

`/tests` directory of the crate, which is standard practice for testing a
binary's public interface.[^13]

These integration tests will cover a wide range of scenarios:

- Verifying that the linter exits with a success code when run on valid files or
  files with only `warn`-level issues (`.assert().success()`).

- Verifying that the linter exits with a failure code when it encounters an
  `error`-level diagnostic (`.assert().failure().code(1)`).[^10]

- Asserting on the exact content of `stdout` and `stderr` to ensure the correct
  diagnostics are printed in the correct format.

- Testing the full matrix of CLI arguments, such as `--format=json` or
  `--no-ignore`.

- Verifying that configuration files (`ddlint.toml`) are correctly located and
  that their settings properly override the defaults.

- Testing file system interactions, such as the behaviour of the `--fix` flag,
  likely in combination with a crate like `assert_fs` for creating temporary
  file fixtures.[^10]

This comprehensive, three-tiered testing strategy ensures that every aspect of
the linter is validated, from the micro-level logic of a single rule to the
macro-level behaviour of the final executable.

### 6.4. Fixture expansion lint scope

A formatter profile that enables `fn_single_line` collapses a single-expression
`rstest` fixture onto one line, and `rstest` then re-emits that body as
`{ { body } }`. Rustc's `unused_braces` lint reports the fixture's own braces
as redundant whether the fixture was collapsed by a formatter or written on one
line by hand. The canonical profile is adopted separately from this helper. The
repository suppresses that formatting artefact through the `fixture-lints` proc
macro. The allowance is item-wide for the items it qualifies: the helper emits
it for any function whose body is exactly one expression statement without a
trailing semicolon, including a semicolon-free `return { value }`, so it can
also suppress a genuine `unused_braces` finding in such a body. Multi-statement
bodies and items that do not parse as functions pass through unchanged, and a
single expression statement with a trailing semicolon does not qualify, so
genuine findings in those shapes remain visible. The helper's trigger is the
item's syntactic shape, independent of formatter configuration, and it does not
inspect or enforce formatter settings. The 2026-11-06 addendum in
[ADR 005](adrs/adr-0005-fixture-expansion-lint-helper.md) records the scope and
limitations, alongside the qualification rule and compile-test contract.

## 7. Phased implementation roadmap and future work

This design is translated into an actionable, multiphase project plan. Each
phase is designed to deliver concrete, demonstrable value, and build upon the
foundations laid by the previous one. This iterative approach mitigates risk
and allows for feedback to be incorporated throughout the development cycle.

### Phase 1: The foundation (target: 1–2 sprints)

The goal of this initial phase is to establish the core project structure and
validate the fundamental architectural choices. It is a proof-of-concept phase
focused on getting a minimal end-to-end pipeline working.

- **Tasks:**

  1. Initialize the Rust project workspace using `cargo`.

  2. Define the initial `SyntaxKind` enum for a minimal but non-trivial subset
     of the DDlog grammar (e.g., relation declarations and simple rules).

  3. Implement a basic parser for this subset using `chumsky`.[^8] The parser's
     output must be a valid

     `rowan` CST.[^1]

  4. Implement a single, simple rule (e.g., a rule that flags numeric literals,
     `no-magic-numbers`) to demonstrate the ability to traverse the CST and
     identify nodes of interest.

  5. Emit diagnostics to the console using basic `println!` calls. No rich
     formatting is required at this stage.

- **Deliverable:** A command-line binary that can successfully parse a simple
  DDlog file and print a basic warning message to the console. This deliverable
  validates the `chumsky`-to-`rowan` pipeline.

### Phase 2: The engine (target: 3–4 sprints)

With the foundation in place, this phase focuses on building out the robust,
scalable linter engine, the rule management system, and the user-facing CLI.

- **Tasks:**

  1. Implement the full linter engine inspired by `rslint_core`, including the
     `Rule` and `CstRule` traits, the `RuleCtx` struct, the `CstRuleStore`, and
     the parallelized rule runner.[^2]

  2. Implement the `declare_lint!` macro to streamline rule creation.[^2]

  3. Integrate the OrthoConfig v0.12.0 application configuration spine to load
     and parse `ddlint.toml`, respecting the defined schema.[^11]

  4. Build the full CLI using `clap`[^9], implementing the `explain` and `rules`
     subcommands and all specified flags.

  5. Implement the initial set of "correctness" rules from the catalogue, such
     as
     `unused-relation` and `recursive-negation`.

  6. Establish the full testing infrastructure, writing snapshot tests with
     `insta` 10 and CLI integration tests with

     `assert_cmd`.[^10]

- **Deliverable:** A functional, configurable CLI linter. It can be installed
  and run on real DDlog projects, it respects configuration from a
  `ddlint.toml` file, and it reports a useful set of correctness-related
  diagnostics.

### Phase 3: Polish and expansion (target: 3–4 sprints)

This phase is dedicated to enhancing the user experience and expanding the
linter's analytical capabilities to cover the full language and a wider range
of issues.

- **Tasks:**

  1. Replace all diagnostic `println!` calls with rich, beautifully formatted
    output generated by the `miette` library.[^5]

  2. Implement the autofixing infrastructure as described in the design. Add
     automatic fixes for all rules marked as `Autofixable` in the catalogue, with
     corresponding "dual snapshot" tests.

  3. Expand the `chumsky` parser to cover the complete DDlog language
     specification, ensuring it has robust error recovery strategies for all
     major syntactic constructs.

  4. Implement the remaining "performance" and "style" rule sets from the
     catalogue.

  5. Write comprehensive user documentation covering installation,
     configuration, all CLI commands, and details for every implemented rule.

- **Deliverable:** A feature-complete, polished, and well-documented linter
  ready for a stable 1.0 release.

### Phase 4 (future): IDE integration via the language server protocol (LSP)

The architecture designed in the preceding phases explicitly paves the way for
future extension into an IDE language server. The decoupling of the core
linting logic into a reusable library is the key enabler for this.

- **High-Level Plan:**

  1. A new binary crate will be created within the workspace to house the
     language server. This server will depend on the core `ddlint` crate as a
     library.

  2. A dedicated LSP framework library, such as `tower-lsp`, will be used to
     handle the boilerplate of the Language Server Protocol (LSP) communication
     (JavaScript Object Notation (JSON) Remote Procedure Call (RPC), message
     handling, etc.).

  3. The `lsp-types` crate will be used for all LSP-defined data
     structures.[^14] This ensures protocol compliance and provides strongly
     typed Rust representations for messages like

     `PublishDiagnosticsParams` and `Diagnostic`.[^15]

  4. The core work will be to implement the LSP notification handlers, such as
     textDocument/didOpen and textDocument/didChange. When the server receives
     a notification that a document has changed, it will:

     a. Retrieve the updated document text.

     b. Invoke the ddlint core library to run the linter on this text.

     c. Receive a list of internal Diagnostic objects from the linter.

     d. Translate these objects into the lsp_types::Diagnostic format.

     e. Send the translated diagnostics back to the IDE client via a
     textDocument/publishDiagnostics notification.

- **Deliverable:** A DDlog language server that provides real-time, on-the-fly
diagnostics directly within supported editors like Visual Studio Code,
completing the vision of a truly interactive developer assistant.

[^1]: `rowan` crate documentation. Lossless syntax tree utilities for Rust
      tooling. <https://crates.io/crates/rowan>

[^2]: References:

- `rust-analyzer` manual, "Syntax Trees". Explains the rowan red/green
        tree design, `SyntaxKind` enums, and the `rowan::Language` bridge.
        <https://rust-analyzer.github.io/manual.html#syntax-trees>
- `rslint_core` repository and architecture overview (CST-first linter
        engine, rule metadata, macros). <https://github.com/rslint/rslint>

[^4]: `rayon` crate documentation. Parallel iterators and thread pools for
      Rust. <https://crates.io/crates/rayon>

[^5]: `miette` crate documentation. Describes annotated snippets, labels,
      theming, and other rich diagnostic features.
      <https://docs.rs/miette/latest/miette/>

[^6]: `insta` snapshot testing documentation. Covers snapshot macros and the
      `cargo insta review` workflow. <https://insta.rs/docs/>

[^7]: `num-derive` crate documentation. Derive helpers for `FromPrimitive` and
      `ToPrimitive`. <https://crates.io/crates/num-derive>

[^8]: `chumsky` crate documentation. Parser combinators with error recovery for
      Rust. <https://crates.io/crates/chumsky>

[^9]: `clap` crate documentation. Command-line argument parser for Rust.
      <https://crates.io/crates/clap>

[^10]: `assert_cmd` crate documentation. High-level assertions for testing
       command-line applications. <https://crates.io/crates/assert_cmd>

[^11]: OrthoConfig v0.12.0 user's guide, imported from the immutable release
       commit. See [the import provenance](ortho-config-provenance.md).

[^12]: Rust compiler diagnostics guide. Overview of how `rustc` presents
       annotated error output.
       <https://doc.rust-lang.org/rustc/diagnostics.html>

[^13]: *The Rust Programming Language*, Chapter 11.3 "Integration Tests".
       Explains the `/tests` convention.
       <https://doc.rust-lang.org/book/ch11-03-test-organization.html#integration-tests>

[^14]: `tower-lsp` crate documentation. Language Server Protocol tooling for
       Rust. <https://crates.io/crates/tower-lsp>

[^15]: `lsp-types` crate documentation. Rust types for the Language Server
       Protocol specification. <https://crates.io/crates/lsp-types>

[^16]: `smallvec` crate documentation. Provides small, inline vectors that
       spill to the heap when needed. <https://crates.io/crates/smallvec>
