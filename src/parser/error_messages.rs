//! Shared parser diagnostic messages.
//!
//! Centralizing parser-facing message text keeps scanner code and test helpers
//! aligned when diagnostics are intentionally part of the parser contract.

/// Diagnostic emitted for a literal that mixes vector elements and map
/// entries.
///
/// Upstream `DDlog` decides between `evec_literal` and `emap_literal` from the
/// first item, so a literal cannot be both.
pub const MIXED_COLLECTION_ENTRY_ERROR: &str =
    "cannot mix vector elements and map entries in one literal";

/// Diagnostic emitted when a bracket map entry ends without its `->`.
///
/// The literal began as a map, so a key followed by end of input is an
/// unfinished entry rather than a vector element: the entry is missing its
/// value.
pub const MISSING_MAP_ARROW_ERROR: &str = "expected '->' in map entry";

/// Diagnostic emitted for the empty vector literal `[]`.
///
/// Upstream `evec_literal` uses `commaSepEnd1`, so the empty form is not
/// syntax; the standard library provides the constructors instead.
pub const EMPTY_VECTOR_LITERAL_ERROR: &str =
    "empty vector literals are not DDlog syntax; use vec_empty() instead";

/// Diagnostic emitted for `;` outside a block item.
///
/// Upstream `DDlog` has no sequencing operator: `;` separates the items of a
/// brace block (`eseq`) and has no other meaning, so a sequence in any other
/// position is a block that lost its braces.
pub const SEMICOLON_OUTSIDE_BLOCK_ERROR: &str =
    "`;` separates items only inside a block; wrap the sequence in `{ … }`";

/// Diagnostic emitted when a top-level `for` binder is not one lower-case name.
pub const TOP_LEVEL_FOR_BINDER_ERROR: &str =
    "a top-level `for` binds a single lower-case variable before `in`";

/// Diagnostic emitted when a top-level `for` header is not a relation atom.
pub const TOP_LEVEL_FOR_ATOM_ERROR: &str =
    "a top-level `for` iterates a relation atom: write `for (R(…))` or `for (v in R(…))`";

/// Diagnostic emitted for a `.` terminating a top-level `for` statement.
pub const TOP_LEVEL_FOR_TERMINATOR_ERROR: &str =
    "a top-level `for` statement takes no terminating `.`";

/// Diagnostic emitted when an `if` statement condition is not parenthesized.
pub const STATEMENT_IF_PAREN_ERROR: &str =
    "an `if` statement condition is parenthesized: `if (cond) …`";

/// Diagnostic emitted for a `;` after the last statement of a statement block.
pub const STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR: &str =
    "statements in a block are separated by `;` with no trailing `;`";

/// Diagnostic emitted when a statement body is not a statement form.
pub const STATEMENT_EXPECTED_ERROR: &str =
    "expected a statement: an `if`, `match`, `for`, `skip`, block, assignment, or insert";

/// Diagnostic emitted when an attribute precedes a top-level `for` statement.
pub const STATEMENT_ATTRIBUTE_ERROR: &str =
    "an attribute cannot precede a top-level `for` statement";

/// Diagnostic emitted when top-level statements nest too deeply.
pub const STATEMENT_DEPTH_ERROR: &str = "top-level `for` statements are nested too deeply";

/// Diagnostic emitted when the left-hand side of `=` is not a pattern.
///
/// A loop or conditional expression is not an assignment target: upstream's
/// `checkLExpr` rejects `for (x in xs) y = f(x)`, because `=` splits the
/// literal at the loop rather than inside its body.
pub const ASSIGNMENT_TARGET_ERROR: &str =
    "the left-hand side of `=` must be a pattern; wrap a loop body in `{ … }`";

/// Diagnostic emitted when an `if` condition or branch is not a term.
pub const IF_TERM_EXPECTED_ERROR: &str = concat!(
    "an `if` condition and branches are single terms; ",
    "parenthesize the condition and brace the branches",
);

/// Diagnostic emitted when `else` does not directly follow an `if` branch.
pub const DANGLING_ELSE_ERROR: &str =
    "`else` must directly follow the `if` branch; wrap the branch in `{ … }`";

/// Diagnostic emitted when a `for` body is not a term.
pub const FOR_BODY_TERM_ERROR: &str =
    "a `for` body is a single term; brace the body: `for (x in xs) { … }`";

/// Diagnostic emitted when a postfix form applies to a `for` expression.
pub const FOR_POSTFIX_ERROR: &str =
    "a `for` loop has type `()`; brace the body: `for (x in xs) { f(x) }`";

/// Diagnostic emitted when an expression `for` carries an `if` guard.
pub const FOR_GUARD_ERROR: &str =
    "an expression `for` takes no `if` guard; test the condition in the body";

/// Diagnostic emitted when a block item is not followed by `;` or `}`.
///
/// Inside braces `;` separates block items; it is not the sequencing operator,
/// so an adjacent expression is a missing separator rather than a
/// continuation.
pub const BLOCK_ITEM_SEPARATOR_ERROR: &str = "expected ';' or '}' after a block item";

/// Diagnostic emitted for an empty block item, as in `{ ; }` or `{ a;; b }`.
///
/// A separator with no item on one side would make the block's item order
/// ambiguous, so it is rejected rather than skipped.
pub const EMPTY_BLOCK_ITEM_ERROR: &str = "empty statement in block: remove the extra ';'";

/// Diagnostic emitted when a block reaches end of input before its `}`.
pub const UNCLOSED_BLOCK_ERROR: &str = "expected '}' to close block";

/// Diagnostic emitted for `return` in a rule-body literal.
///
/// `return` supplies a value to a function or closure body. A rule body has no
/// return value, so the keyword is rejected wherever it appears in one,
/// including inside a block, `if`, or loop nested in the body.
pub const RETURN_IN_RULE_BODY_ERROR: &str =
    "return is not valid in a rule body; use a function or closure body";

/// Diagnostic emitted when a transformer declaration omits `:` or its first
/// output identifier.
pub const MISSING_OUTPUT_SIGNATURE_ERROR: &str =
    "transformer declarations require ':' followed by at least one output identifier";

/// Diagnostic emitted when a transformer name starts with an uppercase letter
/// instead of a lowercase letter or underscore.
pub const CAPITALIZED_TRANSFORMER_NAME_ERROR: &str =
    "transformer names must start with a lowercase letter or underscore";

/// Message for [`DiagnosticCode::RelationKindBeforeRole`].
///
/// [`DiagnosticCode::RelationKindBeforeRole`]: super::diagnostics::DiagnosticCode::RelationKindBeforeRole
pub const RELATION_KIND_BEFORE_ROLE_ERROR: &str =
    "D-REL-001: relation role keyword (input/output) must precede the kind keyword";

/// Message for [`DiagnosticCode::RelationDuplicateRole`].
///
/// [`DiagnosticCode::RelationDuplicateRole`]: super::diagnostics::DiagnosticCode::RelationDuplicateRole
pub const RELATION_DUPLICATE_ROLE_ERROR: &str =
    "D-REL-002: at most one role keyword (input, output) is permitted";

/// Message for [`DiagnosticCode::RelationDuplicateKind`].
///
/// [`DiagnosticCode::RelationDuplicateKind`]: super::diagnostics::DiagnosticCode::RelationDuplicateKind
pub const RELATION_DUPLICATE_KIND_ERROR: &str =
    "D-REL-003: at most one kind keyword (relation, stream, multiset) is permitted";

/// Message for [`DiagnosticCode::RelationBracketPrimaryKey`].
///
/// [`DiagnosticCode::RelationBracketPrimaryKey`]: super::diagnostics::DiagnosticCode::RelationBracketPrimaryKey
pub const RELATION_BRACKET_PRIMARY_KEY_ERROR: &str =
    "D-REL-004: bracket-form relations cannot declare a primary key clause";

/// Message for [`DiagnosticCode::RelationInvalidBracketElementType`].
///
/// [`DiagnosticCode::RelationInvalidBracketElementType`]: super::diagnostics::DiagnosticCode::RelationInvalidBracketElementType
pub const RELATION_INVALID_BRACKET_ELEMENT_TYPE_ERROR: &str =
    "D-REL-005: bracket-form relations require a single element type between '[' and ']'";

/// Message for [`DiagnosticCode::RelationPrimaryKeyOnNonInput`].
///
/// [`DiagnosticCode::RelationPrimaryKeyOnNonInput`]: super::diagnostics::DiagnosticCode::RelationPrimaryKeyOnNonInput
pub const RELATION_PRIMARY_KEY_ON_NON_INPUT_ERROR: &str =
    "D-REL-006: primary key clauses are only valid on input relations";

/// Message for [`DiagnosticCode::RelationMalformedPrimaryKey`].
///
/// [`DiagnosticCode::RelationMalformedPrimaryKey`]: super::diagnostics::DiagnosticCode::RelationMalformedPrimaryKey
pub const RELATION_MALFORMED_PRIMARY_KEY_ERROR: &str =
    "D-REL-007: unexpected or malformed primary key clause";

/// Message for [`DiagnosticCode::RelationBracketWrappedPrimaryKey`].
///
/// [`DiagnosticCode::RelationBracketWrappedPrimaryKey`]: super::diagnostics::DiagnosticCode::RelationBracketWrappedPrimaryKey
pub const RELATION_BRACKET_WRAPPED_PRIMARY_KEY_ERROR: &str = concat!(
    "D-REL-008: bracket-wrapped primary key clauses are not supported; ",
    "remove the surrounding '['/']'"
);
