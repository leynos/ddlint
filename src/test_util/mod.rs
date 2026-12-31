//! Helpers for constructing expression nodes and asserting parser errors in
//! tests.
//!
//! These functions reduce boilerplate when asserting over
//! [`Expr`](crate::parser::ast::Expr) nodes and
//! verifying that parsing failures surface precise spans and messages.

mod assertions;
mod expressions;
mod literals;
mod semantic;

pub use assertions::{
    assert_custom_parse_error_contains,
    assert_delimiter_error,
    assert_first_rule_without_parse_stage_aggregation_errors,
    assert_no_custom_parse_error_contains,
    assert_no_parse_errors,
    assert_parse_error,
    assert_unclosed_delimiter_error,
    find_matching_error,
};
/// Diagnostic emitted when an output relation omits its signature.
pub const MISSING_OUTPUT_SIGNATURE_ERROR: &str =
    crate::parser::error_messages::MISSING_OUTPUT_SIGNATURE_ERROR;
/// Diagnostic emitted for a transformer whose name starts with an uppercase
/// letter.
pub const CAPITALIZED_TRANSFORMER_NAME_ERROR: &str =
    crate::parser::error_messages::CAPITALIZED_TRANSFORMER_NAME_ERROR;
/// Diagnostic emitted when one bracket literal mixes vector elements and map
/// entries.
pub const MIXED_COLLECTION_ENTRY_ERROR: &str =
    crate::parser::error_messages::MIXED_COLLECTION_ENTRY_ERROR;
/// Diagnostic emitted when a bracket map entry ends before its `->`.
pub const MISSING_MAP_ARROW_ERROR: &str = crate::parser::error_messages::MISSING_MAP_ARROW_ERROR;
/// Diagnostic emitted for `[]`, which `DDlog` spells `vec_empty()`.
pub const EMPTY_VECTOR_LITERAL_ERROR: &str =
    crate::parser::error_messages::EMPTY_VECTOR_LITERAL_ERROR;
/// Diagnostic emitted when an `if` condition or branch is not a term.
pub const IF_TERM_EXPECTED_ERROR: &str = crate::parser::error_messages::IF_TERM_EXPECTED_ERROR;
/// Diagnostic emitted when `else` does not directly follow an `if` branch.
pub const DANGLING_ELSE_ERROR: &str = crate::parser::error_messages::DANGLING_ELSE_ERROR;
/// Diagnostic emitted when a `for` body is not a term.
pub const FOR_BODY_TERM_ERROR: &str = crate::parser::error_messages::FOR_BODY_TERM_ERROR;
/// Diagnostic emitted when a postfix form applies to a `for` expression.
pub const FOR_POSTFIX_ERROR: &str = crate::parser::error_messages::FOR_POSTFIX_ERROR;
/// Diagnostic emitted when an expression `for` carries an `if` guard.
pub const FOR_GUARD_ERROR: &str = crate::parser::error_messages::FOR_GUARD_ERROR;
/// Diagnostic emitted for `;` outside a block item.
pub const SEMICOLON_OUTSIDE_BLOCK_ERROR: &str =
    crate::parser::error_messages::SEMICOLON_OUTSIDE_BLOCK_ERROR;
/// Diagnostic emitted when two block items lack the `;` between them.
pub const BLOCK_ITEM_SEPARATOR_ERROR: &str =
    crate::parser::error_messages::BLOCK_ITEM_SEPARATOR_ERROR;
/// Diagnostic emitted for an empty item between two `;` separators.
pub const EMPTY_BLOCK_ITEM_ERROR: &str = crate::parser::error_messages::EMPTY_BLOCK_ITEM_ERROR;
/// Diagnostic emitted when a block reaches a delimiter without its `}`.
pub const UNCLOSED_BLOCK_ERROR: &str = crate::parser::error_messages::UNCLOSED_BLOCK_ERROR;
pub use expressions::{
    atom_delay,
    atom_diff,
    bit_slice,
    block,
    break_expr,
    call,
    call_expr,
    closure,
    continue_expr,
    field,
    field_access,
    for_loop,
    if_expr,
    map_entry,
    map_lit,
    match_arm,
    match_expr,
    method_call,
    pat,
    qualified_call,
    return_expr,
    struct_expr,
    tuple,
    tuple_index,
    var,
    vec_lit,
};
pub use literals::{
    NumericText,
    StringBody,
    lit_bool,
    lit_interned_raw_interpolated_str,
    lit_interned_raw_str,
    lit_interned_str,
    lit_interpolated_str,
    lit_num,
    lit_raw_interpolated_str,
    lit_raw_str,
    lit_str,
};
pub use semantic::{render_semantic_rule, render_semantic_term};

use crate::{Span, SyntaxKind, tokenize_with_trivia};

/// Tokenize `src` into `(SyntaxKind, Span)` pairs using
/// [`tokenize_with_trivia`].
///
/// # Examples
///
/// ```rust,no_run
/// # #[cfg(feature = "test-support")]
/// # {
/// use ddlint::test_util::tokenize;
/// assert!(tokenize("input relation R(x: u32);").len() > 0);
/// # }
/// ```
#[must_use]
pub fn tokenize(src: &str) -> Vec<(SyntaxKind, Span)> { tokenize_with_trivia(src) }

/// Slice `source` by a validated byte span for test assertions.
///
/// # Examples
///
/// ```rust,no_run
/// # #[cfg(feature = "test-support")]
/// # {
/// use ddlint::test_util::span_text;
///
/// assert_eq!(span_text("abcdef", &(1..4)), "bcd");
/// # }
/// ```
#[must_use]
pub fn span_text<'a>(source: &'a str, span: &Span) -> &'a str {
    let Some(text) = source.get(span.start..span.end) else {
        panic!(
            "invalid UTF-8 boundary for span {}..{} in `{source}`",
            span.start, span.end
        )
    };
    text
}

/// Typed wrapper for variable and function names.
#[derive(Debug, Clone)]
pub struct Name(pub(crate) String);

impl From<&str> for Name {
    fn from(s: &str) -> Self { Self(s.to_owned()) }
}

impl From<String> for Name {
    fn from(s: String) -> Self { Self(s) }
}

/// Common error message patterns for parser assertions.
#[derive(Debug, Clone)]
pub enum ErrorPattern {
    Custom(String),
}

impl From<&str> for ErrorPattern {
    fn from(s: &str) -> Self { Self::Custom(s.to_owned()) }
}

/// Replace internal token names with human-readable forms.
pub(crate) fn normalise_tokens(s: &str) -> String {
    // Build replacements from SyntaxKind debug names to human-friendly labels.
    // This avoids a hand-maintained token map drifting from the parser.
    use SyntaxKind as K;
    let keys = [
        (K::T_LPAREN, "left paren"),
        (K::T_RPAREN, "right paren"),
        (K::T_LBRACKET, "left bracket"),
        (K::T_RBRACKET, "right bracket"),
        (K::T_LBRACE, "left brace"),
        (K::T_RBRACE, "right brace"),
        (K::T_COMMA, "comma"),
        (K::T_SEMI, "semicolon"),
        (K::T_PIPE, "pipe"),
        (K::T_DOT, "dot"),
        (K::T_COLON, "colon"),
        (K::T_IDENT, "identifier"),
        (K::T_NUMBER, "number"),
    ];
    let mut out = s.to_owned();
    for (k, human) in keys {
        let raw = format!("{k:?}");
        out = out.replace(&raw, human);
    }
    out
}
