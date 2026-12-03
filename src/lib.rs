//! Library crate for ddlint.
//!
//! Exposes parser language definitions and lexical analysis functionality.

#![forbid(unsafe_code)]

pub mod language;
pub mod linter;
pub mod parser;
pub mod sema;
pub mod syntax_utils;
pub mod tokenizer;

// Only expose test utilities to tests and opt-in consumers.
#[cfg(any(test, feature = "test-support"))]
#[doc(hidden)]
pub mod test_util;

pub use language::{DdlogLanguage, SyntaxKind};
#[cfg(feature = "observability")]
pub use parser::observability::TelemetryObserver;
pub use parser::{
    Parsed,
    ast,
    diagnostics::{DiagnosticCategory, DiagnosticCode},
    observability::{
        DiagnosticContext,
        DiagnosticSeverity,
        NoopParseObserver,
        ParseAttemptContext,
        ParseObserver,
    },
    parse,
    parse_with_observer,
};
/// Re-exported for macro-generated rule handlers and downstream CST consumers
/// so callers can use `ddlint`'s public syntax types without a direct `rowan`
/// dependency.
pub use rowan::{SyntaxNode, SyntaxToken};
pub use syntax_utils::parse_parenthesized_list;
pub use tokenizer::{Span, tokenize_with_trivia, tokenize_without_trivia};

/// Executes the Rust examples in the user's guide as doctests.
///
/// The guide includes an observability example, so the carrier is compiled only
/// for the all-features doctest run that enables it; a default-feature doctest
/// run would otherwise fail on that fence.
#[cfg(all(doctest, feature = "observability"))]
#[doc = include_str!("../docs/users-guide.md")]
struct UsersGuideExamples;
