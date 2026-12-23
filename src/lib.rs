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
    diagnostics::{DiagnosticCategory, DiagnosticCode, ParseDiagnostic, ParseDiagnosticKind},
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
#[cfg(doctest)]
#[doc = include_str!("../docs/users-guide.md")]
struct UsersGuideExamples;

/// Executes the Rust examples in the v0.2.0 migration guide as doctests.
///
/// The guide's "before" fences are `compile_fail`, so the old shapes are
/// checked against the current API as well as the replacements.
#[cfg(doctest)]
#[doc = include_str!("../docs/v0-2-0-migration-guide.md")]
struct MigrationGuideExamples;

/// Executes the Rust examples in the observability adapter guide as doctests.
///
/// The adapter example needs the `observability` feature, so this carrier is
/// gated on it while the main guide's examples stay available to a
/// default-feature doctest run.
#[cfg(all(doctest, feature = "observability"))]
#[doc = include_str!("../docs/users-guide-observability.md")]
struct ObservabilityGuideExamples;
