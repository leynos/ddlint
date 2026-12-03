//! Backend-neutral parser observability.
//!
//! The observer contract contains no logging or metrics runtime types.
//! Applications opt in by passing an observer to
//! [`parse_with_observer`](crate::parser::parse_with_observer). Observer return
//! values cannot alter parser control flow.

use chumsky::error::Simple;

pub use super::diagnostics::DiagnosticSeverity;
use super::diagnostics::{DiagnosticCategory, DiagnosticCode, ParseDiagnostic};
use crate::{Span, SyntaxKind};

#[cfg(feature = "observability")]
mod telemetry;
#[cfg(feature = "observability")]
pub use telemetry::TelemetryObserver;

/// Structured context for one parser diagnostic.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiagnosticContext<'a> {
    code: Option<DiagnosticCode>,
    category: DiagnosticCategory,
    span: Span,
    severity: DiagnosticSeverity,
    message: &'a str,
}

impl<'a> DiagnosticContext<'a> {
    /// Return the stable diagnostic code, when one is assigned.
    #[must_use]
    pub const fn code(&self) -> Option<DiagnosticCode> { self.code }

    /// Return the diagnostic's parser category.
    #[must_use]
    pub const fn category(&self) -> DiagnosticCategory { self.category }

    /// Return the source span associated with the diagnostic.
    #[must_use]
    pub const fn span(&self) -> &Span { &self.span }

    /// Return the diagnostic severity.
    #[must_use]
    pub const fn severity(&self) -> DiagnosticSeverity { self.severity }

    /// Return the human-facing diagnostic message.
    ///
    /// Message text is structured logging context, not a metrics label.
    #[must_use]
    pub const fn message(&self) -> &'a str { self.message }
}

/// Completion context for one parser or scanner attempt.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ParseAttemptContext {
    category: DiagnosticCategory,
    diagnostic_count: usize,
}

impl ParseAttemptContext {
    /// Construct completion context for a parser attempt.
    #[must_use]
    pub const fn new(category: DiagnosticCategory, diagnostic_count: usize) -> Self {
        Self {
            category,
            diagnostic_count,
        }
    }

    /// Return the attempted parser category.
    #[must_use]
    pub const fn category(self) -> DiagnosticCategory { self.category }

    /// Return the number of diagnostics associated with the completed attempt.
    ///
    /// For the top-level `Parser` category this is an aggregate count from all
    /// parser phases. Consumers should not add it to the per-phase counts.
    #[must_use]
    pub const fn diagnostic_count(self) -> usize { self.diagnostic_count }
}

/// Observer for deterministic parser attempts and diagnostics.
///
/// Implementations may forward callbacks to any logging or metrics backend.
/// Callback results are deliberately absent, so an observer cannot direct
/// parser recovery or change the returned syntax tree.
pub trait ParseObserver {
    /// Return whether diagnostic callbacks are needed.
    ///
    /// The default reports every diagnostic. An observer that does not need
    /// diagnostic context may return `false` to skip message formatting; parse
    /// attempt callbacks remain enabled.
    fn should_report_diagnostics(&self) -> bool { true }

    /// Observe the start of a parser or scanner attempt.
    fn parse_attempt_started(&self, _category: DiagnosticCategory) {}

    /// Observe completion of a parser or scanner attempt.
    ///
    /// The top-level `Parser` completion summarizes all final diagnostics,
    /// including reserved-token completion. Child diagnostics are not emitted
    /// again; newly completed diagnostics are reported before completion.
    fn parse_attempt_completed(&self, _context: ParseAttemptContext) {}

    /// Observe one parser diagnostic.
    fn diagnostic_emitted(&self, _context: &DiagnosticContext<'_>) {}
}

/// Observer that discards every callback.
#[derive(Debug, Default, Clone, Copy)]
pub struct NoopParseObserver;

impl ParseObserver for NoopParseObserver {
    fn should_report_diagnostics(&self) -> bool { false }
}

pub(crate) fn report_diagnostics(
    observer: &dyn ParseObserver,
    category: DiagnosticCategory,
    errors: &[Simple<SyntaxKind>],
) {
    if !observer.should_report_diagnostics() {
        return;
    }

    for error in errors {
        let diagnostic = ParseDiagnostic::from_error(error);
        let context = DiagnosticContext {
            code: diagnostic.code(),
            category,
            span: diagnostic.span().clone(),
            severity: diagnostic.severity(),
            message: diagnostic.message(),
        };
        observer.diagnostic_emitted(&context);
    }
}

pub(crate) fn complete_attempt(
    observer: &dyn ParseObserver,
    category: DiagnosticCategory,
    errors: &[Simple<SyntaxKind>],
) {
    report_diagnostics(observer, category, errors);
    observer.parse_attempt_completed(ParseAttemptContext::new(category, errors.len()));
}
