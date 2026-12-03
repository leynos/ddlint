//! Stable program parse diagnostics and the parser-internal adapter.

use std::fmt;

use chumsky::error::{Simple, SimpleReason};

use super::{DiagnosticCategory, DiagnosticCode};
use crate::{Span, SyntaxKind, parser::lexer_helpers::token_display};

/// Severity of a parser diagnostic.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum DiagnosticSeverity {
    /// The parser could not accept or validate part of the source.
    Error,
}

impl DiagnosticSeverity {
    /// Return the stable, low-cardinality severity label.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Error => "error",
        }
    }
}

impl fmt::Display for DiagnosticSeverity {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.as_str())
    }
}

/// Broad parser error kinds available even when a specific code is absent.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[non_exhaustive]
pub enum ParseDiagnosticKind {
    /// A token did not meet the grammar at this position.
    UnexpectedToken,
    /// A delimiter was left open.
    UnclosedDelimiter,
    /// A parser or validator reported a diagnostic with a specific explanation.
    Reported,
}

/// A diagnostic emitted while parsing a complete program.
///
/// Use the code when present or the broad kind to group errors. The message
/// is human-facing and may gain detail in later releases.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParseDiagnostic {
    span: Span,
    kind: ParseDiagnosticKind,
    code: Option<DiagnosticCode>,
    message: String,
}

impl ParseDiagnostic {
    pub(in crate::parser) fn from_error(error: &Simple<SyntaxKind>) -> Self {
        let message = diagnostic_message(error);
        let kind = match error.reason() {
            SimpleReason::Unexpected => ParseDiagnosticKind::UnexpectedToken,
            SimpleReason::Unclosed { .. } => ParseDiagnosticKind::UnclosedDelimiter,
            SimpleReason::Custom(_) => ParseDiagnosticKind::Reported,
        };
        Self {
            span: error.span(),
            kind,
            code: DiagnosticCode::from_message(&message),
            message,
        }
    }

    /// Return the half-open byte range in the parsed source.
    #[must_use]
    pub const fn span(&self) -> &Span { &self.span }

    /// Return the broad diagnostic kind.
    #[must_use]
    pub const fn kind(&self) -> ParseDiagnosticKind { self.kind }

    /// Return the specific stable diagnostic code when one has been assigned.
    #[must_use]
    pub const fn code(&self) -> Option<DiagnosticCode> { self.code }

    /// Return the category associated with the code, or the program parser
    /// category for diagnostics without a code.
    #[must_use]
    pub const fn category(&self) -> DiagnosticCategory {
        match self.code {
            Some(code) => code.category(),
            None => DiagnosticCategory::Parser,
        }
    }

    /// Return the diagnostic severity.
    #[must_use]
    pub const fn severity(&self) -> DiagnosticSeverity { DiagnosticSeverity::Error }

    /// Return the human-facing diagnostic message.
    #[must_use]
    pub fn message(&self) -> &str { &self.message }
}

fn diagnostic_message(error: &Simple<SyntaxKind>) -> String {
    match error.reason() {
        SimpleReason::Custom(message) => message.clone(),
        SimpleReason::Unexpected => {
            let found = error
                .found()
                .map_or_else(|| "end of input".to_owned(), |kind| display_kind(*kind));
            let mut expected: Vec<String> = error
                .expected()
                .map(|kind| {
                    kind.as_ref().map_or_else(
                        || "end of input".to_owned(),
                        |expected_kind| display_kind(*expected_kind),
                    )
                })
                .collect();
            expected.sort();

            if expected.is_empty() {
                format!("unexpected {found}")
            } else {
                format!("expected {} but found {found}", expected.join(" or "))
            }
        }
        SimpleReason::Unclosed { delimiter, .. } => {
            format!("unclosed {}", display_kind(*delimiter))
        }
    }
}

fn display_kind(kind: SyntaxKind) -> String {
    match token_display(kind) {
        "" => format!("{kind:?}"),
        symbol => format!("`{symbol}`"),
    }
}

#[cfg(test)]
mod tests {
    //! Tests for deterministic parser diagnostic messages.

    use chumsky::error::Error;

    use super::diagnostic_message;
    use crate::SyntaxKind;

    #[test]
    fn unexpected_message_includes_sorted_expected_and_found_tokens() {
        let error = chumsky::error::Simple::<SyntaxKind>::expected_input_found(
            4..5,
            [Some(SyntaxKind::T_IDENT), Some(SyntaxKind::T_LPAREN)],
            Some(SyntaxKind::T_RPAREN),
        );

        assert_eq!(
            diagnostic_message(&error),
            "expected T_IDENT or `(` but found `)`"
        );
    }

    #[test]
    fn unclosed_message_includes_the_delimiter_kind() {
        let error = chumsky::error::Simple::<SyntaxKind>::unclosed_delimiter(
            0..1,
            SyntaxKind::T_LBRACKET,
            4..5,
            SyntaxKind::T_RBRACKET,
            Some(SyntaxKind::T_IDENT),
        );

        assert_eq!(diagnostic_message(&error), "unclosed `[`");
    }
}
