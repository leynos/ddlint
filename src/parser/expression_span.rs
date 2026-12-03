//! Utilities for locating and validating expression spans.
//!
//! The functions in this module help other parser components extract the byte
//! ranges of expressions from a token stream. They also allow validating the
//! text within those ranges using the Pratt expression parser without
//! introducing additional coupling.

use chumsky::error::Simple;
use thiserror::Error;

use crate::{
    Span,
    SyntaxKind,
    parser::{
        assignment::parse_rule_assignment,
        expression::parse_rule_body_expression,
        span_utils::shift_errors,
    },
};

/// Split a rule body into the spans of its comma-separated literals.
///
/// The function walks the token slice starting at `start_idx` and ending when
/// the byte offset `end` is reached. Each literal span is trimmed to exclude
/// trivia so downstream consumers can parse expressions without re-trimming.
#[must_use]
pub(crate) fn rule_body_literal_spans(
    tokens: &[(SyntaxKind, Span)],
    start_idx: usize,
    end: usize,
) -> Vec<Span> {
    let Some((body_start, body_end)) = locate_body_bounds(tokens, start_idx, end) else {
        return Vec::new();
    };

    split_literals(tokens, body_start, body_end)
}

/// Delimiter nesting depths tracked while walking a token slice.
#[derive(Default)]
struct DelimiterDepths {
    paren: usize,
    brace: usize,
    bracket: usize,
}

impl DelimiterDepths {
    /// Adjust the depths if `kind` opens or closes a delimiter.
    fn update(&mut self, kind: SyntaxKind) {
        match kind {
            SyntaxKind::T_LPAREN => self.paren += 1,
            SyntaxKind::T_RPAREN => {
                debug_assert!(self.paren > 0, "unbalanced parentheses");
                self.paren = self.paren.saturating_sub(1);
            }
            SyntaxKind::T_LBRACE => self.brace += 1,
            SyntaxKind::T_RBRACE => {
                debug_assert!(self.brace > 0, "unbalanced braces");
                self.brace = self.brace.saturating_sub(1);
            }
            SyntaxKind::T_LBRACKET => self.bracket += 1,
            SyntaxKind::T_RBRACKET => {
                debug_assert!(self.bracket > 0, "unbalanced brackets");
                self.bracket = self.bracket.saturating_sub(1);
            }
            _ => {}
        }
    }

    /// Return `true` when no parenthesis, brace, or bracket is open.
    const fn at_top_level(&self) -> bool { self.paren == 0 && self.brace == 0 && self.bracket == 0 }
}

fn locate_body_bounds(
    tokens: &[(SyntaxKind, Span)],
    start_idx: usize,
    end: usize,
) -> Option<(usize, usize)> {
    let mut idx = start_idx;
    let mut body_start = None;
    let mut body_end = None;
    let mut depths = DelimiterDepths::default();

    while let Some((kind, span)) = tokens.get(idx) {
        if span.start >= end {
            break;
        }

        depths.update(*kind);
        let at_top_level = depths.at_top_level();

        match kind {
            SyntaxKind::T_IMPLIES if at_top_level => body_start = Some(idx + 1),
            SyntaxKind::T_DOT if at_top_level => {
                body_end = Some(idx);
                break;
            }
            _ => {}
        }

        idx += 1;
    }

    let start = body_start?;
    let end_idx = body_end.unwrap_or(idx);
    if start >= end_idx {
        None
    } else {
        Some((start, end_idx))
    }
}

/// Close the literal opened at `literal_start`, pushing its trimmed span.
fn flush_literal(
    tokens: &[(SyntaxKind, Span)],
    literal_start: &mut Option<usize>,
    end_idx: usize,
    spans: &mut Vec<Span>,
) {
    if let Some(start_idx) = literal_start.take()
        && let Some(sp) = trim_literal_span(tokens, start_idx, end_idx)
    {
        spans.push(sp);
    }
}

fn split_literals(tokens: &[(SyntaxKind, Span)], start: usize, end: usize) -> Vec<Span> {
    let mut spans = Vec::new();
    let mut literal_start = None;
    let mut depths = DelimiterDepths::default();

    let mut idx = start;
    while idx < end {
        let Some((kind, _)) = tokens.get(idx) else {
            break;
        };

        if literal_start.is_none() {
            literal_start = Some(idx);
        }

        depths.update(*kind);

        if depths.at_top_level() && matches!(kind, SyntaxKind::T_COMMA) {
            flush_literal(tokens, &mut literal_start, idx, &mut spans);
        }

        idx += 1;
    }

    flush_literal(tokens, &mut literal_start, end, &mut spans);

    spans
}

fn trim_literal_span(
    tokens: &[(SyntaxKind, Span)],
    start_idx: usize,
    end_idx: usize,
) -> Option<Span> {
    if start_idx >= end_idx {
        return None;
    }

    let mut first = start_idx;
    while first < end_idx {
        match tokens.get(first) {
            Some((kind, _)) if is_trivia(*kind) => first += 1,
            Some(_) => break,
            None => return None,
        }
    }

    if first >= end_idx {
        return None;
    }

    let mut last = end_idx - 1;
    while last > first {
        match tokens.get(last) {
            Some((kind, _)) if is_trivia(*kind) => last -= 1,
            Some(_) => break,
            None => return None,
        }
    }

    let start = tokens.get(first)?.1.start;
    let end = tokens.get(last)?.1.end;
    (start < end).then_some(start..end)
}

const fn is_trivia(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
}

/// Parse the text within `span` using the expression parser.
///
/// Any syntax errors reported by the parser are returned for the caller to
/// aggregate. A successful parse yields `()`.
#[derive(Debug, Error)]
pub(crate) enum ExpressionError {
    /// The provided span falls outside the source text bounds.
    #[error("span {span:?} out of bounds")]
    OutOfBounds { span: Span },
    /// The expression parser reported syntax errors.
    #[error("{0:?}")]
    Parse(Vec<Simple<SyntaxKind>>),
}

pub(crate) fn validate_expression(src: &str, span: Span) -> Result<(), ExpressionError> {
    let base_offset = span.start;
    let text = src
        .get(span.clone())
        .ok_or(ExpressionError::OutOfBounds { span: span.clone() })?;
    // Rule bodies allow pattern assignments that the expression parser on its
    // own would reject. Validate their shape here so syntax errors still
    // surface during span scanning.
    if parse_rule_assignment(text, &span)
        .map_err(ExpressionError::Parse)?
        .is_some()
    {
        return Ok(());
    }
    parse_rule_body_expression(text)
        .map(|_| ())
        .map_err(|errs| ExpressionError::Parse(shift_errors(errs, base_offset)))
}
