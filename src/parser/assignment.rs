//! Shared parsing for rule-body assignments and their source coordinates.

use chumsky::error::Simple;

use super::{
    ast::RuleAssignment,
    delimiter::find_top_level_eq_span,
    expression::parse_rule_body_expression,
    pattern::parse_pattern,
    span_utils::{shift_errors, trim_byte_range},
};
use crate::{Span, SyntaxKind};

#[derive(Debug)]
pub(crate) struct AssignmentParts<'a> {
    pub(crate) pattern: &'a str,
    pub(crate) value: &'a str,
    pub(crate) pattern_offset: usize,
    pub(crate) value_offset: usize,
}

/// Split a literal on a single top-level `=` into pattern/value parts.
///
/// Only `=` tokens at delimiter depth zero are treated as assignments; equality
/// tests must use `==` (`T_EQEQ`) or occur inside delimiters.
pub(crate) fn split_assignment(raw: &str) -> Option<AssignmentParts<'_>> {
    let eq_span = find_top_level_eq_span(raw)?;
    let lhs_full = raw.get(..eq_span.start).unwrap_or("");
    let (lhs_start, lhs_end) = trim_byte_range(lhs_full);
    let pattern = lhs_full.get(lhs_start..lhs_end).unwrap_or("");

    let rhs_full = raw.get(eq_span.end..).unwrap_or("");
    let (rhs_start, rhs_end) = trim_byte_range(rhs_full);
    let value = rhs_full.get(rhs_start..rhs_end).unwrap_or("");

    Some(AssignmentParts {
        pattern,
        value,
        pattern_offset: lhs_start,
        value_offset: eq_span.end.saturating_add(rhs_start),
    })
}

/// Parse one rule literal if it contains a top-level assignment separator.
///
/// Both the parser and the AST accessor use the source span to report errors
/// against the original file. Pattern errors come first, in source order.
pub(super) fn parse_rule_assignment(
    raw: &str,
    span: &Span,
) -> Result<Option<RuleAssignment>, Vec<Simple<SyntaxKind>>> {
    let Some(parts) = split_assignment(raw) else {
        return Ok(None);
    };
    if parts.pattern.is_empty() {
        return Err(vec![Simple::custom(
            span.clone(),
            "expected pattern before '=' in rule literal",
        )]);
    }
    let pattern = parse_pattern(parts.pattern)
        .map_err(|errors| shift_errors(errors, span.start.saturating_add(parts.pattern_offset)))?;
    if parts.value.is_empty() {
        return Err(vec![Simple::custom(
            span.clone(),
            "expected expression after '=' in rule literal",
        )]);
    }
    let value = parse_rule_body_expression(parts.value)
        .map_err(|errors| shift_errors(errors, span.start.saturating_add(parts.value_offset)))?;
    Ok(Some(RuleAssignment { pattern, value }))
}
