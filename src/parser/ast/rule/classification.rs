//! Rule-body term classification helpers for [`super::Rule`].
//!
//! This module keeps the raw-literal classification pipeline separate from the
//! main AST wrapper types so `rule.rs` stays focused on the public surface.

use chumsky::error::Simple;

use super::{
    AggregationSource,
    AssignmentParts,
    RuleAggregation,
    RuleAssignment,
    RuleBodyTerm,
    split_assignment,
};
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::Expr,
        error_messages::ASSIGNMENT_TARGET_ERROR,
        expression::parse_expression,
        pattern::parse_pattern,
        span_utils::shift_errors,
    },
};

/// Classify a raw rule-body literal into the structured rule-body term used by
/// semantic consumers.
///
/// The caller provides the literal span so diagnostics can point back to the
/// CST node that supplied the raw text. `first_aggregation_span` is shared
/// across the surrounding rule body, allowing this helper to reject multiple
/// aggregations while still parsing each literal independently.
pub(super) fn parse_rule_body_term(
    raw: &str,
    literal_span: Span,
    first_aggregation_span: &mut Option<Span>,
    errors: &mut Vec<Simple<SyntaxKind>>,
) -> Option<RuleBodyTerm> {
    if let Some(parts) = split_assignment(raw) {
        match parse_assignment(&parts, &literal_span) {
            Ok(term) => return term,
            Err(mut errs) => {
                errors.append(&mut errs);
                return None;
            }
        }
    }

    match parse_expression(raw.trim()) {
        Ok(expr) => {
            let mut ctx = ClassificationContext {
                literal_span: &literal_span,
                first_aggregation_span,
                errors,
            };
            classify_expression(expr, &mut ctx)
        }
        Err(mut errs) => {
            errors.append(&mut errs);
            None
        }
    }
}

fn parse_assignment(
    parts: &AssignmentParts,
    literal_span: &Span,
) -> Result<Option<RuleBodyTerm>, Vec<Simple<SyntaxKind>>> {
    if parts.pattern.trim().is_empty() {
        return Err(vec![Simple::custom(
            literal_span.clone(),
            "expected pattern before '=' in rule literal",
        )]);
    }

    if parts.value.trim().is_empty() {
        return Err(vec![Simple::custom(
            literal_span.clone(),
            "expected expression after '=' in rule literal",
        )]);
    }

    let pattern_base_offset = literal_span.start.saturating_add(parts.pattern_offset);
    let pattern = match parse_pattern(&parts.pattern) {
        Ok(pattern) => pattern,
        Err(errs) => {
            if is_loop_or_conditional_left_hand_side(&parts.pattern) {
                return Err(vec![Simple::custom(
                    literal_span.clone(),
                    ASSIGNMENT_TARGET_ERROR,
                )]);
            }
            return Err(shift_errors(errs, pattern_base_offset));
        }
    };

    let value_base_offset = literal_span.start.saturating_add(parts.value_offset);
    match parse_expression(&parts.value) {
        Ok(expr) => Ok(Some(RuleBodyTerm::Assignment(RuleAssignment {
            pattern,
            value: expr,
        }))),
        Err(errs) => Err(shift_errors(errs, value_base_offset)),
    }
}

struct ClassificationContext<'a> {
    literal_span: &'a Span,
    first_aggregation_span: &'a mut Option<Span>,
    errors: &'a mut Vec<Simple<SyntaxKind>>,
}

fn classify_expression(expr: Expr, ctx: &mut ClassificationContext<'_>) -> Option<RuleBodyTerm> {
    match expr {
        Expr::ForLoop { ref body, .. } => {
            track_for_body_aggregations(body, ctx);
            Some(RuleBodyTerm::Expression(expr))
        }
        Expr::Apply { callee, args } => {
            if let Some(source) = invocation_aggregation_source(&callee) {
                return classify_aggregation_with_tracking(args, source, ctx);
            }
            Some(RuleBodyTerm::Expression(Expr::Apply { callee, args }))
        }
        Expr::Call { callee, args } => {
            if let Some(source) = invocation_aggregation_source(&callee) {
                return classify_aggregation_with_tracking(args, source, ctx);
            }
            Some(RuleBodyTerm::Expression(Expr::Call { callee, args }))
        }
        other => Some(RuleBodyTerm::Expression(other)),
    }
}

fn aggregation_source_for(name: &str) -> Option<AggregationSource> {
    match name {
        "group_by" => Some(AggregationSource::GroupBy),
        "Aggregate" => Some(AggregationSource::LegacyAggregate),
        _ => None,
    }
}

fn invocation_aggregation_source(callee: &Expr) -> Option<AggregationSource> {
    if let Expr::Variable(name) = callee {
        aggregation_source_for(name.as_str())
    } else {
        None
    }
}

fn classify_aggregation_with_tracking(
    args: Vec<Expr>,
    source: AggregationSource,
    ctx: &mut ClassificationContext<'_>,
) -> Option<RuleBodyTerm> {
    if args.len() != 2 {
        ctx.errors
            .extend(aggregation_arity_error(ctx.literal_span, source));
        return None;
    }

    let mut iter = args.into_iter();
    let (Some(first), Some(second)) = (iter.next(), iter.next()) else {
        // Unreachable: the arity is pre-checked as 2 above; decline the
        // term rather than panic if the invariant is ever broken.
        debug_assert!(false, "len pre-checked as 2; arguments missing");
        return None;
    };
    let (project, key) = match source {
        AggregationSource::GroupBy => (first, second),
        AggregationSource::LegacyAggregate => (second, first),
    };

    let term = RuleBodyTerm::Aggregation(RuleAggregation {
        project,
        key,
        source,
    });

    if record_aggregation(ctx.literal_span, ctx.first_aggregation_span, ctx.errors) {
        None
    } else {
        Some(term)
    }
}

/// Record one aggregation occurrence, reporting a second one in the same body.
///
/// Returns `true` when this occurrence is a duplicate and the caller must
/// discard it.
fn record_aggregation(
    literal_span: &Span,
    first_aggregation_span: &mut Option<Span>,
    errors: &mut Vec<Simple<SyntaxKind>>,
) -> bool {
    if let Some(first_span) = first_aggregation_span {
        errors.push(multiple_aggregations_error(first_span, literal_span));
        true
    } else {
        *first_aggregation_span = Some(literal_span.clone());
        false
    }
}

fn aggregation_arity_error(
    literal_span: &Span,
    source: AggregationSource,
) -> Vec<Simple<SyntaxKind>> {
    vec![Simple::custom(
        literal_span.clone(),
        format!("{} expects exactly two arguments", source.label()),
    )]
}

/// Count aggregations inside a rule-body `for` body without rebuilding terms.
///
/// A rule-body `for` is an expression clause, so its body is not split into
/// rule terms. Aggregation misuse inside it is still a rule-body defect, so the
/// same shapes the old flattening walked are inspected here: block items, a
/// parenthesized body, a nested loop's body, and a call at the top of each.
/// Other expression forms are left alone, matching the previous coverage.
fn track_for_body_aggregations(expression: &Expr, ctx: &mut ClassificationContext<'_>) {
    match expression {
        Expr::ForLoop { body, .. } => track_for_body_aggregations(body, ctx),
        Expr::Group(inner) => track_for_body_aggregations(inner, ctx),
        Expr::Block(block) => {
            for item in block.items() {
                track_for_body_aggregations(item, ctx);
            }
        }
        Expr::Apply { callee, args } | Expr::Call { callee, args } => {
            if let Some(source) = invocation_aggregation_source(callee) {
                validate_aggregation_call(args, source, ctx);
            }
        }
        _ => {}
    }
}

/// Validate one `group_by`/`Aggregate` call found inside a `for` body.
///
/// The term itself is discarded: the call is part of the loop expression, not
/// an aggregation clause, but its arity and the one-aggregation limit still
/// apply to the rule body.
fn validate_aggregation_call(
    args: &[Expr],
    source: AggregationSource,
    ctx: &mut ClassificationContext<'_>,
) {
    if args.len() != 2 {
        ctx.errors
            .extend(aggregation_arity_error(ctx.literal_span, source));
        return;
    }
    record_aggregation(ctx.literal_span, ctx.first_aggregation_span, ctx.errors);
}

/// Whether a failed assignment pattern starts with `for` or `if`.
///
/// `for (x in xs) y = f(x)` splits at the depth-zero `=` into a loop
/// expression and a value. The loop is not an assignment target; upstream
/// `checkLExpr` rejects it, so the defect is reported as an assignment-target
/// error rather than as a raw pattern-parse failure.
fn is_loop_or_conditional_left_hand_side(pattern: &str) -> bool {
    crate::tokenize_without_trivia(pattern)
        .first()
        .is_some_and(|(kind, _)| matches!(kind, SyntaxKind::K_FOR | SyntaxKind::K_IF))
}

fn multiple_aggregations_error(_first_span: &Span, second_span: &Span) -> Simple<SyntaxKind> {
    Simple::custom(
        second_span.clone(),
        "at most one aggregation (group_by or Aggregate) is permitted per rule body".to_owned(),
    )
}

#[cfg(test)]
mod tests {
    //! Tests for rule body classification.
    use chumsky::error::SimpleReason;

    use super::*;

    fn span_for(src: &str) -> Span { 0..src.len() }

    #[test]
    fn assignment_literal_becomes_assignment_term() {
        let src = "var item = FlatMap(items)";
        let mut first_aggregation_span = None;
        let mut errors = Vec::new();

        let term =
            parse_rule_body_term(src, span_for(src), &mut first_aggregation_span, &mut errors)
                .expect("assignment should parse");

        let RuleBodyTerm::Assignment(assignment) = term else {
            panic!("expected assignment term");
        };
        assert_eq!(assignment.pattern.to_source(), "var item");
        assert_eq!(assignment.value.to_sexpr(), "(call FlatMap items)");
        assert_eq!(errors.len(), 0);
    }

    #[test]
    fn rejects_whitespace_as_an_assignment_value() {
        let src = "var item =  ";
        let span = 12..12 + src.len();
        let mut aggregation_span = None;
        let mut errors = Vec::new();

        let term = parse_rule_body_term(src, span.clone(), &mut aggregation_span, &mut errors);

        assert!(
            term.is_none(),
            "a missing value must not produce an assignment"
        );
        assert_eq!(
            errors,
            [Simple::custom(
                span,
                "expected expression after '=' in rule literal"
            )],
            "the diagnostic should describe the empty value at the source span",
        );
    }

    #[test]
    fn first_aggregation_records_its_source_span() {
        let src = "group_by(count(), key)";
        let span = 6..6 + src.len();
        let mut aggregation_span = None;
        let mut errors = Vec::new();

        let term = parse_rule_body_term(src, span.clone(), &mut aggregation_span, &mut errors);
        let Some(RuleBodyTerm::Aggregation(aggregation)) = term else {
            panic!("expected aggregation, got {term:?}: {errors:?}");
        };

        assert!(
            errors.is_empty(),
            "a first aggregation is valid: {errors:?}"
        );
        assert_eq!(
            aggregation_span,
            Some(span),
            "record the first aggregation site"
        );
        assert_eq!(
            aggregation.project.to_sexpr(),
            "(call count)",
            "keep the projection"
        );
        assert_eq!(aggregation.key.to_sexpr(), "key", "keep the grouping key");
    }

    #[test]
    fn second_aggregation_reports_error() {
        let src = "group_by(count(), key)";
        let mut first_aggregation_span = Some(0..4);
        let mut errors = Vec::new();

        let term =
            parse_rule_body_term(src, span_for(src), &mut first_aggregation_span, &mut errors);

        assert!(term.is_none());
        assert_eq!(errors.len(), 1);
        let error = errors.first().expect("aggregation error missing");
        assert!(matches!(
            error.reason(),
            SimpleReason::Custom(message)
                if message == "at most one aggregation (group_by or Aggregate) is permitted per rule body"
        ));
    }
}
