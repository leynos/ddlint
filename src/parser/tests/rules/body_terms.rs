//! Tests for rule body term classification.

use super::super::helpers::parse_err;
use crate::{
    parser::ast::{BinaryOp, Expr, Pattern, RuleBodyTerm},
    test_util::{call, var},
};

macro_rules! assert_body_assignment {
    ($src:expr, $expected_terms_count:expr, $assignment_index:expr $(,)?) => {{
        // A macro rather than a function so a failure points at the calling
        // test, and so the arrangement's `expect` sits in the test body where
        // a failure is the verdict.
        let rule = super::super::helpers::parse_single_rule($src).expect("expected a single rule");
        $crate::parser::tests::rules::body_terms::rule_body_assignment(
            &rule,
            $expected_terms_count,
            $assignment_index,
        )
    }};
}

pub(super) fn rule_body_assignment(
    rule: &crate::parser::ast::rule::Rule,
    expected_terms_count: usize,
    assignment_index: usize,
) -> (Pattern, Expr) {
    let terms = match rule.body_terms() {
        Ok(terms) => terms,
        Err(errs) => panic!("body terms should parse: {errs:?}"),
    };
    assert_eq!(terms.len(), expected_terms_count);
    let assignment = match terms.get(assignment_index) {
        Some(RuleBodyTerm::Assignment(assign)) => assign,
        other => panic!("expected assignment term, got {other:?}"),
    };
    (assignment.pattern.clone(), assignment.value.clone())
}

#[test]
fn body_terms_capture_flatmap_assignments() {
    let src = "Flat(ip) :- Source(addrs), var ip = FlatMap(extract_ips(addrs)).";
    let (pattern, value) = assert_body_assignment!(src, 2, 1);
    assert_eq!(
        pattern,
        Pattern::Var {
            declared: true,
            name: "ip".to_owned()
        }
    );
    assert_eq!(
        value,
        call("FlatMap", vec![call("extract_ips", vec![var("addrs")])])
    );
}

#[test]
fn body_terms_capture_tuple_bind_assignments() {
    let src = "Joined(key, value) :- Source(pairs), (key, value) = FlatMap(extract_pairs(pairs)).";
    let (pattern, _value) = assert_body_assignment!(src, 2, 1);
    assert_eq!(
        pattern,
        Pattern::Tuple(vec![
            Pattern::Var {
                declared: false,
                name: "key".to_owned(),
            },
            Pattern::Var {
                declared: false,
                name: "value".to_owned(),
            },
        ])
    );
}

#[test]
fn body_terms_shift_assignment_pattern_error_spans() {
    let pattern_src = r#""${x}""#;
    let Err(pattern_errors) = crate::parser::pattern::parse_pattern(pattern_src) else {
        panic!("expected pattern parser to reject interpolated string patterns");
    };
    let base_span = pattern_errors
        .iter()
        .find(|err| format!("{err:?}").contains("interpolated strings are not allowed"))
        .unwrap_or_else(|| panic!("expected interpolation diagnostic, got {pattern_errors:?}"))
        .span();

    let src = format!("Bad() :- Source(), {pattern_src} = FlatMap(foo()).");
    let parsed = parse_err(src.as_str());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let errors = match rule.body_terms() {
        Ok(terms) => panic!("expected body terms error, got {terms:?}"),
        Err(errs) => errs,
    };

    let pattern_start = src
        .find(pattern_src)
        .unwrap_or_else(|| panic!("expected pattern source {pattern_src:?} in rule"));
    let expected_span = (pattern_start + base_span.start)..(pattern_start + base_span.end);
    let shifted = errors
        .iter()
        .find(|err| format!("{err:?}").contains("interpolated strings are not allowed"))
        .unwrap_or_else(|| panic!("expected interpolation diagnostic, got {errors:?}"));
    assert_eq!(shifted.span(), expected_span);
}

#[test]
fn body_terms_shift_assignment_value_error_spans() {
    let value_src = "1 2";
    let Err(value_errors) = crate::parser::expression::parse_expression(value_src) else {
        panic!("expected expression parser to reject invalid value source");
    };
    let base_span = value_errors
        .first()
        .unwrap_or_else(|| panic!("expected expression parse error, got {value_errors:?}"))
        .span();

    let src = format!("Bad() :- Source(), x = {value_src}.");
    let parsed = parse_err(src.as_str());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let errors = match rule.body_terms() {
        Ok(terms) => panic!("expected body terms error, got {terms:?}"),
        Err(errs) => errs,
    };

    let value_start = src
        .find(value_src)
        .unwrap_or_else(|| panic!("expected value source {value_src:?} in rule"));
    let expected_span = (value_start + base_span.start)..(value_start + base_span.end);
    assert!(
        errors.iter().any(|err| err.span() == expected_span),
        "expected shifted value error span {expected_span:?}, got {errors:?}",
    );
}

#[test]
fn body_terms_rejects_whitespace_only_value() {
    let src = "Bad() :- Source(), x =   .";
    let parsed = parse_err(src);
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let errors = match rule.body_terms() {
        Ok(terms) => panic!("expected body terms error, got {terms:?}"),
        Err(errs) => errs,
    };
    assert!(
        errors
            .iter()
            .any(|e| format!("{e:?}").contains("expected expression after '='")),
        "expected 'expected expression after =' diagnostic, got {errors:?}",
    );
}

#[test]
fn loop_left_hand_side_is_an_assignment_target_error() {
    // `=` splits the literal at the loop, so the loop itself would be the
    // assignment target; upstream's `checkLExpr` rejects it.
    let src = "R(x) :- S(xs), for (x in xs) y = f(x).";
    let parsed = parse_err(src);
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let Err(errors) = rule.body_terms() else {
        panic!("expected the loop left-hand side to be rejected");
    };
    assert!(
        errors.iter().any(|error| matches!(
            error.reason(),
            chumsky::error::SimpleReason::Custom(message)
                if message == crate::parser::error_messages::ASSIGNMENT_TARGET_ERROR
        )),
        "expected the assignment-target diagnostic, got {errors:?}"
    );
}

/// The term-level `elhs` probe reads a dotted lvalue in a loop body.
///
/// Upstream's `term` tries `elhs` before the ordinary productions, so
/// `for (x in xs) acc.f = x` reads `acc.f` as the loop body and leaves `= x`
/// to the enclosing expression. `checkLExpr` then rejects the loop as an
/// assignment target, and the diagnostic covers the dotted lvalue.
#[test]
fn a_dotted_loop_body_lvalue_is_an_assignment_target() {
    let src = "R(x) :- S(xs), for (x in xs) acc.f = x.";
    // The scanner keeps the whole literal, including the access dot, so the
    // assignment-target defect is reported by rule-body classification; the
    // parse also reports the pattern mismatch on the same left-hand side.
    let parsed = parse_err(src);
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let Err(errors) = rule.body_terms() else {
        panic!("expected the loop left-hand side to be rejected");
    };
    let targets: Vec<_> = errors
        .iter()
        .filter(|error| {
            matches!(
                error.reason(),
                chumsky::error::SimpleReason::Custom(message)
                    if message == crate::parser::error_messages::ASSIGNMENT_TARGET_ERROR
            )
        })
        .collect();
    assert_eq!(
        targets.len(),
        1,
        "expected exactly one assignment-target error, got {errors:?}"
    );
    let span = targets.first().expect("one target error").span();
    let text = src.get(span).unwrap_or_default();
    assert!(
        text.contains("acc.f"),
        "the diagnostic should cover the dotted lvalue, got {text:?}"
    );
}

/// The term-level `elhs` probe returns the dotted lvalue as a field access.
#[test]
fn a_loop_body_lvalue_probe_reads_a_field_access() {
    let expr = crate::parser::expression::parse_expression("for (x in xs) acc.f = x")
        .expect("the loop and assignment should parse");
    let Expr::Binary { op, lhs, .. } = expr else {
        panic!("expected an assignment expression, got {expr:?}");
    };
    assert_eq!(op, BinaryOp::Assign, "expected the assignment operator");
    let Expr::ForLoop { body, .. } = *lhs else {
        panic!("expected the loop as the assignment target, got {lhs:?}");
    };
    assert_eq!(
        *body,
        Expr::FieldAccess {
            expr: Box::new(var("acc")),
            field: "f".to_owned(),
        },
        "the probe should read `acc.f` as the loop body"
    );
}
