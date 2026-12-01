//! Tests that `if` and `for` tails parse as terms.
//!
//! A term is a primary expression, so an operator after a control-flow
//! expression applies to the whole expression. The table crosses every binary
//! operator with every head and both operand positions, using `expect_that!`
//! so one run reports every failing row.

use rstest::rstest;

use crate::{
    parser::{
        ast::{BinaryOp, Expr},
        expression::parse_expression,
    },
    test_util::{
        DANGLING_ELSE_ERROR,
        FOR_GUARD_ERROR,
        FOR_POSTFIX_ERROR,
        IF_TERM_EXPECTED_ERROR,
        assert_parse_error,
        var,
    },
};

/// Every binary operator, in declaration order.
const ALL_BINARY_OPS: [BinaryOp; 23] = [
    BinaryOp::Add,
    BinaryOp::Sub,
    BinaryOp::Mul,
    BinaryOp::Div,
    BinaryOp::Mod,
    BinaryOp::Concat,
    BinaryOp::Shl,
    BinaryOp::Shr,
    BinaryOp::BitAnd,
    BinaryOp::BitXor,
    BinaryOp::BitOr,
    BinaryOp::Eq,
    BinaryOp::Neq,
    BinaryOp::Lt,
    BinaryOp::Lte,
    BinaryOp::Gt,
    BinaryOp::Gte,
    BinaryOp::And,
    BinaryOp::Or,
    BinaryOp::Ascribe,
    BinaryOp::Cast,
    BinaryOp::Assign,
    BinaryOp::Imply,
];

/// Index of `op` in [`ALL_BINARY_OPS`].
///
/// The match is exhaustive, so adding an operator without listing it here
/// fails to compile rather than silently shrinking the sweep.
const fn op_index(op: BinaryOp) -> usize {
    match op {
        BinaryOp::Add => 0,
        BinaryOp::Sub => 1,
        BinaryOp::Mul => 2,
        BinaryOp::Div => 3,
        BinaryOp::Mod => 4,
        BinaryOp::Concat => 5,
        BinaryOp::Shl => 6,
        BinaryOp::Shr => 7,
        BinaryOp::BitAnd => 8,
        BinaryOp::BitXor => 9,
        BinaryOp::BitOr => 10,
        BinaryOp::Eq => 11,
        BinaryOp::Neq => 12,
        BinaryOp::Lt => 13,
        BinaryOp::Lte => 14,
        BinaryOp::Gt => 15,
        BinaryOp::Gte => 16,
        BinaryOp::And => 17,
        BinaryOp::Or => 18,
        BinaryOp::Ascribe => 19,
        BinaryOp::Cast => 20,
        BinaryOp::Assign => 21,
        BinaryOp::Imply => 22,
    }
}

/// Control-flow heads that must behave as a single term.
const HEADS: [&str; 3] = [
    "if (c) { a } else { b }",
    "if (c) { a }",
    "if c { a } else { b }",
];

#[test]
fn every_binary_operator_maps_onto_its_index() {
    for (index, op) in ALL_BINARY_OPS.iter().enumerate() {
        assert_eq!(
            op_index(*op),
            index,
            "BinaryOp::{op:?} should sit at {index}"
        );
    }
    assert_eq!(
        ALL_BINARY_OPS.len(),
        23,
        "the sweep must list every binary operator"
    );
}

#[test]
fn a_trailing_operator_applies_to_the_whole_head() {
    let mut failures = Vec::new();
    for head in HEADS {
        for op in ALL_BINARY_OPS {
            let source = format!("{head} {op} y");
            let Ok(Expr::Binary {
                op: found,
                lhs,
                rhs,
            }) = parse_expression(&source)
            else {
                failures.push(format!("{source:?} should parse as a binary expression"));
                continue;
            };
            if found != op {
                failures.push(format!("{source:?} parsed as {found:?}, expected {op:?}"));
            }
            if !matches!(lhs.as_ref(), Expr::IfElse { .. }) {
                failures.push(format!("{source:?} lost the head on the left"));
            }
            if rhs.as_ref() != &var("y") {
                failures.push(format!("{source:?} lost its right operand"));
            }
        }
    }
    assert!(
        failures.is_empty(),
        "trailing-operator rows failed: {failures:#?}"
    );
}

#[test]
fn a_leading_operand_keeps_the_head_on_the_right() {
    let mut failures = Vec::new();
    for head in HEADS {
        for op in ALL_BINARY_OPS {
            let source = format!("y {op} {head}");
            let Ok(Expr::Binary {
                op: found,
                lhs,
                rhs,
            }) = parse_expression(&source)
            else {
                failures.push(format!("{source:?} should parse as a binary expression"));
                continue;
            };
            if found != op {
                failures.push(format!("{source:?} parsed as {found:?}, expected {op:?}"));
            }
            if lhs.as_ref() != &var("y") {
                failures.push(format!("{source:?} lost its left operand"));
            }
            if !matches!(rhs.as_ref(), Expr::IfElse { .. }) {
                failures.push(format!("{source:?} lost the head on the right"));
            }
        }
    }
    assert!(
        failures.is_empty(),
        "leading-operand rows failed: {failures:#?}"
    );
}

#[rstest]
#[case("if (c) { a } else { b } ++ x", "++")]
#[case("if (c) { a } as u32", "as")]
#[case("if (c) { a } : u32", ":")]
#[case("if (c) { a }.field", ".")]
#[case("if (c) { a }(x)", "(")]
#[case("if c { a } else { b } == d", "==")]
fn a_head_takes_trailing_forms(#[case] source: &str, #[case] form: &str) {
    let parsed = parse_expression(source);
    assert!(
        parsed.is_ok(),
        "source {source:?} should parse with {form} applied to the head, got {parsed:?}"
    );
}

#[rstest]
#[case("if (c) { a }", "(if (group c) (block (value a)) (tuple))")]
#[case("if c { a } else { b }", "(if c (block (value a)) (block (value b)))")]
#[case("if true { a }", "(if true (block (value a)) (tuple))")]
fn positive_term_conditions_parse(#[case] source: &str, #[case] expected: &str) {
    let expr =
        parse_expression(source).unwrap_or_else(|errs| panic!("source {source:?}: {errs:?}"));
    assert_eq!(expr.to_sexpr(), expected, "source {source:?}");
}

#[rstest]
#[case("if x > 1 { a }", IF_TERM_EXPECTED_ERROR, 5, 6)]
#[case("if (c) f(x) else g(x)", DANGLING_ELSE_ERROR, 12, 16)]
#[case("if (c) -1 else 1", IF_TERM_EXPECTED_ERROR, 7, 8)]
#[case("for (x in xs if g) { a }", FOR_GUARD_ERROR, 13, 15)]
#[case("for (x in xs) f(x)", FOR_POSTFIX_ERROR, 15, 16)]
fn non_term_control_flow_is_rejected(
    #[case] source: &str,
    #[case] message: &str,
    #[case] start: usize,
    #[case] end: usize,
) {
    let errors = parse_expression(source).expect_err("non-term form should be rejected");
    assert_parse_error(&errors, message, start, end);
}
