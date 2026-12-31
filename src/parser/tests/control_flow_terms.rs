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
        FOR_BODY_TERM_ERROR,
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

/// Which side of the head the operator occupies.
#[derive(Clone, Copy)]
enum Side {
    /// `head ⊕ y`: the head is the left operand.
    Trailing,
    /// `y ⊕ head`: the head is the right operand.
    Leading,
}

#[test]
fn an_operator_binds_to_the_whole_head_on_either_side() {
    let failures: Vec<String> = head_sweep_rows()
        .filter_map(|(head, op, side)| head_sweep_failure(head, op, side))
        .collect();
    assert!(failures.is_empty(), "head sweep failed: {failures:#?}");
}

/// Every head/operator/side row of the sweep.
fn head_sweep_rows() -> impl Iterator<Item = (&'static str, BinaryOp, Side)> {
    HEADS.into_iter().flat_map(|head| {
        ALL_BINARY_OPS
            .into_iter()
            .flat_map(move |op| [Side::Trailing, Side::Leading].map(|side| (head, op, side)))
    })
}

/// Return a failure message for one head/operator/side row, if it fails.
fn head_sweep_failure(head: &str, op: BinaryOp, side: Side) -> Option<String> {
    let source = match side {
        Side::Trailing => format!("{head} {op} y"),
        Side::Leading => format!("y {op} {head}"),
    };
    let Ok(Expr::Binary {
        op: found,
        lhs,
        rhs,
    }) = parse_expression(&source)
    else {
        return Some(format!("{source:?} should parse as a binary expression"));
    };
    if found != op {
        return Some(format!("{source:?} parsed as {found:?}, expected {op:?}"));
    }
    let (outer, inner) = match side {
        Side::Trailing => (lhs.as_ref(), rhs.as_ref()),
        Side::Leading => (rhs.as_ref(), lhs.as_ref()),
    };
    if !matches!(outer, Expr::IfElse { .. }) {
        return Some(format!("{source:?} lost the head as the outer operand"));
    }
    if inner != &var("y") {
        return Some(format!("{source:?} lost its other operand"));
    }
    None
}

/// A postfix field access attaches to the whole control-flow head.
#[rstest]
#[case("if (c) { a }.field")]
#[case("if c { a } else { b }.field")]
fn a_postfix_field_applies_to_the_whole_head(#[case] source: &str) {
    let expr = parse_expression(source)
        .unwrap_or_else(|errs| panic!("source {source:?} should parse: {errs:?}"));
    let Expr::FieldAccess { expr: inner, field } = expr else {
        panic!("source {source:?} should parse as a field access, got {expr:?}");
    };
    assert!(
        matches!(*inner, Expr::IfElse { .. }),
        "source {source:?} should apply {field:?} to the whole head, got {inner:?}"
    );
}

/// A postfix call attaches to the whole control-flow head.
#[rstest]
#[case("if (c) { a }(x)")]
#[case("if c { a } else { b }(x)")]
fn a_postfix_call_applies_to_the_whole_head(#[case] source: &str) {
    let expr = parse_expression(source)
        .unwrap_or_else(|errs| panic!("source {source:?} should parse: {errs:?}"));
    let Expr::Apply { callee, args } = expr else {
        panic!("source {source:?} should parse as an application, got {expr:?}");
    };
    assert!(
        matches!(*callee, Expr::IfElse { .. }),
        "source {source:?} should call the whole head, got {callee:?}"
    );
    assert_eq!(
        args.len(),
        1,
        "source {source:?} should keep its single argument, got {args:?}"
    );
}

#[rstest]
#[case("if (c) { a } else { b } ++ x")]
#[case("if (c) { a } as u32")]
#[case("if (c) { a } : u32")]
#[case("if (c) { a }.field")]
#[case("if (c) { a }(x)")]
#[case("if c { a } else { b } == d")]
fn a_head_takes_trailing_forms(#[case] source: &str) {
    let parsed = parse_expression(source);
    assert!(
        parsed.is_ok(),
        "source {source:?} should accept a trailing form, got {parsed:?}"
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

/// One rejected control-flow case.
struct RejectionCase {
    source: &'static str,
    message: &'static str,
    span: (usize, usize),
}

#[rstest]
#[case(RejectionCase { source: "if x > 1 { a }", message: IF_TERM_EXPECTED_ERROR, span: (5, 6) })]
#[case(RejectionCase { source: "if (c) f(x) else g(x)", message: DANGLING_ELSE_ERROR, span: (12, 16) })]
#[case(RejectionCase { source: "if (c) -1 else 1", message: IF_TERM_EXPECTED_ERROR, span: (7, 8) })]
#[case(RejectionCase { source: "for (x in xs if g) { a }", message: FOR_GUARD_ERROR, span: (13, 15) })]
#[case(RejectionCase { source: "for (x in xs) -x", message: FOR_BODY_TERM_ERROR, span: (14, 15) })]
#[case(RejectionCase { source: "for (x in xs) f(x)", message: FOR_POSTFIX_ERROR, span: (15, 16) })]
#[case(RejectionCase { source: "for (x in xs) -1", message: FOR_BODY_TERM_ERROR, span: (14, 15) })]
#[case(RejectionCase { source: "(for (x in xs) x).f", message: FOR_POSTFIX_ERROR, span: (17, 18) })]
fn non_term_control_flow_is_rejected(#[case] case: RejectionCase) {
    let RejectionCase {
        source,
        message,
        span: (start, end),
    } = case;
    let errors = parse_expression(source).expect_err("non-term form should be rejected");
    assert_parse_error(&errors, message, start, end);
}
