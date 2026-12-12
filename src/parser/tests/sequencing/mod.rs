//! Tests for `;` sequencing.
//!
//! Upstream `DDlog` has no sequencing operator: `;` separates the items of a
//! brace block and has no other meaning. These tests pin that a stray `;`
//! yields exactly one diagnostic at its own span, that the following item is
//! consumed for recovery, and that a block still sequences its items. The
//! generated cases live in [`props`].

mod props;

use rstest::rstest;

use crate::{
    parser::{ast::Expr, expression::parse_expression},
    test_util::{SEMICOLON_OUTSIDE_BLOCK_ERROR, assert_parse_error, block, if_expr, tuple, var},
};

/// Parse `src` and assert the expected number of stray-separator diagnostics
/// at the recorded spans.
fn assert_stray_separators(src: &str, spans: &[(usize, usize)]) {
    let errors = parse_expression(src).expect_err("a stray `;` should be rejected");
    assert_eq!(
        errors.len(),
        spans.len(),
        "source {src:?} should report one diagnostic per stray separator, got {errors:?}"
    );
    for ((start, end), error) in spans.iter().zip(&errors) {
        assert_eq!(
            error.reason(),
            &chumsky::error::SimpleReason::Custom(SEMICOLON_OUTSIDE_BLOCK_ERROR.to_owned()),
            "source {src:?} should report the stray-separator message, got {error:?}"
        );
        assert_eq!(
            error.span(),
            *start..*end,
            "source {src:?} should point at the separator, got {error:?}"
        );
    }
}

#[rstest]
#[case::group("(a; b)", &[(2, 3)])]
#[case::call_arguments("f(a; b)", &[(3, 4)])]
#[case::vector_item("[a; b]", &[(2, 3)])]
#[case::struct_field("S { x: a; b }", &[(8, 9)])]
#[case::match_arm("match (x) { _ -> a; b }", &[(18, 19)])]
#[case::return_value("return x; y", &[(8, 9)])]
#[case::trailing("x ;", &[(2, 3)])]
#[case::top_level("a; b", &[(1, 2)])]
#[case::two_separators("(a; b; c)", &[(2, 3), (5, 6)])]
#[case::adjacent_separators("a;;b", &[(1, 2), (2, 3)])]
fn a_stray_semicolon_is_reported_once_per_separator(
    #[case] src: &str,
    #[case] spans: &[(usize, usize)],
) {
    assert_stray_separators(src, spans);
}

#[rstest]
#[case::items("{ a; b }", block(vec![var("a")], Some(var("b"))))]
#[case::tuple_item("{ (a, b); c }", block(vec![tuple(vec![var("a"), var("b")])], Some(var("c"))))]
#[case::control_flow_item(
    "{ if (c) { a } else { b }; d }",
    block(
        vec![if_expr(
            Expr::Group(Box::new(var("c"))),
            block(vec![], Some(var("a"))),
            Some(block(vec![], Some(var("b")))),
        )],
        Some(var("d")),
    )
)]
fn a_block_still_sequences_its_items(#[case] src: &str, #[case] expected: Expr) {
    let expr =
        parse_expression(src).unwrap_or_else(|errs| panic!("source {src:?} errors: {errs:?}"));
    assert_eq!(expr, expected, "source {src:?} should parse as a block");
}

#[test]
fn a_rule_body_literal_reports_the_stray_separator() {
    let src = "R(x) :- A(x); B(x).";
    let parsed = crate::parse(src);
    assert_parse_error(parsed.errors(), SEMICOLON_OUTSIDE_BLOCK_ERROR, 12, 13);
}
