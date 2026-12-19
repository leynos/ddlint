//! Diagnostics for unterminated function and method calls.

use chumsky::error::SimpleReason;
use ddlint::parser::expression::parse_expression;
use rstest::rstest;

#[rstest]
#[case("foo(", 4..4)]
#[case("foo(x", 5..5)]
#[case("foo(x,", 6..6)]
#[case("x.foo(x", 7..7)]
#[case("foo(x }", 6..7)]
#[case("foo(bar(x)", 10..10)]
fn identifies_the_missing_close(#[case] source: &str, #[case] span: std::ops::Range<usize>) {
    let errors = parse_expression(source).expect_err("the call needs a closing parenthesis");
    assert_eq!(
        errors.len(),
        1,
        "a missing call closer should produce one diagnostic"
    );
    assert!(
        errors.iter().any(|error| {
            error.span() == span
                && matches!(
                    error.reason(),
                    SimpleReason::Custom(message) if message == "expected ')' to close call arguments"
                )
        }),
        "{source:?} should report the missing call parenthesis at {span:?}: {errors:?}"
    );
}
