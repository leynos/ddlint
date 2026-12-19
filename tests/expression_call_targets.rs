//! Application of values produced by expressions through the public parser.

use ddlint::{
    parser::{ast::Expr, expression::parse_expression},
    test_util::var,
};
use rstest::rstest;

#[rstest]
#[case("(|y| y)(x)", "(|y| y)")]
#[case("compose(f, g)(x)", "compose(f, g)")]
fn applies_expression_to_arguments(#[case] source: &str, #[case] target: &str) {
    let parsed = parse_expression(source).expect("the call should parse");
    let expected_callee = parse_expression(target).expect("the target expression should parse");
    let Expr::Apply { callee, args } = parsed else {
        panic!("{source:?} should parse as value application, got {parsed:?}");
    };

    assert_eq!(
        *callee, expected_callee,
        "callee of {source:?} should retain its structure"
    );
    assert_eq!(
        args,
        vec![var("x")],
        "the call should retain its own argument"
    );
}

#[test]
fn applies_closure_in_rule_body() {
    let source = concat!(
        "input relation Source(x: string)\n",
        "output relation Answer(x: string)\n",
        "Answer(y) :- Source(x), var y = (|z| z)(x).",
    );
    let parsed = ddlint::parse(source);

    ddlint::test_util::assert_no_parse_errors(parsed.errors());
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the whole rule should parse"
    );
}
