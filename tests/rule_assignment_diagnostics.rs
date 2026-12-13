//! File-coordinate diagnostics shared by parser and AST assignment paths.

use chumsky::error::SimpleReason;
use ddlint::{SyntaxKind, parse};

#[test]
fn assignment_value_uses_the_same_rule_body_policy_in_both_paths() {
    let source = "// résumé\nAnswer(out) :- Source(x), var out = return x.";
    let parsed = parse(source);
    let start = source
        .find("return")
        .expect("the fixture includes the return keyword");
    let expected_span = start..start + "return".len();

    let rule = parsed
        .root()
        .rules()
        .into_iter()
        .next()
        .expect("the rule should survive diagnostic recovery");
    let accessor_errors = rule
        .body_terms()
        .expect_err("the AST accessor must reject a return in an assignment");

    let is_misplaced_return = |error: &chumsky::error::Simple<SyntaxKind>| {
        error.span() == expected_span
            && matches!(
                error.reason(),
                SimpleReason::Custom(message) if message.contains("is not valid in a rule body")
            )
    };
    assert!(
        parsed.errors().iter().any(is_misplaced_return),
        "parsing should report the keyword in file coordinates: {:?}",
        parsed.errors(),
    );
    assert!(
        accessor_errors.iter().any(is_misplaced_return),
        "AST access should report the same keyword in file coordinates: {accessor_errors:?}",
    );
}
