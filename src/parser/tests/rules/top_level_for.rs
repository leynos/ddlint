//! Top-level `for` statements lower into rules.
//!
//! Each row transcribes an upstream `convertStatement` equation or a form from
//! the tutorial, and asserts the lowered rules by rendering them. The renderer
//! prints the head, the optional location, and each body term, so a row that
//! loses a guard, reverses a branch, or drops a binder fails visibly.

use rstest::rstest;

use super::super::helpers::{parse_err, parse_ok};
use crate::{
    parser::ast::SemanticRuleOrigin,
    test_util::{ErrorPattern, find_matching_error, render_semantic_rule},
};

/// Parse `src`, assert it produced no diagnostics, and render every rule.
fn rendered_rules(src: &str) -> Vec<String> {
    let parsed = parse_ok(src);
    parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect()
}

/// Assert that `src` reports `message` exactly once and lowers no rules.
#[track_caller]
fn assert_single_diagnostic(src: &str, message: &str) {
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a malformed statement should lower no rules, got {:?}",
        parsed.semantic_rules()
    );
    assert_eq!(
        parsed.errors().len(),
        1,
        "a malformed statement should report exactly one diagnostic for {src:?}, got {:?}",
        parsed.errors()
    );
    let pattern = ErrorPattern::from(message);
    assert!(
        find_matching_error(parsed.errors(), &pattern).is_some(),
        "expected diagnostic {message:?}, got {:?}",
        parsed.errors()
    );
}

#[test]
fn a_missing_location_expression_is_reported() {
    let src = "for (A(a)) B(a) @";
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a malformed location should lower no rules, got {:?}",
        parsed.semantic_rules()
    );
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains("expected an expression after `@`")),
        "expected the missing-location diagnostic, got {:?}",
        parsed.errors()
    );
}

#[test]
fn a_guard_with_a_stray_separator_lowers_no_rules() {
    let src = "for (A(a) if (x; y)) B(a)";
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a statement with diagnostics should lower no rules, got {:?}",
        parsed.semantic_rules()
    );
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains("separates items only inside a block")),
        "expected the stray-separator diagnostic, got {:?}",
        parsed.errors()
    );
}

#[rstest]
#[case("for (A(a)) B(a)", &["(call B a) :- (call A a)"])]
#[case("for (r in A(a)) B(a)", &["(call B a) :- r in (call A a)"])]
#[case(
    "for (r in A(a) if a > 0) B(a)",
    &["(call B a) :- r in (call A a), (> a 0)"]
)]
#[case(
    "for (A(a)) B(a) @ location(a)",
    &["(call B a) @ (call location a) :- (call A a)"]
)]
#[case(
    "for (&A(a)) B(a)",
    &["(call B a) :- (& (call A a))"]
)]
#[case(
    "for (A(a)) &B(a)",
    &["(call ref_new (call B a)) :- (call A a)"]
)]
#[case(
    "for (A(a)) { B(a); skip; C(a) }",
    &["(call B a) :- (call A a)", "(call C a) :- (call A a)"]
)]
#[case(
    "for (a in A(a)) for (b in B(b)) Pair(a, b)",
    &["(call Pair a b) :- a in (call A a), b in (call B b)"]
)]
#[case(
    "for (A(a)) { { a } in B(a) }",
    &["(call B a) :- (call A a), (block (value a))"]
)]
#[case(
    "for (A(a)) B(a) @ x.f",
    &["(call B a) @ (field x f) :- (call A a)"]
)]
#[case(
    "for (A(a)) { B(a); true in C(a) }",
    &[
        "(call B a) :- (call A a)",
        "(call C a) :- (call A a), true",
    ]
)]
fn lowers_statement_forms_to_rules(#[case] src: &str, #[case] expected: &[&str]) {
    assert_eq!(rendered_rules(src), expected);
}

#[test]
fn every_rule_records_its_statement_index_and_span() {
    let src = "for (A(a)) B(a)\nfor (C(c)) D(c)";
    let parsed = parse_ok(src);
    let rules = parsed.semantic_rules();
    assert_eq!(rules.len(), 2, "expected one rule per statement");
    let first = rules.first().expect("first rule");
    let second = rules.get(1).expect("second rule");

    assert_eq!(first.statement_index(), 0);
    assert_eq!(second.statement_index(), 1);
    assert_eq!(
        first.source_span().end,
        src.find("B(a)").expect("first insert") + "B(a)".len(),
        "the first rule should span the first statement only"
    );
    assert!(
        second.source_span().start > first.source_span().end,
        "the second statement should start after the first ends"
    );
    assert!(
        rules
            .iter()
            .all(|rule| rule.origin() == SemanticRuleOrigin::TopLevelFor),
        "all lowered rules carry the top-level `for` origin"
    );
}

#[test]
fn a_rule_head_span_covers_only_the_insert_head() {
    let src = "for (r in A(a) if a > 0) B(a)";
    let parsed = parse_ok(src);
    let rule = parsed.semantic_rules().first().expect("one rule");
    let head_span = rule.head_span();
    assert_eq!(
        src.get(head_span).expect("head span text"),
        "B(a)",
        "the head span should cover the insert atom"
    );
}

#[test]
fn a_statement_after_a_rule_on_the_same_line_is_scanned() {
    let src = "R(x) :- A(x). for (B(b)) C(b)";
    let parsed = parse_ok(src);
    assert_eq!(parsed.root().rules().len(), 1);
    assert_eq!(rendered_rules(src), ["(call C b) :- (call B b)"]);
}

#[rstest]
#[case(
    "for ((k, v) in Pairs(k, v)) Out(k)",
    crate::parser::error_messages::TOP_LEVEL_FOR_BINDER_ERROR
)]
#[case(
    "for (x in a + b) Out(x)",
    crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR
)]
#[case(
    "for (A(.f = e)) Out(x)",
    crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR
)]
#[case(
    "for (A[e]) Out(x)",
    crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR
)]
#[case(
    "for (A(a)) B(a).",
    crate::parser::error_messages::TOP_LEVEL_FOR_TERMINATOR_ERROR
)]
#[case(
    "for (A(a)) { B(a); }",
    crate::parser::error_messages::STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR
)]
#[case("for (A(a)) B(a) @", "expected an expression after `@`")]
fn malformed_statements_report_one_targeted_diagnostic(#[case] src: &str, #[case] message: &str) {
    assert_single_diagnostic(src, message);
}

#[test]
fn an_attribute_before_a_statement_is_rejected() {
    let src = "#[derive(Foo)]\nfor (A(a)) B(a)";
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "an attributed statement should not lower, got {:?}",
        parsed.semantic_rules()
    );
    assert!(
        !parsed.errors().is_empty(),
        "the attribute should be rejected"
    );
}
