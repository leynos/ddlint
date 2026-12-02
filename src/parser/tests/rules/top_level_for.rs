//! Top-level `for` statements lower into rules.
//!
//! Each row transcribes an upstream `convertStatement` equation or a form from
//! the tutorial, and asserts the lowered rules by rendering them. The renderer
//! prints the head, the optional location, and each body term, so a row that
//! loses a guard, reverses a branch, or drops a binder fails visibly.

use pretty_assertions::assert_eq;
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

#[rstest]
#[case("for (A(a)) B(a) @", "expected an expression after `@`")]
#[case("for (A(a) if (x; y)) B(a)", "separates items only inside a block")]
fn malformed_statements_lower_no_rules(#[case] src: &str, #[case] needle: &str) {
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a statement with diagnostics should lower no rules for {src:?}, got {:?}",
        parsed.semantic_rules()
    );
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains(needle)),
        "expected a diagnostic containing {needle:?} for {src:?}, got {:?}",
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
    "for (A(a)) x.f in B(a)",
    &["(call B a) :- (call A a), (field x f)"]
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

/// One row of the semantic-rule field table.
///
/// `terms` lists the source text each body term's span covers, in order, so a
/// term that swallows a separator or loses a guard is caught as well as a
/// mis-rendered one.
struct RuleFields {
    src: &'static str,
    rule_index: usize,
    statement_index: usize,
    source_text: &'static str,
    head_text: &'static str,
    term_texts: &'static [&'static str],
}

#[rstest]
#[case(RuleFields {
    src: "for (r in A(a) if a > 0) B(a) @ l(a)",
    rule_index: 0,
    statement_index: 0,
    source_text: "for (r in A(a) if a > 0) B(a) @ l(a)",
    head_text: "B(a)",
    term_texts: &["A(a)", "a > 0"],
})]
#[case(RuleFields {
    src: "for (A(a)) B(a)\nfor (C(c)) D(c)",
    rule_index: 1,
    statement_index: 1,
    source_text: "for (C(c)) D(c)",
    head_text: "D(c)",
    term_texts: &["C(c)"],
})]
#[case(RuleFields {
    src: "for (A(a)) { B(a); skip; C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_text: "for (A(a)) { B(a); skip; C(a) }",
    head_text: "C(a)",
    term_texts: &["A(a)"],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 0,
    statement_index: 0,
    source_text: "for (A(a)) if (c(a)) B(a) else C(a)",
    head_text: "B(a)",
    term_texts: &["A(a)", "c(a)"],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 1,
    statement_index: 0,
    source_text: "for (A(a)) if (c(a)) B(a) else C(a)",
    head_text: "C(a)",
    term_texts: &["A(a)", "c(a)"],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 0,
    statement_index: 0,
    source_text: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    head_text: "B(a)",
    term_texts: &["A(a)", "a"],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_text: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    head_text: "C(a)",
    term_texts: &["A(a)", "a"],
})]
#[case(RuleFields {
    src: "for (A(a)) x = f(a) in B(x)",
    rule_index: 0,
    statement_index: 0,
    source_text: "for (A(a)) x = f(a) in B(x)",
    head_text: "B(x)",
    term_texts: &["A(a)", "x = f(a)"],
})]
fn semantic_rule_fields_are_pinned(#[case] case: RuleFields) {
    let parsed = parse_ok(case.src);
    let span_text = |span: &crate::Span| {
        case.src
            .get(span.clone())
            .expect("a rule span should lie on source character boundaries")
    };
    let rule = parsed
        .semantic_rules()
        .get(case.rule_index)
        .expect("the table's rule index should exist");
    assert_eq!(
        rule.statement_index(),
        case.statement_index,
        "statement index for {:?}",
        case.src
    );
    assert_eq!(
        span_text(&rule.source_span()),
        case.source_text,
        "source span for {:?}",
        case.src
    );
    assert_eq!(
        span_text(&rule.head_span()),
        case.head_text,
        "head span for {:?}",
        case.src
    );
    let term_texts: Vec<&str> = rule
        .body()
        .iter()
        .map(|term| span_text(&term.span()))
        .collect();
    assert_eq!(
        term_texts, case.term_texts,
        "body term spans for {:?}",
        case.src
    );
    assert_eq!(
        rule.origin(),
        SemanticRuleOrigin::TopLevelFor,
        "origin for {:?}",
        case.src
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
