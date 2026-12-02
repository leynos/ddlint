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
    parser::ast::{Expr, SemanticBodyTerm, SemanticRule, SemanticRuleOrigin},
    test_util::{ErrorPattern, find_matching_error, render_semantic_rule, render_semantic_term},
};

/// A source snippet and the diagnostic it should report.
struct DiagnosticCase {
    src: &'static str,
    expected: &'static str,
}

/// A source snippet and the rules it should render.
struct RenderCase {
    src: &'static str,
    expected: &'static [&'static str],
}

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
fn assert_single_diagnostic(case: &DiagnosticCase) {
    let parsed = parse_err(case.src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a malformed statement should lower no rules, got {:?}",
        parsed.semantic_rules()
    );
    assert_eq!(
        parsed.errors().len(),
        1,
        "a malformed statement should report exactly one diagnostic for {:?}, got {:?}",
        case.src,
        parsed.errors()
    );
    let pattern = ErrorPattern::from(case.expected);
    assert!(
        find_matching_error(parsed.errors(), &pattern).is_some(),
        "expected diagnostic {:?}, got {:?}",
        case.expected,
        parsed.errors()
    );
}

#[rstest]
#[case(DiagnosticCase { src: "for (A(a)) B(a) @", expected: "expected an expression after `@`" })]
#[case(DiagnosticCase { src: "for (A(a) if (x; y)) B(a)", expected: "separates items only inside a block" })]
fn malformed_statements_lower_no_rules(#[case] case: DiagnosticCase) {
    let parsed = parse_err(case.src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a statement with diagnostics should lower no rules for {:?}, got {:?}",
        case.src,
        parsed.semantic_rules()
    );
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains(case.expected)),
        "expected a diagnostic containing {:?} for {:?}, got {:?}",
        case.expected,
        case.src,
        parsed.errors()
    );
}

#[rstest]
#[case(RenderCase { src: "for (A(a)) B(a)", expected: &["(call B a) :- (call A a)"] })]
#[case(RenderCase { src: "for (r in A(a)) B(a)", expected: &["(call B a) :- r in (call A a)"] })]
#[case(RenderCase { src: "for (r in A(a) if a > 0) B(a)", expected: &["(call B a) :- r in (call A a), (> a 0)"] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ location(a)", expected: &["(call B a) @ (call location a) :- (call A a)"] })]
#[case(RenderCase { src: "for (&A(a)) B(a)", expected: &["(call B a) :- (& (call A a))"] })]
#[case(RenderCase { src: "for (A(a)) &B(a)", expected: &["(call ref_new (call B a)) :- (call A a)"] })]
#[case(RenderCase { src: "for (A(a)) { B(a); skip; C(a) }", expected: &["(call B a) :- (call A a)", "(call C a) :- (call A a)"] })]
#[case(RenderCase { src: "for (a in A(a)) for (b in B(b)) Pair(a, b)", expected: &["(call Pair a b) :- a in (call A a), b in (call B b)"] })]
#[case(RenderCase { src: "for (A(a)) { { a } in B(a) }", expected: &["(call B a) :- (call A a), (block (value a))"] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ x.f", expected: &["(call B a) @ (field x f) :- (call A a)"] })]
#[case(RenderCase { src: "for (A(a)) x.f in B(a)", expected: &["(call B a) :- (call A a), (field x f)"] })]
#[case(RenderCase { src: "for (A(a)) { B(a); true in C(a) }", expected: &[
        "(call B a) :- (call A a)",
        "(call C a) :- (call A a), true",
    ] })]
fn lowers_statement_forms_to_rules(#[case] case: RenderCase) {
    assert_eq!(rendered_rules(case.src), case.expected);
}

/// One row of the semantic-rule field table.
///
/// Each row pins the exact span offsets and the rendered value of every field
/// the lowering sets, so a span that lands on a look-alike token or a lost
/// location fails as surely as a mis-rendered rule.
struct RuleFields {
    src: &'static str,
    rule_index: usize,
    statement_index: usize,
    source_span: std::ops::Range<usize>,
    head_span: std::ops::Range<usize>,
    head: &'static str,
    location: Option<&'static str>,
    term_spans: &'static [(usize, usize)],
    terms: &'static [&'static str],
}

#[rstest]
#[case(RuleFields {
    src: "for (r in A(a) if a > 0) B(a) @ l(a)",
    rule_index: 0,
    statement_index: 0,
    source_span: 0..36,
    head_span: 25..29,
    head: "(call B a)",
    location: Some("(call l a)"),
    term_spans: &[(10, 14), (18, 23)],
    terms: &["r in (call A a)", "(> a 0)"],
})]
#[case(RuleFields {
    src: "for (A(a)) B(a)\nfor (C(c)) D(c)",
    rule_index: 1,
    statement_index: 1,
    source_span: 16..31,
    head_span: 27..31,
    head: "(call D c)",
    location: None,
    term_spans: &[(21, 25)],
    terms: &["(call C c)"],
})]
#[case(RuleFields {
    src: "for (A(a)) { B(a); skip; C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_span: 0..31,
    head_span: 25..29,
    head: "(call C a)",
    location: None,
    term_spans: &[(5, 9)],
    terms: &["(call A a)"],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 0,
    statement_index: 0,
    source_span: 0..35,
    head_span: 21..25,
    head: "(call B a)",
    location: None,
    term_spans: &[(5, 9), (15, 19)],
    terms: &["(call A a)", "(call c a)"],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 1,
    statement_index: 0,
    source_span: 0..35,
    head_span: 31..35,
    head: "(call C a)",
    location: None,
    term_spans: &[(5, 9), (15, 19)],
    terms: &["(call A a)", "not ((call c a))"],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 0,
    statement_index: 0,
    source_span: 0..45,
    head_span: 28..32,
    head: "(call B a)",
    location: None,
    term_spans: &[(5, 9), (18, 19)],
    terms: &["(call A a)", "(match a (arm 1 true) (arm _ false))"],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_span: 0..45,
    head_span: 39..43,
    head: "(call C a)",
    location: None,
    term_spans: &[(5, 9), (18, 19)],
    terms: &["(call A a)", "(match a (arm 1 false) (arm _ true))"],
})]
#[case(RuleFields {
    src: "for (A(a)) x = f(a) in B(x)",
    rule_index: 0,
    statement_index: 0,
    source_span: 0..27,
    head_span: 23..27,
    head: "(call B x)",
    location: None,
    term_spans: &[(5, 9), (11, 19)],
    terms: &["(call A a)", "x = (call f a)"],
})]
fn semantic_rule_fields_are_pinned(#[case] case: RuleFields) {
    let parsed = parse_ok(case.src);
    let rule = parsed
        .semantic_rules()
        .get(case.rule_index)
        .expect("the table's rule index should exist");
    assert_rule_spans(rule, &case);
    assert_rule_values(rule, &case);
}

/// Assert the rule's indices and exact span offsets.
fn assert_rule_spans(rule: &SemanticRule, case: &RuleFields) {
    assert_eq!(
        rule.statement_index(),
        case.statement_index,
        "statement index for {:?}",
        case.src
    );
    assert_eq!(
        rule.source_span(),
        case.source_span,
        "source span for {:?}",
        case.src
    );
    assert_eq!(
        rule.head_span(),
        case.head_span,
        "head span for {:?}",
        case.src
    );
    let spans: Vec<(usize, usize)> = rule
        .body()
        .iter()
        .map(|term| {
            let span = SemanticBodyTerm::span(term);
            (span.start, span.end)
        })
        .collect();
    assert_eq!(spans, case.term_spans, "body term spans for {:?}", case.src);
}

/// Assert the rule's rendered values and origin.
fn assert_rule_values(rule: &SemanticRule, case: &RuleFields) {
    assert_eq!(rule.head().to_sexpr(), case.head, "head for {:?}", case.src);
    assert_eq!(
        rule.location().map(Expr::to_sexpr).as_deref(),
        case.location,
        "location for {:?}",
        case.src
    );
    let terms: Vec<String> = rule.body().iter().map(render_semantic_term).collect();
    assert_eq!(terms, case.terms, "body terms for {:?}", case.src);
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
#[case(DiagnosticCase { src: "for ((k, v) in Pairs(k, v)) Out(k)", expected: crate::parser::error_messages::TOP_LEVEL_FOR_BINDER_ERROR })]
#[case(DiagnosticCase { src: "for (x in a + b) Out(x)", expected: crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR })]
#[case(DiagnosticCase { src: "for (A(.f = e)) Out(x)", expected: crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR })]
#[case(DiagnosticCase { src: "for (A[e]) Out(x)", expected: crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR })]
#[case(DiagnosticCase { src: "for (A(a)) B(a).", expected: crate::parser::error_messages::TOP_LEVEL_FOR_TERMINATOR_ERROR })]
#[case(DiagnosticCase { src: "for (A(a)) { B(a); }", expected: crate::parser::error_messages::STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR })]
#[case(DiagnosticCase { src: "for (A(a)) B(a) @", expected: "expected an expression after `@`" })]
fn malformed_statements_report_one_targeted_diagnostic(#[case] case: DiagnosticCase) {
    assert_single_diagnostic(&case);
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
