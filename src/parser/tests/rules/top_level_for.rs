//! Top-level `for` statements lower into rules.
//!
//! Each row transcribes an upstream `convertStatement` equation or a form from
//! the tutorial, and asserts the lowered rules by rendering them. The renderer
//! prints the head, the optional location, and each body term, so a row that
//! loses a guard, reverses a branch, or drops a binder fails visibly.

use pretty_assertions::assert_eq;
use rstest::rstest;

use super::super::helpers::{parse_err, parse_ok};
use crate::test_util::{ErrorPattern, find_matching_error, render_semantic_rule};

#[path = "top_level_for_fields.rs"]
mod fields;

#[path = "top_level_for_scan.rs"]
mod scan;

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
#[case(RenderCase { src: "for (R(x)) match (x) { 0 -> A(x), _ -> true in B(x) }", expected: &[
        "(call A x) :- (call R x), (match x (arm 0 true) (arm _ false))",
        "(call B x) :- (call R x), (match x (arm 0 false) (arm _ true)), true",
    ] })]
#[case(RenderCase { src: "for (A(a)) { B(a); x = f(a) in C(x) }", expected: &[
        "(call B a) :- (call A a)",
        "(call C x) :- (call A a), x = (call f a)",
    ] })]
#[case(RenderCase { src: "for (R([1])) Out(1)", expected: &["(call Out 1) :- (call R (vec 1))"] })]
#[case(RenderCase { src: "for (A(a)) x + for (y in ys) y in B(a)", expected: &[
        "(call B a) :- (call A a), (+ x (for y ys y))",
    ] })]
#[case(RenderCase { src: "for (R(x)) match (x) { 0 -> A(x), _ -> y = 1 in B(y) }", expected: &[
        "(call A x) :- (call R x), (match x (arm 0 true) (arm _ false))",
        "(call B y) :- (call R x), (match x (arm 0 false) (arm _ true)), y = 1",
    ] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ x. f", expected: &["(call B a) @ (field x f) :- (call A a)"] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ loc -<1>", expected: &[
        "(delay 1 (call B a)) @ loc :- (call A a)",
    ] })]
#[case(RenderCase { src: "for (_row in A(a)) B(a)", expected: &["(call B a) :- _row in (call A a)"] })]
#[case(RenderCase { src: "for (std::Pred(a)) B(a)", expected: &["(call B a) :- (call std::Pred a)"] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ l = r for (C(c)) x = 1 in D(x)", expected: &[
        "(call B a) @ (= l r) :- (call A a)",
        "(call D x) :- (call C c), x = 1",
    ] })]
#[case(RenderCase { src: "for (A(a)) var b = for (x in xs) { x } in B(b)", expected: &[
        "(call B b) :- (call A a), var b = (for x xs (block (value x)))",
    ] })]
#[case(RenderCase { src: "for (A(a)) B(a) @ l(a) for (C(c)) D(c) @ l(c)", expected: &[
        "(call B a) @ (call l a) :- (call A a)",
        "(call D c) @ (call l c) :- (call C c)",
    ] })]
#[case(RenderCase { src: "for (A(a)) B(a) for (C(c)) D(c)", expected: &[
        "(call B a) :- (call A a)",
        "(call D c) :- (call C c)",
    ] })]
#[case(RenderCase { src: "for (R(x)) if (c(x)) A(x) else true in B(x)", expected: &[
        "(call A x) :- (call R x), (call c x)",
        "(call B x) :- (call R x), not ((call c x)), true",
    ] })]
#[case(RenderCase { src: "for (A(a)) { B(a); true in C(a) }", expected: &[
        "(call B a) :- (call A a)",
        "(call C a) :- (call A a), true",
    ] })]
#[case(RenderCase { src: "for (R(x)) true in var y = 1 in Out(y)", expected: &[
        "(call Out y) :- (call R x), true, var y = 1",
    ] })]
fn lowers_statement_forms_to_rules(#[case] case: RenderCase) {
    assert_eq!(
        rendered_rules(case.src),
        case.expected,
        "source {:?} should lower as documented",
        case.src
    );
}

#[rstest]
#[case(
    "for (A(a)) B(a) @\nfor (y in xs) { y }",
    "(for y xs (block (value y)))"
)]
#[case(
    "for (A(a)) B(a) @ if (c) for (x in xs) { x } else y",
    "(if (group c) (for x xs (block (value x))) y)"
)]
fn a_location_keeps_its_control_flow(#[case] src: &str, #[case] expected: &str) {
    let parsed = parse_ok(src);
    let rules = parsed.semantic_rules();
    assert_eq!(rules.len(), 1, "source {src:?} should lower one rule");
    let rule = rules.first().expect("one rule");
    let location = rule.location().expect("a location expression");
    assert_eq!(
        location.to_sexpr(),
        expected,
        "source {src:?} should keep its complete location"
    );
}

#[test]
fn an_incomplete_guard_reports_at_the_guard_end() {
    let src = "for (R(x) if if) Out(x)";
    let parsed = parse_err(src);
    let error = parsed.errors().first().expect("one diagnostic");
    assert_eq!(
        error.span(),
        15..15,
        "the diagnostic should point at the end of the guard slot"
    );
    assert!(
        error.span().end < src.len(),
        "the diagnostic should not point past the statement"
    );
}

#[test]
fn an_empty_guard_reports_at_the_delimiter() {
    let parsed = parse_err("for (R if ) Out(1)");
    assert_eq!(
        parsed.errors().len(),
        1,
        "the empty guard should report once, got {:?}",
        parsed.errors()
    );
    let error = parsed.errors().first().expect("one diagnostic");
    assert_eq!(
        error.span(),
        10..10,
        "the empty guard should point at the closing delimiter"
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
#[case(DiagnosticCase {
    src: "for (R(x)) { for (S(x)) }",
    expected: "expected a statement",
})]
#[case(DiagnosticCase {
    src: "for (std::pred(a)) B(a)",
    expected: crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (R-<1>(a)-<2>) B(a)",
    expected: crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (A(a)) &",
    expected: crate::parser::error_messages::STATEMENT_EXPECTED_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (R(x) if return true) Out(x)",
    expected: crate::parser::error_messages::RETURN_IN_RULE_BODY_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (R(x)) var y = return true in Out(y)",
    expected: crate::parser::error_messages::RETURN_IN_RULE_BODY_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (R(x)) return true in Out(x)",
    expected: crate::parser::error_messages::RETURN_IN_RULE_BODY_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (R(x)) if (c(x)) typedef",
    expected: crate::parser::reserved_tokens::RESERVED_TYPEDEF_ERROR,
})]
#[case(DiagnosticCase {
    src: "for (A(a) if (x; y)) B(a)",
    expected: "separates items only inside a block",
})]
#[case(DiagnosticCase {
    src: "for (R(x)) { skip )",
    expected: "expected `}` to close the statement block",
})]
#[case(DiagnosticCase {
    src: "for (R if ) Out(1)",
    expected: "expected an expression in the statement",
})]
#[case(DiagnosticCase {
    src: "for (R(x)) = 1 in B(x)",
    expected: "expected a pattern in the statement",
})]
fn malformed_statements_report_one_targeted_diagnostic(#[case] case: DiagnosticCase) {
    assert_single_diagnostic(&case);
}

#[test]
fn a_rejected_attributed_statement_does_not_emit_nested_rules() {
    let src = "#[derive(Foo)]\nfor (A(a))\nfor (B(b)) C(b)";
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "an attributed statement should not lower its nested for, got {:?}",
        parsed.semantic_rules()
    );

    let same_line_src = "#[derive(Foo)]\nfor (A(a)) B(a) for (C(c)) D(c)";
    let same_line = parse_err(same_line_src);
    let rendered: Vec<String> = same_line
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect();
    assert_eq!(
        rendered,
        ["(call D c) :- (call C c)"],
        "the same-line statement after an attributed one should lower"
    );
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
