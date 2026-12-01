//! End-to-end behaviour of statements through parse, sema, and the lint runner.
//!
//! A statement lowers into one or more rules, so the pipeline must declare its
//! binders once, keep atom arguments as uses, and treat only the header atom
//! as a relation read.

#[path = "support/lint.rs"]
mod lint;

use ddlint::linter::rules::correctness::{UnusedRelationRule, UnusedVariableRule};

/// Run the `unused-relation` rule on `source`.
fn run_unused_relation_rule(source: &str) -> Vec<ddlint::linter::LintDiagnostic> {
    lint::run_rule(UnusedRelationRule, source)
}

/// Run the `unused-variable` rule on `source`.
fn run_unused_variable_rule(source: &str) -> Vec<ddlint::linter::LintDiagnostic> {
    lint::run_rule(UnusedVariableRule, source)
}

/// Messages the rule reported, in order.
fn messages(diagnostics: &[ddlint::linter::LintDiagnostic]) -> Vec<&str> {
    diagnostics
        .iter()
        .map(ddlint::linter::LintDiagnostic::message)
        .collect()
}

#[test]
fn a_relation_read_only_in_a_header_is_not_unused() {
    let source = concat!(
        "input relation A(a: u32)\n",
        "output relation B(a: u32)\n",
        "for (A(a)) B(a)\n",
    );
    let diagnostics = run_unused_relation_rule(source);
    assert_eq!(
        messages(&diagnostics),
        ["relation `B` is declared but never read from"],
        "the header atom should count as a read of `A`"
    );
}

#[test]
fn an_unread_relation_is_still_reported() {
    let source = concat!(
        "input relation A(a: u32)\n",
        "relation Unread(a: u32)\n",
        "output relation B(a: u32)\n",
        "for (A(a)) B(a)\n",
    );
    let diagnostics = run_unused_relation_rule(source);
    assert_eq!(
        messages(&diagnostics),
        [
            "relation `Unread` is declared but never read from",
            "relation `B` is declared but never read from",
        ],
        "a relation nothing reads should still be reported"
    );
}

#[test]
fn a_multi_rule_statement_reports_the_binder_once() {
    let source = concat!(
        "input relation A(a: u32, b: u32)\n",
        "output relation B(a: u32)\n",
        "output relation C(b: u32)\n",
        "for (r in A(a, b)) { B(a); C(b) }\n",
    );
    let diagnostics = run_unused_variable_rule(source);
    assert_eq!(
        messages(&diagnostics),
        ["variable `r` is defined but never used in this rule"],
        "the unused binder should be reported once, and used arguments not at all"
    );
}

#[test]
fn a_used_binder_is_not_reported() {
    let source = concat!(
        "input relation A(a: u32)\n",
        "output relation B(a: u32)\n",
        "for (r in A(r)) B(r)\n",
    );
    let diagnostics = run_unused_variable_rule(source);
    assert_eq!(
        messages(&diagnostics),
        Vec::<&str>::new(),
        "a binder used in the insert head should count as used"
    );
}

#[test]
fn a_binder_used_only_in_a_later_rule_of_the_statement_is_used() {
    let source = concat!(
        "input relation A(a: u32)\n",
        "output relation B(a: u32)\n",
        "output relation C(a: u32)\n",
        "for (r in A(a)) { B(a); C(r) }\n",
    );
    let diagnostics = run_unused_variable_rule(source);
    assert_eq!(
        messages(&diagnostics),
        Vec::<&str>::new(),
        "a binder used by any rule of the statement should count as used"
    );
}
