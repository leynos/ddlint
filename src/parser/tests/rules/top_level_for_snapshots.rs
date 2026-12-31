//! Snapshots of rendered top-level statement lowering and diagnostics.
//!
//! The table tests assert semantic rules field by field; these snapshots pin
//! the whole rendered program output and every diagnostic's message and span,
//! so a change in either appears as one reviewable diff.

use crate::{Span, SyntaxKind, parse, test_util::render_semantic_rule};

/// Programs whose lowered rules are snapshotted.
const PROGRAMS: &[&str] = &[
    "for (A(a)) B(a)",
    "for (r in A(a) if a > 0) if (ok(r)) B(a) else C(a)",
    "for (A(a)) match (a) { 0 -> B(a), _ -> C(a) }",
    "for (A(a)) var b = f(a) in B(b)",
    "for (A(a)) { B(a); skip; C(a) }",
    "for (a in A(a)) for (b in B(b)) Pair(a, b)",
    "for (A(a)) B(a) @ l(a)",
    "for (A(a)) B(a)\nR(x) :- A(x).",
];

/// Programs whose diagnostics are snapshotted.
const MALFORMED: &[&str] = &[
    "for (A(a)) B(a).",
    "for ((k, v) in Pairs(k, v)) Out(k)",
    "for (a + b) Out(x)",
    "for (A(a)) { B(a); }",
    "for (A(a)) if a > 0 B(a)",
    "for (A(a))",
];

/// Render one program as `program => rule | rule`.
fn render_program(source: &str) -> String {
    let parsed = parse(source);
    let rules: Vec<String> = parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect();
    format!("{source:?} => {}", rules.join(" | "))
}

/// Render one diagnostic as `message @ span`.
fn render_diagnostic(error: &chumsky::error::Simple<SyntaxKind>) -> String {
    let message = match error.reason() {
        chumsky::error::SimpleReason::Custom(message) => message.clone(),
        other => format!("{other:?}"),
    };
    let span: Span = error.span().clone();
    format!("{message} @ {span:?}")
}

/// Render one malformed program's diagnostics, in order.
fn render_diagnostics(source: &str) -> String {
    let parsed = parse(source);
    let errors: Vec<String> = parsed.errors().iter().map(render_diagnostic).collect();
    format!("{source:?} => {}", errors.join(" | "))
}

#[test]
fn lowered_rules_are_snapshotted() {
    let rendered: Vec<String> = PROGRAMS
        .iter()
        .map(|source| render_program(source))
        .collect();
    insta::assert_snapshot!(rendered.join("\n"));
}

#[test]
fn statement_diagnostics_are_snapshotted() {
    let rendered: Vec<String> = MALFORMED
        .iter()
        .map(|source| render_diagnostics(source))
        .collect();
    insta::assert_snapshot!(rendered.join("\n"));
}
