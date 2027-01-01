//! Consecutive-statement recovery and scan-work tests.
//!
//! These cases parse many statements in sequence, check recovery at a stray
//! terminator, and use the token-stream visit counter to show that parsing
//! work grows linearly with the number of statements.

use rstest::rstest;

use crate::parser::{
    expression::take_token_visits,
    parse,
    tests::helpers::{parse_err, parse_ok},
};

#[test]
fn many_consecutive_statements_lower() {
    let count = 500usize;
    for source in [
        "for (A(a)) B(a)\n".repeat(count),
        "for (A(a)) B(a) @ l(a)\n".repeat(count),
    ] {
        let parsed = parse_ok(source.as_str());
        assert_eq!(
            parsed.semantic_rules().len(),
            count,
            "every consecutive statement should lower once"
        );
    }
}

#[test]
fn statement_scans_scale_linearly() {
    let visits = |count: usize, suffix: &str| {
        let source = format!("for (A(a)) B(a){suffix}\n").repeat(count);
        let _ = take_token_visits();
        let parsed = parse_ok(source.as_str());
        assert_eq!(
            parsed.semantic_rules().len(),
            count,
            "every statement should lower for suffix {suffix:?}"
        );
        take_token_visits()
    };
    for suffix in ["", " @ l(a)"] {
        let small = visits(50, suffix);
        let large = visits(100, suffix);
        assert!(small > 0, "the parse should visit tokens");
        assert!(
            large <= small * 3,
            "token visits should grow linearly for suffix {suffix:?}: {small} -> {large}"
        );
    }
}

#[test]
fn a_terminating_dot_before_a_declaration_is_reported() {
    let src = "for (A(a)) B(a) @ loc.\nR(x) :- A(x).";
    let parsed = parse_err(src);
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains("takes no terminating")),
        "the dot should report the statement terminator, got {:?}",
        parsed.errors()
    );
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the following declaration should still be scanned"
    );
    assert!(
        parsed.semantic_rules().is_empty(),
        "a statement with a terminator should lower no rules"
    );
}

/// Boundary work must stay linear: a per-token prefix search, or re-parsing an
/// import for every later token, makes the prescan quadratic.
#[rstest]
#[case::no_imports(|n: usize| "A(x) :- B(x).\n".repeat(n), 50, 100, false)]
#[case::scoped_import(|n: usize| format!("import {} for (A(a)) B(a)", vec!["a"; n].join("::")), 20, 40, false)]
#[case::malformed_import(|n: usize| format!("import {}:: for (A(a)) B(a)", vec!["a"; n].join("::")), 20, 40, true)]
fn boundary_work_scales_linearly(
    #[case] build: fn(usize) -> String,
    #[case] small_count: usize,
    #[case] large_count: usize,
    #[case] is_malformed: bool,
) {
    let work = |count: usize| {
        let source = build(count);
        let _ = take_token_visits();
        let parsed = parse(source.as_str());
        assert_eq!(!parsed.errors().is_empty(), is_malformed, "diagnostics");
        take_token_visits()
    };
    let (small, large) = (work(small_count), work(large_count));
    assert!(large <= small.max(1) * 3, "work grew: {small} -> {large}");
}
