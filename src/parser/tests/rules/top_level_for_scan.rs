//! Consecutive-statement recovery and scan-work tests.
//!
//! These cases parse many statements in sequence, check recovery at a stray
//! terminator, and use the token-stream visit counter to show that parsing
//! work grows linearly with the number of statements.

use crate::parser::{
    expression::take_token_visits,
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

/// Declarations must not pay a per-token prefix search: it is quadratic.
#[test]
fn declaration_boundaries_scale_without_imports() {
    let work = |count: usize| {
        let declarations = (0..count)
            .map(|index| format!("input relation R{index}(x: u32) primary key (x) x.id\n"))
            .fold(String::new(), |mut all, line| {
                all.push_str(&line);
                all
            });
        let _ = take_token_visits();
        let parsed = parse_ok(declarations.as_str());
        assert_eq!(
            parsed.root().relations().len(),
            count,
            "declarations scanned"
        );
        take_token_visits()
    };
    let (small, large) = (work(50), work(100));
    assert!(
        large <= small.max(1) * 3,
        "boundary work grew: {small} -> {large}"
    );
}
