//! Model-based properties for top-level statement parsing and lowering.
//!
//! A generated statement tree is rendered to source, parsed, lowered, and
//! compared with an independent specification computed directly from the tree
//! (`spec`). The generator and renderer live in `model`, and the token-coverage
//! invariant in `coverage`.

mod coverage;
mod direct;
mod model;
mod spec;

use model::{GenStmt, parse_and_render, statement, wrap_program};
use proptest::prelude::*;
use spec::spec_rules;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(2048))]

    /// Generated statements parse and lower exactly as the specification says.
    #[test]
    fn generated_statements_match_the_lowering_specification(stmt in statement(4)) {
        let expected = spec_rules(&wrap_program(&stmt));
        let actual = parse_and_render(&stmt)
            .map_err(TestCaseError::fail)?;
        prop_assert_eq!(actual, expected, "statement body {:?}", stmt);
    }
}

/// One statement of each form, used to prove the generator's coverage.
fn every_form() -> Vec<GenStmt> {
    vec![
        GenStmt::For {
            binder: Some("r"),
            atom: "A(a)",
            guard: Some("c(a)"),
            body: Box::new(GenStmt::Skip),
        },
        GenStmt::If {
            cond: "c(a)",
            then_branch: Box::new(GenStmt::Skip),
            else_branch: Some(Box::new(GenStmt::Skip)),
        },
        GenStmt::Match {
            scrutinee: "a",
            arms: vec![("0", GenStmt::Skip), ("_", GenStmt::Skip)],
        },
        GenStmt::Assign {
            pattern: "x",
            value: "f(a)",
            body: Box::new(GenStmt::Skip),
        },
        GenStmt::CondAssign {
            expr: "c(a)",
            body: Box::new(GenStmt::Skip),
        },
        GenStmt::Insert {
            head: "A(a)",
            location: None,
        },
        GenStmt::Block(Vec::new()),
        GenStmt::Skip,
    ]
}

/// Wrap `child` as the body of each parent form, in turn.
fn parent_forms(child: &GenStmt) -> Vec<(&'static str, GenStmt)> {
    vec![
        (
            "for",
            GenStmt::For {
                binder: Some("r"),
                atom: "A(a)",
                guard: Some("c(a)"),
                body: Box::new(child.clone()),
            },
        ),
        (
            "if",
            GenStmt::If {
                cond: "c(a)",
                then_branch: Box::new(child.clone()),
                else_branch: Some(Box::new(child.clone())),
            },
        ),
        (
            "match",
            GenStmt::Match {
                scrutinee: "a",
                arms: vec![("0", child.clone()), ("_", child.clone())],
            },
        ),
        (
            "assign",
            GenStmt::Assign {
                pattern: "x",
                value: "f(a)",
                body: Box::new(child.clone()),
            },
        ),
        (
            "cond-assign",
            GenStmt::CondAssign {
                expr: "c(a)",
                body: Box::new(child.clone()),
            },
        ),
        ("block", GenStmt::Block(vec![child.clone()])),
    ]
}

/// Every parent-to-child pair is exercised and matches the specification.
///
/// The pair loop is deterministic, so the coverage claim does not depend on a
/// sampled property run.
#[test]
fn every_parent_child_pair_matches_the_specification() {
    let forms = every_form();
    let mut pairs = 0usize;
    for child in &forms {
        for (parent, stmt) in parent_forms(child) {
            let expected = spec_rules(&wrap_program(&stmt));
            let actual = parse_and_render(&stmt)
                .unwrap_or_else(|message| panic!("pair {parent}->{child:?} failed: {message}"));
            assert_eq!(
                actual, expected,
                "pair {parent}->{child:?} should lower to the specification"
            );
            pairs += 1;
        }
    }
    assert_eq!(
        pairs,
        forms.len() * 6,
        "every parent form should be paired with every child form"
    );
}
