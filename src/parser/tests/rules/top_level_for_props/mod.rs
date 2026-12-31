//! Model-based properties for top-level statement parsing and lowering.
//!
//! A generated statement tree is rendered to source, parsed, lowered, and
//! compared with an independent specification computed directly from the tree
//! (`spec`). The generator and renderer live in `model`, and the token-coverage
//! invariant in `coverage`.

mod coverage;
mod direct;
mod model;
mod round_trip;
mod spec;

use model::{GenStmt, parse_and_render, statement, wrap_program};
use proptest::{prelude::*, strategy::ValueTree, test_runner::TestRunner};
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
    let leaf = || GenStmt::Insert {
        head: "B(b)",
        location: None,
    };
    vec![
        GenStmt::For {
            binder: Some("r"),
            atom: "A(a)",
            guard: Some("c(a)"),
            body: Box::new(leaf()),
        },
        GenStmt::If {
            cond: "c(a)",
            then_branch: Box::new(leaf()),
            else_branch: Some(Box::new(leaf())),
        },
        GenStmt::Match {
            scrutinee: "a",
            arms: vec![("0", leaf()), ("_", leaf())],
        },
        GenStmt::Assign {
            pattern: "x",
            value: "f(a)",
            body: Box::new(leaf()),
        },
        GenStmt::CondAssign {
            expr: "c(a)",
            body: Box::new(leaf()),
        },
        GenStmt::Insert {
            head: "A(a)",
            location: None,
        },
        GenStmt::Block(vec![leaf()]),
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

/// Number of parent forms that own child statements.
const PARENT_KINDS: usize = 5;
/// Number of statement forms a child may take.
const CHILD_KINDS: usize = 7;

/// A statement's coverage coordinates.
#[derive(Clone, Copy)]
struct Shape {
    /// Index of the statement's form among `CHILD_KINDS`.
    form: usize,
    /// Index of the statement's form among `PARENT_KINDS`, when it owns
    /// child statements.
    parent: Option<usize>,
}

/// The coverage coordinates of a statement's form.
const fn shape(stmt: &GenStmt) -> Shape {
    match stmt {
        GenStmt::For { .. } => Shape {
            form: 0,
            parent: Some(0),
        },
        GenStmt::If { .. } => Shape {
            form: 1,
            parent: Some(1),
        },
        GenStmt::Match { .. } => Shape {
            form: 2,
            parent: Some(2),
        },
        GenStmt::Assign { .. } | GenStmt::CondAssign { .. } => Shape {
            form: 3,
            parent: Some(3),
        },
        GenStmt::Insert { .. } => Shape {
            form: 4,
            parent: None,
        },
        GenStmt::Block(_) => Shape {
            form: 5,
            parent: Some(4),
        },
        GenStmt::Skip => Shape {
            form: 6,
            parent: None,
        },
    }
}

/// The direct children of a statement.
fn child_statements(stmt: &GenStmt) -> Vec<&GenStmt> {
    match stmt {
        GenStmt::For { body, .. }
        | GenStmt::Assign { body, .. }
        | GenStmt::CondAssign { body, .. } => {
            vec![body.as_ref()]
        }
        GenStmt::If {
            then_branch,
            else_branch,
            ..
        } => else_branch.as_deref().map_or_else(
            || vec![then_branch.as_ref()],
            |branch| vec![then_branch.as_ref(), branch],
        ),
        GenStmt::Match { arms, .. } => arms.iter().map(|(_, body)| body).collect(),
        GenStmt::Block(children) => children.iter().collect(),
        GenStmt::Insert { .. } | GenStmt::Skip => Vec::new(),
    }
}

/// Count each form and each parent-to-child pair in the tree.
fn count_shapes(stmt: &GenStmt, forms: &mut [usize; CHILD_KINDS], pairs: &mut [usize]) {
    let current = shape(stmt);
    *forms
        .get_mut(current.form)
        .expect("form index stays below CHILD_KINDS") += 1;
    let Some(parent) = current.parent else {
        return;
    };
    for child in child_statements(stmt) {
        let pair = parent * CHILD_KINDS + shape(child).form;
        *pairs
            .get_mut(pair)
            .expect("pair index stays below PARENT_KINDS * CHILD_KINDS") += 1;
        count_shapes(child, forms, pairs);
    }
}

/// The generator reaches every form and every parent-to-child pair often
/// enough in a deterministic 2,048-draw sample.
#[test]
fn the_generator_covers_every_form_and_parent_child_pair() {
    let mut runner = TestRunner::deterministic();
    let mut forms = [0usize; CHILD_KINDS];
    let mut pairs = vec![0usize; PARENT_KINDS * CHILD_KINDS];
    for _ in 0..2_048 {
        let stmt = statement(4)
            .new_tree(&mut runner)
            .expect("the statement strategy always builds a tree")
            .current();
        count_shapes(&stmt, &mut forms, &mut pairs);
    }
    for (index, count) in forms.iter().enumerate() {
        assert!(
            *count >= 10,
            "form {index} appeared {count} times in 2,048 draws"
        );
    }
    for (index, count) in pairs.iter().enumerate() {
        assert!(
            *count >= 10,
            "parent/child pair {index} appeared {count} times in 2,048 draws"
        );
    }
}
