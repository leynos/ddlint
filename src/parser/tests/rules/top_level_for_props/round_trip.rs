//! Round-trip property for rendered statements.
//!
//! The generator, the renderer, and the statement parser form a loop: a
//! generated tree is rendered to source, parsed back, and compared with the
//! tree the renderer intended. A parser that loses a construct, stops short of
//! the statement's extent, or admits a rendering the generator would not
//! produce fails here rather than in a downstream milestone.

use proptest::prelude::*;

use super::{
    direct::to_statement,
    model::{render, statement, wrap_program},
};
use crate::{
    SyntaxKind,
    parser::{
        ast::Expr,
        expression::{MatchArmStatement, Statement, StatementTerm, parse_top_level_statement},
    },
    tokenize_with_trivia,
};

/// Mirror the renderer's braced bodies in an expected tree.
///
/// Every nested body is rendered inside `{ … }`, so the parsed tree holds a
/// block at each body position even when the generated tree does not.
fn wrap_bodies(stmt: Statement) -> Statement {
    match stmt {
        Statement::For {
            binder,
            atom,
            atom_span,
            guard,
            guard_span,
            body,
            span,
        } => Statement::For {
            binder,
            atom,
            atom_span,
            guard,
            guard_span,
            body: Box::new(as_block(*body)),
            span,
        },
        Statement::If {
            condition,
            condition_span,
            then_branch,
            else_branch,
            span,
        } => Statement::If {
            condition,
            condition_span,
            then_branch: Box::new(as_block(*then_branch)),
            else_branch: else_branch.map(|branch| Box::new(as_block(*branch))),
            span,
        },
        Statement::Match {
            scrutinee,
            scrutinee_span,
            arms,
            span,
        } => Statement::Match {
            scrutinee,
            scrutinee_span,
            arms: arms
                .into_iter()
                .map(|arm| MatchArmStatement {
                    pattern: arm.pattern,
                    body: as_block(arm.body),
                })
                .collect(),
            span,
        },
        Statement::Assign { term, body, span } => Statement::Assign {
            term,
            body: Box::new(as_block(*body)),
            span,
        },
        Statement::Block { statements, span } => Statement::Block {
            statements: statements.into_iter().map(wrap_bodies).collect(),
            span,
        },
        other => other,
    }
}

/// A body position after rendering: always a block.
fn as_block(stmt: Statement) -> Statement {
    match stmt {
        Statement::Block { statements, span } => Statement::Block {
            statements: statements.into_iter().map(wrap_bodies).collect(),
            span,
        },
        other => Statement::Block {
            statements: vec![wrap_bodies(other)],
            span: 0..0,
        },
    }
}

/// A span-insensitive rendering of a statement tree.
///
/// The round-trip property compares this fingerprint because the parsed tree
/// carries real spans while the generated tree carries placeholders.
fn fingerprint(stmt: &Statement) -> String {
    match stmt {
        Statement::For {
            binder,
            atom,
            guard,
            body,
            ..
        } => format!(
            "for({binder:?},{},{},{})",
            atom.to_sexpr(),
            guard.as_ref().map_or_else(String::new, Expr::to_sexpr),
            fingerprint(body)
        ),
        Statement::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => format!(
            "if({},{},{})",
            condition.to_sexpr(),
            fingerprint(then_branch),
            else_branch
                .as_ref()
                .map_or_else(String::new, |branch| fingerprint(branch))
        ),
        Statement::Match {
            scrutinee, arms, ..
        } => {
            let rendered_arms = arms
                .iter()
                .map(|arm| format!("{}->{}", arm.pattern.to_source(), fingerprint(&arm.body)))
                .collect::<Vec<_>>()
                .join(",");
            format!(
                "match({scrutinee};{rendered_arms})",
                scrutinee = scrutinee.to_sexpr()
            )
        }
        Statement::Assign { term, body, .. } => {
            format!("{}({})", term_fingerprint(term), fingerprint(body))
        }
        Statement::Insert { head, location, .. } => format!(
            "insert({},{})",
            head.to_sexpr(),
            location.as_ref().map_or_else(String::new, Expr::to_sexpr)
        ),
        Statement::Block { statements, .. } => format!(
            "block[{}]",
            statements
                .iter()
                .map(fingerprint)
                .collect::<Vec<_>>()
                .join(",")
        ),
        Statement::Skip { .. } => "skip".to_owned(),
    }
}

/// A span-insensitive rendering of an assignment term.
fn term_fingerprint(term: &StatementTerm) -> String {
    match term {
        StatementTerm::Condition { expr, .. } => expr.to_sexpr(),
        StatementTerm::Assignment { pattern, value, .. } => {
            format!("{}={}", pattern.to_source(), value.to_sexpr())
        }
    }
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(2048))]

    /// A rendered statement parses back to the same tree and full extent.
    #[test]
    fn a_rendered_statement_parses_back_to_the_same_tree(stmt in statement(4)) {
        let tree = wrap_program(&stmt);
        let source = render(&tree);
        let tokens: Vec<_> = tokenize_with_trivia(&source)
            .into_iter()
            .filter(|(kind, _)| {
                !matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
            })
            .collect();
        let parsed = parse_top_level_statement(&tokens, &source, 0, tokens.len());
        prop_assert!(
            parsed.diagnostics.is_empty(),
            "source {:?} reported {:?}",
            source,
            parsed.diagnostics
        );
        prop_assert_eq!(parsed.span.end, source.len(), "source {:?} extent", source);
        let actual = parsed.tree.expect("a clean statement has a tree");
        prop_assert_eq!(
            fingerprint(&actual),
            fingerprint(&wrap_bodies(to_statement(&tree))),
            "source {:?}",
            source
        );
    }
}
