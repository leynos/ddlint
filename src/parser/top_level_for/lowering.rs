//! `convertStatement` lowering.
//!
//! Each rule's body is the concatenation of the terms contributed by the
//! statements on the path from the top-level `for` to the insert statement
//! that produced it, in source order. The recursion mirrors upstream's
//! `Statement.hs`, with ddlint's `Assignment` term standing in for an
//! `RHSCondition` whose expression is an assignment.

use crate::{
    Span,
    parser::{
        ast::{
            Expr,
            Literal,
            MatchArm,
            RuleAssignment,
            SemanticBodyTerm,
            SemanticLiteral,
            SemanticRule,
            SemanticRuleOrigin,
            SemanticRuleSpec,
            UnaryOp,
        },
        expression::{MatchArmStatement, Statement, StatementTerm, TopLevelStatement},
    },
};

/// Shared state for one statement's lowering.
struct Lowering<'a> {
    /// Rules emitted so far, in insert order.
    rules: &'a mut Vec<SemanticRule>,
    /// Index of the statement that owns every emitted rule.
    statement_index: usize,
    /// Span of the whole statement.
    source_span: &'a Span,
}

/// Lower every parsed top-level statement into semantic rules.
///
/// Statements that produced diagnostics carry no tree and contribute nothing.
pub(crate) fn lower_top_level_statements(statements: &[TopLevelStatement]) -> Vec<SemanticRule> {
    let mut rules = Vec::new();
    for (statement_index, statement) in statements.iter().enumerate() {
        let Some(tree) = statement.tree.as_ref() else {
            continue;
        };
        let mut lowering = Lowering {
            rules: &mut rules,
            statement_index,
            source_span: &statement.span,
        };
        lowering.lower(tree, &mut Vec::new());
    }
    rules
}

impl Lowering<'_> {
    /// Lower one statement, appending its terms to `prefix`.
    fn lower(&mut self, statement: &Statement, prefix: &mut Vec<SemanticBodyTerm>) {
        match statement {
            Statement::For { .. } => self.lower_for(statement, prefix),
            Statement::If { .. } => self.lower_if(statement, prefix),
            Statement::Match { .. } => self.lower_match(statement, prefix),
            Statement::Assign { term, body, .. } => {
                prefix.push(term_of(term));
                self.lower(body, prefix);
                prefix.pop();
            }
            Statement::Insert { .. } => self.lower_insert(statement, prefix),
            Statement::Block { statements, .. } => {
                for child in statements {
                    self.lower(child, prefix);
                }
            }
            Statement::Skip { .. } => {}
        }
    }

    /// Lower a `for` statement: its atom, then its guard, then its body.
    fn lower_for(&mut self, statement: &Statement, prefix: &mut Vec<SemanticBodyTerm>) {
        let Statement::For {
            binder,
            atom,
            atom_span,
            guard,
            guard_span,
            body,
            ..
        } = statement
        else {
            return;
        };
        prefix.push(SemanticBodyTerm::Literal(SemanticLiteral::new(
            binder.clone(),
            atom.clone(),
            atom_span.clone(),
        )));
        let has_guard = guard.is_some();
        if let (Some(guard_expr), Some(span)) = (guard, guard_span) {
            prefix.push(SemanticBodyTerm::Condition {
                expr: guard_expr.clone(),
                span: span.clone(),
            });
        }
        self.lower(body, prefix);
        prefix.pop();
        if has_guard {
            prefix.pop();
        }
    }

    /// Lower an `if` statement: the condition, then the negated else branch.
    fn lower_if(&mut self, statement: &Statement, prefix: &mut Vec<SemanticBodyTerm>) {
        let Statement::If {
            condition,
            condition_span,
            then_branch,
            else_branch,
            ..
        } = statement
        else {
            return;
        };
        prefix.push(SemanticBodyTerm::Condition {
            expr: condition.clone(),
            span: condition_span.clone(),
        });
        self.lower(then_branch, prefix);
        prefix.pop();
        let Some(else_statement) = else_branch else {
            return;
        };
        prefix.push(SemanticBodyTerm::Condition {
            expr: Expr::Unary {
                op: UnaryOp::Not,
                expr: Box::new(condition.clone()),
            },
            span: condition_span.clone(),
        });
        self.lower(else_statement, prefix);
        prefix.pop();
    }

    /// Lower a `match` statement: one first-match filter per arm.
    fn lower_match(&mut self, statement: &Statement, prefix: &mut Vec<SemanticBodyTerm>) {
        let Statement::Match {
            scrutinee,
            scrutinee_span,
            arms,
            ..
        } = statement
        else {
            return;
        };
        for (index, arm) in arms.iter().enumerate() {
            prefix.push(SemanticBodyTerm::Condition {
                expr: match_filter(scrutinee, arms, index),
                span: scrutinee_span.clone(),
            });
            self.lower(&arm.body, prefix);
            prefix.pop();
        }
    }

    /// Lower an insert statement into one rule.
    fn lower_insert(&mut self, statement: &Statement, prefix: &[SemanticBodyTerm]) {
        let Statement::Insert {
            head,
            head_span,
            location,
            ..
        } = statement
        else {
            return;
        };
        self.rules.push(SemanticRule::new(SemanticRuleSpec {
            origin: SemanticRuleOrigin::TopLevelFor,
            statement_index: self.statement_index,
            source_span: self.source_span.clone(),
            head: head.clone(),
            head_span: head_span.clone(),
            location: location.clone(),
            body: prefix.to_vec(),
        }));
    }
}

/// Convert an assignment statement's clause into a body term.
fn term_of(term: &StatementTerm) -> SemanticBodyTerm {
    match term {
        StatementTerm::Condition { expr, span } => SemanticBodyTerm::Condition {
            expr: expr.clone(),
            span: span.clone(),
        },
        StatementTerm::Assignment {
            pattern,
            value,
            span,
        } => SemanticBodyTerm::Assignment {
            assignment: RuleAssignment {
                pattern: pattern.clone(),
                value: value.clone(),
            },
            span: span.clone(),
        },
    }
}

/// Build the `match` filter contributed by one arm.
///
/// Exactly one arm maps to `true`, so the filter holds when that arm is the
/// first match and the original first-match semantics are preserved.
fn match_filter(scrutinee: &Expr, arms: &[MatchArmStatement], selected: usize) -> Expr {
    let filter_arms = arms
        .iter()
        .enumerate()
        .map(|(index, arm)| MatchArm {
            pattern: arm.pattern.clone(),
            body: Expr::Literal(Literal::Bool(index == selected)),
        })
        .collect();
    Expr::Match {
        scrutinee: Box::new(scrutinee.clone()),
        arms: filter_arms,
    }
}
