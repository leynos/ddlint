//! Direct-lowering property with an explicit-stack specification.
//!
//! The other property renders source, parses it, and compares rendered rules.
//! This one builds the private statement tree directly, calls the lowering
//! without parsing, and compares it with a path enumeration that uses an
//! explicit stack rather than recursion, so the oracle shares neither the
//! production recursion's shape nor its call structure.

use proptest::prelude::*;

use super::model::{ATOMS, CONDITIONS, GenStmt, LOCATIONS, VALUES, sexpr, statement, wrap_program};
use crate::{
    parser::{
        ast::Pattern,
        expression::{
            MatchArmStatement,
            Statement,
            StatementTerm,
            TopLevelStatement,
            parse_expression,
        },
        pattern::parse_pattern,
        top_level_for::lower_top_level_statements,
    },
    test_util::render_semantic_rule,
};

/// Build the contract statement tree for a generated statement.
fn to_statement(stmt: &GenStmt) -> Statement {
    match stmt {
        GenStmt::For { .. } => to_for(stmt),
        GenStmt::If { .. } => to_if(stmt),
        GenStmt::Match { .. } => to_match(stmt),
        GenStmt::Assign {
            pattern: source,
            value,
            body,
        } => Statement::Assign {
            term: StatementTerm::Assignment {
                pattern: pattern(source),
                value: expr(value),
                span: 0..0,
            },
            body: Box::new(to_statement(body)),
            span: 0..0,
        },
        GenStmt::CondAssign {
            expr: condition,
            body,
        } => Statement::Assign {
            term: StatementTerm::Condition {
                expr: expr(condition),
                span: 0..0,
            },
            body: Box::new(to_statement(body)),
            span: 0..0,
        },
        GenStmt::Insert { head, location } => Statement::Insert {
            head: expr(head),
            head_span: 0..0,
            location: location.map(expr),
            span: 0..0,
        },
        GenStmt::Block(children) => Statement::Block {
            statements: children.iter().map(to_statement).collect(),
            span: 0..0,
        },
        GenStmt::Skip => Statement::Skip { span: 0..0 },
    }
}

/// Build a `for` statement.
fn to_for(stmt: &GenStmt) -> Statement {
    let GenStmt::For {
        binder,
        atom,
        guard,
        body,
    } = stmt
    else {
        return Statement::Skip { span: 0..0 };
    };
    Statement::For {
        binder: binder.map(str::to_owned),
        atom: expr(atom),
        atom_span: 0..0,
        guard: guard.map(expr),
        guard_span: guard.map(|_| 0..0),
        body: Box::new(to_statement(body)),
        span: 0..0,
    }
}

/// Build an `if` statement.
fn to_if(stmt: &GenStmt) -> Statement {
    let GenStmt::If {
        cond,
        then_branch,
        else_branch,
    } = stmt
    else {
        return Statement::Skip { span: 0..0 };
    };
    Statement::If {
        condition: expr(cond),
        condition_span: 0..0,
        then_branch: Box::new(to_statement(then_branch)),
        else_branch: else_branch
            .as_ref()
            .map(|branch| Box::new(to_statement(branch))),
        span: 0..0,
    }
}

/// Build a `match` statement.
fn to_match(stmt: &GenStmt) -> Statement {
    let GenStmt::Match { scrutinee, arms } = stmt else {
        return Statement::Skip { span: 0..0 };
    };
    Statement::Match {
        scrutinee: expr(scrutinee),
        scrutinee_span: 0..0,
        arms: arms
            .iter()
            .map(|(source, body)| MatchArmStatement {
                pattern: pattern(source),
                body: to_statement(body),
            })
            .collect(),
        span: 0..0,
    }
}

/// Parse a vocabulary atom, condition, value, or location into an expression.
fn expr(source: &str) -> crate::parser::ast::Expr {
    parse_expression(source)
        .unwrap_or_else(|errors| panic!("vocabulary source {source:?} should parse: {errors:?}"))
}

/// Parse a vocabulary pattern.
fn pattern(source: &str) -> Pattern {
    parse_pattern(source)
        .unwrap_or_else(|errors| panic!("vocabulary pattern {source:?} should parse: {errors:?}"))
}

/// Lower a generated tree directly and render the rules.
fn lower_rendered(stmt: &GenStmt) -> Vec<String> {
    let tree = wrap_program(stmt);
    let statement = TopLevelStatement {
        span: 0..0,
        tree: Some(to_statement(&tree)),
        diagnostics: Vec::new(),
    };
    lower_top_level_statements(&[statement])
        .iter()
        .map(render_semantic_rule)
        .collect()
}

/// Enumerate the specification rules with an explicit stack.
///
/// Each stack frame carries the terms contributed by the path so far. Children
/// are pushed in reverse so the stack yields them in source order, and an
/// insert leaf renders its rule when popped.
fn spec_rules_explicit(stmt: &GenStmt) -> Vec<String> {
    let mut rules = Vec::new();
    let mut stack: Vec<(&GenStmt, Vec<String>)> = vec![(stmt, Vec::new())];
    while let Some((node, terms)) = stack.pop() {
        push_node(node, terms, &mut stack, &mut rules);
    }
    rules
}

/// Push `node`'s children, or render its rule when it is an insert.
fn push_node<'a>(
    node: &'a GenStmt,
    terms: Vec<String>,
    stack: &mut Vec<(&'a GenStmt, Vec<String>)>,
    rules: &mut Vec<String>,
) {
    match node {
        GenStmt::For { .. } => push_for(node, terms, stack),
        GenStmt::If { .. } => push_if(node, terms, stack),
        GenStmt::Match { .. } => push_match(node, &terms, stack),
        GenStmt::Assign { pattern, value, .. } => {
            let mut next = terms;
            next.push(format!("{pattern} = {}", sexpr(VALUES, value)));
            push_body(node, next, stack);
        }
        GenStmt::CondAssign {
            expr: condition, ..
        } => {
            let mut next = terms;
            next.push(sexpr(CONDITIONS, condition).to_owned());
            push_body(node, next, stack);
        }
        GenStmt::Insert { head, location } => {
            rules.push(render_insert(head, *location, &terms));
        }
        GenStmt::Block(children) => {
            for child in children.iter().rev() {
                stack.push((child, terms.clone()));
            }
        }
        GenStmt::Skip => {}
    }
}

/// Push a `for` statement's body with its literal and guard terms.
fn push_for<'a>(
    node: &'a GenStmt,
    terms: Vec<String>,
    stack: &mut Vec<(&'a GenStmt, Vec<String>)>,
) {
    let GenStmt::For {
        binder,
        atom,
        guard,
        body,
    } = node
    else {
        return;
    };
    let mut next = terms;
    let base = sexpr(ATOMS, atom);
    next.push(binder.map_or_else(|| base.to_owned(), |name| format!("{name} in {base}")));
    if let Some(condition) = guard {
        next.push(sexpr(CONDITIONS, condition).to_owned());
    }
    stack.push((body, next));
}

/// Push an `if` statement's branches with their condition terms.
fn push_if<'a>(node: &'a GenStmt, terms: Vec<String>, stack: &mut Vec<(&'a GenStmt, Vec<String>)>) {
    let GenStmt::If {
        cond,
        then_branch,
        else_branch,
    } = node
    else {
        return;
    };
    let condition = sexpr(CONDITIONS, cond).to_owned();
    if let Some(branch) = else_branch {
        let mut else_terms = terms.clone();
        else_terms.push(format!("not ({condition})"));
        stack.push((branch, else_terms));
    }
    let mut then_terms = terms;
    then_terms.push(condition);
    stack.push((then_branch, then_terms));
}

/// Push a `match` statement's arms with their filters.
fn push_match<'a>(
    node: &'a GenStmt,
    terms: &[String],
    stack: &mut Vec<(&'a GenStmt, Vec<String>)>,
) {
    let GenStmt::Match { scrutinee, arms } = node else {
        return;
    };
    for (selected, (_, body)) in arms.iter().enumerate().rev() {
        let filters = arms
            .iter()
            .enumerate()
            .map(|(index, (source, _))| format!("(arm {source} {})", index == selected))
            .collect::<Vec<_>>()
            .join(" ");
        let mut next = terms.to_vec();
        next.push(format!("(match {scrutinee} {filters})"));
        stack.push((body, next));
    }
}

/// Push an assignment statement's body.
fn push_body<'a>(
    node: &'a GenStmt,
    terms: Vec<String>,
    stack: &mut Vec<(&'a GenStmt, Vec<String>)>,
) {
    match node {
        GenStmt::Assign { body, .. } | GenStmt::CondAssign { body, .. } => {
            stack.push((body, terms));
        }
        _ => {}
    }
}

/// Render an insert rule.
fn render_insert(head: &str, location: Option<&str>, terms: &[String]) -> String {
    let mut rule = sexpr(ATOMS, head).to_owned();
    if let Some(target) = location {
        rule.push_str(" @ ");
        rule.push_str(sexpr(LOCATIONS, target));
    }
    if !terms.is_empty() {
        rule.push_str(" :- ");
        rule.push_str(&terms.join(", "));
    }
    rule
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(2048))]

    /// Direct lowering matches the explicit-stack specification.
    #[test]
    fn direct_lowering_matches_the_explicit_stack_specification(stmt in statement(4)) {
        let tree = wrap_program(&stmt);
        let expected = spec_rules_explicit(&tree);
        let actual = lower_rendered(&stmt);
        prop_assert_eq!(actual, expected, "statement body {:?}", stmt);
    }
}

/// The direct property is non-vacuous: every form renders at least one rule.
#[test]
fn every_form_produces_a_rule_under_direct_lowering() {
    let forms = super::every_form();
    for form in &forms {
        let lowered = lower_rendered(form);
        let expected = spec_rules_explicit(&wrap_program(form));
        assert_eq!(lowered, expected, "form {form:?}");
    }
}
