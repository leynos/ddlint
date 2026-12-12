//! The independent specification of statement lowering.
//!
//! Each insert leaf renders its prefix of contributed terms. This is a direct
//! path enumeration over the generated tree and shares no code with the
//! production lowering it is compared against.

use super::model::{ATOMS, CONDITIONS, GenStmt, LOCATIONS, VALUES, sexpr};

/// Compute the rules the specification requires for `stmt`.
///
/// This is a direct path enumeration: each insert leaf renders its prefix of
/// contributed terms. It shares no code with the production lowering.
pub(super) fn spec_rules(stmt: &GenStmt) -> Vec<String> {
    let mut rules = Vec::new();
    spec_walk(stmt, &mut Vec::new(), &mut rules);
    rules
}

/// Append every insert leaf of `stmt` to `rules`, carrying the term prefix.
fn spec_walk(stmt: &GenStmt, prefix: &mut Vec<String>, rules: &mut Vec<String>) {
    match stmt {
        GenStmt::For { .. } => spec_for(stmt, prefix, rules),
        GenStmt::If { .. } => spec_if(stmt, prefix, rules),
        GenStmt::Match { .. } => spec_match(stmt, prefix, rules),
        GenStmt::Assign {
            pattern,
            value,
            body,
        } => {
            prefix.push(format!("{pattern} = {}", sexpr(VALUES, value)));
            spec_walk(body, prefix, rules);
            prefix.pop();
        }
        GenStmt::CondAssign { expr, body } => {
            prefix.push(sexpr(CONDITIONS, expr).to_owned());
            spec_walk(body, prefix, rules);
            prefix.pop();
        }
        GenStmt::Insert { .. } => spec_insert(stmt, prefix, rules),
        GenStmt::Block(children) => {
            for child in children {
                spec_walk(child, prefix, rules);
            }
        }
        GenStmt::Skip => {}
    }
}

/// Append a `for` statement's literal and guard terms.
fn spec_for(stmt: &GenStmt, prefix: &mut Vec<String>, rules: &mut Vec<String>) {
    let GenStmt::For {
        binder,
        atom,
        guard,
        body,
    } = stmt
    else {
        return;
    };
    let base = sexpr(ATOMS, atom);
    prefix.push(binder.map_or_else(|| base.to_owned(), |name| format!("{name} in {base}")));
    if let Some(guard_condition) = guard {
        prefix.push(sexpr(CONDITIONS, guard_condition).to_owned());
    }
    spec_walk(body, prefix, rules);
    prefix.pop();
    if guard.is_some() {
        prefix.pop();
    }
}

/// Append an `if` statement's condition and negation terms.
fn spec_if(stmt: &GenStmt, prefix: &mut Vec<String>, rules: &mut Vec<String>) {
    let GenStmt::If {
        cond,
        then_branch,
        else_branch,
    } = stmt
    else {
        return;
    };
    let condition = sexpr(CONDITIONS, cond).to_owned();
    prefix.push(condition.clone());
    spec_walk(then_branch, prefix, rules);
    prefix.pop();
    if let Some(otherwise) = else_branch {
        prefix.push(format!("not ({condition})"));
        spec_walk(otherwise, prefix, rules);
        prefix.pop();
    }
}

/// Append a `match` statement's per-arm filter terms.
fn spec_match(stmt: &GenStmt, prefix: &mut Vec<String>, rules: &mut Vec<String>) {
    let GenStmt::Match { scrutinee, arms } = stmt else {
        return;
    };
    for (selected, (_, body)) in arms.iter().enumerate() {
        let filters = arms
            .iter()
            .enumerate()
            .map(|(index, (pattern, _))| format!("(arm {pattern} {})", index == selected))
            .collect::<Vec<_>>()
            .join(" ");
        prefix.push(format!("(match {scrutinee} {filters})"));
        spec_walk(body, prefix, rules);
        prefix.pop();
    }
}

/// Append an insert statement's rule.
fn spec_insert(stmt: &GenStmt, prefix: &[String], rules: &mut Vec<String>) {
    let GenStmt::Insert { head, location } = stmt else {
        return;
    };
    let mut rule = sexpr(ATOMS, head).to_owned();
    if let Some(target) = location {
        rule.push_str(" @ ");
        rule.push_str(sexpr(LOCATIONS, target));
    }
    if !prefix.is_empty() {
        rule.push_str(" :- ");
        rule.push_str(&prefix.join(", "));
    }
    rules.push(rule);
}
