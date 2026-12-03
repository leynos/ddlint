//! Rendering helpers for lowered semantic rules.
//!
//! A lowered rule has no source text of its own: it is built from statement
//! pieces during parsing. Rendering it keeps table expectations readable and
//! lets a failing row show the whole rule instead of one field.

use crate::parser::ast::{Expr, SemanticBodyTerm, SemanticRule, UnaryOp};

/// Render a lowered rule as `head @ location :- term, term`.
///
/// Heads, atoms, and conditions use their s-expression form; a binder renders
/// as `r in (call A a)`, a negated condition as `not (…)`, and an assignment
/// as `pattern = value`.
#[must_use]
pub fn render_semantic_rule(rule: &SemanticRule) -> String {
    let mut rendered = rule.head().to_sexpr();
    if let Some(location) = rule.location() {
        rendered.push_str(" @ ");
        rendered.push_str(&location.to_sexpr());
    }
    if !rule.body().is_empty() {
        rendered.push_str(" :- ");
        let terms: Vec<String> = rule.body().iter().map(render_semantic_term).collect();
        rendered.push_str(&terms.join(", "));
    }
    rendered
}

/// Render one body term.
#[must_use]
pub fn render_semantic_term(term: &SemanticBodyTerm) -> String {
    match term {
        SemanticBodyTerm::Literal(literal) => literal.binder().map_or_else(
            || literal.atom().to_sexpr(),
            |binder| format!("{binder} in {}", literal.atom().to_sexpr()),
        ),
        SemanticBodyTerm::Condition { expr, .. } => render_condition(expr),
        SemanticBodyTerm::Assignment { assignment, .. } => {
            format!(
                "{} = {}",
                assignment.pattern.to_source(),
                assignment.value.to_sexpr()
            )
        }
    }
}

/// Render a condition, marking any negation explicitly.
fn render_condition(expression: &Expr) -> String {
    match expression {
        Expr::Unary {
            op: UnaryOp::Not,
            expr,
        } => format!("not ({})", expr.to_sexpr()),
        other => other.to_sexpr(),
    }
}
