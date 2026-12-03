//! Snapshot tests for the S-expression rendered by every expression variant.

use super::{Expr, Literal};
use crate::parser::expression::parse_expression;

fn variant_name(expr: &Expr) -> &'static str {
    match expr {
        Expr::Literal(Literal::Number(_)) => "number",
        Expr::Literal(Literal::String(_)) => "string",
        Expr::Literal(Literal::Bool(_)) => "boolean",
        Expr::Variable(_) => "variable",
        Expr::Apply { .. } => "apply",
        Expr::Call { .. } => "call",
        Expr::MethodCall { .. } => "method",
        Expr::FieldAccess { .. } => "field",
        Expr::TupleIndex { .. } => "tuple index",
        Expr::BitSlice { .. } => "bit slice",
        Expr::Struct { .. } => "struct",
        Expr::Tuple(_) => "tuple",
        Expr::Closure { .. } => "closure",
        Expr::IfElse { .. } => "if",
        Expr::Unary { .. } => "unary",
        Expr::AtomDiff { .. } => "diff",
        Expr::AtomDelay { .. } => "delay",
        Expr::Binary { .. } => "binary",
        Expr::Group(_) => "group",
        Expr::Block(_) => "block",
        Expr::ForLoop { .. } => "for",
        Expr::Match { .. } => "match",
        Expr::Break => "break",
        Expr::Continue => "continue",
        Expr::Return { .. } => "return",
        Expr::VecLit(_) => "vector",
        Expr::MapLit(_) => "map",
    }
}

#[test]
fn renders_every_expression_variant() {
    let cases = [
        ("number", "42"),
        ("string", r#""hi""#),
        ("boolean", "true"),
        ("variable", "item"),
        ("apply", "project(item)"),
        ("call", "std::project(item)"),
        ("method", "item.project(1)"),
        ("field", "item.name"),
        ("tuple index", "pair.1"),
        ("bit slice", "item[7,0]"),
        ("struct", "Point { x: 1, y: 2 }"),
        ("tuple", "(x, y)"),
        ("closure", "|x, y| x + y"),
        ("if", "if condition { left } else { right }"),
        ("unary", "-item"),
        ("diff", "Items'(x)"),
        ("delay", "Items(x)-<5>"),
        ("binary", "left + right"),
        ("group", "(item)"),
        ("block", "{ first; last }"),
        ("for", "for (item in items) { visit(item) }"),
        ("match", "match (item) { Point { x: v } -> v, _ -> 0 }"),
        ("break", "break"),
        ("continue", "continue"),
        ("return", "return item"),
        ("vector", "[first, second]"),
        ("map", "[key -> value, other -> 0]"),
    ];

    let rendered = cases.map(|(name, source)| {
        let expr = parse_expression(source)
            .unwrap_or_else(|errors| panic!("{name} example {source:?} must parse: {errors:?}"));
        assert_eq!(
            variant_name(&expr),
            name,
            "{source:?} should exercise {name}"
        );
        format!("{name}: {}", expr.to_sexpr())
    });
    insta::assert_snapshot!("expression_variants", rendered.join("\n"));
}
