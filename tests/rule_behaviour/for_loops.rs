//! Rule-body `for` loops are expression clauses.
//!
//! Upstream has no relational rule-body loop: a `for` is an ordinary
//! expression over a collection that declares nothing for later clauses. These
//! tests pin that classification keeps the loop whole, that aggregation misuse
//! inside its body is still a rule-body error, and that a loop between two
//! ordinary clauses keeps its position.

use ddlint::parser::ast::{Expr, Rule, RuleBodyTerm};

use super::{
    assert_body_terms_error_contains,
    assert_body_terms_ok,
    mixed_rule,
    parse_and_extract_rule,
};

#[test]
fn for_loop_in_rule_body_is_an_expression_clause() {
    let src = "ItemsProcessed(count) :- for (entry in Items(entry)) { Process(entry) }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);
    assert_eq!(terms.len(), 1);
    let Some(RuleBodyTerm::Expression(Expr::ForLoop { iterable, body, .. })) = terms.first() else {
        panic!("expected one loop expression, got {terms:?}");
    };
    assert_eq!(iterable.to_sexpr(), "(call Items entry)");
    assert_eq!(
        body.to_sexpr(),
        "(block (value (call Process entry)))",
        "the braced body stays inside the loop expression"
    );
}

#[test]
fn nested_for_loops_preserve_structure() {
    let src = "Pairs(a, b) :- for (a in A(a)) { for (b in B(b)) { Match(a, b) } }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);
    assert_eq!(terms.len(), 1);

    let Some(RuleBodyTerm::Expression(Expr::ForLoop { iterable, body, .. })) = terms.first() else {
        panic!("expected one outer loop expression, got {terms:?}");
    };
    assert_eq!(iterable.to_sexpr(), "(call A a)");

    let Expr::Block(block) = body.as_ref() else {
        panic!("expected the braced body as a block, got {body:?}");
    };
    let Some(Expr::ForLoop {
        iterable: inner_iterable,
        ..
    }) = block.value.as_deref()
    else {
        panic!("expected the nested loop in the outer body, got {body:?}");
    };
    assert_eq!(inner_iterable.to_sexpr(), "(call B b)");
}

#[test]
fn for_loop_pattern_is_preserved() {
    let src = "R(k, v) :- for ((k, v) in Pairs(k, v)) { Accept(k, v) }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);

    let Some(RuleBodyTerm::Expression(Expr::ForLoop { pattern, .. })) = terms.first() else {
        panic!("expected one loop expression, got {terms:?}");
    };
    assert_eq!(pattern.to_source(), "(k, v)");
}

#[test]
fn block_body_stays_inside_the_loop_expression() {
    let src = "R(x) :- for (x in Source(x)) { Pre(x); Inner(x) }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);
    assert_eq!(terms.len(), 1);

    let Some(RuleBodyTerm::Expression(Expr::ForLoop { body, .. })) = terms.first() else {
        panic!("expected one loop expression, got {terms:?}");
    };
    let Expr::Block(block) = body.as_ref() else {
        panic!("expected the braced body as a block, got {body:?}");
    };
    assert_eq!(
        block.statements.len() + usize::from(block.value.is_some()),
        2,
        "the block should hold both body items"
    );
}

#[test]
fn for_loop_with_aggregation_in_body() {
    let src = "Totals(user, total) :- for (order in Orders(order)) { group_by(sum(order.amt), \
               order.user) }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);
    assert_eq!(terms.len(), 1);
    assert!(
        matches!(
            terms.first(),
            Some(RuleBodyTerm::Expression(Expr::ForLoop { .. }))
        ),
        "the loop body is an expression, not an aggregation clause"
    );
}

#[test]
fn rejects_multiple_aggregations_inside_for_loop() {
    // Aggregation inside a loop body still counts toward the one-aggregation
    // limit for the rule body.
    let src = "R(x) :- for (x in X(x)) { group_by(sum(x), x); group_by(count(x), x) }.";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    assert_body_terms_error_contains(
        &rule,
        "at most one aggregation (group_by or Aggregate) is permitted per rule body",
    );
}

#[test]
fn rejects_aggregation_inside_and_outside_for_loop() {
    let src = "R(x) :- for (x in X(x)) { group_by(sum(x), x) }, group_by(count(x), k).";
    let rule = parse_and_extract_rule(src).expect("source should parse and contain a rule");
    assert_body_terms_error_contains(
        &rule,
        "at most one aggregation (group_by or Aggregate) is permitted per rule body",
    );
}

#[rstest::rstest]
fn mixed_for_loop_and_regular_terms(#[from(mixed_rule)] rule_res: Result<Rule, String>) {
    let rule = rule_res.expect("mixed rule fixture should parse and contain a rule");
    let terms = assert_body_terms_ok(&rule);
    assert_eq!(terms.len(), 3);

    assert!(
        matches!(
            terms.first(),
            Some(RuleBodyTerm::Expression(Expr::Apply { .. }))
        ),
        "the clause before the loop is an expression"
    );
    assert!(
        matches!(
            terms.get(1),
            Some(RuleBodyTerm::Expression(Expr::ForLoop { .. }))
        ),
        "the loop between the clauses stays one expression"
    );
    assert!(
        matches!(
            terms.get(2),
            Some(RuleBodyTerm::Expression(Expr::Apply { .. }))
        ),
        "the clause after the loop is an expression"
    );
}
