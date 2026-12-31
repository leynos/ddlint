//! Tests for the rule AST wrapper.

use super::{Expr, RuleBodyTerm};
use crate::parse;

#[test]
fn rule_head_and_body() {
    let parsed = parse("A(x) :- B(x).");
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    assert_eq!(rule.head().as_deref(), Some("A(x)"));
    assert_eq!(rule.body_literals(), vec!["B(x)".to_owned()]);
}

#[test]
fn body_expressions_parse_control_flow() {
    let src = concat!(
        "R(x) :- for (item in Items(item)) { Process(item) }, if (ready(x)) { Accept(x) } else ",
        "{ Skip() }."
    );
    let parsed = parse(src);
    crate::test_util::assert_no_parse_errors(parsed.errors());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");

    let exprs = rule.body_expressions().expect("expressions should parse");
    assert_eq!(
        exprs.len(),
        2,
        "expected two body expressions, got {exprs:?}"
    );
    assert!(
        matches!(exprs.first(), Some(Expr::ForLoop { .. })),
        "first body expression should be a for loop, got {:?}",
        exprs.first()
    );
    assert!(
        matches!(exprs.get(1), Some(Expr::IfElse { .. })),
        "second body expression should be an if expression, got {:?}",
        exprs.get(1)
    );

    let terms = rule.body_terms().expect("terms should parse");
    assert_eq!(terms.len(), 2, "expected two body terms, got {terms:?}");
    assert!(
        matches!(terms.first(), Some(RuleBodyTerm::Expression(_))),
        "first body term should be an expression, got {:?}",
        terms.first()
    );
    assert!(
        matches!(terms.get(1), Some(RuleBodyTerm::Expression(_))),
        "second body term should be an expression, got {:?}",
        terms.get(1)
    );
}

#[test]
fn parses_multi_head_rules_with_location_delay_and_diff() {
    let src = "A(a)@site(x) -<10>, B'(b) :- Src(a, b).";
    let parsed = parse(src);
    crate::test_util::assert_no_parse_errors(parsed.errors());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let heads = rule.heads().expect("heads should parse");
    assert_eq!(heads.len(), 2);

    let first = heads.first().expect("first head missing");
    assert!(matches!(first.location, Some(Expr::Apply { .. })));
    assert!(matches!(first.atom, Expr::AtomDelay { delay: 10, .. }));

    let second = heads.get(1).expect("second head missing");
    assert!(second.location.is_none());
    assert!(matches!(second.atom, Expr::AtomDiff { .. }));
}

#[test]
fn lowers_by_ref_heads_to_ref_new() {
    let src = "&RefOrder{ id: id, amt: amt } :- incoming_order(id, amt).";
    let parsed = parse(src);
    crate::test_util::assert_no_parse_errors(parsed.errors());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let heads = rule.heads().expect("heads should parse");
    let head = heads.first().expect("head missing");
    assert!(matches!(
        head.atom,
        Expr::Call { ref callee, .. } if matches!(&**callee, Expr::Variable(name) if name == "ref_new")
    ));
}

#[test]
fn classifies_rule_body_for_as_expression_clause() {
    let src = "R(x) :- for (item in Items(item)) { Process(item) }.";
    let parsed = parse(src);
    crate::test_util::assert_no_parse_errors(parsed.errors());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let terms = rule.body_terms().expect("should parse");
    assert_eq!(terms.len(), 1);
    let Some(RuleBodyTerm::Expression(Expr::ForLoop { iterable, body, .. })) = terms.first() else {
        panic!("expected the `for` to classify as an expression, got {terms:?}");
    };
    assert_eq!(
        iterable.to_sexpr(),
        "(call Items item)",
        "the iterable stays inside the loop expression"
    );
    assert_eq!(
        body.to_sexpr(),
        "(block (value (call Process item)))",
        "the braced body stays inside the loop expression"
    );
}

#[test]
fn nested_for_loops_stay_nested_in_the_expression() {
    let src = "R(a, b) :- for (a in A(a)) { for (b in B(b)) { Pair(a, b) } }.";
    let parsed = parse(src);
    crate::test_util::assert_no_parse_errors(parsed.errors());
    let rule = parsed
        .root()
        .rules()
        .first()
        .cloned()
        .expect("rule missing");
    let terms = rule.body_terms().expect("should parse");
    assert_eq!(terms.len(), 1);
    let Some(RuleBodyTerm::Expression(Expr::ForLoop { body, .. })) = terms.first() else {
        panic!("expected the outer `for` to be an expression");
    };
    let Expr::Block(block) = body.as_ref() else {
        panic!("expected the braced body as a block, got {body:?}");
    };
    assert!(
        matches!(block.value.as_deref(), Some(Expr::ForLoop { .. })),
        "the nested loop belongs to the outer loop's body, got {body:?}"
    );
}
