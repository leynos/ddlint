//! Whole-program expression scanning tests.
//!
//! Exercise expressions embedded in rules and inspect the resulting CST nodes.
//! Expression-only grammar cases belong in the expression fixture suite.

use crate::{SyntaxKind, parse, test_util::assert_no_parse_errors};

#[test]
fn rule_body_expression_creates_node() {
    let src = "R(x) :- 1 + 2 * 3.";
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());
    let root = parsed.root().syntax();
    let mut expr_nodes = root
        .descendants()
        .filter(|n| n.kind() == SyntaxKind::N_EXPR_NODE);
    let node = expr_nodes.next().expect("expr node missing");
    assert!(expr_nodes.next().is_none());
    let text = node.text().to_string();
    assert_eq!(text.trim(), "1 + 2 * 3");
}
