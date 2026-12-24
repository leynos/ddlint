//! Contract for streaming rule access from the public AST root.

use ddlint::parse;

#[test]
fn iteration_visits_rules_in_source_order() {
    let parsed = parse("relation Source(x: u32)\nA(x) :- Source(x).\nB(x) :- A(x).");
    let root = parsed.root();
    let streamed: Vec<_> = root
        .iter_rules()
        .map(|rule| (rule.head(), rule.body_literals()))
        .collect();
    let collected: Vec<_> = root
        .rules()
        .iter()
        .map(|rule| (rule.head(), rule.body_literals()))
        .collect();

    assert_eq!(
        streamed,
        [
            (Some("A(x)".to_owned()), vec!["Source(x)".to_owned()]),
            (Some("B(x)".to_owned()), vec!["A(x)".to_owned()]),
        ],
        "the iterator should visit the rule declarations in source order"
    );
    assert_eq!(
        streamed, collected,
        "both accessors should expose the same rules"
    );
}
