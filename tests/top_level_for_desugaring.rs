//! Behavioural tests for top-level `for` statements (conformance item 8).
//!
//! Verifies end-to-end that an upstream statement lowers into semantic rules
//! without polluting CST rule spans, that a declaration after a statement is
//! still scanned, and that malformed statements report targeted diagnostics.

use ddlint::{
    parse,
    test_util::{ErrorPattern, find_matching_error, render_semantic_term},
};
use rstest::rstest;

/// One top-level `for` case.
struct TopLevelForCase {
    src: &'static str,
    semantic_rules: usize,
    cst_rules: usize,
    relations: usize,
    error_pattern: Option<&'static str>,
    head: Option<&'static str>,
    first_term: Option<&'static str>,
}

impl TopLevelForCase {
    /// Build a case that asserts only the declaration counts.
    const fn counts(
        src: &'static str,
        semantic_rules: usize,
        cst_rules: usize,
        relations: usize,
    ) -> Self {
        Self {
            src,
            semantic_rules,
            cst_rules,
            relations,
            error_pattern: None,
            head: None,
            first_term: None,
        }
    }
}

#[rstest]
#[case::atom_header(TopLevelForCase {
    head: Some("(call Process x)"),
    first_term: Some("(call Items x)"),
    ..TopLevelForCase::counts(
        concat!(
            "input relation Items(x: u32)\n",
            "for (Items(x)) Process(x)\n",
        ),
        1,
        0,
        1,
    )
})]
#[case::binder_and_guard(TopLevelForCase {
    head: Some("(call Process x)"),
    first_term: Some("r in (call Items x)"),
    ..TopLevelForCase::counts("for (r in Items(x) if x > 0) Process(x)", 1, 0, 0)
})]
#[case::multiline_statement(TopLevelForCase::counts(
    concat!(
        "input relation Items(x: u32)\n",
        "for (Items(x))\n",
        "Process(x)\n",
    ),
    1,
    0,
    1,
))]
#[case::rule_before_statement(TopLevelForCase::counts("A(x) :- B(x). for (C(y)) D(y)", 1, 1, 0,))]
#[case::statement_then_relation(TopLevelForCase::counts(
    "for (A(x)) B(x)\nrelation Rel(x: u32)",
    1,
    0,
    1,
))]
#[case::block_lowers_each_insert(TopLevelForCase::counts("for (A(a)) { B(a); C(a) }", 2, 0, 0,))]
#[case::natural_join(TopLevelForCase::counts(
    "for (a in A(a)) for (b in B(b)) Pair(a, b)",
    1,
    0,
    0,
))]
#[case::stray_terminator(TopLevelForCase {
    error_pattern: Some("takes no terminating `.`"),
    ..TopLevelForCase::counts("for (A(x)) B(x).", 0, 0, 0)
})]
#[case::non_atom_iterable(TopLevelForCase {
    error_pattern: Some("iterates a relation atom"),
    ..TopLevelForCase::counts("for (a + b) C(x)", 0, 0, 0)
})]
#[case::trailing_separator(TopLevelForCase {
    error_pattern: Some("with no trailing `;`"),
    ..TopLevelForCase::counts("for (A(a)) { B(a); }", 0, 0, 0)
})]
fn top_level_for_behaviour(#[case] case: TopLevelForCase) {
    let TopLevelForCase {
        src,
        semantic_rules,
        cst_rules,
        relations,
        error_pattern,
        head,
        first_term,
    } = case;
    let parsed = parse(src);

    if let Some(pattern_source) = error_pattern {
        let expected_error = ErrorPattern::from(pattern_source);
        assert!(
            find_matching_error(parsed.errors(), &expected_error).is_some(),
            "expected diagnostic `{expected_error:?}`, got: {:?}",
            parsed.errors()
        );
    } else {
        assert!(
            parsed.errors().is_empty(),
            "unexpected parse errors for top-level `for`: {:?}",
            parsed.errors()
        );
    }

    assert_eq!(
        parsed.semantic_rules().len(),
        semantic_rules,
        "unexpected semantic rule count"
    );
    assert_eq!(
        parsed.root().rules().len(),
        cst_rules,
        "unexpected CST rule count"
    );
    assert_eq!(
        parsed.root().relations().len(),
        relations,
        "unexpected relation declaration count"
    );

    if let Some(head_sexpr) = head {
        let rule = parsed
            .semantic_rules()
            .first()
            .expect("missing semantic rule");
        assert_eq!(rule.head().to_sexpr(), head_sexpr);
    }

    if let Some(term) = first_term {
        let rule = parsed
            .semantic_rules()
            .first()
            .expect("missing semantic rule");
        let body_term = rule.body().first().expect("missing body term");
        assert_eq!(render_semantic_term(body_term), term);
    }
}

#[test]
fn rule_body_for_stays_an_expression_clause() {
    let parsed = parse("R(x) :- for (item in Items(item)) { Process(item) }.");
    assert!(
        parsed.errors().is_empty(),
        "rule-body `for` must not produce errors: {:?}",
        parsed.errors()
    );
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "expected one rule with body `for`"
    );
    assert!(
        parsed.semantic_rules().is_empty(),
        "rule-body `for` must not generate top-level semantic rules"
    );
}

#[test]
fn the_shipped_example_parses_without_diagnostics() {
    let source = include_str!("../examples/imperative_syntax.dl");
    let parsed = parse(source);
    assert!(
        parsed.errors().is_empty(),
        "the example should parse, got {:?}",
        parsed.errors()
    );
    assert!(
        !parsed.semantic_rules().is_empty(),
        "the example should lower its statement"
    );
}
