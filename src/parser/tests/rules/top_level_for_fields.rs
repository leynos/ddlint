//! Structural field assertions for lowered top-level `for` rules.
//!
//! Each row pins the exact span offsets and the structural value of every
//! field the lowering sets. Comparing `SemanticBodyTerm` values rather than
//! rendered text distinguishes a binderless literal from a condition holding
//! the same atom, and exact offsets distinguish look-alike tokens.

use pretty_assertions::assert_eq;
use rstest::rstest;

use crate::{
    SyntaxKind,
    parser::{
        ast::{
            Expr,
            RuleAssignment,
            SemanticBodyTerm,
            SemanticLiteral,
            SemanticRule,
            SemanticRuleOrigin,
            UnaryOp,
        },
        pattern::parse_pattern,
        tests::helpers::parse_ok,
    },
};

/// One body term a table row expects, as the values the lowering stores.
enum TermSpec {
    /// A positive relation atom with an optional binder.
    Literal {
        binder: Option<&'static str>,
        atom: &'static str,
        span: (usize, usize),
    },
    /// A condition expression.
    Condition {
        expr: &'static str,
        span: (usize, usize),
    },
    /// A condition expression negated for an `else` branch.
    NegatedCondition {
        expr: &'static str,
        span: (usize, usize),
    },
    /// A pattern assignment.
    Assignment {
        pattern: &'static str,
        value: &'static str,
        span: (usize, usize),
    },
}

impl TermSpec {
    /// Build the structural term this row expects.
    fn build(&self) -> SemanticBodyTerm {
        match self {
            Self::Literal { binder, atom, span } => SemanticBodyTerm::Literal(
                SemanticLiteral::new(binder.map(str::to_owned), expression(atom), span.0..span.1),
            ),
            Self::Condition { expr, span } => SemanticBodyTerm::Condition {
                expr: expression(expr),
                span: span.0..span.1,
            },
            Self::NegatedCondition { expr, span } => SemanticBodyTerm::Condition {
                expr: Expr::Unary {
                    op: UnaryOp::Not,
                    expr: Box::new(expression(expr)),
                },
                span: span.0..span.1,
            },
            Self::Assignment {
                pattern,
                value,
                span,
            } => SemanticBodyTerm::Assignment {
                assignment: RuleAssignment {
                    pattern: parse_pattern(pattern).expect("the table's pattern should parse"),
                    value: expression(value),
                },
                span: span.0..span.1,
            },
        }
    }
}

/// One row of the semantic-rule field table.
///
/// Each row pins the exact span offsets and the structural value of every
/// field the lowering sets, so a span that lands on a look-alike token, a
/// literal misread as a condition, or a lost location fails as surely as a
/// mis-rendered rule.
struct RuleFields {
    src: &'static str,
    rule_index: usize,
    statement_index: usize,
    source_span: (usize, usize),
    head_span: (usize, usize),
    head: &'static str,
    location: Option<&'static str>,
    terms: &'static [TermSpec],
}

#[rstest]
#[case(RuleFields {
    src: "for (r in A(a) if a > 0) B(a) @ l(a)",
    rule_index: 0,
    statement_index: 0,
    source_span: (0, 36),
    head_span: (25, 29),
    head: "B(a)",
    location: Some("l(a)"),
    terms: &[
        TermSpec::Literal {
            binder: Some("r"),
            atom: "A(a)",
            span: (10, 14),
        },
        TermSpec::Condition {
            expr: "a > 0",
            span: (18, 23),
        },
    ],
})]
#[case(RuleFields {
    src: "for (A(a)) B(a)\nfor (C(c)) D(c)",
    rule_index: 1,
    statement_index: 1,
    source_span: (16, 31),
    head_span: (27, 31),
    head: "D(c)",
    location: None,
    terms: &[TermSpec::Literal {
        binder: None,
        atom: "C(c)",
        span: (21, 25),
    }],
})]
#[case(RuleFields {
    src: "for (A(a)) { B(a); skip; C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_span: (0, 31),
    head_span: (25, 29),
    head: "C(a)",
    location: None,
    terms: &[TermSpec::Literal {
        binder: None,
        atom: "A(a)",
        span: (5, 9),
    }],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 0,
    statement_index: 0,
    source_span: (0, 35),
    head_span: (21, 25),
    head: "B(a)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: None,
            atom: "A(a)",
            span: (5, 9),
        },
        TermSpec::Condition {
            expr: "c(a)",
            span: (15, 19),
        },
    ],
})]
#[case(RuleFields {
    src: "for (A(a)) if (c(a)) B(a) else C(a)",
    rule_index: 1,
    statement_index: 0,
    source_span: (0, 35),
    head_span: (31, 35),
    head: "C(a)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: None,
            atom: "A(a)",
            span: (5, 9),
        },
        TermSpec::NegatedCondition {
            expr: "c(a)",
            span: (15, 19),
        },
    ],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 0,
    statement_index: 0,
    source_span: (0, 45),
    head_span: (28, 32),
    head: "B(a)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: None,
            atom: "A(a)",
            span: (5, 9),
        },
        TermSpec::Condition {
            expr: "match (a) { 1 -> true, _ -> false }",
            span: (18, 19),
        },
    ],
})]
#[case(RuleFields {
    src: "for (A(a)) match (a) { 1 -> B(a), _ -> C(a) }",
    rule_index: 1,
    statement_index: 0,
    source_span: (0, 45),
    head_span: (39, 43),
    head: "C(a)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: None,
            atom: "A(a)",
            span: (5, 9),
        },
        TermSpec::Condition {
            expr: "match (a) { 1 -> false, _ -> true }",
            span: (18, 19),
        },
    ],
})]
#[case(RuleFields {
    src: "for (A(a)) x = f(a) in B(x)",
    rule_index: 0,
    statement_index: 0,
    source_span: (0, 27),
    head_span: (23, 27),
    head: "B(x)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: None,
            atom: "A(a)",
            span: (5, 9),
        },
        TermSpec::Assignment {
            pattern: "x",
            value: "f(a)",
            span: (11, 19),
        },
    ],
})]
#[case(RuleFields {
    src: "for (a in A(a)) for (b in B(b)) Pair(a, b)",
    rule_index: 0,
    statement_index: 0,
    source_span: (0, 42),
    head_span: (32, 42),
    head: "Pair(a, b)",
    location: None,
    terms: &[
        TermSpec::Literal {
            binder: Some("a"),
            atom: "A(a)",
            span: (10, 14),
        },
        TermSpec::Literal {
            binder: Some("b"),
            atom: "B(b)",
            span: (26, 30),
        },
    ],
})]
fn semantic_rule_fields_are_pinned(#[case] case: RuleFields) {
    let parsed = parse_ok(case.src);
    let rule = parsed
        .semantic_rules()
        .get(case.rule_index)
        .expect("the table's rule index should exist");
    assert_rule_spans(rule, &case);
    assert_rule_values(rule, &case);
}

/// Assert the rule's indices and exact span offsets.
fn assert_rule_spans(rule: &SemanticRule, case: &RuleFields) {
    assert_eq!(
        rule.statement_index(),
        case.statement_index,
        "statement index for {:?}",
        case.src
    );
    assert_eq!(
        (rule.source_span().start, rule.source_span().end),
        case.source_span,
        "source span for {:?}",
        case.src
    );
    assert_eq!(
        (rule.head_span().start, rule.head_span().end),
        case.head_span,
        "head span for {:?}",
        case.src
    );
}

/// Assert the rule's structural values and origin.
fn assert_rule_values(rule: &SemanticRule, case: &RuleFields) {
    assert_eq!(
        rule.head(),
        &expression(case.head),
        "head for {:?}",
        case.src
    );
    let location = case.location.map(expression);
    assert_eq!(
        rule.location().cloned(),
        location,
        "location for {:?}",
        case.src
    );
    let terms: Vec<SemanticBodyTerm> = case.terms.iter().map(TermSpec::build).collect();
    assert_eq!(rule.body(), terms.as_slice(), "body for {:?}", case.src);
    assert_eq!(
        rule.origin(),
        SemanticRuleOrigin::TopLevelFor,
        "origin for {:?}",
        case.src
    );
}

/// Parse one expression the table expects.
fn expression(src: &str) -> Expr {
    crate::parser::expression::parse_expression(src)
        .expect("the table's expression source should parse")
}

#[test]
fn statement_spans_cover_their_bodies() {
    let src = "for (R(x)) Out(x)";
    let tokens: Vec<_> = crate::tokenize_with_trivia(src)
        .into_iter()
        .filter(|(kind, _)| !matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT))
        .collect();
    let parsed =
        crate::parser::expression::parse_top_level_statement(&tokens, src, 0, tokens.len());
    let statement = parsed.tree.expect("a clean statement has a tree");
    let crate::parser::expression::Statement::For { body, span, .. } = statement else {
        panic!("expected a for statement");
    };
    assert_eq!(
        src.get(span.clone()),
        Some(src),
        "the for span should cover its body"
    );
    let crate::parser::expression::Statement::Insert {
        span: insert_span, ..
    } = *body
    else {
        panic!("expected an insert body");
    };
    assert_eq!(
        src.get(insert_span),
        Some("Out(x)"),
        "the insert span should cover its own tokens"
    );
}
