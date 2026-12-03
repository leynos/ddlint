//! Extent and recovery of top-level `for` statements.
//!
//! A statement has no terminating `.`, so its extent is the end of its last
//! token. These tests pin that the declaration after a statement, on the same
//! or the next line, is still scanned, that a malformed statement recovers at
//! the next column-zero declaration, and that statement nesting is capped
//! rather than overflowing the stack.

use rstest::rstest;

use super::super::helpers::{parse_err, parse_ok};
use crate::{SyntaxKind, test_util::render_semantic_rule};

/// Declarations a statement may be followed by, and how to count them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Declaration {
    Relation,
    Rule,
    ByRefRule,
    Function,
    Typedef,
    Index,
    Import,
    Transformer,
    Apply,
    Statement,
}

impl Declaration {
    /// Source text of a minimal valid declaration of this kind.
    const fn source(self) -> &'static str {
        match self {
            Self::Relation => "relation Rel(x: u32)",
            Self::Rule => "R(x) :- A(x).",
            Self::ByRefRule => "&R(x) :- A(x).",
            Self::Function => "function f(): u32 { 1 }",
            Self::Typedef => "extern type Ext",
            Self::Index => "index Idx(x: u32) on Rel[x]",
            Self::Import => "import other",
            Self::Transformer => "extern transformer t(input: Rel): Rel",
            Self::Apply => "apply t(Rel) -> (Rel)",
            Self::Statement => "for (B(b)) C(b)",
        }
    }

    /// CST node kind this declaration creates, or `None` for a statement.
    const fn node_kind(self) -> Option<SyntaxKind> {
        match self {
            Self::Relation => Some(SyntaxKind::N_RELATION_DECL),
            Self::Rule | Self::ByRefRule => Some(SyntaxKind::N_RULE),
            Self::Function => Some(SyntaxKind::N_FUNCTION),
            Self::Typedef => Some(SyntaxKind::N_TYPE_DEF),
            Self::Index => Some(SyntaxKind::N_INDEX),
            Self::Import => Some(SyntaxKind::N_IMPORT_STMT),
            Self::Transformer => Some(SyntaxKind::N_TRANSFORMER),
            Self::Apply => Some(SyntaxKind::N_APPLY),
            Self::Statement => None,
        }
    }

    /// Count this kind in the parsed program.
    fn count(self, parsed: &crate::Parsed) -> usize {
        self.node_kind().map_or_else(
            || parsed.semantic_rules().len(),
            |kind| {
                parsed
                    .root()
                    .syntax()
                    .descendants()
                    .filter(|node| node.kind() == kind)
                    .count()
            },
        )
    }
}

/// Build `prefix` followed by `declaration`, separated by `separator`.
fn program(prefix: &str, separator: &str, declaration: Declaration) -> String {
    format!("{prefix}{separator}{}", declaration.source())
}

#[rstest]
#[case(Declaration::Relation)]
#[case(Declaration::Rule)]
#[case(Declaration::ByRefRule)]
#[case(Declaration::Function)]
#[case(Declaration::Typedef)]
#[case(Declaration::Index)]
#[case(Declaration::Import)]
#[case(Declaration::Transformer)]
#[case(Declaration::Apply)]
#[case(Declaration::Statement)]
fn a_declaration_after_a_statement_is_scanned(#[case] declaration: Declaration) {
    for separator in ["\n", " "] {
        let src = program("for (A(a)) B(a)", separator, declaration);
        let parsed = parse_ok(src.as_str());
        let expected = if matches!(declaration, Declaration::Statement) {
            2
        } else {
            1
        };
        assert_eq!(
            declaration.count(&parsed),
            expected,
            "declaration {declaration:?} after a statement separated by {separator:?} should be \
             scanned: {src:?}"
        );
    }
}

#[rstest]
#[case("for (A(a)) B(a)\nR(x) :- A(x).", 1)]
#[case("for (A(a)) B(a) R(x) :- A(x).", 1)]
#[case("for (A(a)) B(a)\n&C(x) :- D(x).", 1)]
#[case("for (A(a)) { B(a); C(a) }\nR(x) :- A(x).", 2)]
#[case("for (A(a)) if (ok(a)) B(a)\nR(x) :- A(x).", 1)]
fn the_declaration_after_a_statement_keeps_its_own_span(
    #[case] src: &str,
    #[case] expected_semantic_rules: usize,
) {
    let parsed = parse_ok(src);
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the rule after the statement should be scanned in {src:?}"
    );
    assert_eq!(
        parsed.semantic_rules().len(),
        expected_semantic_rules,
        "the statement should still lower in {src:?}"
    );
}

#[test]
fn a_location_expression_continues_across_a_line_break() {
    // Upstream's `rulelhs` reads the location as a full expression, so the
    // `&C(x)` on the next line joins it; the `:-` then starts a separate
    // (malformed here) declaration.
    let src = "for (A(a)) B(a) @ l\n&C(x) :- D(x).";
    let parsed = parse_err(src);
    let rule = parsed.semantic_rules().first().expect("one lowered rule");
    let location = rule.location().expect("a location expression");
    assert_eq!(
        location.to_sexpr(),
        "(& l (call C x))",
        "the location should absorb the by-reference atom"
    );
    assert!(
        parsed.root().rules().is_empty(),
        "the absorbed head must not also become a rule"
    );
}

#[rstest]
#[case("for (A(a)) B(a).", &["takes no terminating `.`"])]
#[case("for (A(a). B(a)", &["expected `)`"])]
#[case("for (A(a)) {", &["expected `}`"])]
#[case("for (A(a))", &["expected a statement"])]
#[case("for (", &["expected `)`"])]
#[case("for (A(a)) B(", &["expected T_RPAREN"])]
fn malformed_statements_report_a_diagnostic(#[case] src: &str, #[case] message_parts: &[&str]) {
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a malformed statement should lower no rules: {src:?}"
    );
    let rendered: Vec<String> = parsed
        .errors()
        .iter()
        .map(|error| format!("{error:?}"))
        .collect();
    let joined = rendered.join("\n");
    assert!(
        message_parts.iter().all(|part| joined.contains(part)),
        "expected {message_parts:?} in diagnostics for {src:?}, got {joined}"
    );
}

#[test]
fn a_rule_body_for_on_its_own_line_is_not_a_statement() {
    let src = "R(x) :- S(xs),\nfor (y in xs) { f(y) }.\n";
    let parsed = parse_ok(src);
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the for should stay inside the rule body"
    );
    assert!(
        parsed.semantic_rules().is_empty(),
        "a rule-body for must not lower as a top-level statement, got {:?}",
        parsed.semantic_rules()
    );
}

/// Where an access dot sits relative to a rule-body `for`.
#[derive(Clone, Copy)]
enum AccessDot {
    /// A dot inside the loop body, after the `for`.
    InsideLoop,
    /// A dot on a body term before the line-start `for`.
    BeforeLoop,
}

impl AccessDot {
    /// Source text exercising this position.
    const fn source(self) -> &'static str {
        match self {
            Self::InsideLoop => "R(x) :- S(xs),\nfor (y in xs) { y.f }.\n",
            Self::BeforeLoop => "R(x) :- S(xs), y.f,\nfor (y in xs) { y.g }.\n",
        }
    }

    /// Description used in assertion messages.
    const fn description(self) -> &'static str {
        match self {
            Self::InsideLoop => "a dot inside the loop body",
            Self::BeforeLoop => "a dot before the loop",
        }
    }
}

#[rstest]
#[case(AccessDot::InsideLoop)]
#[case(AccessDot::BeforeLoop)]
fn a_rule_body_for_survives_an_access_dot(#[case] case: AccessDot) {
    // An access dot, in the loop body or on a body term before the loop, must
    // not end the rule or turn the `for` into a top-level statement.
    let parsed = parse_ok(case.source());
    let context = case.description();
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the statement should be part of the rule with {context}"
    );
    assert!(
        parsed.semantic_rules().is_empty(),
        "a rule-body for must not lower as a top-level statement with {context}, got {:?}",
        parsed.semantic_rules()
    );
}

#[test]
fn a_malformed_statement_is_not_replayed() {
    // A failed statement covers its malformed tail, so the scanner resumes at
    // the declaration after it instead of re-reading the same tokens.
    let src = "for (A(a)) for (B(b) C(c)\nR(x) :- A(x).";
    let parsed = parse_err(src);
    assert!(
        parsed.semantic_rules().is_empty(),
        "a malformed statement should lower no rules, got {:?}",
        parsed.semantic_rules()
    );
    assert_eq!(
        parsed.errors().len(),
        1,
        "the malformed region should be diagnosed once, got {:?}",
        parsed.errors()
    );
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the following declaration should still be scanned"
    );
}

#[test]
fn a_recovered_statement_does_not_open_a_rule() {
    // The stray `:-` in the failed statement must not make the following
    // statement look like part of a rule body.
    let src = "for (A(a)) ) :- garbage\nfor (B(b)) C(b)";
    let parsed = parse_err(src);
    let rendered: Vec<String> = parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect();
    assert_eq!(
        rendered,
        ["(call C b) :- (call B b)"],
        "only the valid statement should lower"
    );
}

#[test]
fn many_consecutive_statements_lower() {
    let count = 500usize;
    for source in [
        "for (A(a)) B(a)\n".repeat(count),
        "for (A(a)) B(a) @ l(a)\n".repeat(count),
    ] {
        let parsed = parse_ok(source.as_str());
        assert_eq!(
            parsed.semantic_rules().len(),
            count,
            "every consecutive statement should lower once"
        );
    }
}

#[test]
fn statement_nesting_through_blocks_is_capped() {
    for (blocks, parses) in [(254usize, true), (255, false)] {
        let mut src = String::from("for (A(a)) ");
        for _ in 0..blocks {
            src.push('{');
        }
        src.push_str("B(a)");
        for _ in 0..blocks {
            src.push('}');
        }
        let parsed = crate::parse(&src);
        if parses {
            assert!(
                parsed.errors().is_empty(),
                "{blocks} nested blocks should parse, got {:?}",
                parsed.errors()
            );
            assert_eq!(parsed.semantic_rules().len(), 1);
        } else {
            assert!(
                parsed
                    .errors()
                    .iter()
                    .any(|error| format!("{error:?}").contains("nested too deeply")),
                "{blocks} nested blocks should report the depth cap, got {:?}",
                parsed.errors()
            );
        }
    }
}

#[test]
fn recovery_resynchronizes_at_the_next_column_zero_declaration() {
    let src = "for (A(a)) ) garbage\nR(x) :- A(x).";
    let parsed = parse_err(src);
    assert!(
        parsed
            .errors()
            .iter()
            .any(|error| format!("{error:?}").contains("unexpected")),
        "the malformed body should be reported, got {:?}",
        parsed.errors()
    );
    assert_eq!(
        parsed.root().rules().len(),
        1,
        "the next declaration should still be scanned"
    );
}

#[rstest]
#[case(255, true)]
#[case(256, false)]
fn statement_nesting_is_capped(#[case] depth: usize, #[case] parses: bool) {
    let mut src = String::new();
    for _ in 0..depth {
        src.push_str("for (A(a)) ");
    }
    src.push_str("B(a)");
    let parsed = crate::parse(&src);
    if parses {
        assert!(
            parsed.errors().is_empty(),
            "depth {depth} should parse, got {:?}",
            parsed.errors()
        );
        assert_eq!(parsed.semantic_rules().len(), 1);
    } else {
        assert!(
            parsed
                .errors()
                .iter()
                .any(|error| format!("{error:?}").contains("nested too deeply")),
            "depth {depth} should report the depth cap, got {:?}",
            parsed.errors()
        );
    }
}

#[test]
fn nested_for_and_block_bodies_keep_their_term_order() {
    let src = "for (a in A(a) if g(a)) if (c(a)) { B(a); C(a) } else D(a)";
    let parsed = parse_ok(src);
    let rules: Vec<String> = parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect();
    assert_eq!(
        rules,
        [
            "(call B a) :- a in (call A a), (call g a), (call c a)",
            "(call C a) :- a in (call A a), (call g a), (call c a)",
            "(call D a) :- a in (call A a), (call g a), not ((call c a))",
        ]
    );
}
