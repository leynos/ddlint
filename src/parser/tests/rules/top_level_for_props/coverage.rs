//! Coverage of mixed statement and declaration programs.
//!
//! A statement's tokens are not a declaration node, so the CST leaves them
//! under the program node. The invariant checked here is that every non-trivia
//! token still belongs to a declaration node or to a statement's own span.

use proptest::prelude::*;

use super::model::{GenStmt, render, statement, wrap_program};

/// Declarations mixed with statements by the coverage property.
const DECLARATIONS: &[&str] = &[
    "relation R1(x: u32)",
    "R2(x) :- R1(x).",
    "&R3(x) :- R1(x).",
    "index I1(x: u32) on R1[x]",
    "extern type T1",
    "function f1(): u32 { 1 }",
    "import other",
    "extern transformer t1(input: R1): R1",
    "apply t1(R1) -> (R1)",
];

/// CST node kinds that own a declaration's tokens.
fn is_declaration_node(kind: crate::SyntaxKind) -> bool {
    use crate::SyntaxKind;
    matches!(
        kind,
        SyntaxKind::N_RELATION_DECL
            | SyntaxKind::N_RULE
            | SyntaxKind::N_INDEX
            | SyntaxKind::N_TYPE_DEF
            | SyntaxKind::N_FUNCTION
            | SyntaxKind::N_IMPORT_STMT
            | SyntaxKind::N_TRANSFORMER
            | SyntaxKind::N_APPLY
    )
}

/// Assert every non-trivia token is inside a declaration, a statement, or a
/// diagnostic span.
fn assert_tokens_covered(source: &str) -> Result<(), String> {
    let parsed = crate::parse(source);
    if !parsed.errors().is_empty() {
        return Err(format!("source {source:?} reported {:?}", parsed.errors()));
    }
    let tokens = crate::tokenize_with_trivia(source);
    let statements = crate::parser::expression::parse_top_level_statements(&tokens, source, &[]);
    let node_ranges: Vec<crate::Span> = parsed
        .root()
        .syntax()
        .descendants()
        .filter(|node| is_declaration_node(node.kind()))
        .map(|node| {
            let range = node.text_range();
            usize::from(range.start())..usize::from(range.end())
        })
        .collect();
    let statement_ranges: Vec<crate::Span> = statements
        .iter()
        .map(|statement| statement.span.clone())
        .collect();
    for (kind, span) in crate::tokenize_without_trivia(source) {
        if matches!(
            kind,
            crate::SyntaxKind::T_WHITESPACE | crate::SyntaxKind::T_COMMENT
        ) {
            continue;
        }
        let in_range = |ranges: &[crate::Span]| {
            ranges
                .iter()
                .any(|range| range.start <= span.start && span.end <= range.end)
        };
        if !in_range(&node_ranges) && !in_range(&statement_ranges) {
            return Err(format!(
                "token {kind:?} at {span:?} is not covered in {source:?}"
            ));
        }
    }
    Ok(())
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    /// Every token of a mixed program lies in a declaration or a statement.
    #[test]
    fn generated_programs_are_fully_covered(
        stmt in statement(3),
        declaration in prop::sample::select(DECLARATIONS),
        statement_first in any::<bool>(),
    ) {
        let statement_source = render(&wrap_program(&stmt));
        let source = if statement_first {
            format!("{statement_source}\n{declaration}\n")
        } else {
            format!("{declaration}\n{statement_source}\n")
        };
        if let Err(message) = assert_tokens_covered(&source) {
            prop_assert!(false, "{}", message);
        }
    }
}

/// Every declaration kind is covered when it follows a statement, and when it
/// precedes one.
#[test]
fn every_declaration_kind_is_covered() {
    for declaration in DECLARATIONS {
        for statement_first in [true, false] {
            let statement_source = render(&wrap_program(&GenStmt::Insert {
                head: "Z(z)",
                location: None,
            }));
            let source = if statement_first {
                format!("{statement_source}\n{declaration}\n")
            } else {
                format!("{declaration}\n{statement_source}\n")
            };
            assert_tokens_covered(&source).unwrap_or_else(|message| {
                panic!(
                    "declaration {declaration:?} (statement first: {statement_first}): {message}"
                )
            });
        }
    }
}
