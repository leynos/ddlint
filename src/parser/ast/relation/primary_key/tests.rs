//! Unit tests for typed primary-key clause access.

use std::ops::Range;

use googletest::{Result, prelude::*};
use pretty_assertions::assert_eq;
use rowan::{GreenNodeBuilder, Language, SyntaxNode};
use rstest::rstest;

use super::{PrimaryKey, Relation};
use crate::{
    DdlogLanguage,
    SyntaxKind,
    parse,
    parser::expression::parse_expression,
    test_util::tokenize,
};

/// Return the first relation parsed from `src`.
fn relation(src: &str) -> Option<Relation> { parse(src).root().relations().into_iter().next() }

/// Return the primary key of `src` when the clause is present and valid.
fn primary_key_of(src: &str) -> Option<PrimaryKey> { relation(src)?.primary_key().ok()? }

/// Build a synthetic relation node from `src`'s tokens.
///
/// Hand-built nodes exercise the accessor without the span scanner, so a
/// clause the scanner would reject still reaches [`Relation::primary_key`].
fn relation_node_from_source(src: &str) -> SyntaxNode<DdlogLanguage> {
    let mut builder = GreenNodeBuilder::new();
    builder.start_node(DdlogLanguage::kind_to_raw(SyntaxKind::N_RELATION_DECL));
    for (kind, span) in tokenize(src) {
        builder.token(
            DdlogLanguage::kind_to_raw(kind),
            src.get(span).expect("token span should index the source"),
        );
    }
    builder.finish_node();
    SyntaxNode::new_root(builder.finish())
}

/// Query a synthetic relation's primary key.
fn primary_key_of_node(src: &str) -> Result<Option<PrimaryKey>, Vec<String>> {
    Relation {
        syntax: relation_node_from_source(src),
    }
    .primary_key()
}

/// A keyed relation exposes its binder, clause span, and expression.
#[gtest]
#[rstest]
#[case::field(
    "input relation R(x: u32) primary key (x) x.id",
    "x",
    "primary key (x) x.id",
    "x.id"
)]
#[case::tuple(
    "input relation Book(row: BookRow) primary key (row) (row.author, row.title)",
    "row",
    "primary key (row) (row.author, row.title)",
    "(row.author, row.title)"
)]
#[case::underscore(
    "input relation R(_x: u32) primary key (_x) _x.id",
    "_x",
    "primary key (_x) _x.id",
    "_x.id"
)]
#[case::mixed_case_lower_start(
    "input relation R(rowId: u32) primary key (rowId) rowId.id",
    "rowId",
    "primary key (rowId) rowId.id",
    "rowId.id"
)]
fn exposes_binder_and_clause_span(
    #[case] src: &str,
    #[case] expected_binder: &str,
    #[case] expected_span: &str,
    #[case] expected_expression: &str,
) -> Result<()> {
    let key = primary_key_of(src).expect("primary key");

    verify_that!(key.binder().name(), eq(expected_binder))?;
    verify_that!(src.get(key.span()), eq(Some(expected_span)))?;
    verify_that!(key.expression().text(), eq(expected_expression))?;
    Ok(())
}

/// One row of the binder-span table: the source and the binder's exact slice.
#[derive(Debug)]
struct BinderSpanCase {
    src: &'static str,
    expected: (&'static str, Range<usize>),
}

/// A binder span bounds the name exactly and excludes surrounding trivia.
///
/// Each case repeats the binder name in the column list, so a span taken from
/// the wrong occurrence cannot satisfy the comparison.
#[rstest]
#[case::space_before_close(BinderSpanCase {
    src: "input relation R(a: u32, b: u32) primary key (a ) a.id",
    expected: ("a", 46..47),
})]
#[case::comment_after_name(BinderSpanCase {
    src: "input relation R(a: u32, b: u32) primary key (a /* first */) a.id",
    expected: ("a", 46..47),
})]
#[case::name_also_in_column_list(BinderSpanCase {
    src: "input relation R(a: u32, b: u32) primary key (b) b.id",
    expected: ("b", 46..47),
})]
fn binder_span_is_exact_and_excludes_surrounding_trivia(#[case] case: BinderSpanCase) {
    let BinderSpanCase { src, expected } = case;
    let key = primary_key_of(src).expect("primary key");
    let binder = key.binder();

    assert_eq!(
        (binder.name(), binder.span()),
        expected,
        "binder name and span should match the table"
    );
    assert_eq!(
        src.get(expected.1),
        Some(expected.0),
        "the binder span should slice to the binder name"
    );
}

/// A relation without a readable clause exposes no primary key.
///
/// `primary_key()` returns `Ok(None)` for a relation that has no clause and
/// for one whose clause the scanner could not attach to the relation node.
#[rstest]
#[case::no_clause("input relation R(x: u32)")]
#[case::bracket_body("input R[Row] primary key (row) row.id")]
#[case::output_relation("output relation R(x: u32) primary key (x) x.id")]
fn primary_key_is_absent(#[case] src: &str) {
    assert!(
        matches!(relation(src).expect("relation").primary_key(), Ok(None)),
        "a relation without an attached clause should expose no key"
    );
}

/// A synthetic unclosed clause is rejected rather than read as a key.
///
/// The first case leaves the binder's own `(` open; the second closes the
/// group but leaves an opener inside the expression. Both are clauses the
/// scanner rejects, so the reader must reject them too.
#[test]
fn synthetic_unclosed_clause_is_rejected() {
    for src in UNCLOSED_CLAUSES {
        let errors = primary_key_of_node(src).expect_err("an unclosed clause must be rejected");

        assert!(
            errors.iter().any(|error| error.contains("D-REL-007")),
            "expected a D-REL-007 error for {src:?}, got {errors:?}"
        );
    }
}

/// Clauses with an unclosed binder group and with an unclosed expression.
const UNCLOSED_CLAUSES: [&str; 2] = [
    "input relation R(x: u32) primary key (x",
    "input relation R(x: u32) primary key (x) (x.id",
];

/// One row of the expression table: the source, the captured text, and span.
#[derive(Debug)]
struct ExpressionCaptureCase {
    src: &'static str,
    text: &'static str,
    span: Range<usize>,
}

/// A captured expression keeps its text, its span, and its source extent.
///
/// The cases cover a trailing line comment, an interior block comment, a
/// multiline expression inside delimiters, and an expression at end of file
/// without a newline. Each captured text also parses directly, so the lazy
/// parse agrees with the captured extent.
#[rstest]
#[case::trailing_line_comment(ExpressionCaptureCase {
    src: "input relation R(x: R) primary key (x) x.id // note",
    text: "x.id",
    span: 39..43,
})]
#[case::interior_block_comment(ExpressionCaptureCase {
    src: "input relation R(x: R) primary key (x) (x.a, /* keep */ x.b)",
    text: "(x.a, /* keep */ x.b)",
    span: 39..60,
})]
#[case::multiline_inside_delimiters(ExpressionCaptureCase {
    src: "input relation R(x: R) primary key (x) (x.a,\n x.b)",
    text: "(x.a,\n x.b)",
    span: 39..50,
})]
#[case::end_of_file_without_newline(ExpressionCaptureCase {
    src: "input relation R(x: R) primary key (x) x.id",
    text: "x.id",
    span: 39..43,
})]
#[case::next_line_expression(ExpressionCaptureCase {
    src: "input relation R(x: R) primary key (x)\n  (x.id)",
    text: "(x.id)",
    span: 41..47,
})]
fn captures_expression_text_and_span(#[case] case: ExpressionCaptureCase) {
    let ExpressionCaptureCase { src, text, span } = case;
    let key = primary_key_of(src).expect("primary key");
    let expression = key.expression();

    assert_eq!(expression.text(), text, "expression text should match");
    assert_eq!(expression.span(), span, "expression span should match");
    assert_eq!(
        src.get(expression.span()),
        Some(text),
        "the expression span should slice to its text"
    );
    assert!(
        parse_expression(expression.text()).is_ok(),
        "the captured expression should parse directly"
    );
}

/// A block comment before the expression stays outside the expression span.
#[test]
fn leading_comment_does_not_enter_the_expression_span() {
    let src = "input relation R(x: R) primary key (x) /* c */ x + * 1";
    let key = primary_key_of(src).expect("primary key");
    let expression = key.expression();

    assert_eq!(
        expression.span(),
        47..54,
        "the leading comment should stay outside the expression span"
    );
    assert_eq!(expression.text(), "x + * 1", "expression text should match");
}

/// A keyed relation after a preceding declaration reports absolute spans.
///
/// Every offset here is non-zero, so a span computed relative to the relation
/// or to the clause cannot satisfy the assertions.
#[test]
fn spans_stay_source_absolute_after_a_preceding_declaration() {
    let src = "input relation A(x: u32)\ninput relation Book(row: BookRow) primary key (row) \
               (row.author, row.title)";
    // The second declaration starts after the first, so the first relation is
    // not the one under test.
    let relations = parse(src).root().relations();
    let key = relations
        .get(1)
        .expect("second relation")
        .primary_key()
        .expect("primary key query")
        .expect("clause present");

    assert_eq!(key.binder().name(), "row", "binder name should match");
    assert_eq!(
        key.binder().span(),
        72..75,
        "binder span should be absolute"
    );
    assert_eq!(key.span(), 59..100, "clause span should be absolute");
    assert_eq!(
        key.expression().span(),
        77..100,
        "expression span should be absolute"
    );
    assert_eq!(
        src.get(key.expression().span()),
        Some("(row.author, row.title)"),
        "the expression span should slice to the expression text"
    );
}

/// A clause missing the `key` keyword reports which word was expected.
#[test]
fn missing_key_keyword_is_error() {
    let relation = Relation {
        syntax: relation_node_from_source("input relation R(x: u32) primary (x) x.id"),
    };
    let errors = relation
        .primary_key()
        .expect_err("clause should be malformed");

    assert!(
        errors
            .iter()
            .any(|message| message.contains("expected `key`")),
        "unexpected errors: {errors:?}"
    );
}
