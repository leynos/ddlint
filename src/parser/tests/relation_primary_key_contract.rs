//! Contract table for primary-key clauses and their recovery, asserting the
//! whole error slice, relation list, and rule count.

use chumsky::error::SimpleReason;
use googletest::prelude::*;
use pretty_assertions::assert_eq;
use rstest::rstest;

use crate::parse;

/// One expected diagnostic: code, byte start, byte end.
type ExpectedError = (&'static str, usize, usize);

/// A clause is accepted only with one lowercase binder and an expression; a
/// rejected clause reports one `D-REL-007` and leaves the next line intact.
#[rustfmt::skip]
#[rstest]
#[case::accepted_field("input relation R(x: u32) primary key (x) x.id\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_underscore("input relation R(_x: u32) primary key (_x) _x.id\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_mixed_case("input relation R(rowId: u32) primary key (rowId) rowId.k\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_next_line_expression("input relation R(x: u32) primary key (x)\n  (x.id)\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_key_on_own_line("input relation R(x: u32)\n  primary key (x) x.id\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_comment_in_group("input relation R(x: u32) primary key ( /* c */ x ) x.id\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::accepted_keyword_name("input relation R(key: u32) primary key (key) key.id\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::capitalised_binder("input relation R(x: u32) primary key (Foo) Foo.x\noutput relation S(x: u32)", &[("D-REL-007", 38, 41)], &["S"], 0)]
#[case::second_binder("input relation R(a: u32) primary key (a, b) a\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::trailing_comma("input relation R(x: u32) primary key (x,) x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::space_separated("input relation R(x: u32) primary key (x y) x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::empty_group("input relation R(x: u32) primary key () x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::underscore_binder("input relation R(x: u32) primary key (_) x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::keyword_binder("input relation R(x: u32) primary key (type) x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::self_type_binder("input relation R(x: u32) primary key (Self) x\noutput relation S(x: u32)", &[("D-REL-007", 37, 38)], &["S"], 0)]
#[case::capitalised_on_next_line("input relation R(x: u32)\n  primary key (Foo) Foo.x\noutput relation S(x: u32)", &[("D-REL-007", 40, 43)], &["S"], 0)]
#[case::group_fault_on_next_line("input relation R(x: u32)\n  primary key (x,) x\noutput relation S(x: u32)", &[("D-REL-007", 39, 40)], &["S"], 0)]
#[case::missing_expression_at_end("input relation R(x: u32)\n  primary key (x)", &[("D-REL-007", 41, 42)], &[], 0)]
#[case::missing_expression_before_semicolon("input relation R(x: u32) primary key (x);\noutput relation S(x: u32)", &[("D-REL-007", 39, 40)], &["S"], 0)]
#[case::missing_expression_before_declaration("input relation R(x: u32) primary key (x)\ninput relation S(x: u32)", &[("D-REL-007", 39, 40)], &["S"], 0)]
#[case::missing_expression_before_rule("input relation R(x: u32) primary key (x)\nR2(y) :- S(y).", &[("D-REL-007", 39, 40)], &[], 1)]
#[case::missing_expression_before_ref_rule("input relation R(x: u32) primary key (x)\n&R2(y) :- S(y).", &[("D-REL-007", 39, 40)], &[], 1)]
#[case::missing_expression_before_in_rule("input relation R(x: u32) primary key (x)\ny in R2(y) :- S(y).", &[("D-REL-007", 39, 40), ("Unexpected", 43, 45)], &[], 0)]
#[case::group_fault_without_expression("input relation R(x: u32)\n  primary key (x,)", &[("D-REL-007", 39, 40)], &[], 0)]
#[case::unmatched_delimiter_before_relation("input relation R(x: u32) primary key (Foo) (\noutput relation S(x: u32)", &[("D-REL-007", 38, 41)], &["S"], 0)]
#[case::dotted_group_before_rule("input relation R(x: u32) primary key (x.y) x\nS2(y) :- T(y).", &[("D-REL-007", 37, 38)], &[], 1)]
#[case::unclosed_expression_keeps_later_import("input relation Bad(x: u32) primary key (x) (\nimport foo", &[("D-REL-007", 55, 55)], &[], 0)]
#[case::unclosed_group_keeps_later_import("input relation Bad(x: u32) primary key (x\nimport foo", &[("unclosed", 52, 52)], &[], 0)]
#[case::missing_group_keeps_later_relation("input relation Bad(x: u32) primary key\noutput relation Good(y: u32)", &[("D-REL-007", 39, 45)], &["Good"], 0)]
#[case::unclosed_expression_does_not_leak_rule("input relation Bad(x: u32) primary key (x) (\n  foo(y) :- bar(y).", &[("D-REL-007", 64, 64)], &[], 0)]
#[case::compatibility_keyword_expression("input relation R(x: u32) primary key (x) FlatMap\noutput relation S(x: u32)", &[], &["R", "S"], 0)]
#[case::malformed_output_clause("output R(id: u32) primary key (Foo) Foo.x\noutput S(id: u32)", &[("D-REL-007", 31, 34)], &["S"], 0)]
#[case::malformed_bracket_clause("input R[u32] primary key (Foo) Foo.x\noutput S(id: u32)", &[("D-REL-007", 26, 29)], &["S"], 0)]
#[case::well_formed_output_clause("output R(id: u32) primary key (id) id\noutput S(id: u32)", &[("D-REL-006", 17, 37)], &["R", "S"], 0)]
#[case::well_formed_bracket_clause("input R[u32] primary key (id) id\noutput S(id: u32)", &[("D-REL-004", 12, 32)], &["R", "S"], 0)]
fn primary_key_contract(
    #[case] source: &str,
    #[case] errors: &[ExpectedError],
    #[case] relations: &[&str],
    #[case] rules: usize,
) {
    let parsed = parse(source);
    assert_that!(parsed.errors().len(), eq(errors.len()));
    for (index, &(code, start, end)) in errors.iter().enumerate() {
        let error = parsed.errors().get(index).expect("error index");
        let message = match error.reason() {
            SimpleReason::Custom(message) => message.clone(),
            reason => format!("{reason:?}"),
        };
        assert_that!(message, contains_substring(code));
        assert_eq!(error.span(), start..end, "unexpected span for {source:?}");
    }

    let names: Vec<String> = parsed
        .root()
        .relations()
        .into_iter()
        .filter_map(|relation| relation.name())
        .collect();
    let wanted: Vec<String> = relations.iter().map(|name| (*name).to_owned()).collect();
    assert_eq!(names, wanted, "unexpected relation list for {source:?}");
    assert_eq!(
        parsed.root().rules().len(),
        rules,
        "unexpected rule count for {source:?}"
    );
}

/// A multi-line string is an expression token, not a statement boundary: the
/// scanner consumes it and the accessor exposes the same text.
#[test]
fn multiline_string_expression_agrees_between_scanner_and_accessor() {
    let source = "input relation R(x: u32) primary key (x) [|first\nsecond|]";
    let parsed = parse(source);
    assert!(
        parsed.errors().is_empty(),
        "unexpected errors: {:?}",
        parsed.errors()
    );
    let key = parsed
        .root()
        .relations()
        .into_iter()
        .next()
        .expect("relation R should be exposed")
        .primary_key()
        .expect("primary key should be readable")
        .expect("primary key should exist");
    assert_eq!(
        key.expression().text(),
        "[|first\nsecond|]",
        "the accessor should expose the whole string expression"
    );
    assert_eq!(
        key.span().end,
        source.len(),
        "the clause span should reach the end of the string"
    );
}

/// The four Purpose declarations render their code, span, and text.
#[test]
fn renders_contract_rows_as_code_span_and_text() {
    let corpus = [
        "input relation A(x: u32) primary key (x) x.id",
        "input relation B(x: u32) primary key (Foo) Foo.x",
        "input relation C(a: u32) primary key (a, b) a",
        "input relation D(x: u32) primary key (x)",
    ];
    let rows: Vec<String> = corpus.iter().map(|source| render_row(source)).collect();
    insta::assert_snapshot!(rows.join("\n"), @r###"
    accepted | <none> | <none>
    D-REL-007 | 38..41 | Foo
    D-REL-007 | 37..38 | (
    D-REL-007 | 39..40 | )
    "###);
}

/// Render one source as `code | span | text`, or an accepted row.
fn render_row(source: &str) -> String {
    let parsed = parse(source);
    let Some(error) = parsed.errors().first() else {
        return "accepted | <none> | <none>".to_owned();
    };
    let message = match error.reason() {
        SimpleReason::Custom(message) => message.clone(),
        reason => format!("{reason:?}"),
    };
    let code = message.split(':').next().unwrap_or("<none>");
    let span = error.span();
    let text = source.get(span.clone()).unwrap_or("<none>");
    format!("{code} | {span:?} | {text}")
}
