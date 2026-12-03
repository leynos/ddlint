//! Tests for span validation in CST building helpers.

use rstest::rstest;

use super::*;

#[test]
fn validate_spans_sorted_err_on_overlap() {
    let spans = vec![0..5, 4..8];
    assert!(validate_spans_sorted(&spans).is_err());
}

#[test]
fn validate_spans_sorted_err_on_unsorted() {
    let spans = vec![5..10, 0..2];
    assert!(validate_spans_sorted(&spans).is_err());
}

#[test]
fn validate_spans_sorted_ok_on_empty() {
    let spans: Vec<Span> = Vec::new();
    assert!(validate_spans_sorted(&spans).is_ok());
}

#[test]
#[expect(
    clippy::single_range_in_vec_init,
    reason = "clarity preferred over iterator for a single span literal"
)]
fn validate_spans_sorted_ok_on_single() {
    let spans: Vec<Span> = vec![0..3];
    assert!(validate_spans_sorted(&spans).is_ok());
}

#[test]
fn validate_spans_sorted_ok_on_sorted() {
    let spans = vec![0..2, 3..5, 5..8];
    assert!(validate_spans_sorted(&spans).is_ok());
}

#[test]
fn validate_span_lists_sorted_reports_list_name() {
    let imports = vec![2..4, 1..2];
    let err = validate_span_lists_sorted(&[("imports", &imports)])
        .expect_err("expected validation error");
    let issue = err.issues().first().expect("expected at least one issue");
    assert_eq!(issue.list(), "imports");
}

#[test]
fn builder_succeeds_on_sorted_spans() {
    let spans = vec![0..2, 2..4];
    let parsed = ParsedSpans::builder()
        .imports(spans.clone())
        .build()
        .expect("expected valid spans");
    assert_eq!(parsed.imports(), spans.as_slice());
}

fn expect_build_err(spans: Vec<Span>) -> SpanListValidationError {
    ParsedSpans::builder()
        .imports(spans)
        .build()
        .expect_err("expected validation error")
}

#[rstest]
#[case::unsorted(vec![1..2, 0..1])]
#[case::overlap(vec![0..3, 2..4])]
fn builder_errs_on_invalid_spans(#[case] spans: Vec<Span>) {
    let err = expect_build_err(spans);
    assert!(err.to_string().contains("imports not sorted"));
}

#[test]
fn builder_reports_all_errors() {
    let imports = vec![1..2, 0..1];
    let typedefs = vec![4..5, 3..4];
    let err = ParsedSpans::builder()
        .imports(imports)
        .typedefs(typedefs)
        .build()
        .expect_err("expected validation error");
    let text = err.to_string();
    assert!(text.contains("imports not sorted"));
    assert!(text.contains("typedefs not sorted"));
}

/// Public builder setter and getter for one span category.
struct Category {
    name: &'static str,
    set: fn(ParsedSpansBuilder, Vec<Span>) -> ParsedSpansBuilder,
    get: fn(&ParsedSpans) -> &[Span],
}

const fn category(
    name: &'static str,
    set: fn(ParsedSpansBuilder, Vec<Span>) -> ParsedSpansBuilder,
    get: fn(&ParsedSpans) -> &[Span],
) -> Category {
    Category { name, set, get }
}

#[rstest]
#[case(category("imports", ParsedSpansBuilder::imports, ParsedSpans::imports))]
#[case(category("typedefs", ParsedSpansBuilder::typedefs, ParsedSpans::typedefs))]
#[case(category("relations", ParsedSpansBuilder::relations, ParsedSpans::relations))]
#[case(category("indexes", ParsedSpansBuilder::indexes, ParsedSpans::indexes))]
#[case(category("functions", ParsedSpansBuilder::functions, ParsedSpans::functions))]
#[case(category(
    "transformers",
    ParsedSpansBuilder::transformers,
    ParsedSpans::transformers
))]
#[case(category("applys", ParsedSpansBuilder::applys, ParsedSpans::applys))]
#[case(category("rules", ParsedSpansBuilder::rules, ParsedSpans::rules))]
#[case(category(
    "expressions",
    ParsedSpansBuilder::expressions,
    ParsedSpans::expressions
))]
#[case(category("attributes", ParsedSpansBuilder::attributes, ParsedSpans::attributes))]
fn each_category_round_trips_and_validates(#[case] category: Category) {
    let Category { name, set, get } = category;
    let valid = set(ParsedSpans::builder(), vec![2..4, 4..8])
        .build()
        .expect("adjacent spans should validate");
    assert_eq!(get(&valid), [2..4, 4..8], "{name} should retain both spans");

    let invalid = set(ParsedSpans::builder(), vec![2..5, 4..8])
        .build()
        .expect_err("overlapping spans should fail validation");
    assert_eq!(
        invalid.issues(),
        [SpanListIssue::new(name, 2..5, 4..8)],
        "{name} should label its own invalid spans",
    );
}
