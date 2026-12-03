//! Behavioural tests for `apply` statements.

use ddlint::{
    parse,
    test_util::{MISSING_OUTPUT_SIGNATURE_ERROR, assert_custom_parse_error_contains},
};
use rstest::rstest;

#[test]
fn parses_apply_items_in_program() {
    let src = concat!(
        "extern transformer normalise(input: User): Normalised\n",
        "apply normalise(User) -> (Normalised)\n",
    );
    let parsed = parse(src);
    assert!(
        parsed.errors().is_empty(),
        "unexpected parse errors: {:?}",
        parsed.errors()
    );
    let applies = parsed.root().applies();
    assert_eq!(
        applies.len(),
        1,
        "the root should expose exactly one apply statement"
    );
    let Some(apply) = applies.first() else {
        panic!("apply missing");
    };
    assert_eq!(apply.transformer_name().as_deref(), Some("normalise"));
    assert_eq!(apply.inputs(), vec!["User".to_owned()]);
    assert_eq!(apply.outputs(), vec!["Normalised".to_owned()]);
}

#[test]
#[expect(deprecated, reason = "exercise the API spellings retained for callers")]
fn legacy_apply_accessors_match_canonical_accessors() {
    let parsed = parse("apply normalise(User) -> (Normalised)");
    let root = parsed.root();
    assert_eq!(
        root.applys().len(),
        1,
        "the legacy root accessor should expose the parsed statement"
    );
    assert_eq!(
        root.applys().len(),
        root.applies().len(),
        "both root accessors should expose the same number of statements"
    );

    let legacy = ddlint::parser::ParsedSpans::builder()
        .applys(vec![1..2, 4..5])
        .build()
        .expect("the legacy setter should accept ordered spans");
    let canonical = ddlint::parser::ParsedSpans::builder()
        .applies(vec![1..2, 4..5])
        .build()
        .expect("the canonical setter should accept ordered spans");
    assert_eq!(
        legacy.applys(),
        canonical.applies(),
        "both builder spellings should preserve the same span list"
    );
}

#[rstest]
#[case("extern transformer normalise(input: User):")]
#[case("extern transformer normalise(input: User)")]
fn transformer_missing_output_signature_cases(#[case] src: &str) {
    let parsed = parse(src);

    assert_custom_parse_error_contains(parsed.errors(), MISSING_OUTPUT_SIGNATURE_ERROR);
    assert!(parsed.root().transformers().is_empty());
}
