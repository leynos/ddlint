//! Transformer declaration parsing tests.
//!
//! Validates extern transformer syntax and edge cases.

use fixture_lints::allow_fixture_expansion_lints;
use rstest::{fixture, rstest};

use super::helpers::parse_transformer;
use crate::test_util::{
    CAPITALIZED_TRANSFORMER_NAME_ERROR,
    ErrorPattern,
    MISSING_OUTPUT_SIGNATURE_ERROR,
    assert_custom_parse_error_contains,
    assert_no_custom_parse_error_contains,
    assert_no_parse_errors,
    assert_parse_error,
};

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_single_io() -> &'static str {
    "extern transformer normalize(value: UnnormalizedData): NormalizedData"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_multi_io() -> &'static str {
    "extern transformer correlate(users: User, sessions: UserSession): UserActivity, SessionAlerts"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_invalid() -> &'static str {
    "extern transformer incomplete_transformer(input: SomeData)"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_invalid_inputs() -> &'static str { "extern transformer malformed(input: SomeData" }

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_invalid_inputs_multiline() -> &'static str {
    "extern transformer broken(\n    transformer: Type"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_no_inputs() -> &'static str { "extern transformer no_inputs(): OutputType" }

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_no_outputs() -> &'static str { "extern transformer no_outputs(input: InputType):" }

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_multiline_no_outputs() -> &'static str {
    "extern transformer multiline(\n    transformer: InputType\n):"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_extra_ws() -> &'static str {
    " extern   transformer   spaced  (  foo  :  Bar  ,  baz : Qux )  :  Out1 , Out2 "
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_dup_inputs() -> &'static str {
    "extern transformer dup_inputs(foo: Bar, foo: Baz): Out"
}

fn transformer_contextual_names() -> &'static str {
    "extern transformer contextual(on: string, value: Type): out"
}

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_non_extern() -> &'static str { "transformer local(input: InputType): OutputType" }

#[allow_fixture_expansion_lints]
#[fixture]
fn transformer_non_extern_malformed() -> &'static str { "transformer local(input: InputType)" }

#[rstest]
#[case(transformer_single_io(), "normalize", vec![("value", "UnnormalizedData")], vec!["NormalizedData".into()])]
#[case(
    transformer_multi_io(),
    "correlate",
    vec![("users", "User"), ("sessions", "UserSession")],
    vec!["UserActivity".into(), "SessionAlerts".into()],
)]
fn parses_transformers(
    #[case] src: &str,
    #[case] name: &str,
    #[case] inputs: Vec<(&str, &str)>,
    #[case] outputs: Vec<String>,
) {
    let t = parse_transformer(src).expect("expected a single transformer");
    assert_eq!(t.name().as_deref(), Some(name));
    let in_expected: Vec<(String, String)> = inputs
        .into_iter()
        .map(|(n, ty)| (n.into(), ty.into()))
        .collect();
    assert_eq!(t.inputs(), in_expected);
    assert_eq!(t.outputs(), outputs);
}

#[rstest]
fn transformer_malformed_inputs_error(transformer_invalid_inputs: &str) {
    let parsed = crate::parse(transformer_invalid_inputs);
    let errors = parsed.errors();
    assert_parse_error(errors, ErrorPattern::from("Unexpected"), 0, 44);
    assert!(parsed.root().transformers().is_empty());
}

#[rstest]
fn transformer_malformed_inputs_multiline_error(transformer_invalid_inputs_multiline: &str) {
    let parsed = crate::parse(transformer_invalid_inputs_multiline);
    let errors = parsed.errors();
    // Should get an "Unexpected" error for the unterminated parameter list
    assert!(
        !errors.is_empty(),
        "expected parse errors for unterminated multiline parameter list"
    );
    // Should NOT produce a transformer node
    assert!(parsed.root().transformers().is_empty());
    // Verify we don't get a spurious "must be extern" error
    assert_no_custom_parse_error_contains(errors, "must be extern");
}

#[rstest]
#[case::missing_colon(transformer_invalid(), MISSING_OUTPUT_SIGNATURE_ERROR)]
#[case::no_outputs(transformer_no_outputs(), MISSING_OUTPUT_SIGNATURE_ERROR)]
#[case::multiline(transformer_multiline_no_outputs(), MISSING_OUTPUT_SIGNATURE_ERROR)]
fn transformer_missing_output_signature_errors(#[case] src: &str, #[case] expected_message: &str) {
    let parsed = crate::parse(src);
    crate::test_util::assert_custom_parse_error_contains(parsed.errors(), expected_message);
    assert!(parsed.root().transformers().is_empty());
}

#[rstest]
fn transformer_no_inputs_parsed(transformer_no_inputs: &str) {
    let t = parse_transformer(transformer_no_inputs).expect("expected a single transformer");
    assert_eq!(t.inputs(), Vec::<(String, String)>::new());
    assert_eq!(t.outputs(), vec![String::from("OutputType")]);
}

#[rstest]
fn transformer_extra_whitespace_parsed(transformer_extra_ws: &str) {
    let t = parse_transformer(transformer_extra_ws).expect("expected a single transformer");
    assert_eq!(t.name().as_deref(), Some("spaced"));
    assert_eq!(
        t.inputs(),
        vec![("foo".into(), "Bar".into()), ("baz".into(), "Qux".into())]
    );
    assert_eq!(t.outputs(), vec!["Out1".to_owned(), "Out2".to_owned()]);
}

#[rstest]
fn transformer_duplicate_input_names(transformer_dup_inputs: &str) {
    let parsed = crate::parse(transformer_dup_inputs);
    assert_no_parse_errors(parsed.errors());
    let transformers = parsed.root().transformers();
    let t = transformers.first().expect("transformer missing");
    let inputs = t.inputs();
    let foo_count = inputs.iter().filter(|(n, _)| n == "foo").count();
    assert_eq!(foo_count, 2);
}

#[rstest]
#[case("transformer")]
#[case("extern")]
#[case("var")]
#[case("async")]
#[case("string")]
#[case("input")]
fn transformer_rejects_reserved_argument_names(#[case] name: &str) {
    let source = format!(
        "extern transformer normalise(value: Box<Pair<A, B>>, {name}: Value): Result\nrelation \
         Next(x: u32)"
    );
    let start = source
        .find(&format!("{name}:"))
        .expect("test has a named argument");
    let parsed = crate::parse(source.as_str());
    assert_parse_error(
        parsed.errors(),
        ErrorPattern::from("reserved transformer argument name"),
        start,
        start + name.len(),
    );
    assert!(
        parsed.root().transformers().is_empty(),
        "invalid transformer must not be exposed"
    );
    assert_eq!(
        parsed.root().relations().len(),
        1,
        "the following relation must survive"
    );
}

#[test]
fn transformer_accepts_contextual_argument_names() {
    let transformer = parse_transformer(transformer_contextual_names())
        .expect("the transformer should accept contextual names");
    assert_eq!(
        transformer
            .inputs()
            .iter()
            .map(|(name, _)| name.as_str())
            .collect::<Vec<_>>(),
        ["on", "value"],
        "contextual keywords should retain their identifier spelling"
    );
}

#[rstest]
fn transformer_requires_extern(transformer_non_extern: &str) {
    let parsed = crate::parse(transformer_non_extern);
    assert_parse_error(
        parsed.errors(),
        ErrorPattern::from("transformer declarations must be extern"),
        0,
        transformer_non_extern.len(),
    );
    assert!(parsed.root().transformers().is_empty());
}

#[rstest]
#[case::simple_capitalized("extern transformer Foo(input: InputType): OutputType")]
#[case::capitalized_missing_colon("extern transformer Foo(input: InputType) OutputType")]
#[case::capitalized_empty_output("extern transformer Foo(input: InputType):")]
fn transformer_capitalized_name_rejected(#[case] src: &str) {
    let parsed = crate::parse(src);
    assert_custom_parse_error_contains(parsed.errors(), CAPITALIZED_TRANSFORMER_NAME_ERROR);
    assert!(parsed.root().transformers().is_empty());
}

#[rstest]
#[case::capitalized_missing_colon("extern transformer Foo(input: InputType) OutputType")]
#[case::capitalized_empty_output("extern transformer Foo(input: InputType):")]
fn transformer_capitalized_name_with_missing_output(#[case] src: &str) {
    let parsed = crate::parse(src);
    assert_custom_parse_error_contains(parsed.errors(), CAPITALIZED_TRANSFORMER_NAME_ERROR);
    assert_custom_parse_error_contains(parsed.errors(), MISSING_OUTPUT_SIGNATURE_ERROR);
    assert!(parsed.root().transformers().is_empty());
}

#[rstest]
fn transformer_requires_extern_for_malformed(transformer_non_extern_malformed: &str) {
    let parsed = crate::parse(transformer_non_extern_malformed);
    let errors = parsed.errors();
    let keyword_len = "transformer".len();
    let expected = ErrorPattern::from("transformer declarations must be extern");
    let expected_pattern = match &expected {
        ErrorPattern::Custom(msg) => crate::test_util::normalise_tokens(msg),
    };
    let matching_error = errors.iter().find(|error| {
        let rendered = format!("{error:?}");
        let rendered_normalised = crate::test_util::normalise_tokens(&rendered);
        rendered_normalised.contains(&expected_pattern)
    });
    let Some(error) = matching_error else {
        panic!("expected non-extern transformer error");
    };
    assert_eq!(error.span(), 0..keyword_len);
    assert!(parsed.root().transformers().is_empty());
}
