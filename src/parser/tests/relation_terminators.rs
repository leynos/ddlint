//! Differential tests for relation statement boundaries.
//!
//! A `;` terminates a relation declaration, so a declaration that follows it
//! must be scanned whether it starts on the same line or the next. Binder
//! lists must also be comma-separated identifiers; any other content is a
//! malformed primary key (D-REL-007).

use chumsky::error::SimpleReason;
use rstest::rstest;

use super::helpers::{first_relation_end, structure_after};
use crate::{parse, test_util::assert_no_parse_errors};

/// Return the names of the relations scanned from `src`.
fn relation_names(src: &str) -> Vec<String> {
    parse(src)
        .root()
        .relations()
        .into_iter()
        .filter_map(|relation| relation.name())
        .collect()
}

/// Return the custom diagnostic messages reported for `src`.
fn custom_error_messages(src: &str) -> Vec<String> {
    parse(src)
        .errors()
        .iter()
        .filter_map(|error| match error.reason() {
            SimpleReason::Custom(message) => Some(message.clone()),
            _ => None,
        })
        .collect()
}

/// Pins that a trailing `;` ends the declaration whether the key is a binder
/// list or a spec expression, and that both forms scan like their keyless twin.
/// A `;` after a key clause terminates the relation like a keyless `;`.
#[rstest]
#[case(
    "input relation R(x: u32) primary key (x) x.id;",
    "input relation R(x: u32);"
)]
#[case(
    "input relation R(x: R) primary key (x) x.id;",
    "input relation R(x: R);"
)]
fn keyed_semicolon_matches_keyless(#[case] keyed: &str, #[case] keyless: &str) {
    let keyed_parsed = parse(keyed);
    let keyless_parsed = parse(keyless);
    assert_no_parse_errors(keyed_parsed.errors());
    assert_no_parse_errors(keyless_parsed.errors());
    assert_eq!(relation_names(keyed), relation_names(keyless));
    assert_eq!(relation_names(keyed), vec!["R".to_owned()]);
}

/// Guards against the scanner swallowing a same-line successor: the keyed
/// source must yield both `R` and `S`, just as its keyless twin does.
#[test]
fn statement_terminator_does_not_hide_next_declaration() {
    let keyed = "input relation R(x: u32) primary key (x) x.id; output relation S(x: u32)";
    let keyless = "input relation R(x: u32); output relation S(x: u32)";

    let keyed_parsed = parse(keyed);
    let keyless_parsed = parse(keyless);
    assert_no_parse_errors(keyed_parsed.errors());
    assert_no_parse_errors(keyless_parsed.errors());
    assert_eq!(relation_names(keyed), relation_names(keyless));
    assert_eq!(relation_names(keyed), vec!["R".to_owned(), "S".to_owned()]);
}

/// A `;` inside nested delimiters stays in the key expression, so only the
/// depth-zero `;` ends the declaration and the following relation is scanned.
///
/// This is the boundary test the scanner's `stack.is_empty()` guard needs: a
/// scanner that stopped at every `;` would truncate the expression at `x.a` and
/// still pass the flat-expression cases.
#[test]
fn nested_semicolon_stays_in_the_key_expression() {
    let src = "input relation R(x: R) primary key (x) (x.a; x.b);\noutput relation S(y: u32)";
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());

    let key = parsed
        .root()
        .relations()
        .into_iter()
        .next()
        .and_then(|relation| relation.primary_key().ok().flatten())
        .expect("primary key");
    let expression = key.expression();

    assert_eq!(
        expression.text(),
        "(x.a; x.b)",
        "a nested semicolon should stay in the key expression"
    );
    assert_eq!(
        relation_names(src),
        vec!["R".to_owned(), "S".to_owned()],
        "both relations should be scanned"
    );
}

/// A keyed declaration must own the same trailing trivia as its keyless twin.
///
/// `INV-TERM` adjusts spans for the removed clause: the relation span must
/// shrink by exactly the clause length, and the CST after the relation must be
/// identical. A keyed relation that stops at its binder list leaves inline
/// trivia outside the relation while the keyless twin absorbs it, which this
/// comparison detects.
#[rstest]
#[case(
    "input relation R(x: u32) primary key (x) x.id  ;",
    "input relation R(x: u32)  ;"
)]
#[case(
    "input relation R(x: u32) primary key (x) x.id /* note */ ;\noutput relation S(x: u32)",
    "input relation R(x: u32) /* note */ ;\noutput relation S(x: u32)"
)]
#[case(
    "input relation R(x: u32) primary key (x) x.id\n  ;\ninput relation T(y: u32)",
    "input relation R(x: u32)\n  ;\ninput relation T(y: u32)"
)]
fn keyed_relation_owns_the_same_trivia_as_its_keyless_twin(
    #[case] keyed: &str,
    #[case] keyless: &str,
) {
    let keyed_parsed = parse(keyed);
    let keyless_parsed = parse(keyless);
    assert_no_parse_errors(keyed_parsed.errors());
    assert_no_parse_errors(keyless_parsed.errors());
    assert_eq!(relation_names(keyed), relation_names(keyless));

    let removed =
        u32::try_from(keyed.len() - keyless.len()).expect("test sources fit the u32 offset range");
    let keyed_end = first_relation_end(&keyed_parsed).expect("keyed source has a relation");
    let keyless_end = first_relation_end(&keyless_parsed).expect("keyless source has a relation");
    assert_eq!(
        keyed_end,
        keyless_end + removed,
        "the keyed span should shrink by exactly the clause length"
    );
    assert_eq!(
        structure_after(&keyed_parsed, keyed_end),
        structure_after(&keyless_parsed, keyless_end),
        "the CST after the relation should match its keyless twin"
    );
}

/// A rejected clause yields exactly one error and leaks no tokens.
///
/// The second-line group and the dotted group are rejected before scanning
/// resumed at the end of the line containing the group's `)`. A leaked token
/// would be reinterpreted as a rule or declaration and add a second,
/// uncoded error. Recoverable relations with a dotted expression must likewise
/// keep the suffix out of rule scanning.
#[rstest]
#[case::second_line_group(
    "input relation R(x: u32)\n  primary key (x,)",
    "D-REL-007",
    &[],
    0
)]
#[case::dotted_group_with_expression(
    "input relation R(x: u32) primary key (x.y) x\nS2(y) :- T(y).",
    "D-REL-007",
    &[],
    1
)]
#[case::recoverable_bracket_relation(
    "input R[u32] primary key (id) id.x\noutput S(id: u32)",
    "D-REL-004",
    &["R", "S"],
    0
)]
#[case::recoverable_output_relation(
    "output R(id: u32) primary key (id) id.x\noutput S(id: u32)",
    "D-REL-006",
    &["R", "S"],
    0
)]
#[case::unmatched_delimiter_before_next_relation(
    "input relation R(x: u32) primary key (Foo) (\noutput relation S(x: u32)",
    "D-REL-007",
    &["S"],
    0
)]
fn rejected_clause_yields_one_error_and_leaks_no_tokens(
    #[case] src: &str,
    #[case] expected_code: &str,
    #[case] expected_relations: &[&str],
    #[case] expected_rules: usize,
) {
    let parsed = parse(src);
    assert_eq!(
        parsed.errors().len(),
        1,
        "expected exactly one error, got {:?}",
        parsed.errors()
    );
    let messages = custom_error_messages(src);
    assert!(
        messages.first().is_some_and(|m| m.contains(expected_code)),
        "expected {expected_code} in {messages:?}"
    );
    assert_eq!(
        relation_names(src),
        expected_relations,
        "unexpected relation leakage for {src:?}"
    );
    assert_eq!(
        parsed.root().rules().len(),
        expected_rules,
        "unexpected rule leakage for {src:?}"
    );
}

/// Rejected relation text must not expose keywords to other scanners.
#[test]
fn rejected_clause_hides_import_keywords_from_the_import_scanner() {
    let src =
        "input relation R(x: u32) primary key (Foo) import phantom\noutput relation S(x: u32)";
    let parsed = parse(src);
    assert_eq!(
        parsed.root().imports().len(),
        0,
        "a rejected clause must not expose an import"
    );
    assert_eq!(
        relation_names(src),
        ["S"],
        "the rejected clause must not hide the next relation"
    );
}

/// Checks that a binder group other than exactly one lowercase identifier, or
/// a missing expression, reports exactly one D-REL-007 diagnostic and exposes
/// no relation.
#[rstest]
#[case("input relation R(x: u32) primary key (x.y)")]
#[case("input relation R(x: u32) primary key (1)")]
#[case("input relation R(x: u32) primary key (,)")]
#[case("input relation R(x: u32) primary key (x,)")]
#[case("input relation R(x: u32) primary key (x y)")]
#[case("input relation R(x: u32) primary key (Foo) Foo.id")]
#[case("input relation R(x: u32) primary key (x)")]
fn malformed_key_clauses_are_rejected(#[case] src: &str) {
    let parsed = parse(src);
    let messages = custom_error_messages(src);
    let malformed = messages
        .iter()
        .filter(|message| message.contains("D-REL-007"))
        .count();

    assert_eq!(malformed, 1, "expected one D-REL-007, got {messages:?}");
    assert!(
        parsed.root().relations().is_empty(),
        "a malformed key must not yield a relation"
    );
}
