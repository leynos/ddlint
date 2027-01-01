//! Differential tests for relation statement boundaries.
//!
//! A `;` terminates a relation declaration, so a declaration that follows it
//! must be scanned whether it starts on the same line or the next. A rejected
//! key clause must likewise hide its own tokens without hiding what follows.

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

/// A keyed declaration owns the same trailing trivia as its keyless twin.
///
/// `INV-TERM`: the relation span shrinks by exactly the clause length and the
/// CST after it is identical, so stopping at the binder list is detected.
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

/// A rejected clause hides its own tokens without hiding what follows.
///
/// The skipped text must expose no keyword to another scanner, and an unmatched
/// `(` in it must not hide a later top-level `for` from the statement prescan.
#[rstest]
#[case::import_keyword("input relation R(x: u32) primary key (Foo) import phantom\noutput relation S(x: u32)", &["S"], 0)]
#[case::top_level_for("input relation R(x: u32) primary key (Foo) (\nfor (A(a)) B(a)\n", &[], 1)]
fn rejected_clause_hides_its_tokens_only(
    #[case] src: &str,
    #[case] relations: &[&str],
    #[case] rules: usize,
) {
    let parsed = parse(src);
    assert_eq!(relation_names(src), relations, "relations for {src:?}");
    assert_eq!(
        parsed.root().imports().len(),
        0,
        "leaked import for {src:?}"
    );
    assert_eq!(parsed.semantic_rules().len(), rules, "lowering for {src:?}");
}
