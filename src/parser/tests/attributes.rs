//! Tests for attribute parsing and placement validation.
//!
//! These tests exercise the full `parse()` pipeline to verify that
//! attributes are recognized, wrapped in `N_ATTRIBUTE` CST nodes, and
//! that misplaced attributes emit diagnostics.

use rstest::rstest;

use crate::{
    parse,
    test_util::{assert_custom_parse_error_contains, assert_no_parse_errors},
};

#[rstest]
#[case("#[cold]\ntype T = u32")]
#[case("#[inline]\nfunction f() {}")]
#[case("#[hot]\ninput relation R(x: u32)")]
#[case("#[cold]\noutput relation R(x: u32)")]
#[case("#[cold]\nrelation R(x: u32)")]
#[case("#[hot]\nstream R(x: u32)")]
#[case("#[hot]\nmultiset R(x: u32)")]
#[case("#[cold]\nextern function f()")]
#[case("#[cold]\nextern type Handle")]
fn attribute_on_permitted_item_no_error(#[case] src: &str) {
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());
}

#[rstest]
#[case("#[cold]\nindex I(x: u32) on R[x]")]
#[case("#[cold]\napply T(R) -> (S)")]
#[case("#[cold]\nimport foo")]
#[case("#[cold]\nextern transformer t(x: A): B")]
#[case("#[cold]\nextern typedef T = u32")]
fn attribute_on_forbidden_item_emits_error(#[case] src: &str) {
    let parsed = parse(src);
    // These item kinds do not accept leading attributes.
    assert_custom_parse_error_contains(parsed.errors(), "attribute not permitted on this item");
}

#[test]
fn stacked_attributes_on_type_no_error() {
    let src = "#[a]\n#[b]\ntype T = u32";
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());
}

#[test]
fn attribute_on_rule_emits_error() {
    let src = "#[cold]\nR(x) :- S(x).";
    let parsed = parse(src);
    // Rules do not accept leading attributes.
    assert_custom_parse_error_contains(parsed.errors(), "attribute not permitted on this item");
}
