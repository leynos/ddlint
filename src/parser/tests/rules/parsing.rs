//! Round-trip tests for rule parsing.

use fixture_lints::allow_fixture_expansion_lints;
use rstest::{fixture, rstest};

use super::super::helpers::{parse_err, parse_ok, pretty_print};
use crate::parser::ast::AstNode;

#[allow_fixture_expansion_lints]
#[fixture]
fn simple_rule() -> &'static str { "ActiveUser(user_id) :- User(user_id, _, true)." }

#[allow_fixture_expansion_lints]
#[fixture]
fn multi_literal_rule() -> &'static str {
    concat!(
        "UserLogin(username, session_id) :- User(user_id, username, _), UserSession(user_id, ",
        "session_id, _)."
    )
}

#[allow_fixture_expansion_lints]
#[fixture]
fn fact_rule() -> &'static str { "SystemAlert(\"System is now online.\")." }

#[allow_fixture_expansion_lints]
#[fixture]
fn for_loop_rule() -> &'static str {
    "ItemsProcessed(count) :- for (entry in Items(entry)) { Process(entry) }."
}

#[allow_fixture_expansion_lints]
#[fixture]
fn for_loop_with_if_iterable() -> &'static str {
    concat!(
        "ItemsProcessed(count) :- for (entry in if (cond(entry)) { Items(entry) } else ",
        "{ Others(entry) }) { Process(entry) }."
    )
}

#[allow_fixture_expansion_lints]
#[fixture]
fn for_loop_with_guard_rule() -> &'static str {
    "FilteredItems(entry) :- for (entry in Items(entry)) { Process(entry) }."
}

#[allow_fixture_expansion_lints]
#[fixture]
fn nested_for_loop_rule() -> &'static str {
    "PairProcessed(a, b) :- for (a in A(a)) { for (b in B(b)) { ProcessPair(a, b) } }."
}

#[allow_fixture_expansion_lints]
#[fixture]
fn multi_head_rule_with_adornments() -> &'static str { "&A(x), B'(y)@loc(y) -<1> :- C(x, y)." }

#[allow_fixture_expansion_lints]
#[fixture]
fn rule_head_delay_out_of_range() -> &'static str { "A()@loc() -<4294967296> :- B()." }

#[rstest]
#[case::simple_rule(simple_rule(), false)]
#[case::multi_literal_rule(multi_literal_rule(), false)]
#[case::fact_rule(fact_rule(), false)]
#[case::for_loop_rule(for_loop_rule(), false)]
#[case::for_loop_if_iterable(for_loop_with_if_iterable(), false)]
#[case::for_loop_with_guard(for_loop_with_guard_rule(), false)]
#[case::nested_for_loop(nested_for_loop_rule(), false)]
#[case::multi_head_with_adornments(multi_head_rule_with_adornments(), false)]
#[case::delay_out_of_range(rule_head_delay_out_of_range(), true)]
fn rule_parsing_tests(#[case] rule_input: &str, #[case] should_have_errors: bool) {
    let parsed = if should_have_errors {
        parse_err(rule_input)
    } else {
        parse_ok(rule_input)
    };
    let rules = parsed.root().rules();
    assert_eq!(rules.len(), 1);
    let rule = rules.first().expect("rule missing");
    assert_eq!(
        pretty_print(rule.syntax()),
        rule_input,
        "round trip mismatch"
    );
}
