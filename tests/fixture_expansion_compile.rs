//! Compile checks for the fixture expansion lint suppression.
//!
//! The first pass case uses `#[allow_fixture_expansion_lints]` on a single-line,
//! single-expression fixture. The second does the same for a body that is a
//! function call rather than a literal, and the third proves that the attribute
//! is transparent for an item that is not a function. The compile-fail case
//! proves that an unparsable non-function item keeps its own `unused_braces`
//! diagnostic.

#[test]
fn fixture_expansion_lint_scope_is_enforced() {
    let cases = trybuild::TestCases::new();
    cases.pass("tests/ui/fixture_expansion_pass.rs");
    cases.pass("tests/ui/fixture_expansion_call_pass.rs");
    cases.pass("tests/ui/fixture_expansion_non_function_pass.rs");
    cases.compile_fail("tests/ui/fixture_expansion_non_function_fail.rs");
}
