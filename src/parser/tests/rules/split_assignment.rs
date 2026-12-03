//! Tests for assignment splitting in rule bodies.

use crate::parser::assignment::split_assignment;

#[test]
fn split_assignment_ignores_equals_in_parens() {
    let src = "foo = bar(baz = 1)";
    let parts =
        split_assignment(src).expect("expected split_assignment to find a top-level assignment");

    assert_eq!(parts.pattern, "foo");
    assert_eq!(parts.value, "bar(baz = 1)");
}

#[test]
fn split_assignment_ignores_equals_in_brackets_and_braces() {
    let src_brackets = r#"foo = map["a=b"]"#;
    let parts = split_assignment(src_brackets)
        .expect("expected split_assignment to split at the top-level =");
    assert_eq!(parts.pattern, "foo");
    assert_eq!(parts.value, r#"map["a=b"]"#);

    let src_braces = "foo = { key = value }";
    let brace_parts = split_assignment(src_braces)
        .expect("expected split_assignment to split at the top-level =");
    assert_eq!(brace_parts.pattern, "foo");
    assert_eq!(brace_parts.value, "{ key = value }");
}

#[test]
fn split_assignment_trims_pattern_and_value_whitespace() {
    let src = "   foo   =   bar(baz)   ";
    let parts =
        split_assignment(src).expect("expected split_assignment to split at the top-level =");

    assert_eq!(parts.pattern, "foo");
    assert_eq!(parts.value, "bar(baz)");

    let src_mixed = "foo=   bar   ";
    let mixed_parts =
        split_assignment(src_mixed).expect("expected split_assignment to split at the top-level =");
    assert_eq!(mixed_parts.pattern, "foo");
    assert_eq!(mixed_parts.value, "bar");
}
