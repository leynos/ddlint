//! Tests for type expression parsing.
//!
//! Exercise type annotations and return types through declaration CST tokens.
//! Property cases check that nesting preserves type boundaries.

use fixture_lints::allow_fixture_expansion_lints;
use proptest::{prelude::*, test_runner::TestCaseError};
use rowan::SyntaxElement;
use rstest::{fixture, rstest};

use super::{
    super::{
        errors::{Delim, ParseError},
        outputs::skip_to_top_level_colon,
    },
    *,
};
use crate::{
    SyntaxKind,
    parser::{ast::AstNode, parse},
};

/// Collect the syntax elements beneath the item selected from `src`.
///
/// The fixture prefers the first function, then the first relation, and
/// otherwise falls back to the root's children. That order matches the item
/// kinds exercised by the type-expression cases, so each case can place its
/// annotation in whichever position it needs.
#[allow_fixture_expansion_lints]
#[fixture]
fn tokens_for(#[default("function t() {}")] src: &str) -> Vec<SyntaxElement<DdlogLanguage>> {
    let parsed = parse(src);
    let functions = parsed.root().functions();
    functions.first().map_or_else(
        || {
            let relations = parsed.root().relations();
            relations.first().map_or_else(
                || parsed.root().syntax().children_with_tokens().collect(),
                |rel| rel.syntax().children_with_tokens().collect(),
            )
        },
        |func| func.syntax().children_with_tokens().collect(),
    )
}

/// Return the trailing return type of the first function in `src`.
///
/// The fixture walks past the parameter list, tracking parenthesis depth so a
/// nested tuple in a parameter does not end the scan early, and then parses
/// the type after the colon. It returns `None` when the function declares no
/// trailing type, letting cases distinguish that from a parse failure. A source
/// without a function panics, because every case is expected to declare one.
#[allow_fixture_expansion_lints]
#[fixture]
fn return_type_for(#[default("function t() {}")] src: &str) -> Option<String> {
    let parsed = parse(src);
    let functions = parsed.root().functions();
    let Some(func) = functions.first() else {
        panic!("function missing");
    };
    let mut iter = func.syntax().children_with_tokens().peekable();
    let mut depth = 0usize;
    for e in &mut iter {
        match e.kind() {
            SyntaxKind::T_LPAREN => depth += 1,
            SyntaxKind::T_RPAREN => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    break;
                }
            }
            _ => {}
        }
    }
    parse_type_after_colon(&mut iter)
}

#[test]
fn type_expr_unclosed_delimiter_span() {
    let src = "function bad(x: Vec<u32) {}";
    let elements = tokens_for(src);
    let mut iter = elements.clone().into_iter().peekable();
    for e in iter.by_ref() {
        if e.kind() == SyntaxKind::T_LPAREN {
            break;
        }
    }
    skip_to_top_level_colon(&mut iter);
    let (_ty, errors) = parse_type_expr(&mut iter);
    assert_eq!(errors.len(), 1);
    let angle_span = elements
        .iter()
        .find_map(|e| match e {
            SyntaxElement::Token(t) if t.kind() == SyntaxKind::T_LT => Some(t.text_range()),
            _ => None,
        })
        .expect("angle token missing");
    let err = errors.first().expect("no error");
    match err {
        ParseError::UnclosedDelimiter {
            delimiter: '>',
            span,
        } => {
            assert_eq!(*span, angle_span);
        }
        other => panic!("unexpected error: {other:?}"),
    }
}

#[test]
fn mismatched_closing_delimiter_records_error() {
    let src = "function f(): u32> {}";
    let mut iter = tokens_for(src).into_iter().peekable();
    skip_to_top_level_colon(&mut iter);
    let (_ty, errors) = parse_type_expr(&mut iter);
    match errors.as_slice() {
        [ParseError::Delimiter(d)] => {
            assert_eq!(d.expected, Delim::Angle);
            assert_eq!(d.found, SyntaxKind::T_GT);
        }
        other => panic!("expected exactly one delimiter error, got: {other:?}"),
    }
}

#[test]
fn stray_closing_paren_terminates_without_error() {
    let src = "function f(x: u32) {}";
    let mut iter = tokens_for(src).into_iter().peekable();
    for e in iter.by_ref() {
        if e.kind() == SyntaxKind::T_COLON {
            break;
        }
    }
    let (ty, errors) = parse_type_expr(&mut iter);
    assert_eq!(ty, "u32");
    assert_eq!(errors.len(), 0);
    assert_eq!(
        iter.peek().map(SyntaxElement::kind),
        Some(SyntaxKind::T_RPAREN)
    );
}

#[rstest]
#[case("function f(): u32 {}", Some("u32".to_owned()))]
#[case("extern function f(): bool;", Some("bool".to_owned()))]
#[case("function f() {}", None)]
#[case("function f():\n    u32 {}", Some("u32".to_owned()))]
#[case("function f(): /* c */ u32 {}", Some("u32".to_owned()))]
#[case("function f(): {}", None)]
#[case(
    "extern function f(): Map<string, Vec<(u32, Option<bool>)>>;",
    Some("Map<string,Vec<(u32,Option<bool>)>>".to_owned()),
)]
#[case(
    "extern function f(): Map<Vec<u32>, (bool, [string])>;",
    Some("Map<Vec<u32>,(bool,[string])>".to_owned()),
)]
#[case(
    "extern function f(): Map<Vec<Map<string, (u32, [Option<bool>])>>,(bool,[Map<string,u8>])>;",
    Some(
        "Map<Vec<Map<string,(u32,[Option<bool>])>>,(bool,[Map<string,u8>])>".to_owned(),
    ),
)]
fn trailing_type(
    #[case] src: &str,
    #[case] expected: Option<String>,
    #[with(src)] return_type_for: Option<String>,
) {
    let _ = src;
    assert_eq!(return_type_for, expected);
}

/// Builds a balanced type expression nested `depth` parentheses deep, such as
/// `((u32,bool),bool)`.
///
/// The grammar declares return types with a colon and has no `fn(..) -> ..`
/// type form, so tuple types supply the nested parentheses that the
/// parameter-list scan must skip. Type text is emitted without spaces because
/// `return_type` and `parameters` normalise whitespace away.
fn nested_parameter_type(depth: u32) -> String {
    match depth {
        0 => "u32".to_owned(),
        remaining => format!("({},bool)", nested_parameter_type(remaining - 1)),
    }
}

/// Builds a function with `parameter_count` parameters whose types nest to
/// `depth`, returning the source, expected parameters, and return type.
fn generated_function(
    depth: u32,
    parameter_count: usize,
) -> (String, Vec<(String, String)>, String) {
    let parameter_type = nested_parameter_type(depth);
    let return_type = nested_parameter_type(depth + 1);
    let parameters: Vec<(String, String)> = (1..=parameter_count)
        .map(|index| (format!("p{index}"), parameter_type.clone()))
        .collect();
    let parameter_list = parameters
        .iter()
        .map(|(name, ty)| format!("{name}: {ty}"))
        .collect::<Vec<_>>()
        .join(", ");
    let source = format!("function t({parameter_list}): {return_type} {{ }}");
    (source, parameters, return_type)
}

proptest! {
    /// A generated balanced parameter list must not be cut short by a nested
    /// type: the declared return type survives, and every parameter is read.
    #[test]
    fn nested_parameter_types_keep_the_declared_signature(
        depth in 0u32..=3,
        parameter_count in 1usize..=4,
    ) {
        let (source, expected_parameters, expected_return) =
            generated_function(depth, parameter_count);
        let parsed = parse(&source);
        prop_assert!(
            parsed.errors().is_empty(),
            "parse errors in `{}`: {:?}",
            source,
            parsed.errors(),
        );
        let Some(function) = parsed.root().functions().first().cloned() else {
            return Err(TestCaseError::fail(format!(
                "missing function in `{source}`"
            )));
        };
        prop_assert_eq!(
            function.return_type(),
            Some(expected_return),
            "source: {}",
            source,
        );
        prop_assert_eq!(
            function.parameters(),
            expected_parameters,
            "source: {}",
            source,
        );
    }
}
