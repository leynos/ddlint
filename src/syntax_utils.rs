//!
//! Utilities for traversing the syntax tree.
//!
//! These helpers provide small parsing-related operations that work
//! on `rowan` syntax elements without constructing additional nodes.
//! They are shared by AST wrappers when extracting text from the CST.

use rowan::SyntaxElement;

use crate::{DdlogLanguage, SyntaxKind};

/// Skips to the first `(` then collects comma-separated substrings while
/// preserving nested parentheses.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::{parse, syntax_utils::parse_parenthesized_list};
///
/// let src = "relation R(x: u32) // context to build a CST\nfoo(bar, baz)";
/// let parsed = parse(src);
/// let elements = parsed.root().syntax().children_with_tokens();
/// let result = parse_parenthesized_list(elements);
/// assert_eq!(result, vec!["bar".into(), "baz".into()]);
/// ```
#[must_use]
pub fn parse_parenthesized_list(
    tokens: impl Iterator<Item = SyntaxElement<DdlogLanguage>>,
) -> Vec<String> {
    let inner = extract_parenthesized(tokens);
    split_top_level(&inner)
        .into_iter()
        .filter(|s| !s.is_empty())
        .map(String::from)
        .collect()
}

fn extract_parenthesized(tokens: impl Iterator<Item = SyntaxElement<DdlogLanguage>>) -> String {
    use crate::parser::ast::parse_utils::extract_delimited as inner;

    let mut iter = tokens.peekable();
    inner(&mut iter, SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN).unwrap_or_else(|err| err.collected)
}

/// Splits a string at commas that are outside parenthesized groups.
///
/// Each resulting slice is trimmed. Empty slices are preserved, including
/// those before the first comma, between adjacent commas, and after the last
/// comma. Parenthesis depth is counted character by character. This helper
/// does not tokenize `DDlog` or treat quotation marks, square brackets, or
/// braces as grouping delimiters.
///
/// # Examples
///
/// ```
/// use ddlint::syntax_utils::split_top_level;
///
/// assert_eq!(
///     split_top_level("left, call(inner, value), right"),
///     ["left", "call(inner, value)", "right"],
///     "nested parentheses should keep their commas inside one segment",
/// );
/// assert_eq!(
///     split_top_level(", first,, last,"),
///     ["", "first", "", "last", ""],
///     "leading, adjacent, and trailing commas should preserve empty segments",
/// );
/// ```
#[must_use]
pub fn split_top_level(s: &str) -> Vec<&str> {
    let mut parts = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (i, c) in s.char_indices() {
        match c {
            '(' => depth += 1,
            ')' if depth > 0 => depth -= 1,
            ',' if depth == 0 => {
                let segment = s.get(start..i).unwrap_or("");
                parts.push(segment.trim());
                start = i + 1;
            }
            _ => {}
        }
    }
    if let Some(segment) = s.get(start..) {
        parts.push(segment.trim());
    }
    parts
}

#[cfg(test)]
mod tests {
    //! Characterise parenthesis-only comma splitting, trimming, and recovery.

    use rstest::rstest;

    use super::split_top_level;

    #[rstest]
    #[case("left, call(inner, value), right", vec!["left", "call(inner, value)", "right"])]
    #[case("", vec![""])]
    #[case(", first,, last,", vec!["", "first", "", "last", ""])]
    #[case("left, (unclosed, group", vec!["left", "(unclosed, group"])]
    #[case("left), right", vec!["left)", "right"])]
    #[case("\"left, right\", tail", vec!["\"left", "right\"", "tail"])]
    fn splits_only_commas_outside_parentheses(#[case] source: &str, #[case] expected: Vec<&str>) {
        assert_eq!(
            split_top_level(source),
            expected,
            "split result should preserve the documented character-level behaviour for {source:?}",
        );
    }
}
