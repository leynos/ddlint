//! Cursor and logical-line operations shared by token-based span scanners.

use crate::{Span, SyntaxKind};

/// Return whether declaration scanners treat a token as trivia.
pub(super) const fn is_trivia(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
}

/// Advance through any consecutive whitespace and comments, including newlines.
pub(super) fn skip_trivia(tokens: &[(SyntaxKind, Span)], cursor: &mut usize) {
    while tokens
        .get(*cursor)
        .is_some_and(|(kind, _)| is_trivia(*kind))
    {
        *cursor += 1;
    }
}

/// Return the current token's span or the zero-width EOF span.
pub(super) fn current_span(tokens: &[(SyntaxKind, Span)], src: &str, cursor: usize) -> Span {
    tokens
        .get(cursor)
        .map_or(src.len()..src.len(), |(_, span)| span.clone())
}

/// Match a token kind at the given position, treating EOF as a mismatch.
pub(super) fn matches_token(
    tokens: &[(SyntaxKind, Span)],
    cursor: usize,
    expected: SyntaxKind,
) -> bool {
    tokens
        .get(cursor)
        .is_some_and(|(kind, _)| *kind == expected)
}

/// Treat source-line breaks and an immediately preceding dot as boundaries.
///
/// A newline may appear inside a comment or in a gap between token spans.
/// Remembering the dot allows two rules to start on the same physical line.
pub(super) fn is_at_line_start(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    mut cursor: usize,
    span_start: usize,
) -> bool {
    while cursor > 0 {
        cursor -= 1;
        let Some((kind, previous)) = tokens.get(cursor) else {
            break;
        };
        if is_trivia(*kind) {
            if contains_newline(src, previous.clone()) {
                return true;
            }
            continue;
        }
        return *kind == SyntaxKind::T_DOT || contains_newline(src, previous.end..span_start);
    }
    true
}

/// Test a byte span for a line break, including within trivia tokens.
pub(super) fn contains_newline(src: &str, span: Span) -> bool {
    src.get(span).is_some_and(|text| text.contains('\n'))
}

#[cfg(test)]
mod tests {
    //! Scanner boundary behaviour with comments, same-line rules and gaps.

    use rstest::rstest;

    use super::{is_at_line_start, is_trivia};
    use crate::tokenizer::tokenize_with_trivia;

    #[rstest]
    #[case("previous /* inline */ Next", false)]
    #[case("previous /* multi\nline */ Next", true)]
    #[case("previous\nNext", true)]
    #[case("previous. Next", true)]
    #[case("/* leading */ Next", true)]
    fn finds_rule_boundaries(#[case] source: &str, #[case] expected: bool) {
        let tokens = tokenize_with_trivia(source);
        let (cursor, (_, span)) = tokens
            .iter()
            .enumerate()
            .rfind(|(_, (kind, _))| !is_trivia(*kind))
            .expect("the input should contain Next");
        assert_eq!(
            is_at_line_start(&tokens, source, cursor, span.start),
            expected,
            "wrong logical-line boundary in {source:?}",
        );
    }
}
