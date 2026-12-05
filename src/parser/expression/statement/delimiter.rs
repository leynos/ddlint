//! Delimiter and top-level scanning over a significant-token slice.
//!
//! Statement structure is found by matching delimiters and by looking for a
//! separator token only where no delimiter is open. The helpers here are pure
//! functions over a token slice so the statement parser can locate a header's
//! `)`, a guard's `if`, or an assignment's `in` without speculative parsing.

use crate::SyntaxKind;

/// Return `true` when `kind` opens a tracked delimiter.
const fn opens_delimiter(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_LPAREN | SyntaxKind::T_LBRACE | SyntaxKind::T_LBRACKET
    )
}

/// Return `true` when `kind` closes a tracked delimiter.
const fn closes_delimiter(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACE | SyntaxKind::T_RBRACKET
    )
}

/// Index of the token closing the delimiter opened at `open`.
///
/// Returns `None` when the delimiter is unclosed before `end`, or when a close
/// of another kind appears first, so `{ skip )` cannot close the brace.
#[must_use]
pub(super) fn matching_delimiter(
    tokens: &[(SyntaxKind, crate::Span)],
    open: usize,
    end: usize,
) -> Option<usize> {
    let mut expected: Vec<SyntaxKind> = Vec::new();
    for index in open..end {
        let Some((kind, _)) = tokens.get(index) else {
            break;
        };
        match kind {
            SyntaxKind::T_LPAREN => expected.push(SyntaxKind::T_RPAREN),
            SyntaxKind::T_LBRACE => expected.push(SyntaxKind::T_RBRACE),
            SyntaxKind::T_LBRACKET => expected.push(SyntaxKind::T_RBRACKET),
            SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACE | SyntaxKind::T_RBRACKET => {
                if expected.pop()? != *kind {
                    return None;
                }
                if expected.is_empty() {
                    return Some(index);
                }
            }
            _ => {}
        }
    }
    None
}

/// The token slice and source an access check needs.
#[derive(Clone, Copy)]
pub(super) struct TokenView<'a> {
    pub(super) tokens: &'a [(SyntaxKind, crate::Span)],
    pub(super) src: &'a str,
}

/// Index of the first depth-zero `wanted` token in `start..end`.
#[must_use]
pub(super) fn scan_top_level(
    view: TokenView<'_>,
    start: usize,
    end: usize,
    wanted: SyntaxKind,
) -> Option<usize> {
    let mut depth = 0usize;
    for index in start..end {
        let Some((kind, _)) = view.tokens.get(index) else {
            break;
        };
        if depth == 0 && *kind == wanted {
            return Some(index);
        }
        depth = updated_depth(Some(*kind), depth);
    }
    None
}

/// Bracket depth after `kind`.
pub(super) fn updated_depth(kind: Option<SyntaxKind>, depth: usize) -> usize {
    if kind.is_some_and(opens_delimiter) {
        return depth + 1;
    }
    if kind.is_some_and(closes_delimiter) {
        return depth.saturating_sub(1);
    }
    depth
}

/// Whether the `.` at `index` is a field or tuple-index access.
///
/// Access requires a following lower-case identifier or a number; whitespace
/// after the dot is allowed, as in upstream's lexer. A dotted upper-case name
/// is a module path, not an access.
pub(super) fn is_access_dot(tokens: &[(SyntaxKind, crate::Span)], src: &str, index: usize) -> bool {
    let Some((SyntaxKind::T_DOT, _)) = tokens.get(index) else {
        return false;
    };
    let Some((next_kind, next_span)) = tokens.get(index + 1) else {
        return false;
    };
    let text = src.get(next_span.clone()).unwrap_or("");
    is_access_follower(*next_kind, text)
}

/// Whether `kind` with source `text` can follow an access dot.
///
/// A number, or an identifier starting with a lower-case letter or `_`, is a
/// field or tuple index; every other token makes the dot a terminator. Shared
/// by the statement extent scanners and the Pratt postfix loop.
pub(crate) fn is_access_follower(kind: SyntaxKind, text: &str) -> bool {
    match kind {
        SyntaxKind::T_NUMBER => true,
        SyntaxKind::T_IDENT => text
            .chars()
            .next()
            .is_some_and(|first| first.is_ascii_lowercase() || first == '_'),
        _ => false,
    }
}
