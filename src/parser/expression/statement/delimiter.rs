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

/// The token slice, source, and byte bound an access check needs.
///
/// The bound is the end of the statement being parsed, so an access-dot
/// lookahead cannot read the next statement's first token.
#[derive(Clone, Copy)]
pub(super) struct TokenView<'a> {
    pub(super) tokens: &'a [(SyntaxKind, crate::Span)],
    pub(super) src: &'a str,
    pub(super) end: usize,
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
