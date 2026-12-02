//! Delimiter and top-level scanning over a significant-token slice.
//!
//! Statement structure is found by matching delimiters and by looking for
//! separator tokens only where no delimiter is open. The helpers here are pure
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
/// Returns `None` when the delimiter is unclosed before `end`. Different
/// bracket kinds are counted together, so a `)` inside a `{ … }` cannot close
/// an outer `(`.
#[must_use]
pub(super) fn matching_delimiter(
    tokens: &[(SyntaxKind, crate::Span)],
    open: usize,
    end: usize,
) -> Option<usize> {
    let mut depth = 0usize;
    for index in open..end {
        depth = step_depth(tokens, index, depth)?;
        if depth == 0 {
            return Some(index);
        }
    }
    None
}

/// Delimiter depth after the token at `index`, or `None` on an unmatched close.
fn step_depth(tokens: &[(SyntaxKind, crate::Span)], index: usize, depth: usize) -> Option<usize> {
    let Some((kind, _)) = tokens.get(index) else {
        return Some(depth);
    };
    if opens_delimiter(*kind) {
        return Some(depth + 1);
    }
    if closes_delimiter(*kind) {
        return depth.checked_sub(1);
    }
    Some(depth)
}

/// First index in `start..end` holding `wanted` at delimiter depth zero.
///
/// The scan starts at `start` with no delimiter open, so a token inside a
/// nested group is never a separator candidate.
#[must_use]
pub(super) fn find_at_top_level(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
    wanted: SyntaxKind,
) -> Option<usize> {
    scan_at_top_level(tokens, start, end, |kind| kind == wanted)
}

/// Scan `start..end` for a depth-zero token satisfying `matches`.
fn scan_at_top_level(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
    matches: impl Fn(SyntaxKind) -> bool,
) -> Option<usize> {
    let mut depth = 0usize;
    for index in start..end {
        let Some((kind, _)) = tokens.get(index) else {
            break;
        };
        if depth == 0 && matches(*kind) {
            return Some(index);
        }
        depth = if opens_delimiter(*kind) {
            depth + 1
        } else if closes_delimiter(*kind) {
            depth.saturating_sub(1)
        } else {
            depth
        };
    }
    None
}

/// First index in `start..end` holding `wanted` at depth zero, before a `.`.
///
/// Only a rule terminator moves the following tokens into another
/// declaration. A `;` inside a statement's own block, a closing `}`, and a
/// rule's `:-` all belong to the current statement, so the scan continues
/// past them; a depth-zero `.` bounds the search.
#[must_use]
pub(super) fn find_statement_separator(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
    wanted: SyntaxKind,
) -> Option<usize> {
    let bounded_end = find_at_top_level(tokens, start, end, SyntaxKind::T_DOT).unwrap_or(end);
    find_at_top_level(tokens, start, bounded_end, wanted)
}

/// First depth-zero `=` in `start..end`.
#[must_use]
pub(super) fn find_assignment_eq(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
) -> Option<usize> {
    find_at_top_level(tokens, start, end, SyntaxKind::T_EQ)
}

/// First depth-zero token that ends an expression inside a statement.
///
/// A `.` terminates the statement and a `;` separates block items. Neither
/// belongs to the expression, so an expression slot is sliced before them;
/// otherwise the Pratt parser would report the separator as a stray operator.
#[must_use]
pub(super) fn find_expression_end(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
) -> Option<usize> {
    let dot = find_at_top_level(tokens, start, end, SyntaxKind::T_DOT);
    let semi = find_at_top_level(tokens, start, end, SyntaxKind::T_SEMI);
    match (dot, semi) {
        (Some(dot_index), Some(semi_index)) => Some(dot_index.min(semi_index)),
        (Some(index), None) | (None, Some(index)) => Some(index),
        (None, None) => None,
    }
}
