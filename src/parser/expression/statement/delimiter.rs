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

/// What a depth-zero scan should do with a token.
enum ScanStep {
    /// The token is the one being searched for.
    Found,
    /// The token ends the searchable region.
    Stop,
    /// Keep scanning.
    Continue,
}

/// Scan `start..end` for a depth-zero token whose step is [`ScanStep::Found`].
fn scan_at_top_level(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
    classify: impl Fn(usize, SyntaxKind) -> ScanStep,
) -> Option<usize> {
    let mut depth = 0usize;
    for index in start..end {
        let Some((kind, _)) = tokens.get(index) else {
            break;
        };
        if depth == 0 {
            match classify(index, *kind) {
                ScanStep::Found => return Some(index),
                ScanStep::Stop => return None,
                ScanStep::Continue => {}
            }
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
    scan_at_top_level(tokens, start, end, |_, kind| {
        if kind == wanted {
            ScanStep::Found
        } else {
            ScanStep::Continue
        }
    })
}

/// Whether `kind` ends the search for an assignment's `in`.
///
/// A separator, a rule terminator, a block close, or a rule's `:-` means the
/// following tokens belong to another statement, so an `in` beyond one of them
/// is not this statement's separator. A `;` inside the statement's own nested
/// braces is at a deeper delimiter level and does not end the scan.
#[must_use]
pub(super) const fn ends_statement_scan(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_SEMI | SyntaxKind::T_DOT | SyntaxKind::T_RBRACE | SyntaxKind::T_IMPLIES
    )
}

/// First index in `start..end` holding `wanted` at depth zero, before a
/// statement boundary.
#[must_use]
pub(super) fn find_statement_separator(
    tokens: &[(SyntaxKind, crate::Span)],
    start: usize,
    end: usize,
    wanted: SyntaxKind,
) -> Option<usize> {
    scan_at_top_level(tokens, start, end, |_, kind| {
        if kind == wanted {
            ScanStep::Found
        } else if ends_statement_scan(kind) {
            ScanStep::Stop
        } else {
            ScanStep::Continue
        }
    })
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

/// First token that ends an expression inside a statement.
///
/// A `;` separates block items, and a `.` terminates the statement unless it
/// is a field or tuple-index access (`x.f`, `pair.0`). Neither belongs to the
/// expression, so an expression slot is sliced before them; otherwise the
/// Pratt parser would report the separator as a stray operator or swallow it.
#[must_use]
pub(super) fn find_expression_end(
    tokens: &[(SyntaxKind, crate::Span)],
    src: &str,
    start: usize,
    end: usize,
) -> Option<usize> {
    scan_at_top_level(tokens, start, end, |index, kind| match kind {
        SyntaxKind::T_SEMI => ScanStep::Found,
        SyntaxKind::T_DOT if !is_access_dot(tokens, src, index) => ScanStep::Found,
        _ => ScanStep::Continue,
    })
}

/// Whether the `.` at `index` is a field or tuple-index access.
///
/// Access requires no gap between the dot and a lower-case identifier or a
/// number, matching upstream's `field` and `tupField` lookahead. A dotted
/// upper-case name is a module path, not an access.
pub(super) fn is_access_dot(tokens: &[(SyntaxKind, crate::Span)], src: &str, index: usize) -> bool {
    let Some((SyntaxKind::T_DOT, dot_span)) = tokens.get(index) else {
        return false;
    };
    let Some((next_kind, next_span)) = tokens.get(index + 1) else {
        return false;
    };
    if next_span.start != dot_span.end {
        return false;
    }
    match next_kind {
        SyntaxKind::T_NUMBER => true,
        SyntaxKind::T_IDENT => src
            .get(next_span.clone())
            .and_then(|text| text.chars().next())
            .is_some_and(|first| first.is_ascii_lowercase() || first == '_'),
        _ => false,
    }
}
