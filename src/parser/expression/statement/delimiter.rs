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

/// What a depth-zero scan is looking for.
#[derive(Clone, Copy)]
pub(super) enum ScanMode {
    /// A specific token kind.
    Token(SyntaxKind),
    /// A specific token kind, bounded by a statement terminator.
    StatementSeparator(SyntaxKind),
    /// The end of an expression inside a statement.
    ExpressionEnd,
}

/// The token slice and source an access check needs.
#[derive(Clone, Copy)]
pub(super) struct TokenView<'a> {
    pub(super) tokens: &'a [(SyntaxKind, crate::Span)],
    pub(super) src: &'a str,
}

/// How one scan step finished.
enum ScanOutcome {
    /// The wanted token was found at this index.
    Found(usize),
    /// The scan reached a boundary without a result.
    Stop,
    /// Keep scanning.
    Continue,
}

/// Scan `start..end` for a depth-zero token whose step is [`ScanStep::Found`].
#[must_use]
pub(super) fn scan_top_level(
    view: TokenView<'_>,
    start: usize,
    end: usize,
    mode: ScanMode,
) -> Option<usize> {
    let mut depth = 0usize;
    for index in start..end {
        match scan_one(view, index, depth, mode) {
            ScanOutcome::Found(found) => return Some(found),
            ScanOutcome::Stop => return None,
            ScanOutcome::Continue => {
                depth = updated_depth(view.tokens.get(index).map(|(kind, _)| *kind), depth);
            }
        }
    }
    None
}

/// Process one token of a depth-zero scan.
fn scan_one(view: TokenView<'_>, index: usize, depth: usize, mode: ScanMode) -> ScanOutcome {
    if depth != 0 {
        return ScanOutcome::Continue;
    }
    let Some((kind, _)) = view.tokens.get(index) else {
        return ScanOutcome::Stop;
    };
    match mode_step(mode, view, index, *kind) {
        ScanStep::Found => ScanOutcome::Found(index),
        ScanStep::Stop => ScanOutcome::Stop,
        ScanStep::Continue => ScanOutcome::Continue,
    }
}

/// Bracket depth after `kind`.
fn updated_depth(kind: Option<SyntaxKind>, depth: usize) -> usize {
    if kind.is_some_and(opens_delimiter) {
        return depth + 1;
    }
    if kind.is_some_and(closes_delimiter) {
        return depth.saturating_sub(1);
    }
    depth
}

/// Classify one depth-zero token for `mode`.
fn mode_step(mode: ScanMode, view: TokenView<'_>, index: usize, kind: SyntaxKind) -> ScanStep {
    match mode {
        ScanMode::Token(wanted) => {
            if kind == wanted {
                ScanStep::Found
            } else {
                ScanStep::Continue
            }
        }
        ScanMode::StatementSeparator(wanted) => separator_step(view, index, wanted, kind),
        ScanMode::ExpressionEnd => expression_step(view, index, kind),
    }
}

/// A separator search stops at a statement boundary as well as finding `wanted`.
fn separator_step(
    view: TokenView<'_>,
    index: usize,
    wanted: SyntaxKind,
    kind: SyntaxKind,
) -> ScanStep {
    if kind == wanted {
        return ScanStep::Found;
    }
    if ends_statement_scan(view, index, kind) {
        return ScanStep::Stop;
    }
    ScanStep::Continue
}

/// An expression ends at a `;` or at a statement-terminating `.`.
fn expression_step(view: TokenView<'_>, index: usize, kind: SyntaxKind) -> ScanStep {
    if kind == SyntaxKind::T_SEMI {
        return ScanStep::Found;
    }
    if kind == SyntaxKind::T_DOT && !is_access_dot(view.tokens, view.src, index) {
        return ScanStep::Found;
    }
    ScanStep::Continue
}

/// Whether the token at `index` ends the search for an assignment's `in`.
///
/// A separator, a rule terminator, a block close, or a rule's `:-` means the
/// following tokens belong to another statement, so an `in` beyond one of them
/// is not this statement's separator. A `;` inside the statement's own nested
/// braces is at a deeper delimiter level and does not end the scan. A
/// field-access dot is part of the expression, not a boundary, so `x.f in B(a)`
/// still finds its separator.
#[must_use]
fn ends_statement_scan(view: TokenView<'_>, index: usize, kind: SyntaxKind) -> bool {
    if kind == SyntaxKind::T_DOT {
        return !is_access_dot(view.tokens, view.src, index);
    }
    matches!(
        kind,
        SyntaxKind::T_SEMI | SyntaxKind::T_RBRACE | SyntaxKind::T_IMPLIES
    )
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
