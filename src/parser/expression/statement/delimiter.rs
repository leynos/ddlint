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
    /// The end of a location expression, which may begin with a `for`.
    ExpressionEnd,
    /// The end of an insert head; a depth-zero `for` starts the next statement.
    HeadExpressionEnd,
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
    let context = ScanContext { view, start, mode };
    let mut state = ScanState::default();
    for index in start..end {
        let kind = view.tokens.get(index).map(|(kind, _)| *kind);
        match scan_one(context, TokenAt { index, kind: kind? }, &state) {
            ScanOutcome::Found(found) => return Some(found),
            ScanOutcome::Stop => return None,
            ScanOutcome::Continue => {
                state.depth = updated_depth(kind, state.depth);
                if state.depth == 0 && kind == Some(SyntaxKind::T_EQ) {
                    state.seen_eq = true;
                }
            }
        }
    }
    None
}

/// The view, start, and mode shared by every step of one scan.
#[derive(Clone, Copy)]
struct ScanContext<'a> {
    /// Tokens and source an access check needs.
    view: TokenView<'a>,
    /// First token of the scan.
    start: usize,
    /// What the scan is looking for.
    mode: ScanMode,
}

/// One token of a scan.
#[derive(Clone, Copy)]
struct TokenAt {
    /// Index in the token slice.
    index: usize,
    /// Token kind.
    kind: SyntaxKind,
}

/// Mutable state of one depth-zero scan.
#[derive(Default)]
struct ScanState {
    /// Current delimiter depth.
    depth: usize,
    /// Whether a depth-zero `=` has been seen.
    seen_eq: bool,
}

/// Process one token of a depth-zero scan.
fn scan_one(context: ScanContext<'_>, token: TokenAt, state: &ScanState) -> ScanOutcome {
    if state.depth != 0 {
        return ScanOutcome::Continue;
    }
    match mode_step(context, token, state.seen_eq) {
        ScanStep::Found => ScanOutcome::Found(token.index),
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

/// Classify one depth-zero token for the context's mode.
fn mode_step(context: ScanContext<'_>, token: TokenAt, seen_eq: bool) -> ScanStep {
    match context.mode {
        ScanMode::Token(wanted) => {
            if token.kind == wanted {
                ScanStep::Found
            } else {
                ScanStep::Continue
            }
        }
        ScanMode::StatementSeparator(wanted) => separator_step(context, token, wanted, seen_eq),
        ScanMode::ExpressionEnd => expression_step(context, token, false),
        ScanMode::HeadExpressionEnd => expression_step(context, token, true),
    }
}

/// A separator search stops at a statement boundary as well as finding `wanted`.
fn separator_step(
    context: ScanContext<'_>,
    token: TokenAt,
    wanted: SyntaxKind,
    seen_eq: bool,
) -> ScanStep {
    if token.kind == wanted {
        return ScanStep::Found;
    }
    if ends_statement_scan(context, token, seen_eq) {
        return ScanStep::Stop;
    }
    ScanStep::Continue
}

/// Whether the token ends the search for an assignment's `in`.
///
/// A separator, a rule terminator, a block close, a rule's `:-`, a match-arm
/// comma, or an `else` means the following tokens belong to another statement
/// or branch, so an `in` beyond one of them is not this statement's separator.
/// A depth-zero `for` before any `=` starts the next statement; after an `=`
/// it can be the assignment's value. Separators inside the statement's own
/// nested braces sit at a deeper delimiter level and do not end the scan. A
/// field-access dot is part of the expression, not a boundary, so
/// `x.f in B(a)` still finds its separator.
#[must_use]
fn ends_statement_scan(context: ScanContext<'_>, token: TokenAt, seen_eq: bool) -> bool {
    if token.kind == SyntaxKind::T_DOT {
        return !is_access_dot(context.view.tokens, context.view.src, token.index);
    }
    if token.kind == SyntaxKind::K_FOR {
        return !seen_eq;
    }
    matches!(
        token.kind,
        SyntaxKind::T_SEMI
            | SyntaxKind::T_COMMA
            | SyntaxKind::T_RBRACE
            | SyntaxKind::T_IMPLIES
            | SyntaxKind::K_ELSE
    )
}

/// An expression ends at a `;` or a statement-terminating `.`.
///
/// A head scan also ends at a depth-zero `for`, which begins the next
/// statement even on the same line; a location scan keeps a `for` expression
/// at its own start and stops at one that begins a later statement.
fn expression_step(context: ScanContext<'_>, token: TokenAt, stop_at_for: bool) -> ScanStep {
    if token.kind == SyntaxKind::T_SEMI {
        return ScanStep::Found;
    }
    if is_later_for(context, token, stop_at_for) {
        return ScanStep::Found;
    }
    if token.kind == SyntaxKind::T_DOT
        && !is_access_dot(context.view.tokens, context.view.src, token.index)
    {
        return ScanStep::Found;
    }
    ScanStep::Continue
}

/// Whether the token is a `for` that ends the scanned expression.
fn is_later_for(context: ScanContext<'_>, token: TokenAt, stop_at_for: bool) -> bool {
    if token.kind != SyntaxKind::K_FOR {
        return false;
    }
    if stop_at_for {
        return true;
    }
    token.index > context.start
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
