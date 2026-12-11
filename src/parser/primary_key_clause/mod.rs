//! Shared acceptance rules for relation primary-key clauses.
//!
//! The span scanner and the typed accessor both interpret the same clause;
//! `binder_group` classifies the group and `expression_start` locates the
//! required expression. Upstream requires one lowercase binder and an
//! expression.

use super::ident_case::{is_lc_name, is_uc_name};
use crate::{Span, SyntaxKind};

/// A balanced binder group holding exactly one lowercase binder.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct BinderGroup {
    /// Precise span of the binder name.
    pub(crate) binder: Span,
    pub(crate) close: Span,
    pub(crate) next: usize,
}

/// Why a binder group does not satisfy the upstream `LcName` contract.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum BinderFault {
    /// No `(` appears where the group must start.
    MissingOpen {
        /// Span of the offending token, or the end of input.
        anchor: Span,
        next: usize,
    },
    /// The group never closes before the end of input.
    Unclosed,
    /// A balanced group that is not exactly one identifier.
    Malformed {
        /// Diagnostic anchor: the group's opening `(`.
        anchor: Span,
        close: Span,
        next: usize,
    },
    /// A balanced group with one identifier whose name is not lowercase.
    NonLc {
        /// Diagnostic anchor: the binder itself.
        anchor: Span,
        close: Span,
        next: usize,
    },
}

/// Classify the parenthesized binder group that starts at `open`.
///
/// `open` indexes the group's opening `(`. Trivia inside the group is ignored.
/// A group holding exactly one identifier is accepted only when the name is a
/// lowercase identifier; every other balanced group is malformed. An
/// unterminated group is reported separately because the scanner keeps its
/// existing `unclosed ')'` diagnostic.
///
/// # Examples
///
/// ```rust,ignore
/// let tokens = tokenize_with_trivia("(row) row.id");
/// assert!(binder_group(&tokens, "(row) row.id", 0).is_ok());
/// ```
pub(crate) fn binder_group(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    open: usize,
) -> Result<BinderGroup, BinderFault> {
    let Some((SyntaxKind::T_LPAREN, open_span)) = tokens.get(open) else {
        let anchor = tokens
            .get(open)
            .map_or_else(|| eof_span(src), |(_, span)| span.clone());
        return Err(BinderFault::MissingOpen { anchor, next: open });
    };
    let group_open = open_span.clone();
    let mut stack = vec![SyntaxKind::T_RPAREN];
    let mut binder = BinderAccumulator::default();
    let mut index = open + 1;

    while let Some((kind, span)) = tokens.get(index) {
        if is_trivia(*kind) {
            index += 1;
            continue;
        }
        if closes_outer_group(*kind, &stack) {
            let close = span.clone();
            return classify(
                binder.binder,
                binder.has_extra,
                GroupExtent {
                    open: group_open,
                    close,
                    next: index + 1,
                },
                src,
            );
        }
        if stack.len() == 1 {
            binder.observe(*kind, span);
        }
        adjust_delimiters(*kind, &mut stack);
        index += 1;
    }

    Err(BinderFault::Unclosed)
}

/// Accumulates the binder group's identifier and any extra content.
#[derive(Default)]
struct BinderAccumulator {
    binder: Option<Span>,
    has_extra: bool,
}

impl BinderAccumulator {
    /// Record one token at the group's top level.
    fn observe(&mut self, kind: SyntaxKind, span: &Span) {
        if self.binder.is_none() && kind == SyntaxKind::T_IDENT {
            self.binder = Some(span.clone());
        } else {
            self.has_extra = true;
        }
    }
}

/// Locate the first token of the required key expression after `after`.
///
/// Returns `None` when no token can start an expression. The returned index
/// skips whitespace and comments, so an expression may begin on a later line.
/// On a later line, a token that can also start a declaration or rule is
/// excluded (see `expression_starts`).
///
/// # Examples
///
/// ```rust,ignore
/// let src = "(row) row.id";
/// let tokens = tokenize_with_trivia(src);
/// assert_eq!(expression_start(&tokens, src, 3), Some(4));
/// ```
pub(crate) fn expression_start(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    after: usize,
) -> Option<usize> {
    let (index, is_later_line) = next_significant(tokens, src, after)?;
    let (kind, _) = tokens.get(index)?;
    if !can_start_expression(*kind) {
        return None;
    }
    if is_later_line && starts_declaration_or_rule(tokens, src, index) {
        return None;
    }
    Some(index)
}

/// Return whether a token sequence starting at `after` can be a key expression.
///
/// Production callers need the expression's index and use [`expression_start`];
/// this boolean wrapper keeps the contract explicit for tests.
///
/// # Examples
///
/// ```rust,ignore
/// let src = "(row) row.id";
/// let tokens = tokenize_with_trivia(src);
/// assert!(expression_starts(&tokens, src, 3));
/// ```
#[cfg(test)]
pub(crate) fn expression_starts(tokens: &[(SyntaxKind, Span)], src: &str, after: usize) -> bool {
    expression_start(tokens, src, after).is_some()
}

/// Classify a balanced group once its extent is known.
fn classify(
    binder: Option<Span>,
    has_extra: bool,
    extent: GroupExtent,
    src: &str,
) -> Result<BinderGroup, BinderFault> {
    let GroupExtent { open, close, next } = extent;
    let Some(accepted_binder) = binder.filter(|_| !has_extra) else {
        return Err(BinderFault::Malformed {
            anchor: open,
            close,
            next,
        });
    };
    let name = src.get(accepted_binder.clone()).unwrap_or("");
    if is_lc_name(name) {
        Ok(BinderGroup {
            binder: accepted_binder,
            close,
            next,
        })
    } else {
        Err(BinderFault::NonLc {
            anchor: accepted_binder,
            close,
            next,
        })
    }
}

/// Extent of a balanced group: its delimiters and the index after its close.
struct GroupExtent {
    open: Span,
    close: Span,
    next: usize,
}

/// Return whether `kind` closes the outermost group.
fn closes_outer_group(kind: SyntaxKind, stack: &[SyntaxKind]) -> bool {
    stack.len() == 1 && stack.last().copied() == Some(kind)
}

/// Update a delimiter stack for `kind`, keeping mismatches for recovery.
fn adjust_delimiters(kind: SyntaxKind, stack: &mut Vec<SyntaxKind>) {
    match kind {
        SyntaxKind::T_LPAREN => stack.push(SyntaxKind::T_RPAREN),
        SyntaxKind::T_LBRACKET => stack.push(SyntaxKind::T_RBRACKET),
        SyntaxKind::T_LBRACE => stack.push(SyntaxKind::T_RBRACE),
        SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACKET | SyntaxKind::T_RBRACE
            if stack.last().copied() == Some(kind) =>
        {
            stack.pop();
        }
        _ => {}
    }
}

/// Find the next non-trivia token and whether a newline preceded it.
fn next_significant(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    after: usize,
) -> Option<(usize, bool)> {
    let mut index = after;
    let mut is_later_line = false;
    while let Some((kind, span)) = tokens.get(index) {
        if !is_trivia(*kind) {
            return Some((index, is_later_line));
        }
        is_later_line |= token_text(src, span).is_some_and(|text| text.contains('\n'));
        index += 1;
    }
    None
}

/// Return the index of the next non-trivia token after `after`.
fn next_significant_index(tokens: &[(SyntaxKind, Span)], src: &str, after: usize) -> Option<usize> {
    next_significant(tokens, src, after).map(|(index, _)| index)
}

/// Token kinds that can start an upstream expression.
const fn can_start_expression(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_IDENT
            | SyntaxKind::T_NUMBER
            | SyntaxKind::T_STRING
            | SyntaxKind::T_APOSTROPHE
            | SyntaxKind::T_LPAREN
            | SyntaxKind::T_LBRACE
            | SyntaxKind::T_LBRACKET
            | SyntaxKind::T_PIPE
            | SyntaxKind::T_MINUS
            | SyntaxKind::T_TILDE
            | SyntaxKind::T_AMP
            | SyntaxKind::K_UNDERSCORE
            | SyntaxKind::K_TRUE
            | SyntaxKind::K_FALSE
            | SyntaxKind::K_MATCH
            | SyntaxKind::K_IF
            | SyntaxKind::K_FOR
            | SyntaxKind::K_VAR
            | SyntaxKind::K_CONTINUE
            | SyntaxKind::K_BREAK
            | SyntaxKind::K_RETURN
            | SyntaxKind::K_FUNCTION
            | SyntaxKind::K_NOT
            | SyntaxKind::K_INDEX
            | SyntaxKind::K_ON
    )
}

/// Return whether `index` begins a declaration or rule on a later line.
///
/// A relation declaration, a rule head, and a top-level `for` look like
/// expressions at their first token; the exclusions keep them out of the key
/// clause.
fn starts_declaration_or_rule(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> bool {
    let Some((kind, _)) = tokens.get(index) else {
        return false;
    };
    match kind {
        SyntaxKind::T_AMP | SyntaxKind::K_FOR | SyntaxKind::K_FUNCTION | SyntaxKind::K_INDEX => {
            true
        }
        SyntaxKind::T_IDENT | SyntaxKind::K_ON => {
            identifier_is_followed_by_in(tokens, src, index)
                || path_ends_uppercase(tokens, src, index)
        }
        _ => false,
    }
}

/// Return whether the identifier at `index` is followed by `in`.
fn identifier_is_followed_by_in(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> bool {
    next_significant_index(tokens, src, index + 1)
        .and_then(|next| tokens.get(next))
        .is_some_and(|(kind, _)| *kind == SyntaxKind::K_IN)
}

/// Return whether the `::` path at `index` ends in an uppercase segment.
fn path_ends_uppercase(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> bool {
    let mut last_segment = index;
    while let Some(next) = next_path_segment(tokens, src, last_segment) {
        last_segment = next;
    }
    tokens
        .get(last_segment)
        .and_then(|(_, span)| token_text(src, span))
        .is_some_and(is_uc_name)
}

/// Follow one `::` step from `segment`, returning the next segment's index.
fn next_path_segment(tokens: &[(SyntaxKind, Span)], src: &str, segment: usize) -> Option<usize> {
    let separator = next_significant_index(tokens, src, segment + 1)?;
    if tokens.get(separator)?.0 != SyntaxKind::T_COLON_COLON {
        return None;
    }
    let next = next_significant_index(tokens, src, separator + 1)?;
    (tokens.get(next)?.0 == SyntaxKind::T_IDENT).then_some(next)
}

/// Return whether `kind` is trivia for clause scanning.
const fn is_trivia(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
}

/// Return the source text covered by `span`.
fn token_text<'a>(src: &'a str, span: &Span) -> Option<&'a str> { src.get(span.clone()) }

/// Return the zero-width span at the end of the source.
const fn eof_span(src: &str) -> Span { src.len()..src.len() }

#[cfg(test)]
mod tests;
