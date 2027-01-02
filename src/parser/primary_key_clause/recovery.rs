//! Where a rejected primary-key clause stops hiding tokens.
//!
//! A malformed clause is rejected as a unit, but it must not swallow the
//! declarations that follow it. This module owns the recovery boundary so the
//! span scanner has one rule to apply, and it shares the declaration test with
//! the expression-start heuristic: a token that begins the next declaration is
//! never the key expression and never part of the rejected range.

use crate::{
    Span,
    SyntaxKind,
    parser::{
        ident_case::is_uc_name,
        primary_key_clause::{next_significant_index, token_text},
        span_scanners::starts_declaration,
        token_stream::TokenStream,
    },
};

/// Return the offset where a rejected clause's recovery must stop.
///
/// Recovery never swallows a later declaration. It ends at the first line
/// after `from` whose first token begins a declaration or rule, which keeps
/// `output relation Good(…)` and `import foo` visible after a malformed clause.
/// A clause may legitimately span lines — an expression on its own line, a
/// multi-line string, a block comment — so a line that continues the clause is
/// skipped rather than treated as the end.
///
/// When no such line exists, recovery ends at the end of the line containing
/// `pointer`, the furthest token the failed parse reached. It never ends before
/// `from`, so at least the clause itself is rejected.
///
/// # Examples
///
/// ```rust,ignore
/// let src = "primary key (x\nimport foo";
/// let tokens = tokenize_with_trivia(src);
/// assert_eq!(recovery_end(&tokens, src, 0, 0), 15, "stops at the import");
/// ```
pub(crate) fn recovery_end(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    from: usize,
    pointer: usize,
) -> usize {
    let stream = TokenStream::new(tokens, src);
    // A fault's lookahead can cross a newline and land on the next
    // declaration, so a pointer past the clause's own line must not extend
    // recovery over it.
    let own_line_end = stream.line_end(from);
    let start = if tokens
        .get(pointer)
        .is_some_and(|(_, span)| span.start >= own_line_end)
    {
        from
    } else {
        pointer
    };
    let mut line_end = stream.line_end(start);
    while let Some((index, kind, span)) = first_token_after(tokens, src, line_end) {
        if starts_declaration_or_rule(tokens, src, index) || starts_declaration(kind) {
            return span.start.max(from);
        }
        line_end = span.end;
    }
    src.len().max(from)
}

/// Return the first non-trivia token after `offset`: its index, kind, and span.
fn first_token_after(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    offset: usize,
) -> Option<(usize, SyntaxKind, Span)> {
    let next = tokens.partition_point(|(_, span)| span.end <= offset);
    let index = next_significant_index(tokens, src, next)?;
    tokens
        .get(index)
        .map(|(kind, span)| (index, *kind, span.clone()))
}

/// Return whether `index` begins a declaration or rule on a later line.
///
/// A relation declaration, a rule head, and a top-level `for` look like
/// expressions at their first token; the exclusions keep them out of the key
/// clause.
pub(super) fn starts_declaration_or_rule(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    index: usize,
) -> bool {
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
