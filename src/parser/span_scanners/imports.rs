//! Scanner for import statement spans.
//!
//! Parses `import` declarations, records their spans, and reports malformed
//! imports while skipping invalid lines to keep later passes aligned.
//!
//! Upstream `Parse.hs` reads an import as an optional alias over a
//! `::`-separated `modname`; an alias may use any case and may be scoped. A
//! trailing `::`, a bare `as`, and a keyword alias are errors.

use chumsky::error::Simple;

use super::utils::State;
use crate::{Span, SyntaxKind};

/// Boxed scanner error; `Simple::<SyntaxKind>` is too large to return bare.
type ImportError = Box<Simple<SyntaxKind>>;

/// Scan import statements and record their spans.
pub(crate) fn collect_import_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
) -> (Vec<Span>, Vec<Simple<SyntaxKind>>) {
    let mut st: State<'_> = State::new(tokens, src, Vec::new());
    let mut index = 0usize;

    while let Some((kind, span)) = tokens.get(index) {
        if *kind == SyntaxKind::K_IMPORT {
            match parse_import(tokens, src, index) {
                Ok(end) => {
                    st.spans.push(span.start..end);
                    st.stream.skip_until(end);
                }
                Err(error) => {
                    st.extra.push(*error);
                    st.skip_line();
                }
            }
            index = st.stream.cursor();
        } else {
            st.stream.advance();
            index += 1;
        }
    }

    st.into_parts()
}

/// Parse the import at `index`, returning the end offset of the statement.
pub(crate) fn parse_import(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    index: usize,
) -> Result<usize, ImportError> {
    let mut cursor = index + 1;
    cursor = parse_path(tokens, cursor)?;

    let mut probe = cursor;
    skip_trivia(tokens, &mut probe);
    if token_kind(tokens, probe) == Some(SyntaxKind::K_AS) {
        cursor = probe + 1;
        cursor = parse_path(tokens, cursor)?;
    }

    finish_statement(tokens, src, cursor)
}

/// Parse a `::`-separated module path, returning the index after it.
///
/// A trailing `::` is an error, so a path is never silently truncated.
fn parse_path(tokens: &[(SyntaxKind, Span)], cursor: usize) -> Result<usize, ImportError> {
    let mut last = require_identifier(tokens, cursor)?;
    loop {
        let mut probe = last + 1;
        skip_trivia(tokens, &mut probe);
        if token_kind(tokens, probe) != Some(SyntaxKind::T_COLON_COLON) {
            return Ok(last + 1);
        }
        last = require_identifier(tokens, probe + 1)?;
    }
}

/// Require an identifier at the next significant position.
///
/// Upstream reads imports as whitespace-separated syntax, so trivia may contain
/// newlines and a path or alias can continue on the next line.
fn require_identifier(tokens: &[(SyntaxKind, Span)], cursor: usize) -> Result<usize, ImportError> {
    let mut index = cursor;
    skip_trivia(tokens, &mut index);
    match tokens.get(index) {
        Some((SyntaxKind::T_IDENT, _)) => Ok(index),
        Some((_, span)) => Err(Box::new(Simple::custom(
            span.clone(),
            "expected identifier",
        ))),
        None => Err(Box::new(Simple::custom(
            eof_span(tokens),
            "expected identifier",
        ))),
    }
}

/// Consume the end of the import statement at `cursor`.
///
/// Accepts an optional `;`, inline trivia, a newline-bearing trivia token, a
/// declaration, or a rule starting on the same line.
fn finish_statement(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    mut cursor: usize,
) -> Result<usize, ImportError> {
    let mut end = end_of_previous(tokens, cursor);
    skip_inline_trivia(tokens, src, &mut cursor);
    end = end.max(end_of_previous(tokens, cursor));

    if token_kind(tokens, cursor) == Some(SyntaxKind::T_SEMI) {
        end = tokens.get(cursor).map_or(end, |(_, span)| span.end);
        cursor += 1;
        skip_inline_trivia(tokens, src, &mut cursor);
        end = end.max(end_of_previous(tokens, cursor));
        // A statement-level `;` ends the import, so a declaration that follows
        // on the same line belongs to the next scanner.
        return Ok(end);
    }

    let Some((kind, span)) = tokens.get(cursor) else {
        return Ok(end);
    };
    // Upstream reads declarations with `many`: a declaration or rule may follow
    // on the same line without a separator.
    if starts_declaration(*kind) || starts_rule(tokens, cursor) {
        return Ok(end);
    }
    if is_trivia(*kind) && token_contains_newline(src, span) {
        return Ok(span.end);
    }
    Err(Box::new(Simple::custom(
        span.clone(),
        "unexpected token in import",
    )))
}

/// Return whether a rule head begins at `cursor`: an identifier-led atom whose
/// next significant token opens a rule, so `import foo bar` stays an error.
fn starts_rule(tokens: &[(SyntaxKind, Span)], cursor: usize) -> bool {
    if token_kind(tokens, cursor) != Some(SyntaxKind::T_IDENT) {
        return false;
    }
    let mut probe = cursor + 1;
    skip_trivia(tokens, &mut probe);
    if token_kind(tokens, probe) != Some(SyntaxKind::T_LPAREN) {
        return false;
    }
    let mut depth = 0usize;
    for (kind, _) in tokens.get(probe..).unwrap_or_default() {
        probe += 1;
        match kind {
            SyntaxKind::T_LPAREN | SyntaxKind::T_LBRACKET | SyntaxKind::T_LBRACE => depth += 1,
            SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACKET | SyntaxKind::T_RBRACE => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    break;
                }
            }
            _ => {}
        }
    }
    skip_trivia(tokens, &mut probe);
    token_kind(tokens, probe) == Some(SyntaxKind::T_IMPLIES)
}

/// Return whether `kind` starts a declaration, an attribute, or a statement.
///
/// Upstream's `decl` accepts any of these after an import on the same line.
pub(crate) const fn starts_declaration(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_HASH
            | SyntaxKind::K_IMPORT
            | SyntaxKind::K_EXTERN
            | SyntaxKind::K_FUNCTION
            | SyntaxKind::K_TYPE
            | SyntaxKind::K_TYPEDEF
            | SyntaxKind::K_FOR
            | SyntaxKind::K_TRANSFORMER
            | SyntaxKind::K_INPUT
            | SyntaxKind::K_OUTPUT
            | SyntaxKind::K_RELATION
            | SyntaxKind::K_STREAM
            | SyntaxKind::K_MULTISET
            | SyntaxKind::K_INDEX
            | SyntaxKind::K_APPLY
    )
}

/// Skip all trivia, including newlines.
fn skip_trivia(tokens: &[(SyntaxKind, Span)], cursor: &mut usize) {
    while let Some((kind, _)) = tokens.get(*cursor) {
        if !is_trivia(*kind) {
            break;
        }
        *cursor += 1;
    }
}

/// Skip trivia that stays on the current line.
fn skip_inline_trivia(tokens: &[(SyntaxKind, Span)], src: &str, cursor: &mut usize) {
    while let Some((kind, span)) = tokens.get(*cursor) {
        if !is_trivia(*kind) || token_contains_newline(src, span) {
            break;
        }
        *cursor += 1;
    }
}

/// Return the kind at `cursor`, if any.
fn token_kind(tokens: &[(SyntaxKind, Span)], cursor: usize) -> Option<SyntaxKind> {
    tokens.get(cursor).map(|(kind, _)| *kind)
}

/// Return whether the token span contains a newline.
fn token_contains_newline(src: &str, span: &Span) -> bool {
    src.get(span.clone())
        .is_some_and(|text| text.contains('\n'))
}

/// Return the end offset of the token before `cursor`, or zero.
fn end_of_previous(tokens: &[(SyntaxKind, Span)], cursor: usize) -> usize {
    cursor
        .checked_sub(1)
        .and_then(|previous| tokens.get(previous))
        .map_or(0, |(_, span)| span.end)
}

/// Return whether `kind` is trivia for import scanning.
const fn is_trivia(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
}

/// Return the zero-width span at the end of the input.
fn eof_span(tokens: &[(SyntaxKind, Span)]) -> Span {
    let end = tokens.last().map_or(0, |(_, span)| span.end);
    end..end
}
