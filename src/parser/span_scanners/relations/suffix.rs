//! Primary-key suffix parsing and recovery for relation declarations.

use chumsky::error::Simple;

use super::{
    D_REL_004,
    D_REL_006,
    D_REL_007,
    D_REL_008,
    ParsedRelation,
    ScanResult,
    cursor::{
        adjust_stack,
        consume_text,
        current_span,
        parse_balanced_block,
        skip_trivia,
        skip_trivia_end,
        token_text_at,
    },
    preamble::RelationRole,
};
use crate::{
    Span,
    SyntaxKind,
    parser::{
        primary_key_clause::{BinderFault, binder_group, ends_expression, expression_start},
        span_scanners::{BodyForm, RelationSuffixContext},
        token_stream::TokenStream,
    },
};

/// A malformed clause plus the offset at which scanning resumes.
///
/// Recovery resumes at the end of the line containing the furthest clause
/// token so the rejected clause cannot leak tokens to the rule scanner.
struct ClauseError {
    error: Box<Simple<SyntaxKind>>,
    recovery_end: usize,
}

pub(super) fn parse_relation_suffix(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    mut cursor: usize,
    context: RelationSuffixContext,
) -> ScanResult<ParsedRelation> {
    let body_end = context.body_end;
    let mut trailing_end = skip_trivia_end(tokens, &mut cursor, body_end);

    if starts_bracket_wrapped_primary_key(tokens, src, cursor) {
        let mut has_content = true;
        let recovery_end = parse_balanced_block(
            &TokenStream::new(tokens, src),
            &mut cursor,
            SyntaxKind::T_RBRACKET,
            &mut has_content,
        )?;
        return Ok(ParsedRelation::recoverable(
            body_end,
            recovery_end,
            D_REL_008,
        ));
    }

    if !starts_primary_key(tokens, src, cursor) {
        return Ok(ParsedRelation::accepted(trailing_end));
    }

    let clause_end = match parse_primary_key_clause(tokens, src, &mut cursor) {
        Ok(end) => end,
        Err(err) => return Ok(ParsedRelation::rejected(err.recovery_end, *err.error)),
    };

    if context.body == BodyForm::Bracket {
        return Ok(ParsedRelation::recoverable(body_end, clause_end, D_REL_004));
    }

    if context.role != Some(RelationRole::Input) {
        return Ok(ParsedRelation::recoverable(body_end, clause_end, D_REL_006));
    }

    trailing_end = skip_trivia_end(tokens, &mut cursor, clause_end);
    Ok(ParsedRelation::accepted(trailing_end))
}

fn parse_primary_key_clause(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
) -> Result<usize, ClauseError> {
    let clause_start = *cursor;
    consume_keyword(tokens, src, cursor, "primary")?;
    skip_trivia(tokens, cursor);
    consume_keyword(tokens, src, cursor, "key")?;
    skip_trivia(tokens, cursor);

    let group = binder_group(tokens, src, *cursor)
        .map_err(|fault| clause_fault(tokens, src, clause_start, fault))?;
    *cursor = group.next;
    let Some(expression_index) = expression_start(tokens, src, group.next) else {
        return Err(ClauseError {
            error: Box::new(custom_error(&group.close, D_REL_007)),
            recovery_end: line_end_at(tokens, src, group.next),
        });
    };
    *cursor = expression_index;
    let clause_line_end = line_end_at(tokens, src, expression_index);
    // An unclosed delimiter runs to EOF, but only the clause's own line is
    // rejected; later declarations must survive.
    consume_opaque_primary_key_expr(tokens, src, cursor).map_err(|error| ClauseError {
        error,
        recovery_end: clause_line_end,
    })
}

/// Consume a clause keyword, mapping failures to clause recovery.
fn consume_keyword(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
    expected: &'static str,
) -> Result<usize, ClauseError> {
    consume_text(tokens, src, cursor, expected).map_err(|error| ClauseError {
        error,
        recovery_end: line_end_at(tokens, src, *cursor),
    })
}

/// Convert a binder-group fault into a diagnostic and recovery offset.
///
/// A fault's `next` may lie on the next declaration, because lookahead skips
/// trivia across a newline; recovery starts at the clause's own keyword and
/// ends at that keyword's line, so a later declaration survives.
fn clause_fault(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    clause_start: usize,
    fault: BinderFault,
) -> ClauseError {
    let recovery_end = line_end_at(tokens, src, clause_start);
    let error = match fault {
        // The group never closes, so it has no anchor of its own.
        BinderFault::Unclosed => Simple::custom(src.len()..src.len(), "unclosed ')'"),
        BinderFault::MissingOpen { anchor, .. }
        | BinderFault::Malformed { anchor, .. }
        | BinderFault::NonLc { anchor, .. } => custom_error(&anchor, D_REL_007),
    };
    ClauseError {
        error: Box::new(error),
        recovery_end,
    }
}

/// Return the end of the line containing the token at `index`.
fn line_end_at(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> usize {
    TokenStream::new(tokens, src).line_end(index)
}

fn consume_opaque_primary_key_expr(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
) -> ScanResult<usize> {
    let mut stack = Vec::new();
    let mut end = current_span(tokens, src, *cursor).start;

    while let Some((kind, span)) = tokens.get(*cursor) {
        if stack.is_empty() && ends_expression(*kind, src, span) {
            break;
        }
        adjust_stack(*kind, &mut stack);
        end = span.end;
        *cursor += 1;
    }

    if stack.is_empty() {
        Ok(end)
    } else {
        Err(Box::new(Simple::custom(
            current_span(tokens, src, *cursor),
            D_REL_007,
        )))
    }
}

pub(super) fn starts_primary_key(tokens: &[(SyntaxKind, Span)], src: &str, cursor: usize) -> bool {
    token_text_at(tokens, src, cursor) == Some("primary")
}

fn starts_bracket_wrapped_primary_key(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: usize,
) -> bool {
    if !matches!(tokens.get(cursor), Some((SyntaxKind::T_LBRACKET, _))) {
        return false;
    }
    let mut next = cursor + 1;
    skip_trivia(tokens, &mut next);
    token_text_at(tokens, src, next) == Some("primary")
}

fn custom_error(span: &Span, message: &'static str) -> Simple<SyntaxKind> {
    Simple::custom(span.clone(), message)
}
