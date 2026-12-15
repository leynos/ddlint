//! Scanner for relation declarations.
//!
//! Parses relation declarations before CST construction, including role/kind
//! preambles, record and bracket body forms, ref markers, and primary-key
//! clause recovery.

mod cursor;
mod preamble;
mod suffix;

use chumsky::error::Simple;

use crate::{
    Span,
    SyntaxKind,
    parser::{diagnostics::DiagnosticCode, token_stream::TokenStream},
};

const D_REL_004: &str = DiagnosticCode::RelationBracketPrimaryKey.message_text();
const D_REL_005: &str = DiagnosticCode::RelationInvalidBracketElementType.message_text();
const D_REL_006: &str = DiagnosticCode::RelationPrimaryKeyOnNonInput.message_text();
const D_REL_007: &str = DiagnosticCode::RelationMalformedPrimaryKey.message_text();
const D_REL_008: &str = DiagnosticCode::RelationBracketWrappedPrimaryKey.message_text();

use cursor::{
    adjust_stack,
    consume_kind,
    current_span,
    is_trivia,
    parse_balanced_block,
    skip_trivia,
    token_text,
};
pub(super) use preamble::RelationRole;
use preamble::parse_preamble;
use suffix::{parse_relation_suffix, starts_primary_key};

use super::{BodyForm, RelationSuffixContext, utils::State};

pub(super) type ScanResult<T> = Result<T, Box<Simple<SyntaxKind>>>;

#[derive(Debug)]
struct ParsedRelation {
    end: usize,
    recovery_end: usize,
    error: Option<Simple<SyntaxKind>>,
}

/// Extract relation declaration spans from the token stream.
///
/// * `tokens` - Slice of `(SyntaxKind, Span)` pairs representing the tokenised source.
/// * `src` - Source string used for span slicing and diagnostic context.
///
/// Returns `(Vec<Span>, Vec<Simple<SyntaxKind>>)` containing collected spans and any parse errors.
#[cfg(test)]
pub(crate) fn collect_relation_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
) -> (Vec<Span>, Vec<Simple<SyntaxKind>>) {
    collect_relation_spans_with_boundaries(tokens, src, &[])
}

/// Extract relation declaration spans, skipping top-level `for` statements.
///
/// A statement's body can begin with a bare atom on its own line, which would
/// otherwise look like a relation declaration, so statement spans are skipped
/// wholesale. Their ends still count as line starts, because a declaration may
/// follow a statement on the same line.
pub(crate) fn collect_relation_spans_with_boundaries(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    statement_spans: &[Span],
) -> (Vec<Span>, Vec<Simple<SyntaxKind>>) {
    let mut st: State<'_> = State::new(tokens, src, Vec::new());
    let mut context = RelationScanContext::default();
    let mut observed = 0usize;
    let statement_ends: Vec<usize> = statement_spans.iter().map(|span| span.end).collect();

    while let Some(&(kind, ref span_ref)) = st.stream.peek() {
        let span = span_ref.clone();
        if let Some(statement) = statement_spans
            .iter()
            .find(|statement| statement.start <= span.start && span.start < statement.end)
        {
            st.stream.skip_until(statement.end);
            observe_scanned_tokens(
                &mut context,
                &TokenStream::new(tokens, src),
                &mut observed,
                st.stream.cursor(),
            );
            continue;
        }
        if is_relation_candidate(kind) {
            handle_candidate(
                &mut st,
                span,
                context.is_top_level_line_start(&statement_ends),
            );
        } else {
            st.stream.advance();
        }
        observe_scanned_tokens(
            &mut context,
            &TokenStream::new(tokens, src),
            &mut observed,
            st.stream.cursor(),
        );
    }

    st.into_parts()
}

fn handle_candidate(st: &mut State<'_>, span: Span, is_top_level_line_start: bool) {
    if !is_top_level_line_start {
        st.stream.advance();
        return;
    }

    let start = span.start;
    match parse_relation_decl(st.stream.tokens(), st.stream.src(), st.stream.cursor()) {
        Ok(Some(parsed)) => {
            st.spans.push(start..parsed.end);
            if let Some(error) = parsed.error {
                st.extra.push(error);
            }
            st.stream.skip_until(parsed.recovery_end);
        }
        Ok(None) => st.stream.advance(),
        Err(error) => {
            st.extra.push(*error);
            st.skip_line();
        }
    }
}

fn parse_relation_decl(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    mut cursor: usize,
) -> ScanResult<Option<ParsedRelation>> {
    let preamble = parse_preamble(tokens, &mut cursor)?;
    skip_trivia(tokens, &mut cursor);

    if matches!(tokens.get(cursor), Some((SyntaxKind::T_AMP, _))) {
        cursor += 1;
        skip_trivia(tokens, &mut cursor);
    }

    consume_kind(tokens, src, &mut cursor, SyntaxKind::T_IDENT)?;
    skip_trivia(tokens, &mut cursor);

    let Some((body_open, _)) = tokens.get(cursor) else {
        return Ok(None);
    };
    let body = match body_open {
        SyntaxKind::T_LPAREN => BodyForm::Record,
        SyntaxKind::T_LBRACKET => BodyForm::Bracket,
        _ => return Ok(None),
    };
    let body_end = parse_body(tokens, src, &mut cursor, body)?;

    let has_preamble = preamble.role.is_some() || preamble.has_kind;
    if is_bare_rule_or_fact(tokens, src, &mut cursor, has_preamble) {
        return Ok(None);
    }

    let context = RelationSuffixContext {
        role: preamble.role,
        body,
        body_end,
    };
    parse_relation_suffix(tokens, src, cursor, context).map(Some)
}

fn parse_body(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
    body: BodyForm,
) -> ScanResult<usize> {
    let close = match body {
        BodyForm::Record => SyntaxKind::T_RPAREN,
        BodyForm::Bracket => SyntaxKind::T_RBRACKET,
    };
    let mut has_element = body == BodyForm::Record;
    let end = parse_balanced_block(
        &TokenStream::new(tokens, src),
        cursor,
        close,
        &mut has_element,
    )?;
    if body == BodyForm::Bracket && !has_element {
        return Err(Box::new(custom_error(
            &current_span(tokens, src, *cursor),
            D_REL_005,
        )));
    }
    // Keep trailing trivia: the newline after the body must stay visible to
    // `is_bare_rule_or_fact` so newline-separated declarations stay distinct.
    Ok(end)
}

fn is_bare_rule_or_fact(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
    has_preamble: bool,
) -> bool {
    if has_preamble {
        return false;
    }

    let mut next = *cursor;
    let saw_newline = skip_trivia_and_check_newline(tokens, src, &mut next);
    if tokens.get(next).is_none() || starts_primary_key(tokens, src, next) {
        *cursor = next;
        return false;
    }
    if saw_newline {
        return false;
    }

    *cursor = next;
    true
}

fn skip_trivia_and_check_newline(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    cursor: &mut usize,
) -> bool {
    let mut saw_newline = false;
    while let Some((kind, span)) = tokens.get(*cursor) {
        if !is_trivia(*kind) {
            break;
        }
        saw_newline |= token_text(src, span).is_some_and(|text| text.contains('\n'));
        *cursor += 1;
    }
    saw_newline
}

#[derive(Default)]
struct RelationScanContext {
    delimiters: Vec<SyntaxKind>,
    previous_non_trivia: Option<SyntaxKind>,
    previous_non_trivia_end: usize,
    saw_newline_since_non_trivia: bool,
}

impl RelationScanContext {
    fn is_top_level_line_start(&self, statement_ends: &[usize]) -> bool {
        let after_statement = statement_ends.contains(&self.previous_non_trivia_end);
        self.delimiters.is_empty()
            && self.previous_non_trivia.is_none_or(|previous| {
                // A `;` terminates the enclosing statement, so the next
                // declaration may start on the same line. A top-level `for`
                // statement ends without a separator, so its end is a boundary
                // too. Otherwise a newline must separate statements.
                (after_statement
                    || self.saw_newline_since_non_trivia
                    || previous == SyntaxKind::T_SEMI)
                    && !matches!(
                        previous,
                        SyntaxKind::K_ON
                            | SyntaxKind::T_COLON
                            | SyntaxKind::T_COMMA
                            | SyntaxKind::T_IMPLIES
                    )
            })
    }

    fn observe(&mut self, kind: SyntaxKind, span: &Span, src: &str) {
        if is_trivia(kind) {
            self.saw_newline_since_non_trivia |=
                token_text(src, span).is_some_and(|text| text.contains('\n'));
            return;
        }

        adjust_stack(kind, &mut self.delimiters);
        self.previous_non_trivia = Some(kind);
        self.previous_non_trivia_end = span.end;
        self.saw_newline_since_non_trivia = false;
    }
}

const fn is_relation_candidate(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::K_INPUT
            | SyntaxKind::K_OUTPUT
            | SyntaxKind::K_RELATION
            | SyntaxKind::K_STREAM
            | SyntaxKind::K_MULTISET
            | SyntaxKind::T_AMP
            | SyntaxKind::T_IDENT
    )
}

fn observe_scanned_tokens(
    context: &mut RelationScanContext,
    stream: &TokenStream<'_>,
    observed: &mut usize,
    end: usize,
) {
    while *observed < end {
        let Some((kind, span)) = stream.tokens().get(*observed) else {
            break;
        };
        context.observe(*kind, span, stream.src());
        *observed += 1;
    }
}

fn custom_error(span: &Span, message: &'static str) -> Simple<SyntaxKind> {
    Simple::custom(span.clone(), message)
}
