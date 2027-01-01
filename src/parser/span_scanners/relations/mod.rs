//! Scanner for relation declarations.
//!
//! Parses role/kind preambles, record and bracket bodies, ref markers, and
//! primary-key clause recovery before CST construction.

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

/// One relation declaration's scan outcome.
///
/// `end` is the accepted span's end, `None` when the declaration is rejected
/// and exposes no relation. `skip_from` marks an accepted but recovered suffix.
#[derive(Debug)]
struct ParsedRelation {
    end: Option<usize>,
    recovery_end: usize,
    error: Option<Simple<SyntaxKind>>,
    skip_from: Option<usize>,
}

impl ParsedRelation {
    /// A declaration that is accepted without recovery.
    const fn accepted(end: usize) -> Self {
        Self {
            end: Some(end),
            recovery_end: end,
            error: None,
            skip_from: None,
        }
    }

    /// A declaration exposed up to `body_end`, whose rejected suffix is
    /// skipped so rule scanning cannot reinterpret it.
    fn recoverable(body_end: usize, recovery_end: usize, message: &'static str) -> Self {
        Self {
            end: Some(body_end),
            recovery_end,
            error: Some(Simple::custom(body_end..recovery_end, message)),
            skip_from: Some(body_end),
        }
    }

    /// A declaration whose clause is rejected; no relation is exposed.
    const fn rejected(recovery_end: usize, error: Simple<SyntaxKind>) -> Self {
        Self {
            end: None,
            recovery_end,
            error: Some(error),
            skip_from: None,
        }
    }
}

/// Spans produced by one relation scan.
#[derive(Debug, Default)]
pub(crate) struct RelationScan {
    pub(crate) spans: Vec<Span>,
    pub(crate) skipped: Vec<Span>,
    pub(crate) errors: Vec<Simple<SyntaxKind>>,
}

/// Extract relation declaration spans without statement boundaries.
///
/// The orchestration calls this first, only for the rejected ranges, so the
/// statement prescan can step over text it cannot parse; it then repeats the
/// scan with those statements as boundaries.
pub(crate) fn collect_relation_spans(tokens: &[(SyntaxKind, Span)], src: &str) -> RelationScan {
    collect_relation_spans_with_boundaries(tokens, src, &[])
}

/// Extract relation declaration spans, skipping top-level `for` statements.
///
/// A statement's body can begin with a bare atom on its own line, which would
/// otherwise look like a relation declaration, so statement spans are skipped
/// wholesale. Their ends still count as line starts, because a declaration may
/// follow a statement on the same line.
///
/// A rejected declaration also contributes a skipped range, so later scanners
/// cannot reinterpret its tokens as an import or a rule.
pub(crate) fn collect_relation_spans_with_boundaries(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    statement_spans: &[Span],
) -> RelationScan {
    let mut st: State<'_> = State::new(tokens, src, Vec::new());
    let mut skipped = Vec::new();
    let mut context = RelationScanContext::default();
    let statement_ends: Vec<usize> = statement_spans.iter().map(|span| span.end).collect();

    let stream = TokenStream::new(tokens, src);
    while let Some(&(kind, ref span_ref)) = st.stream.peek() {
        let span = span_ref.clone();
        if let Some(statement) = statement_spans
            .iter()
            .find(|statement| statement.start <= span.start && span.start < statement.end)
        {
            st.stream.skip_until(statement.end);
            context.observe_until(&stream, st.stream.cursor());
            continue;
        }
        let skipped_range = if is_relation_candidate(kind) {
            handle_candidate(
                &mut st,
                &mut skipped,
                span,
                context.is_top_level_line_start(&statement_ends),
            )
        } else {
            st.stream.advance();
            None
        };
        if let Some(range) = skipped_range {
            context.skip_rejected(&range, src);
            context.observed = st.stream.cursor();
        }
        context.observe_until(&stream, st.stream.cursor());
    }

    let (spans, errors) = st.into_parts();
    RelationScan {
        spans,
        skipped,
        errors,
    }
}

fn handle_candidate(
    st: &mut State<'_>,
    skipped: &mut Vec<Span>,
    span: Span,
    is_top_level_line_start: bool,
) -> Option<Span> {
    if !is_top_level_line_start {
        st.stream.advance();
        return None;
    }

    let start = span.start;
    match parse_relation_decl(st.stream.tokens(), st.stream.src(), st.stream.cursor()) {
        Ok(Some(parsed)) => {
            let skip_span = skipped_range(&parsed, start);
            if let Some(end) = parsed.end {
                st.spans.push(start..end);
            }
            if let Some(error) = parsed.error {
                st.extra.push(error);
            }
            if let Some(skip_range) = skip_span.clone() {
                skipped.push(skip_range);
            }
            st.stream.skip_until(parsed.recovery_end);
            skip_span
        }
        Ok(None) => {
            st.stream.advance();
            None
        }
        Err(error) => {
            st.extra.push(*error);
            let recovery_end =
                TokenStream::new(st.stream.tokens(), st.stream.src()).line_end(st.stream.cursor());
            st.skip_line();
            Some(span.start..recovery_end)
        }
    }
}

/// Range to exclude from later scanners for `parsed`.
///
/// A recoverable relation skips only its rejected suffix. A rejected clause
/// skips the whole declaration, because its tokens belong to no CST node.
fn skipped_range(parsed: &ParsedRelation, start: usize) -> Option<Span> {
    parsed
        .skip_from
        .map(|from| from..parsed.recovery_end)
        .or_else(|| parsed.end.is_none().then_some(start..parsed.recovery_end))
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
    let is_rule =
        !saw_newline && tokens.get(next).is_some() && !starts_primary_key(tokens, src, next);
    *cursor = next;
    is_rule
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
    /// Index of the next token to observe.
    observed: usize,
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

    /// Observe every token before `end` that has not been seen yet.
    fn observe_until(&mut self, stream: &TokenStream<'_>, end: usize) {
        while self.observed < end {
            let Some((kind, span)) = stream.tokens().get(self.observed) else {
                break;
            };
            self.observe(*kind, span, stream.src());
            self.observed += 1;
        }
    }

    /// Reset statement tracking after rejecting a declaration.
    ///
    /// Rejected text belongs to no CST node, so its delimiters and tokens must
    /// not constrain the next declaration. A newline inside the rejected text
    /// still separates it from what follows; otherwise a newline or `;` after
    /// the rejected range is required.
    fn skip_rejected(&mut self, range: &Span, src: &str) {
        self.delimiters.clear();
        self.previous_non_trivia = Some(SyntaxKind::T_IDENT);
        self.saw_newline_since_non_trivia = src
            .get(range.clone())
            .is_some_and(|text| text.contains('\n'));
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

fn custom_error(span: &Span, message: &'static str) -> Simple<SyntaxKind> {
    Simple::custom(span.clone(), message)
}
