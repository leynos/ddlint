//! Scanner for rule declarations and embedded expressions.
//!
//! Handles rule statements, control flow, and expression span collection while
//! respecting exclusions produced by other scanners.

use chumsky::prelude::*;

use super::utils::State;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::rule_head::parse_rule_heads,
        expression::TopLevelStatement,
        expression_span::{ExpressionError, rule_body_literal_spans, validate_expression},
        lexer_helpers::{atom, balanced_block, inline_ws},
    },
};

#[path = "rules_assign.rs"]
mod assign;
#[path = "rules_support.rs"]
mod support;

use assign::assignment_statement;
use support::is_at_line_start;

fn rule_decl() -> impl Parser<SyntaxKind, Span, Error = Simple<SyntaxKind>> {
    let ws = inline_ws().repeated().ignored();

    let atom_p = atom();

    let statement = rule_statement(ws.clone());

    let body = statement
        .separated_by(just(SyntaxKind::T_COMMA).padded_by(ws.clone()))
        .allow_trailing()
        .at_least(1)
        .ignored();

    let head_tail_token = choice((
        balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN),
        balanced_block(SyntaxKind::T_LBRACE, SyntaxKind::T_RBRACE),
        balanced_block(SyntaxKind::T_LBRACKET, SyntaxKind::T_RBRACKET),
        filter(|kind: &SyntaxKind| {
            !matches!(
                kind,
                SyntaxKind::T_COMMA | SyntaxKind::T_DOT | SyntaxKind::T_IMPLIES
            )
        })
        .ignored()
        .padded_by(ws.clone()),
    ))
    .ignored();

    let location = just(SyntaxKind::T_AT)
        .padded_by(ws.clone())
        .then(head_tail_token.repeated().at_least(1))
        .ignored();

    let delay_marker = just(SyntaxKind::T_MINUS)
        .padded_by(ws.clone())
        .then_ignore(just(SyntaxKind::T_LT).padded_by(ws.clone()))
        .then_ignore(just(SyntaxKind::T_NUMBER).padded_by(ws.clone()))
        .then_ignore(just(SyntaxKind::T_GT))
        .ignored();

    let head_lhs = atom_p
        .clone()
        .then(location.or_not())
        .then(delay_marker.or_not())
        .ignored();

    let heads = head_lhs
        .separated_by(just(SyntaxKind::T_COMMA).padded_by(ws.clone()))
        .at_least(1)
        .ignored();

    heads
        .then(
            just(SyntaxKind::T_IMPLIES)
                .padded_by(ws.clone())
                .ignore_then(body)
                .or_not(),
        )
        .padded_by(ws.clone())
        .then_ignore(just(SyntaxKind::T_DOT))
        .padded_by(ws)
        .map_with_span(|_, sp: Span| sp)
}

pub(super) fn rule_statement(
    ws_parser: impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone + 'static,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    recursive(|stmt| {
        let ws = ws_parser.clone();
        let pad = |p: BoxedParser<'static, SyntaxKind, (), Simple<SyntaxKind>>| {
            p.padded_by(ws.clone()).boxed()
        };

        let skip_stmt = just(SyntaxKind::K_SKIP).ignored().boxed();
        let atom_stmt = atom().boxed();

        let condition = balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN)
            .or(filter(|kind: &SyntaxKind| *kind != SyntaxKind::T_LBRACE)
                .ignored()
                .repeated()
                .at_least(1)
                .ignored())
            .boxed();

        let if_stmt = just(SyntaxKind::K_IF)
            .then_ignore(pad(condition.clone()))
            .then(pad(stmt.clone().boxed()))
            .then(
                just(SyntaxKind::K_ELSE)
                    .then_ignore(ws.clone())
                    .ignore_then(stmt.clone())
                    .or_not(),
            )
            .ignored()
            .boxed();

        let header_expr = for_header(ws.clone());

        let for_stmt = just(SyntaxKind::K_FOR)
            .then_ignore(pad(header_expr.boxed()))
            .then(pad(stmt.clone().boxed()))
            .ignored()
            .boxed();

        let expr_token = choice((
            // A scoped name such as `y.f` is one term; the generic token loop
            // below stops at every dot, so consume the whole name first.
            atom_stmt.clone(),
            balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN),
            balanced_block(SyntaxKind::T_LBRACE, SyntaxKind::T_RBRACE),
            balanced_block(SyntaxKind::T_LBRACKET, SyntaxKind::T_RBRACKET),
            // Keywords that begin or continue statement structure end an
            // expression statement. `else` belongs here with `if`: if the
            // general loop consumed it, `if (c) a else b` would swallow its
            // else branch into the then-branch expression, leaving the
            // enclosing `if` with nothing to bind.
            filter(|kind: &SyntaxKind| {
                !matches!(
                    kind,
                    SyntaxKind::T_COMMA
                        | SyntaxKind::T_DOT
                        | SyntaxKind::K_IF
                        | SyntaxKind::K_FOR
                        | SyntaxKind::K_SKIP
                        | SyntaxKind::K_ELSE
                )
            })
            .ignored()
            .padded_by(ws.clone()),
        ));
        let expr_stmt = expr_token.repeated().at_least(1).ignored();

        let assign_stmt = assignment_statement(ws.clone(), stmt.clone().boxed());

        // Keep `expr_stmt` before `atom_stmt` so general expressions (including
        // aggregations) win over the more restrictive atom grammar. This
        // ordering guards future refactors from silently changing rule-body
        // semantics.
        //
        // A statement that starts with `{` is an expression statement, not a
        // separate block alternative: `expr_stmt` keeps consuming operators
        // after the brace group, so `{ x } + 2` stays one term instead of
        // ending the rule body at `}`.
        choice((
            for_stmt,
            if_stmt,
            skip_stmt,
            assign_stmt,
            expr_stmt,
            atom_stmt,
        ))
        .padded_by(ws.clone())
        .ignored()
    })
}

fn for_header(
    ws: impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    just(SyntaxKind::T_LPAREN)
        .padded_by(ws.clone())
        .ignore_then(for_binding_complete(ws.clone()))
        .then_ignore(just(SyntaxKind::T_RPAREN))
        .padded_by(ws)
        .ignored()
}

fn for_binding_complete(
    ws: impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    let nested = choice((
        balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN),
        balanced_block(SyntaxKind::T_LBRACKET, SyntaxKind::T_RBRACKET),
        balanced_block(SyntaxKind::T_LBRACE, SyntaxKind::T_RBRACE),
    ));

    let binding_token = nested.clone().or(filter(|kind: &SyntaxKind| {
        matches!(
            kind,
            SyntaxKind::T_IDENT
                | SyntaxKind::K_UNDERSCORE
                | SyntaxKind::T_COMMA
                | SyntaxKind::T_COLON
                | SyntaxKind::T_COLON_COLON
                | SyntaxKind::T_DOT
                | SyntaxKind::T_AT
                | SyntaxKind::T_HASH
                | SyntaxKind::T_NUMBER
                | SyntaxKind::T_STRING
                | SyntaxKind::T_APOSTROPHE
        )
    })
    .ignored());

    let header_token =
        nested.or(filter(|kind: &SyntaxKind| *kind != SyntaxKind::T_RPAREN).ignored());

    binding_token
        .padded_by(ws.clone())
        .repeated()
        .at_least(1)
        .then_ignore(just(SyntaxKind::K_IN).padded_by(ws.clone()))
        .then(header_token.padded_by(ws).repeated().at_least(1))
        .ignored()
}

/// Parse a rule declaration that starts at a logical line boundary.
///
/// `at_boundary` is decided by the caller so a statement's end can count as a
/// boundary, letting a rule follow a top-level statement on the same line.
fn parse_rule_at_line_start(
    st: &mut State<'_>,
    span: Span,
    exprs: &mut Vec<Span>,
    at_boundary: bool,
) {
    if !at_boundary {
        st.stream.advance();
        return;
    }

    let start_idx = st.stream.cursor();
    let parser = rule_decl();
    let (maybe_rule_span, parse_errors) = st.parse_span(parser, span.start);

    let Some(rule_span) = maybe_rule_span else {
        st.extra.extend(parse_errors);
        let end = st.stream.line_end(st.stream.cursor());
        st.stream.skip_until(end);
        return;
    };

    let end = rule_span.end;
    st.spans.push(rule_span.clone());

    if let Some(text) = st.stream.src().get(rule_span.clone())
        && let Err(errs) = parse_rule_heads(text, rule_span.start)
    {
        st.extra.extend(errs);
    }

    for literal_span in rule_body_literal_spans(st.stream.tokens(), start_idx, end) {
        if let Err(err) = validate_expression(st.stream.src(), literal_span.clone()) {
            match err {
                ExpressionError::Parse(errs) => {
                    st.extra.extend(errs);
                }
                ExpressionError::OutOfBounds { span: sp } => {
                    st.extra
                        .push(Simple::custom(sp, "expression span out of bounds"));
                }
            }
        }
        exprs.push(literal_span);
    }

    st.stream.skip_until(end);
}

/// Advance `exclude_idx` past exclusions ending before `span`, then return
/// the end of an exclusion overlapping `span`, if any.
fn overlapping_exclusion_end(
    exclusions: &[Span],
    exclude_idx: &mut usize,
    span: &Span,
) -> Option<usize> {
    while let Some(ex) = exclusions.get(*exclude_idx) {
        if ex.end > span.start {
            break;
        }
        *exclude_idx += 1;
    }
    let ex = exclusions.get(*exclude_idx)?;
    let overlaps = span.start < ex.end && ex.start < span.end;
    overlaps.then_some(ex.end)
}

/// Everything one rules scan produces.
pub(crate) struct RuleScan {
    /// Rule declaration spans, in source order.
    pub(crate) spans: Vec<Span>,
    /// Rule-body expression spans, in source order.
    pub(crate) expressions: Vec<Span>,
    /// Scanner diagnostics.
    pub(crate) errors: Vec<Simple<SyntaxKind>>,
}

/// The recorded statement that starts at `start`, if any.
///
/// Statements are recorded in source order, so the lookup is a binary search.
fn recorded_statement(
    statements: &[TopLevelStatement],
    start: usize,
) -> Option<&TopLevelStatement> {
    debug_assert!(
        statements.windows(2).all(|window| match window {
            [first, second] => first.span.start <= second.span.start,
            _ => true,
        }),
        "statements must be sorted by start offset"
    );
    statements
        .binary_search_by_key(&start, |statement| statement.span.start)
        .ok()
        .and_then(|position| statements.get(position))
}

/// Collect rule spans, skipping the extents of already parsed statements.
///
/// `statements` were parsed before the other scanners ran so their ends could
/// act as line boundaries. A statement's tokens are skipped here rather than
/// scanned as rules, and the token after a statement counts as a line start so
/// a declaration on the same line is still found.
pub(crate) fn collect_rule_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    exclusions: &[Span],
    statements: &[TopLevelStatement],
) -> RuleScan {
    debug_assert!(
        exclusions
            .windows(2)
            .all(|w| matches!((w.first(), w.get(1)), (Some(a), Some(b)) if a.end <= b.start)),
        "exclusions must be sorted, non-overlapping, and merged"
    );
    let mut st = State::new(tokens, src, Vec::new());
    let mut expr_spans = Vec::new();
    let mut statement_boundary_pending = false;

    let mut exclude_idx = 0usize;

    while let Some(&(kind, ref span_ref)) = st.stream.peek() {
        let span = span_ref.clone();

        if matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT) {
            st.stream.advance();
            continue;
        }

        if let Some(statement) = recorded_statement(statements, span.start) {
            st.stream.skip_until(statement.span.end.max(span.end));
            statement_boundary_pending = statement.tree.is_some();
            continue;
        }

        if let Some(end) = overlapping_exclusion_end(exclusions, &mut exclude_idx, &span) {
            st.stream.skip_until(end);
            statement_boundary_pending = false;
            continue;
        }

        let boundary = is_at_line_start(&st, &span) || statement_boundary_pending;
        statement_boundary_pending = false;
        match kind {
            SyntaxKind::T_IDENT | SyntaxKind::T_IMPLIES | SyntaxKind::T_AMP => {
                parse_rule_at_line_start(&mut st, span, &mut expr_spans, boundary);
            }
            _ => st.stream.advance(),
        }
    }

    let (spans, errors) = st.into_parts();
    RuleScan {
        spans,
        expressions: expr_spans,
        errors,
    }
}
