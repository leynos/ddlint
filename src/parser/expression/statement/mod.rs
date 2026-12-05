//! Parsing of top-level `for` statements into a private statement tree.
//!
//! Upstream's `decl` parses one statement and lowers it through
//! `convertStatement`, keeping no statement in the syntax tree. The same split
//! applies here: the rules scanner finds a line-initial `for`, this module
//! parses the statement over a significant-token slice and reports its extent,
//! and [`crate::parser::top_level_for`] lowers the tree into semantic rules.
//!
//! The parser is structural rather than speculative for everything except the
//! assignment form. Delimiters, the header's `if`, and an assignment's `in`
//! are located by scanning at depth zero, and each expression slot is parsed
//! over an exact token range. That keeps a statement's extent equal to the end
//! of its last token, so a declaration on the same line is scanned normally.

mod assignment;
mod block;
pub(super) mod delimiter;
mod dispatch;
mod header;
mod model;
mod prescan;

use chumsky::error::Simple;
pub(crate) use model::{MatchArmStatement, Statement, StatementTerm, TopLevelStatement};
pub(crate) use prescan::parse_top_level_statements;

use super::pratt::Pratt;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{Expr, Pattern},
        error_messages::STATEMENT_DEPTH_ERROR,
        pattern::parse_pattern,
        span_utils::shift_errors,
    },
};

/// Maximum nesting of statement bodies.
///
/// Matches the expression depth cap so a generated program cannot overflow the
/// stack through either grammar.
const MAX_STATEMENT_DEPTH: usize = 256;

/// Parse one top-level statement starting at `tokens[start]`, which must be
/// the `for` keyword.
///
/// `limit` bounds the tokens the statement may consume; the scanner passes the
/// index of the first token that belongs to a span claimed by another scanner.
pub(crate) fn parse_top_level_statement(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    start: usize,
    limit: usize,
) -> TopLevelStatement {
    let Some((_, first_span)) = tokens.get(start) else {
        return TopLevelStatement {
            span: src.len()..src.len(),
            tree: None,
            diagnostics: Vec::new(),
        };
    };
    let mut parser = StatementParser::new(tokens, src, start, limit);
    let parsed = parser.parse_statement(0);
    // A statement that produced diagnostics yields no rules, even when the
    // recovery left a usable-looking tree.
    let tree = if parser.diagnostics.is_empty() {
        parsed
    } else {
        None
    };
    if parser.peek_kind() == Some(SyntaxKind::T_DOT) {
        // One diagnostic with its own span, then consume the `.` so the
        // scanner resumes at the following declaration.
        parser.report_at_cursor(crate::parser::error_messages::TOP_LEVEL_FOR_TERMINATOR_ERROR);
        parser.bump();
        return TopLevelStatement {
            span: first_span.start..parser.max_end,
            tree: None,
            diagnostics: parser.diagnostics,
        };
    }
    TopLevelStatement {
        span: first_span.start..parser.max_end,
        tree,
        diagnostics: parser.diagnostics,
    }
}

/// Cursor and diagnostics for one top-level statement parse.
pub(super) struct StatementParser<'a> {
    /// Significant tokens (no trivia) for the whole program.
    pub(super) tokens: &'a [(SyntaxKind, Span)],
    /// Whole source, so expression spans slice the real text.
    pub(super) src: &'a str,
    /// Index of the next token to consider.
    pub(super) cursor: usize,
    /// Exclusive index the statement may not pass.
    pub(super) limit: usize,
    /// Diagnostics produced so far.
    pub(super) diagnostics: Vec<Simple<SyntaxKind>>,
    /// End offset of the last consumed token.
    last_end: usize,
    /// Greatest end offset this parse consumed, including failed branches.
    pub(super) max_end: usize,
}

impl<'a> StatementParser<'a> {
    fn new(tokens: &'a [(SyntaxKind, Span)], src: &'a str, start: usize, limit: usize) -> Self {
        let bounded_limit = limit.min(tokens.len());
        let bounded_start = start.min(bounded_limit);
        Self {
            tokens,
            src,
            cursor: bounded_start,
            limit: bounded_limit,
            diagnostics: Vec::new(),
            last_end: tokens
                .get(bounded_start.saturating_sub(1))
                .map_or(0, |(_, span)| span.end),
            max_end: tokens.get(bounded_start).map_or(0, |(_, span)| span.end),
        }
    }

    // -- token access ----------------------------------------------------

    pub(super) fn peek_kind(&self) -> Option<SyntaxKind> {
        self.tokens.get(self.cursor).map(|(kind, _)| *kind)
    }

    pub(super) fn peek_span(&self) -> Option<Span> {
        self.tokens.get(self.cursor).map(|(_, span)| span.clone())
    }

    pub(super) fn kind_at(&self, index: usize) -> Option<SyntaxKind> {
        #[cfg(test)]
        super::token_stream::record_scan_visit();
        self.tokens.get(index).map(|(kind, _)| *kind)
    }

    pub(super) fn bump(&mut self) -> Option<(SyntaxKind, Span)> {
        if self.cursor >= self.limit {
            return None;
        }
        let token = self.tokens.get(self.cursor).cloned();
        if let Some((_, span)) = token.as_ref() {
            self.last_end = span.end;
            self.max_end = self.max_end.max(span.end);
        }
        if token.is_some() {
            self.cursor += 1;
        }
        token
    }

    /// Consume `kind`, or report `message` at the current token.
    pub(super) fn expect(&mut self, kind: SyntaxKind, message: &'static str) -> bool {
        if self.peek_kind() == Some(kind) {
            self.bump();
            true
        } else {
            self.report_at_cursor(message);
            false
        }
    }

    /// End offset of the last consumed token.
    pub(super) const fn last_end(&self) -> usize { self.last_end }

    // -- spans and ranges ------------------------------------------------

    /// Span covering the token range `start..end`, if it is non-empty.
    pub(super) fn span_of(&self, start: usize, end: usize) -> Option<Span> {
        if start >= end {
            return None;
        }
        let first = self.tokens.get(start)?;
        let last = self.tokens.get(end.checked_sub(1)?)?;
        Some(first.1.start..last.1.end)
    }

    /// End offset of the token range ending at `end`.
    pub(super) fn range_end(&self, end: usize) -> usize {
        self.tokens
            .get(end.saturating_sub(1))
            .map_or(self.src.len(), |(_, span)| span.end)
    }

    /// Source text of the token range `start..end`.
    pub(super) fn text_of(&self, start: usize, end: usize) -> Option<&'a str> {
        let span = self.span_of(start, end)?;
        self.src.get(span)
    }

    // -- diagnostics -----------------------------------------------------

    pub(super) fn report_at_cursor(&mut self, message: &'static str) {
        let span = self.peek_span().unwrap_or_else(|| self.eof_span());
        self.report(span, message);
    }

    pub(super) fn report(&mut self, span: Span, message: &'static str) {
        self.diagnostics.push(Simple::custom(span, message));
    }

    fn eof_span(&self) -> Span {
        let end = self.max_end.max(self.src.len().min(self.last_end));
        end..end
    }

    // -- expression slots ------------------------------------------------

    /// Parse a complete expression over the exact token range `start..end`.
    pub(super) fn parse_expr_range(&mut self, start: usize, end: usize) -> Option<Expr> {
        if start >= end {
            let span = self
                .tokens
                .get(start)
                .map_or_else(|| self.eof_span(), |(_, span)| span.start..span.start);
            self.diagnostics.push(Simple::custom(
                span,
                "expected an expression in the statement",
            ));
            return None;
        }
        let slice = self.tokens.get(start..end)?;
        let mut pratt = Pratt::new(slice.iter().cloned(), self.src);
        pratt.enable_rule_body();
        pratt.set_statement_mode();
        pratt.set_statement_mode();
        pratt.set_eof_end(self.range_end(end));
        let expr = pratt.parse_complete();
        self.diagnostics.extend(pratt.ts.take_errors());
        expr
    }

    /// Parse one atom (prefix and postfix forms only) over `start..end`.
    pub(super) fn parse_atom_range(&mut self, start: usize, end: usize) -> Option<Expr> {
        let slice = self.tokens.get(start..end)?;
        let mut pratt = Pratt::new(slice.iter().cloned(), self.src);
        pratt.set_statement_mode();
        pratt.set_eof_end(self.range_end(end));
        let expr = pratt
            .parse_prefix()
            .and_then(|prefix| pratt.parse_postfix(prefix));
        if pratt.ts.peek_kind().is_some() {
            let span = pratt.ts.peek_span().unwrap_or_else(|| pratt.ts.eof_span());
            pratt.ts.push_error(
                span,
                crate::parser::error_messages::TOP_LEVEL_FOR_ATOM_ERROR,
            );
        }
        self.diagnostics.extend(pratt.ts.take_errors());
        expr
    }

    /// Parse a pattern over the exact token range `start..end`.
    pub(super) fn parse_pattern_range(&mut self, start: usize, end: usize) -> Option<Pattern> {
        let Some(span) = self.span_of(start, end) else {
            let span = self
                .tokens
                .get(start)
                .map_or_else(|| self.eof_span(), |(_, span)| span.start..span.start);
            self.report(span, "expected a pattern in the statement");
            return None;
        };
        let text = self.src.get(span.clone())?;
        match parse_pattern(text) {
            Ok(pattern) => Some(pattern),
            Err(errors) => {
                self.diagnostics.extend(shift_errors(errors, span.start));
                None
            }
        }
    }

    // -- statement dispatch ---------------------------------------------

    /// Parse one statement at `depth`, dispatching to its form.
    pub(super) fn parse_statement(&mut self, depth: usize) -> Option<Statement> {
        if depth >= MAX_STATEMENT_DEPTH {
            self.report_at_cursor(STATEMENT_DEPTH_ERROR);
            return None;
        }
        if self.cursor >= self.limit {
            self.report_at_cursor("expected a statement");
            return None;
        }
        let Some(kind) = self.peek_kind() else {
            self.report_at_cursor("expected a statement");
            return None;
        };
        match kind {
            SyntaxKind::K_FOR => self.parse_for_statement(depth),
            SyntaxKind::K_SKIP => {
                let (_, span) = self.bump()?;
                Some(Statement::Skip { span })
            }
            SyntaxKind::K_IF => self.parse_if_statement(depth),
            SyntaxKind::K_MATCH => self.parse_match_statement(depth),
            _ => self.parse_expression_leading_statement(depth),
        }
    }
}
