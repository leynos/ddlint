//! Statement forms other than blocks: `for`, `if`, `match`, assignment, and
//! insert.
//!
//! The ordered choice follows upstream's `statement`: the keyword forms commit
//! on their keyword, the assignment form is tried before the insert, and an
//! insert head is an atom with an optional `@` location.

use super::{
    super::pratt::Pratt,
    MatchArmStatement,
    Statement,
    StatementParser,
    delimiter::{TokenView, matching_delimiter, scan_top_level},
    header::is_atom,
};
use crate::{
    SyntaxKind,
    parser::{
        ast::{Expr, rule_head::lower_by_ref_head},
        error_messages::{
            STATEMENT_EXPECTED_ERROR,
            STATEMENT_IF_PAREN_ERROR,
            TOP_LEVEL_FOR_ATOM_ERROR,
        },
    },
};

/// The optional `@` location of an insert statement.
enum InsertLocation {
    /// No `@` follows the head.
    Absent,
    /// The `@` location expression and a delay written after it.
    Present {
        /// The location expression.
        location: Expr,
        /// Delay that belongs to the head, not the location.
        delay: Option<u32>,
    },
}

impl InsertLocation {
    /// The delay written after the location, which belongs to the head.
    const fn delay(&self) -> Option<u32> {
        match self {
            Self::Present { delay, .. } => *delay,
            Self::Absent => None,
        }
    }

    /// Convert to the optional location the tree stores.
    fn into_option(self) -> Option<Expr> {
        match self {
            Self::Present { location, .. } => Some(location),
            Self::Absent => None,
        }
    }
}

impl StatementParser<'_> {
    /// Parse `for (header) statement`.
    pub(super) fn parse_for_statement(&mut self, depth: usize) -> Option<Statement> {
        let start = self.peek_span()?.start;
        self.bump();
        let header = self.parse_header()?;
        let body = self.parse_statement(depth + 1)?;
        Some(Statement::For {
            binder: header.binder,
            atom: header.atom,
            atom_span: header.atom_span,
            guard: header.guard,
            guard_span: header.guard_span,
            body: Box::new(body),
            span: start..self.last_end(),
        })
    }

    /// Parse `if (condition) statement (else statement)?`.
    pub(super) fn parse_if_statement(&mut self, depth: usize) -> Option<Statement> {
        let start = self.peek_span()?.start;
        self.bump();
        if !self.expect(SyntaxKind::T_LPAREN, STATEMENT_IF_PAREN_ERROR) {
            return None;
        }
        let open = self.cursor - 1;
        let close = self.close_condition(open)?;
        let condition = self.parse_expr_range(open + 1, close)?;
        let condition_span = self.span_of(open + 1, close)?;
        self.cursor = close;
        self.bump();

        let then_branch = Box::new(self.parse_statement(depth + 1)?);
        let else_branch = if self.peek_kind() == Some(SyntaxKind::K_ELSE) {
            self.bump();
            Some(Box::new(self.parse_statement(depth + 1)?))
        } else {
            None
        };
        Some(Statement::If {
            condition,
            condition_span,
            then_branch,
            else_branch,
            span: start..self.last_end(),
        })
    }

    /// Consume through the `)` closing a parenthesized condition.
    fn close_condition(&mut self, open: usize) -> Option<usize> {
        let close = matching_delimiter(self.tokens, open, self.limit);
        if close.is_none() {
            let span = self.span_of(open, open + 1).unwrap_or(0..0);
            self.report(span, "expected `)` to close the condition");
        }
        close
    }

    /// Parse `match (scrutinee) { arm, … }`.
    pub(super) fn parse_match_statement(&mut self, depth: usize) -> Option<Statement> {
        let start = self.peek_span()?.start;
        self.bump();
        if !self.expect(SyntaxKind::T_LPAREN, "expected `(` after `match`") {
            return None;
        }
        let open = self.cursor - 1;
        let close = self.close_condition(open)?;
        let scrutinee = self.parse_expr_range(open + 1, close)?;
        let scrutinee_span = self.span_of(open + 1, close)?;
        self.cursor = close;
        self.bump();

        if !self.expect(
            SyntaxKind::T_LBRACE,
            "expected `{` after a `match` scrutinee",
        ) {
            return None;
        }
        let brace_open = self.cursor - 1;
        let brace_close =
            matching_delimiter(self.tokens, brace_open, self.limit).or_else(|| {
                let span = self.span_of(brace_open, brace_open + 1).unwrap_or(0..0);
                self.report(span, "expected `}` to close the `match` arms");
                None
            })?;
        let arms = self.parse_match_arms(brace_close, depth)?;
        self.cursor = brace_close;
        self.bump();
        Some(Statement::Match {
            scrutinee,
            scrutinee_span,
            arms,
            span: start..self.last_end(),
        })
    }

    /// Parse the arms between a `match` statement's braces.
    fn parse_match_arms(
        &mut self,
        brace_close: usize,
        depth: usize,
    ) -> Option<Vec<MatchArmStatement>> {
        let mut arms = Vec::new();
        if self.cursor >= brace_close {
            self.report_at_cursor("expected at least one match arm");
            return None;
        }
        loop {
            let Some(arrow) = scan_top_level(
                TokenView {
                    tokens: self.tokens,
                    src: self.src,
                },
                self.cursor,
                brace_close,
                SyntaxKind::T_ARROW,
            ) else {
                self.report_at_cursor("expected '->' in match arm");
                return None;
            };
            let pattern = self.parse_pattern_range(self.cursor, arrow)?;
            self.cursor = arrow;
            self.bump();
            let body = self.parse_statement_within(depth + 1, brace_close)?;
            arms.push(MatchArmStatement { pattern, body });
            if self.cursor >= brace_close {
                return Some(arms);
            }
            if self.peek_kind() != Some(SyntaxKind::T_COMMA) {
                self.report_at_cursor("expected ',' or '}' after match arm");
                return None;
            }
            self.bump();
            if self.cursor >= brace_close {
                return Some(arms);
            }
        }
    }

    /// Parse a statement without letting it consume past `end`.
    pub(super) fn parse_statement_within(&mut self, depth: usize, end: usize) -> Option<Statement> {
        let outer_limit = std::mem::replace(&mut self.limit, end);
        let statement = self.parse_statement(depth);
        self.limit = outer_limit;
        statement
    }

    /// Parse an insert statement: an atom head with an optional `@` location.
    ///
    /// Returns `None` without diagnostics when the tokens do not begin with an
    /// atom, because the ordered choice then tries the block form.
    pub(super) fn parse_insert_statement(&mut self) -> Option<Statement> {
        let start = self.peek_span()?.start;
        let start_cursor = self.cursor;
        let start_max_end = self.max_end;
        let Some(parsed_head) = self.try_parse_insert_atom() else {
            if self.cursor == start_cursor {
                self.cursor = start_cursor;
                self.max_end = start_max_end;
            }
            return None;
        };
        let head_span = self.span_of(start_cursor, self.cursor)?;
        let parsed_location = self.try_parse_location()?;
        let parsed_delay = parsed_location.delay();
        let location = parsed_location.into_option();
        let head = if let Some(head_delay) = parsed_delay {
            Expr::AtomDelay {
                delay: head_delay,
                expr: Box::new(parsed_head),
            }
        } else {
            parsed_head
        };
        if !is_atom(&head) {
            self.report(head_span.clone(), TOP_LEVEL_FOR_ATOM_ERROR);
            return None;
        }
        Some(Statement::Insert {
            head: lower_by_ref_head(head),
            head_span,
            location,
            span: start..self.last_end(),
        })
    }

    /// Parse an atom at the cursor.
    ///
    /// The Pratt parser consumes only the atom's own prefix and postfix
    /// tokens, so no end scan is needed. A parse error or a non-atom shape
    /// returns `None` so the caller can try another form.
    fn try_parse_insert_atom(&mut self) -> Option<Expr> {
        let start_span = self.peek_span()?;
        let before = self.diagnostics.len();
        let slice = self.tokens.get(self.cursor..self.limit)?;
        let mut pratt = Pratt::new(slice.iter().cloned(), self.src);
        pratt.set_in_block_item(true);
        pratt.set_statement_mode();
        pratt.set_eof_end(self.range_end(self.limit));
        let parsed = pratt
            .parse_prefix()
            .and_then(|prefix| pratt.parse_postfix(prefix));
        let mut errors = pratt.ts.take_errors();
        self.diagnostics.append(&mut errors);
        let Some(expr) = parsed else {
            if self.diagnostics.len() == before {
                self.report(start_span, STATEMENT_EXPECTED_ERROR);
            }
            return None;
        };
        if !is_atom(&expr) {
            self.report(start_span, STATEMENT_EXPECTED_ERROR);
            return None;
        }
        let consumed_end = pratt.last_consumed_end();
        self.advance_past(consumed_end);
        Some(expr)
    }

    /// Parse an optional `@ location` expression.
    ///
    /// The location is a full expression, so a following operator continues it
    /// exactly as upstream's `rulelhs` does. A parse failure reports its own
    /// diagnostics and abandons the location.
    fn try_parse_location(&mut self) -> Option<InsertLocation> {
        let Some((_, marker_span)) = self
            .tokens
            .get(self.cursor)
            .filter(|(kind, _)| *kind == SyntaxKind::T_AT)
        else {
            return Some(InsertLocation::Absent);
        };
        let mark_span = marker_span.clone();
        self.bump();
        let slice = self.tokens.get(self.cursor..self.limit)?;
        let mut pratt = Pratt::new(slice.iter().cloned(), self.src);
        pratt.set_in_block_item(true);
        pratt.set_statement_mode();
        pratt.set_eof_end(self.range_end(self.limit));
        let parsed = pratt.parse_expr(0);
        let errors = pratt.ts.take_errors();
        let reported = !errors.is_empty();
        self.diagnostics.extend(errors);
        let Some(expr) = parsed else {
            if !reported {
                self.report(mark_span, "expected an expression after `@`");
            }
            return None;
        };
        self.advance_past(pratt.last_consumed_end());
        let (location, delay) = match expr {
            Expr::AtomDelay { delay, expr: inner } => (*inner, Some(delay)),
            other => (other, None),
        };
        Some(InsertLocation::Present { location, delay })
    }

    /// Advance the cursor past every token ending at or before `end`.
    fn advance_past(&mut self, end: usize) {
        while let Some((_, span)) = self.tokens.get(self.cursor) {
            if span.end > end {
                break;
            }
            self.cursor += 1;
            self.max_end = self.max_end.max(span.end);
            self.last_end = self.last_end.max(span.end);
        }
        self.max_end = self.max_end.max(end);
        self.last_end = self.last_end.max(end);
    }
}
