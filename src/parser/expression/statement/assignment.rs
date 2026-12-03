//! Assignment statement parsing.
//!
//! The assignment form is the only speculative statement alternative: a
//! pattern followed by `'='` and a value, or a bare expression, then `'in'`
//! and a body. The probes parse their expressions with Pratt and commit once
//! the `'in'` follows, so no token-level `in` search is needed and a `for`
//! inside a value or condition stays part of that expression.

use chumsky::error::Simple;

use super::{
    super::pratt::Pratt,
    Statement,
    StatementParser,
    StatementTerm,
    delimiter::{TokenView, is_access_dot, updated_depth},
};
use crate::{SyntaxKind, parser::ast::Expr};

/// Outcome of trying one assignment form.
enum AssignmentProbe {
    /// The tokens do not form this assignment form.
    NotStarted,
    /// The form committed and produced a statement.
    Committed(Box<Statement>),
    /// The form committed and failed; its diagnostics are recorded.
    Failed,
}

/// Whether `kind` at `index` ends the current statement.
fn ends_statement(kind: SyntaxKind, view: TokenView<'_>, index: usize) -> bool {
    if kind == SyntaxKind::T_DOT {
        return !is_access_dot(view.tokens, view.src, index);
    }
    matches!(
        kind,
        SyntaxKind::T_SEMI | SyntaxKind::T_RBRACE | SyntaxKind::T_IMPLIES
    )
}

/// Whether `kind` cannot belong to a candidate pattern assignment.
fn ends_assignment_scan(view: TokenView<'_>, index: usize, kind: SyntaxKind) -> bool {
    if kind == SyntaxKind::T_DOT {
        return !is_access_dot(view.tokens, view.src, index);
    }
    matches!(
        kind,
        SyntaxKind::K_FOR
            | SyntaxKind::T_SEMI
            | SyntaxKind::T_COMMA
            | SyntaxKind::T_RBRACE
            | SyntaxKind::T_IMPLIES
            | SyntaxKind::K_ELSE
    )
}

/// Inputs for finishing a pattern assignment once `in` is present.
struct PatternCommit {
    /// Token index where the statement starts.
    start_index: usize,
    /// Token index of the separating `=`.
    eq: usize,
    /// Byte offset where the statement starts.
    start: usize,
    /// The parsed value expression.
    value: Expr,
    /// Token index of the separating `in`.
    in_index: usize,
}

/// A committed assignment term and where its `in` sits.
struct PendingAssignment {
    /// Byte offset where the statement starts.
    start: usize,
    /// The assignment or condition term.
    term: StatementTerm,
    /// Token index of the separating `in`.
    in_index: usize,
}

impl StatementParser<'_> {
    /// Parse an expression-leading statement: an assignment, else an insert.
    pub(super) fn parse_expression_leading_statement(&mut self, depth: usize) -> Option<Statement> {
        match self.try_pattern_assignment(depth) {
            AssignmentProbe::Committed(statement) => return Some(*statement),
            AssignmentProbe::Failed => return None,
            AssignmentProbe::NotStarted => {}
        }
        match self.try_expression_assignment(depth) {
            AssignmentProbe::Committed(statement) => return Some(*statement),
            AssignmentProbe::Failed => return None,
            AssignmentProbe::NotStarted => {}
        }
        if self.peek_kind() == Some(SyntaxKind::T_LBRACE) {
            return self.parse_block_statement(depth);
        }
        self.parse_insert_statement()
    }

    /// Try `pattern '=' expr 'in' body`, committing once the `in` follows.
    fn try_pattern_assignment(&mut self, depth: usize) -> AssignmentProbe {
        let Some(start) = self.peek_span().map(|span| span.start) else {
            return AssignmentProbe::NotStarted;
        };
        let start_index = self.cursor;
        let Some(eq) = self.scan_assignment_eq() else {
            return AssignmentProbe::NotStarted;
        };
        let Some((value, in_index, errors)) = self.speculate_expr(eq + 1) else {
            return AssignmentProbe::NotStarted;
        };
        if self.kind_at(in_index) != Some(SyntaxKind::K_IN) {
            return AssignmentProbe::NotStarted;
        }
        // The separator is present, so the assignment form commits: a pattern
        // failure is reported rather than falling back to an insert.
        self.diagnostics.extend(errors);
        let commit = PatternCommit {
            start_index,
            eq,
            start,
            value,
            in_index,
        };
        self.finish_pattern_assignment(commit, depth)
    }

    /// Validate the committed pattern and finish the assignment.
    fn finish_pattern_assignment(
        &mut self,
        commit: PatternCommit,
        depth: usize,
    ) -> AssignmentProbe {
        if commit.start_index == commit.eq {
            self.report(
                commit.start..commit.start,
                "expected a pattern in the statement",
            );
            return AssignmentProbe::Failed;
        }
        let Some(tokens) = self.tokens.get(commit.start_index..commit.eq) else {
            self.report(
                commit.start..commit.start,
                "expected a pattern in the statement",
            );
            return AssignmentProbe::Failed;
        };
        let pattern = match crate::parser::pattern::parse_pattern_tokens(tokens, self.src) {
            Ok(pattern) => pattern,
            Err(pattern_errors) => {
                self.diagnostics.extend(pattern_errors);
                return AssignmentProbe::Failed;
            }
        };
        let Some(span) = self.span_of(commit.start_index, commit.in_index) else {
            return AssignmentProbe::Failed;
        };
        let pending = PendingAssignment {
            start: commit.start,
            term: StatementTerm::Assignment {
                pattern,
                value: commit.value,
                span,
            },
            in_index: commit.in_index,
        };
        self.finish_assignment(pending, depth)
            .map_or(AssignmentProbe::Failed, |statement| {
                AssignmentProbe::Committed(Box::new(statement))
            })
    }

    /// Try `expr 'in' body` without committing on failure.
    fn try_expression_assignment(&mut self, depth: usize) -> AssignmentProbe {
        let Some(start) = self.peek_span().map(|span| span.start) else {
            return AssignmentProbe::NotStarted;
        };
        let start_index = self.cursor;
        let Some((expr, in_index, errors)) = self.speculate_expr(start_index) else {
            return AssignmentProbe::NotStarted;
        };
        if self.kind_at(in_index) != Some(SyntaxKind::K_IN) {
            return AssignmentProbe::NotStarted;
        }
        let Some(span) = self.span_of(start_index, in_index) else {
            return AssignmentProbe::Failed;
        };
        self.diagnostics.extend(errors);
        let pending = PendingAssignment {
            start,
            term: StatementTerm::Condition { expr, span },
            in_index,
        };
        self.finish_assignment(pending, depth)
            .map_or(AssignmentProbe::Failed, |statement| {
                AssignmentProbe::Committed(Box::new(statement))
            })
    }

    /// Commit an assignment at its `in` and parse its body.
    fn finish_assignment(&mut self, pending: PendingAssignment, depth: usize) -> Option<Statement> {
        self.cursor = pending.in_index;
        self.bump();
        let body = Box::new(self.parse_statement(depth + 1)?);
        Some(Statement::Assign {
            term: pending.term,
            body,
            span: pending.start..self.last_end(),
        })
    }

    /// End of the current statement: the first depth-zero item separator.
    ///
    /// A speculative parse must not cross into the next block item or
    /// statement, where a `;` would otherwise be read as stray recovery.
    pub(super) fn statement_end(&self) -> usize {
        let view = TokenView {
            tokens: self.tokens,
            src: self.src,
        };
        let mut depth = 0usize;
        for index in self.cursor..self.limit {
            let Some(kind) = self.kind_at(index) else {
                return self.limit;
            };
            if depth == 0 && ends_statement(kind, view, index) {
                return index;
            }
            depth = updated_depth(Some(kind), depth);
        }
        self.limit
    }

    /// First depth-zero `=` of a candidate pattern assignment.
    ///
    /// The search ends at a token that cannot belong to this statement, so a
    /// later statement's `=` is never taken as the separator.
    fn scan_assignment_eq(&self) -> Option<usize> {
        let view = TokenView {
            tokens: self.tokens,
            src: self.src,
        };
        let end = self.statement_end();
        let mut depth = 0usize;
        for index in self.cursor..end {
            let kind = self.kind_at(index)?;
            if depth == 0 && kind == SyntaxKind::T_EQ {
                return Some(index);
            }
            if depth == 0 && ends_assignment_scan(view, index, kind) {
                return None;
            }
            depth = updated_depth(Some(kind), depth);
        }
        None
    }

    /// Parse an expression from `start`, returning the token after it.
    ///
    /// The speculative parse does not record diagnostics in the statement; the
    /// caller commits them only when the expected separator follows.
    fn speculate_expr(&self, start: usize) -> Option<(Expr, usize, Vec<Simple<SyntaxKind>>)> {
        let slice = self.tokens.get(start..self.statement_end())?;
        let mut pratt = Pratt::new(slice.iter().cloned(), self.src);
        let expr = pratt.parse_expr(0)?;
        let consumed = pratt.last_consumed_end();
        let next = start + slice.partition_point(|(_, span)| span.end <= consumed);
        let errors = pratt.ts.take_errors();
        Some((expr, next, errors))
    }
}
