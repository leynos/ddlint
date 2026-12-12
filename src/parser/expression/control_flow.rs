//! Parsing of control-flow expressions (`if`, `match`, `for`).

use super::{
    pattern_collection::{DelimiterState, PatternContext, TerminationHandler},
    pratt::Pratt,
};
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{Expr, MatchArm},
        error_messages::{
            DANGLING_ELSE_ERROR,
            FOR_BODY_TERM_ERROR,
            FOR_GUARD_ERROR,
            IF_TERM_EXPECTED_ERROR,
            RETURN_IN_RULE_BODY_ERROR,
        },
        reserved_tokens::rejection_for,
    },
};

/// Whether `kind` cannot start a term and has no reserved-token diagnostic.
///
/// A reserved token keeps its own policy message, so it is excluded here.
const fn rejects_as_non_term(kind: SyntaxKind) -> bool {
    !super::prefix::starts_term(kind) && rejection_for(kind).is_none()
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    pub(super) fn parse_if_expression(&mut self) -> Option<Expr> {
        let condition = self.with_struct_literal_activation(|this| this.parse_if_term(None))?;
        let then_branch = self.parse_if_term(None)?;
        let else_branch = if matches!(self.ts.peek_kind(), Some(SyntaxKind::K_ELSE)) {
            let else_span = self
                .ts
                .next_tok()
                .map_or_else(|| self.ts.eof_span(), |(_, span)| span);
            self.parse_if_term(Some(else_span))?
        } else {
            Expr::Tuple(Vec::new())
        };
        Some(Expr::IfElse {
            condition: Box::new(condition),
            then_branch: Box::new(then_branch),
            else_branch: Box::new(else_branch),
        })
    }

    /// Parse one term in an `if` condition or branch.
    ///
    /// A condition or branch is a term, not an expression: `if x > 1 { a }`
    /// and `if (c) f(x) else g(x)` are reported rather than parsed with the
    /// operator or call attached to the branch.
    fn parse_if_term(&mut self, fallback: Option<Span>) -> Option<Expr> {
        let kind = self.ts.peek_kind();
        if kind == Some(SyntaxKind::K_ELSE) {
            let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, DANGLING_ELSE_ERROR);
            return None;
        }
        if let Some(found) = kind
            && let Some(message) = rejection_for(found)
        {
            let span = self
                .ts
                .peek_span()
                .or(fallback)
                .unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_reserved_error(span, message);
            return None;
        }
        if let Some(found) = kind
            && rejects_as_non_term(found)
        {
            let span = self
                .ts
                .peek_span()
                .or(fallback)
                .unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, IF_TERM_EXPECTED_ERROR);
            return None;
        }
        let error_count = self.ts.error_count();
        let term = self.parse_term();
        if term.is_none() && self.ts.error_count() == error_count {
            let span = self
                .ts
                .peek_span()
                .or(fallback)
                .unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, IF_TERM_EXPECTED_ERROR);
        }
        term
    }

    pub(super) fn parse_match_expression(&mut self) -> Option<Expr> {
        if !self.ts.expect(SyntaxKind::T_LPAREN) {
            return None;
        }

        let scrutinee = self.with_nested_delimiter_scope(|this| this.parse_expr(0))?;

        if !self.ts.expect(SyntaxKind::T_RPAREN) {
            return None;
        }

        if !self.ts.expect(SyntaxKind::T_LBRACE) {
            return None;
        }

        let arms = self.parse_match_arms()?;

        if !self.ts.expect(SyntaxKind::T_RBRACE) {
            return None;
        }

        Some(Expr::Match {
            scrutinee: Box::new(scrutinee),
            arms,
        })
    }

    pub(super) const fn parse_break_expression() -> Expr { Expr::Break }

    pub(super) const fn parse_continue_expression() -> Expr { Expr::Continue }

    /// Parse `return` and its optional value.
    ///
    /// `keyword_span` is the `return` token, which is where the rule-body
    /// diagnostic points. Parsing continues after the diagnostic so one
    /// misplaced `return` does not also produce structural errors for the
    /// surrounding block or call.
    pub(super) fn parse_return_expression(&mut self, keyword_span: &Span) -> Option<Expr> {
        if self.in_rule_body() {
            self.ts
                .push_error(keyword_span.clone(), RETURN_IN_RULE_BODY_ERROR);
        }
        if Self::is_return_value_terminator(self.ts.peek_kind()) {
            return Some(Expr::Return {
                value: Box::new(Expr::Tuple(Vec::new())),
            });
        }

        let error_count = self.ts.error_count();
        let value = self.with_struct_literals_suspended(|this| this.parse_expr(0));
        if let Some(expr) = value {
            Some(Expr::Return {
                value: Box::new(expr),
            })
        } else {
            if self.ts.error_count() == error_count {
                let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
                self.ts
                    .push_error(span, "expected expression after 'return'");
            }
            None
        }
    }

    const fn is_return_value_terminator(kind: Option<SyntaxKind>) -> bool {
        matches!(
            kind,
            None | Some(
                SyntaxKind::T_SEMI
                    | SyntaxKind::T_RBRACE
                    | SyntaxKind::T_RPAREN
                    | SyntaxKind::T_RBRACKET
                    | SyntaxKind::T_COMMA
                    | SyntaxKind::T_ARROW,
            )
        )
    }

    fn parse_match_arms(&mut self) -> Option<Vec<MatchArm>> {
        if matches!(self.ts.peek_kind(), Some(SyntaxKind::T_RBRACE)) {
            let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, "expected at least one match arm");
            return None;
        }

        let first_arm = self.parse_single_match_arm()?;
        let mut arms = Vec::with_capacity(1);
        arms.push(first_arm);

        if matches!(self.ts.peek_kind(), Some(SyntaxKind::T_RBRACE)) {
            return Some(arms);
        }

        loop {
            if !self.should_continue_parsing_arms()? {
                break;
            }

            let arm = self.parse_single_match_arm()?;
            arms.push(arm);
        }

        Some(arms)
    }

    fn parse_single_match_arm(&mut self) -> Option<MatchArm> {
        let (pattern, _) = self.collect_match_pattern()?;
        if !self.ts.expect(SyntaxKind::T_ARROW) {
            return None;
        }
        let body = self.with_nested_delimiter_scope(|this| this.parse_expr(0))?;
        Some(MatchArm { pattern, body })
    }

    fn should_continue_parsing_arms(&mut self) -> Option<bool> {
        match self.ts.peek_kind() {
            Some(SyntaxKind::T_COMMA) => {
                self.ts.next_tok();
                Some(!matches!(self.ts.peek_kind(), Some(SyntaxKind::T_RBRACE)))
            }
            Some(SyntaxKind::T_RBRACE) => Some(false),
            None => {
                self.ts
                    .push_error(self.ts.eof_span(), "expected ',' or '}' after match arm");
                None
            }
            _ => {
                let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
                self.ts
                    .push_error(span, "expected ',' or '}' after match arm");
                None
            }
        }
    }

    pub(super) fn should_terminate_at_arrow(
        &self,
        kind: SyntaxKind,
        state: &DelimiterState,
    ) -> bool {
        // Retain `self`, allowing this helper to be passed as a method
        // reference, for example via `Self::should_terminate_at_arrow` in
        // pattern collection closures.
        let _ = self;
        kind == SyntaxKind::T_ARROW && state.is_at_top_level()
    }

    pub(super) fn check_for_invalid_pattern_terminator(
        &mut self,
        kind: SyntaxKind,
        state: &DelimiterState,
    ) -> Option<()> {
        if state.is_at_top_level() && matches!(kind, SyntaxKind::T_RBRACE | SyntaxKind::T_COMMA) {
            let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, "expected '->' in match arm");
            return None;
        }
        Some(())
    }

    pub(super) fn handle_eof_in_pattern_collection(
        &mut self,
        state: &DelimiterState,
        last_span: Option<&Span>,
        context: &PatternContext,
    ) -> Option<Span> {
        if context.validate_on_eof()
            && !self.validate_delimiter_balance(
                (state.paren_depth, state.brace_depth, state.bracket_depth),
                last_span,
            )
        {
            return None;
        }

        self.ts.push_error(
            self.ts.eof_span(),
            context.missing_terminator_msg().to_owned(),
        );
        None
    }

    pub(super) fn handle_pattern_termination<Finalise>(
        &mut self,
        handler: TerminationHandler<Finalise>,
        state: DelimiterState,
        last_span: Option<&Span>,
    ) -> Option<Span>
    where
        Finalise: FnOnce(&mut Self, DelimiterState, Span) -> Option<Span>,
    {
        let TerminationHandler {
            kind,
            consume_terminator,
            finalise,
        } = handler;

        if !self.validate_delimiter_balance(
            (state.paren_depth, state.brace_depth, state.bracket_depth),
            last_span,
        ) {
            return None;
        }

        let terminator_span = if consume_terminator {
            let (_, span) = self
                .ts
                .next_tok()
                .unwrap_or_else(|| (kind, self.ts.eof_span()));
            span
        } else {
            self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span())
        };

        (finalise)(self, state, terminator_span)
    }

    /// Parse an expression at the lowest binding power.
    ///
    /// A method reference keeps the guard-recovery call free of a closure that
    /// only forwards its argument.
    fn parse_expr_zero(&mut self) -> Option<Expr> { self.parse_expr(0) }

    pub(super) fn parse_for_expression(&mut self) -> Option<Expr> {
        if !self.ts.expect(SyntaxKind::T_LPAREN) {
            return None;
        }

        let (pattern, _pattern_span) = self.collect_for_pattern()?;

        let iterable = self.with_nested_delimiter_scope(|this| this.parse_expr(0))?;

        if let Some(if_span) = self.ts.peek_span()
            && matches!(self.ts.peek_kind(), Some(SyntaxKind::K_IF))
        {
            // Upstream's expression `for` takes no guard. Report it once and
            // consume the guard so the header still closes.
            self.ts.push_error(if_span.clone(), FOR_GUARD_ERROR);
            self.ts.next_tok();
            let _ = self.with_guard_expression_scope(Self::parse_expr_zero);
        }

        if !self.ts.expect(SyntaxKind::T_RPAREN) {
            return None;
        }

        if let Some(kind) = self.ts.peek_kind()
            && rejects_as_non_term(kind)
        {
            let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(span, FOR_BODY_TERM_ERROR);
            return None;
        }
        let body = self.with_struct_literals_suspended(Self::parse_term)?;

        Some(Expr::ForLoop {
            pattern,
            iterable: Box::new(iterable),
            body: Box::new(body),
        })
    }
}
