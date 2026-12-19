//! Postfix-operator parsing for the Pratt expression parser.
//!
//! `parse_postfix` dispatches `(`, `[`, `.`, `-<`, and `'` postfix forms to
//! dedicated helpers, coordinating diff-marker tracking across the full chain.

use super::Pratt;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::Expr,
        delimiter::is_access_follower,
        error_messages::FOR_POSTFIX_ERROR,
        expression::qualified::is_qualified_function_callee,
    },
};

/// Whether `expression` is a `for`, possibly wrapped in parentheses.
///
/// A grouped loop still has type `()`, so a postfix form applied through the
/// group is the same defect as applying it directly.
fn is_for_expression(expression: &Expr) -> bool {
    match expression {
        Expr::ForLoop { .. } => true,
        Expr::Group(inner) => is_for_expression(inner),
        _ => false,
    }
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    /// Parse highest-precedence postfix operators.
    pub(in crate::parser::expression) fn parse_postfix(&mut self, mut lhs: Expr) -> Option<Expr> {
        let mut pending_diff_span: Option<Span> = None;
        loop {
            if is_for_expression(&lhs) {
                self.reject_for_postfix();
            }
            let kind = self.ts.peek_kind();
            let terminating_dot = kind == Some(SyntaxKind::T_DOT) && self.ends_at_terminating_dot();
            match kind {
                Some(SyntaxKind::T_APOSTROPHE) => {
                    self.handle_diff_marker(&mut pending_diff_span)?;
                    continue;
                }
                Some(SyntaxKind::T_LPAREN) => {
                    lhs = self.parse_function_call_postfix(lhs)?;
                }
                Some(SyntaxKind::T_LBRACKET) => {
                    lhs = self.parse_bit_slice_postfix(lhs)?;
                }
                Some(SyntaxKind::T_DOT) if terminating_dot => break,
                Some(SyntaxKind::T_DOT) => {
                    lhs = self.parse_dot_access_postfix(lhs)?;
                }
                Some(SyntaxKind::T_MINUS) if self.ts.peek_nth_kind(1) == Some(SyntaxKind::T_LT) => {
                    self.emit_error_if_diff_pending(&mut pending_diff_span);
                    lhs = self.parse_delay_postfix(lhs)?;
                }
                _ => break,
            }

            lhs = Self::apply_pending_diff(lhs, &mut pending_diff_span);
        }

        self.validate_no_pending_diff(&mut pending_diff_span)?;
        Some(lhs)
    }

    /// Report a postfix form applied to a `for` expression.
    ///
    /// A `for` has type `()`, so upstream type inference rejects every such
    /// program; reporting at parse time stops `for (x in xs) f(x)` from
    /// silently meaning `(for (x in xs) f)(x)`.
    fn reject_for_postfix(&mut self) {
        let applies = match self.ts.peek_kind() {
            Some(
                SyntaxKind::T_LPAREN
                | SyntaxKind::T_LBRACKET
                | SyntaxKind::T_DOT
                | SyntaxKind::T_APOSTROPHE,
            ) => true,
            Some(SyntaxKind::T_MINUS) => self.ts.peek_nth_kind(1) == Some(SyntaxKind::T_LT),
            _ => false,
        };
        if !applies {
            return;
        }
        let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
        self.ts.push_error(span, FOR_POSTFIX_ERROR);
    }

    /// Whether this dot is a statement terminator rather than a field access.
    fn ends_at_terminating_dot(&mut self) -> bool {
        if !self.in_statement() {
            return false;
        }
        match self.ts.peek_nth(1) {
            Some((kind, span)) => {
                let text = self.ts.slice(&span);
                !is_access_follower(kind, &text)
            }
            None => true,
        }
    }

    fn parse_function_call_postfix(&mut self, lhs: Expr) -> Option<Expr> {
        let args = self.parse_parenthesized_args()?;
        if is_qualified_function_callee(&lhs) {
            Some(Expr::Call {
                callee: Box::new(lhs),
                args,
            })
        } else {
            Some(Expr::Apply {
                callee: Box::new(lhs),
                args,
            })
        }
    }

    fn parse_bit_slice_postfix(&mut self, lhs: Expr) -> Option<Expr> {
        let (_, _slice_span) = self.ts.next_tok()?;
        self.with_nested_delimiter_scope(move |this| {
            let hi = this.parse_expr(0)?;
            if !this.ts.expect(SyntaxKind::T_COMMA) {
                return None;
            }
            let lo = this.parse_expr(0)?;
            if !this.ts.expect(SyntaxKind::T_RBRACKET) {
                return None;
            }
            Some(Expr::BitSlice {
                expr: Box::new(lhs),
                hi: Box::new(hi),
                lo: Box::new(lo),
            })
        })
    }

    fn parse_dot_access_postfix(&mut self, lhs: Expr) -> Option<Expr> {
        // token is consumed to advance past '.'
        let (_, _dot_span) = self.ts.next_tok()?;
        match self.ts.next_tok() {
            Some((SyntaxKind::T_IDENT, span)) => {
                let name = self.ts.slice(&span);
                if matches!(self.ts.peek_kind(), Some(SyntaxKind::T_LPAREN)) {
                    self.parse_method_call(lhs, name)
                } else {
                    Some(Expr::FieldAccess {
                        expr: Box::new(lhs),
                        field: name,
                    })
                }
            }
            Some((SyntaxKind::T_NUMBER, span)) => {
                let index = self.ts.slice(&span);
                Some(Expr::TupleIndex {
                    expr: Box::new(lhs),
                    index,
                })
            }
            other => {
                let span = other.map_or_else(|| self.ts.eof_span(), |(_, span)| span);
                self.ts
                    .push_error(span, "expected identifier or tuple index after '.'");
                None
            }
        }
    }

    fn parse_method_call(&mut self, lhs: Expr, name: String) -> Option<Expr> {
        let args = self.parse_parenthesized_args()?;
        Some(Expr::MethodCall {
            recv: Box::new(lhs),
            name,
            args,
        })
    }

    fn parse_parenthesized_args(&mut self) -> Option<Vec<Expr>> {
        // token is consumed to advance past '('
        let (_, _open_span) = self.ts.next_tok()?;
        self.with_nested_delimiter_scope(|this| {
            let args = this.parse_args()?;
            if !this.ts.expect(SyntaxKind::T_RPAREN) {
                return None;
            }
            Some(args)
        })
    }

    /// Parse a comma-separated argument list after the opening parenthesis has
    /// already been consumed.
    pub(super) fn parse_args(&mut self) -> Option<Vec<Expr>> {
        let mut args = Vec::new();
        if matches!(self.ts.peek_kind(), Some(SyntaxKind::T_RPAREN)) {
            return Some(args);
        }
        loop {
            if self.ts.peek_kind().is_none() {
                self.ts.expect(SyntaxKind::T_RPAREN);
                return None;
            }
            let expr = self.parse_expr(0)?;
            args.push(expr);
            if !matches!(self.ts.peek_kind(), Some(SyntaxKind::T_COMMA)) {
                break;
            }
            let (_, comma_span) = self.ts.next_tok()?;
            if matches!(self.ts.peek_kind(), Some(SyntaxKind::T_RPAREN)) {
                self.ts
                    .push_error(comma_span, "unexpected trailing comma in argument list");
                return None;
            }
        }
        Some(args)
    }
}

#[cfg(test)]
mod tests {
    //! Tests for postfix expression parsing.
    use chumsky::error::SimpleReason;
    use rstest::rstest;

    use crate::{
        SyntaxKind,
        parser::{ast::Expr, expression::parse_expression},
        tokenize_without_trivia,
    };

    #[test]
    fn qualified_callee_uses_call_postfix() {
        let expr =
            parse_expression("std::map(value)").expect("qualified function call should parse");

        assert_eq!(expr.to_sexpr(), "(call std::map value)");
    }

    #[test]
    fn trailing_argument_comma_is_rejected() {
        let errors = parse_expression("f(1,)").expect_err("trailing comma should fail");

        assert!(errors.iter().any(|error| matches!(
            error.reason(),
            SimpleReason::Custom(message)
                if message == "unexpected trailing comma in argument list"
        )));
        assert!(errors.iter().any(|error| error.span() == (3..4)));
    }

    #[test]
    fn parse_postfix_handles_diff_postfix() {
        let expr = parse_expression("S'(x)").expect("diff postfix should parse");

        assert_eq!(expr.to_sexpr(), "(diff (call S x))");
        let Expr::AtomDiff { expr: inner } = expr else {
            panic!("expected diff postfix to wrap the completed call");
        };
        assert_eq!(inner.to_sexpr(), "(call S x)");
    }

    #[test]
    fn parse_postfix_handles_delay_postfix() {
        let expr = parse_expression("signal-<3>").expect("delay postfix should parse");

        assert_eq!(expr.to_sexpr(), "(delay 3 signal)");
    }

    #[test]
    fn parse_postfix_rejects_delay_when_diff_is_pending() {
        let errors = parse_expression("signal'-<3>")
            .expect_err("delay postfix with pending diff should fail");

        assert!(has_custom_error(
            &errors,
            "diff marker must apply to an atom"
        ));
    }

    #[rstest]
    #[case("(x)", "(call base x)")]
    #[case("[7,0]", "(bitslice base 7 0)")]
    #[case(".field", "(field base field)")]
    #[case(".1", "(tuple-index base 1)")]
    #[case(".method(x)", "(method base method x)")]
    fn dispatches_postfix_from_an_existing_lhs(#[case] source: &str, #[case] expected: &str) {
        let tokens = tokenize_without_trivia(source);
        let mut parser = super::Pratt::new(tokens.into_iter(), source);
        let expression = parser
            .parse_postfix(Expr::Variable("base".to_owned()))
            .expect("the suffix should parse");

        assert_eq!(
            expression.to_sexpr(),
            expected,
            "wrong dispatch for {source:?}"
        );
        assert!(parser.ts.peek_kind().is_none(), "consume all of {source:?}");
    }

    fn has_custom_error(errors: &[chumsky::error::Simple<SyntaxKind>], expected: &str) -> bool {
        errors.iter().any(|error| {
            matches!(
                error.reason(),
                SimpleReason::Custom(message) if message == expected
            )
        })
    }
}
