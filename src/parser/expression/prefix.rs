//! Parsing of prefix expressions for the Pratt parser.

use super::pratt::Pratt;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{Expr, prefix_binding_power},
        reserved_tokens::rejection_for,
    },
};

/// Whether `kind` can start an upstream `term`.
///
/// Prefix operators, infix operators, and closing delimiters cannot. Reserved
/// tokens are excluded because they carry their own policy diagnostic.
pub(super) const fn starts_term(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_IDENT
            | SyntaxKind::T_NUMBER
            | SyntaxKind::T_STRING
            | SyntaxKind::K_UNDERSCORE
            | SyntaxKind::T_LPAREN
            | SyntaxKind::T_LBRACE
            | SyntaxKind::T_LBRACKET
            | SyntaxKind::T_PIPE
            | SyntaxKind::K_IF
            | SyntaxKind::K_MATCH
            | SyntaxKind::K_FOR
            | SyntaxKind::K_BREAK
            | SyntaxKind::K_CONTINUE
            | SyntaxKind::K_RETURN
            | SyntaxKind::K_FLATMAP
            | SyntaxKind::K_AGGREGATE
            | SyntaxKind::K_TRUE
            | SyntaxKind::K_FALSE
    )
}

/// Outcome of the speculative `elhs` probe.
enum ElhsProbe {
    /// The token cannot start an lvalue; parse it as an ordinary prefix.
    NotStarted,
    /// An lvalue followed by `=` was found.
    Lvalue(Expr),
    /// The prefix parsed, but no `=` followed.
    Term(Expr),
    /// The prefix could not parse; its diagnostics are already recorded.
    Failed,
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    /// Parse one upstream `term`.
    ///
    /// A term is a primary expression: literals, variables, constructors and
    /// struct literals, groups and tuples, blocks, collection literals,
    /// `match`, `if`, `for`, `break`, `continue`, `return`, and closures.
    /// Unary operators, postfix forms, and infix operators are not part of a
    /// term; after the surrounding control-flow expression they apply to the
    /// whole expression.
    pub(super) fn parse_term(&mut self) -> Option<Expr> {
        self.with_depth_check(Self::parse_term_inner)
    }

    fn parse_term_inner(&mut self) -> Option<Expr> {
        let kind = self.ts.peek_kind()?;
        if !starts_term(kind) {
            return None;
        }
        match self.probe_elhs() {
            ElhsProbe::Lvalue(expr) | ElhsProbe::Term(expr) => Some(expr),
            ElhsProbe::Failed => None,
            ElhsProbe::NotStarted => self.parse_prefix(),
        }
    }

    /// Parse upstream's `elhs`: an lvalue followed by `=`, if one is present.
    ///
    /// Upstream's `term` tries an lvalue before the ordinary term productions,
    /// so `for (x in xs) acc.f = x` reads the lvalue as the term and leaves
    /// `= x` to the enclosing expression. A speculative parse is rewound when
    /// no `=` follows, so the ordinary term parse sees the same tokens.
    fn probe_elhs(&mut self) -> ElhsProbe {
        let starts_lvalue = matches!(
            self.ts.peek_kind(),
            Some(SyntaxKind::T_IDENT | SyntaxKind::K_UNDERSCORE | SyntaxKind::T_LPAREN)
        );
        if !starts_lvalue {
            return ElhsProbe::NotStarted;
        }
        let Some(prefix) = self.parse_prefix() else {
            return ElhsProbe::Failed;
        };
        let after_prefix = self.ts.checkpoint();
        let lvalue = self.extend_lvalue_fields(prefix.clone());
        if self.ts.peek_kind() == Some(SyntaxKind::T_EQ) {
            return ElhsProbe::Lvalue(lvalue);
        }
        // Undo only the speculative field chain; the prefix already parsed as
        // the ordinary term, so reuse it instead of parsing the group again.
        self.ts.rewind(after_prefix);
        ElhsProbe::Term(prefix)
    }

    /// Extend an lvalue with its field chain, as upstream's `fexpr` does.
    fn extend_lvalue_fields(&mut self, mut expression: Expr) -> Expr {
        while self.ts.peek_kind() == Some(SyntaxKind::T_DOT)
            && self.ts.peek_nth_kind(1) == Some(SyntaxKind::T_IDENT)
        {
            self.ts.next_tok();
            let Some((_, span)) = self.ts.next_tok() else {
                break;
            };
            expression = Expr::FieldAccess {
                expr: Box::new(expression),
                field: self.ts.slice(&span),
            };
        }
        expression
    }

    /// Parse the next token as a prefix expression, literal, or prefix operator.
    ///
    /// Unsupported reserved tokens emit their shared policy diagnostic and
    /// return no expression; ordinary unexpected tokens retain parser errors.
    pub(super) fn parse_prefix(&mut self) -> Option<Expr> {
        let (kind, span) = self.ts.next_tok()?;
        if let Some(lit) = self.parse_literal(kind, &span) {
            return Some(lit);
        }
        if matches!(kind, SyntaxKind::T_NUMBER | SyntaxKind::T_STRING) {
            // Literal parsing already emitted a precise diagnostic; avoid a
            // follow-up "unexpected token" error for the same span.
            return None;
        }
        self.parse_prefix_by_kind(kind, span)
    }

    /// Dispatch a non-literal prefix token to its parser.
    ///
    /// `kind` and `span` come from the token that `parse_prefix` consumed.
    /// Scope: called only from `parse_prefix`.
    fn parse_prefix_by_kind(&mut self, kind: SyntaxKind, span: Span) -> Option<Expr> {
        match kind {
            SyntaxKind::T_IDENT => self.parse_identifier_or_struct(&span),
            SyntaxKind::K_FLATMAP | SyntaxKind::K_AGGREGATE => {
                let name = self.ts.slice(&span);
                self.parse_ident_expression(name, &span)
            }
            SyntaxKind::K_UNDERSCORE => Some(Expr::Variable("_".to_owned())),
            SyntaxKind::T_LPAREN => self.parse_parenthesized_expr(),
            SyntaxKind::T_PIPE => self.parse_closure_literal(),
            SyntaxKind::T_LBRACKET => self.parse_vector_literal(),
            SyntaxKind::T_LBRACE => self.parse_block(),
            SyntaxKind::K_IF => self.parse_if_expression(),
            SyntaxKind::K_MATCH => self.parse_match_expression(),
            SyntaxKind::K_FOR => self.parse_for_expression(),
            SyntaxKind::K_BREAK => Some(Self::parse_break_expression()),
            SyntaxKind::K_CONTINUE => Some(Self::parse_continue_expression()),
            SyntaxKind::K_RETURN => self.parse_return_expression(&span),
            k => self.parse_operator_prefix(k, span),
        }
    }

    /// Parse a prefix operator application, or reject the token.
    ///
    /// Reserved tokens emit their shared policy diagnostic; tokens with no
    /// prefix binding power emit an "unexpected token" error. Either way the
    /// result is `None`. Scope: called only from `parse_prefix_by_kind`.
    fn parse_operator_prefix(&mut self, kind: SyntaxKind, span: Span) -> Option<Expr> {
        if let Some(message) = rejection_for(kind) {
            self.ts.push_reserved_error(span, message);
            return None;
        }
        let Some((bp, op)) = prefix_binding_power(kind) else {
            self.ts
                .push_error(span, format!("unexpected token: {kind:?}"));
            return None;
        };
        let rhs = self.parse_expr(bp)?;
        Some(Expr::Unary {
            op,
            expr: Box::new(rhs),
        })
    }
}
