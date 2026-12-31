//! Core Pratt parser implementation and entry point.
//!
//! This module defines the [`Pratt`] struct and the public
//! [`parse_expression`] function which tokenizes the source and builds
//! expression trees.

use std::collections::HashMap;

use chumsky::error::Simple;

use super::token_stream::TokenStream;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{Expr, StringLiteral},
        error_messages::DANGLING_ELSE_ERROR,
        reserved_tokens::{complete_reserved_token_errors, rejection_for},
    },
    tokenize_without_trivia,
};

mod delay;
mod diff;
mod postfix;

const MAX_EXPR_DEPTH: usize = 256;

pub(super) struct Pratt<'a, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    pub(in crate::parser::expression) ts: TokenStream<'a, I>,
    /// Tracks recursion depth to reject pathologically nested expressions.
    expr_depth: usize,
    /// Records contexts where bare struct literals should be disallowed or temporarily re-enabled.
    struct_literals: StructLiteralState,
    /// When set, the infix loop stops at `;` so the block parser owns the
    /// separator.
    ///
    /// `;` has no other meaning: outside a block item it is a stray separator
    /// and is reported. The mode is set while block items are parsed and
    /// cleared at every nested delimiter, whose contents are not block items.
    in_block_item: bool,
    /// When set, `return` is rejected because the expression is a rule-body
    /// literal.
    ///
    /// A rule body has no return value, so the spec forbids `return` there.
    /// Closure bodies clear the flag because they are function bodies for this
    /// purpose.
    in_rule_body: bool,
    /// When set, a dot with no following field name ends the expression rather
    /// than reporting a field-access error, so the statement parser sees its
    /// terminating dot.
    statement_mode: bool,
    /// Cache of parsed string literals keyed by start offset to avoid re-parsing.
    pub(super) string_literal_cache: HashMap<usize, StringLiteral>,
}

#[derive(Default)]
struct StructLiteralState {
    /// Suspension depth for each active guard, innermost last.
    ///
    /// Suspension is recorded per guard level: a block or delimiter that
    /// suspends an outer guard must not re-enable struct literals inside a
    /// nested control-flow condition, where `ident {` is ambiguous again.
    suspensions: Vec<usize>,
}

impl StructLiteralState {
    fn activate(&mut self) { self.suspensions.push(0); }

    fn deactivate(&mut self) {
        // The guard depth must not underflow; saturate rather than panic if
        // the scopes are ever unbalanced.
        debug_assert!(
            !self.suspensions.is_empty(),
            "struct literal guard underflow"
        );
        self.suspensions.pop();
    }

    /// Suspend an active struct-literal guard, returning `false` when none is
    /// active so the caller knows the guard was not suspended.
    fn suspend(&mut self) -> bool {
        let Some(suspension) = self.suspensions.last_mut() else {
            return false;
        };
        *suspension += 1;
        true
    }

    fn resume(&mut self) {
        // The suspension depth must not underflow; saturate rather than
        // panic if the scopes are ever unbalanced.
        debug_assert!(
            matches!(self.suspensions.last(), Some(suspension) if *suspension > 0),
            "struct literal guard suspension underflow"
        );
        if let Some(suspension) = self.suspensions.last_mut() {
            *suspension = suspension.saturating_sub(1);
        }
    }

    /// Return `true` when a `{` here may open a struct literal, which requires
    /// either no active guard or a suspended innermost one.
    fn allows_struct_literal(&self) -> bool { !matches!(self.suspensions.last(), Some(&0)) }
}

/// Parse a source string into an [`Expr`].
///
/// This tokenizes the input and runs the Pratt parser, collecting any syntax
/// errors for the caller to handle.
///
/// # Errors
/// Returns a vector of [`Simple`] errors when parsing fails.
#[must_use = "discarding the Result will ignore parse errors"]
pub fn parse_expression(src: &str) -> Result<Expr, Vec<Simple<SyntaxKind>>> {
    parse_with_context(src, false)
}

/// Parse a rule-body literal into an [`Expr`], rejecting `return`.
///
/// A rule body has no return value, so `return` is only valid in a function or
/// closure body. The diagnostic points at the `return` keyword inside any
/// nested block, `if`, or loop, while a closure body still accepts it.
///
/// # Errors
/// Returns a vector of [`Simple`] errors when parsing fails or `return`
/// appears outside a closure body.
#[must_use = "discarding the Result will ignore parse errors"]
pub(crate) fn parse_rule_body_expression(src: &str) -> Result<Expr, Vec<Simple<SyntaxKind>>> {
    parse_with_context(src, true)
}

fn parse_with_context(src: &str, in_rule_body: bool) -> Result<Expr, Vec<Simple<SyntaxKind>>> {
    let mut parser = Pratt::new(tokenize_without_trivia(src).into_iter(), src);
    parser.in_rule_body = in_rule_body;
    let expr = parser.parse_complete();
    let mut errors = parser.ts.take_errors();
    complete_reserved_token_errors(&crate::tokenize_with_trivia(src), &mut errors);
    match expr {
        Some(parsed) if errors.is_empty() => Ok(parsed),
        _ => Err(errors),
    }
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    #[must_use]
    pub(in crate::parser::expression) fn new(tokens: I, src: &str) -> Pratt<'_, I> {
        Pratt {
            ts: TokenStream::new(tokens, src),
            expr_depth: 0,
            struct_literals: StructLiteralState::default(),
            in_block_item: false,
            in_rule_body: false,
            statement_mode: false,
            string_literal_cache: HashMap::new(),
        }
    }

    pub(super) fn allows_struct_literals(&self) -> bool {
        self.struct_literals.allows_struct_literal()
    }

    /// Return `true` while a `;` terminates the current block item.
    pub(super) const fn in_block_item(&self) -> bool { self.in_block_item }

    /// Return `true` when the expression is a rule-body literal.
    pub(super) const fn in_rule_body(&self) -> bool { self.in_rule_body }

    /// Parse subsequent expressions as rule-body terms.
    pub(super) const fn enable_rule_body(&mut self) { self.in_rule_body = true; }

    /// Construct a parser for an expression slot in a statement.
    #[must_use]
    pub(super) fn new_statement(tokens: I, src: &str) -> Pratt<'_, I> {
        let mut pratt = Self::new(tokens, src);
        pratt.statement_mode = true;
        pratt
    }

    /// Construct a parser for a statement that is itself a block item.
    #[must_use]
    pub(super) fn new_statement_block_item(tokens: I, src: &str) -> Pratt<'_, I> {
        let mut pratt = Self::new_statement(tokens, src);
        pratt.in_block_item = true;
        pratt
    }

    /// Whether a dot without a following field name ends the expression.
    pub(super) const fn in_statement(&self) -> bool { self.statement_mode }

    /// Report an unfinished expression at `end` rather than at end of input.
    pub(super) const fn set_eof_end(&mut self, end: usize) { self.ts.set_eof_end(end); }

    /// Run `f` for a closure body, where `return` is legal again.
    ///
    /// A closure is a function body for the purpose of the `return`
    /// restriction, so the rule-body context ends at the `|…|` and resumes
    /// after the body.
    pub(super) fn with_closure_body_scope<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        let previous = std::mem::replace(&mut self.in_rule_body, false);
        let result = f(self);
        self.in_rule_body = previous;
        result
    }

    pub(super) fn with_struct_literals_suspended<R>(
        &mut self,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.with_struct_literal_scope(StructLiteralState::suspend, StructLiteralState::resume, f)
    }

    pub(super) fn with_struct_literal_activation<R>(
        &mut self,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.with_struct_literal_scope(
            |state| {
                state.activate();
                true
            },
            StructLiteralState::deactivate,
            f,
        )
    }

    fn with_struct_literal_scope<R>(
        &mut self,
        setup: impl FnOnce(&mut StructLiteralState) -> bool,
        teardown: impl FnOnce(&mut StructLiteralState),
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        if !setup(&mut self.struct_literals) {
            return f(self);
        }
        let result = f(self);
        teardown(&mut self.struct_literals);
        result
    }

    pub(super) fn with_depth_check<R>(
        &mut self,
        f: impl FnOnce(&mut Self) -> Option<R>,
    ) -> Option<R> {
        if self.expr_depth >= MAX_EXPR_DEPTH {
            let sp = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts.push_error(sp, "expression nesting too deep");
            return None;
        }
        self.expr_depth += 1;
        let result = f(self);
        self.expr_depth -= 1;
        result
    }

    pub(super) fn parse_expr(&mut self, min_bp: u8) -> Option<Expr> {
        self.with_depth_check(|this| this.parse_expr_inner(min_bp))
    }

    /// Parse one complete expression, reporting trailing tokens as errors.
    ///
    /// Used where the caller owns an exact token range: a leftover token is a
    /// defect in that range rather than a continuation of the expression.
    pub(super) fn parse_complete(&mut self) -> Option<Expr> {
        let expr = self.parse_expr(0);
        if expr.is_some() {
            self.report_trailing_tokens();
        } else if !self.ts.has_errors() {
            self.ts.push_error(self.ts.eof_span(), "invalid expression");
        }
        expr
    }

    /// Report every token left after a complete expression.
    ///
    /// A dangling `else` ends the report: the rest of its branch belongs to
    /// the `else` already reported, and further token errors would bury it.
    fn report_trailing_tokens(&mut self) {
        for (kind, span) in self.ts.drain_unexpected_tokens() {
            self.report_unexpected(kind, span);
            if kind == SyntaxKind::K_ELSE {
                break;
            }
        }
    }

    /// Report one token that followed a complete expression.
    ///
    /// A stray `else` is the dangling-else case rather than a generic token
    /// error, because it means an `if` branch was not a term.
    fn report_unexpected(&mut self, kind: SyntaxKind, span: Span) {
        if kind == SyntaxKind::K_ELSE {
            self.ts.push_error(span, DANGLING_ELSE_ERROR);
        } else if let Some(message) = rejection_for(kind) {
            self.ts.push_reserved_error(span, message);
        } else {
            self.ts
                .push_error(span, format!("unexpected token: {kind:?}"));
        }
    }

    /// End offset of the last token the parser consumed.
    pub(in crate::parser::expression) const fn last_consumed_end(&self) -> usize {
        self.ts.last_end()
    }

    fn parse_expr_inner(&mut self, min_bp: u8) -> Option<Expr> {
        let prefix = self.parse_prefix()?;
        let lhs = self.parse_postfix(prefix)?;
        self.parse_infix(lhs, min_bp)
    }

    /// Run `f` while parsing one block item.
    ///
    /// A block item needs both states at once: `;` terminates the item so a
    /// construct tail cannot swallow the separator, and struct literals stay
    /// suspended because `{ ident :` inside a block starts a nested item
    /// rather than a struct value.
    pub(super) fn with_block_item_scope<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.with_semicolon_scope(true, |this| this.with_struct_literals_suspended(f))
    }

    /// Run `f` inside a nested delimiter, whose contents are not block items.
    ///
    /// A `;` there is a stray separator and is reported, and struct literals
    /// are allowed, so the two pieces of block state are restored together at
    /// the delimiter.
    pub(super) fn with_nested_delimiter_scope<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.with_semicolon_scope(false, |this| this.with_struct_literals_suspended(f))
    }

    /// Run `f` for a `for`-loop guard.
    ///
    /// The guard is a control-flow prefix like an `if` condition, so the
    /// struct-literal guard stays active: `ident {` there is a variable
    /// followed by a block, not a struct literal (`BG-D6`).
    pub(super) fn with_guard_expression_scope<R>(&mut self, f: impl FnOnce(&mut Self) -> R) -> R {
        self.with_semicolon_scope(false, |this| this.with_struct_literal_activation(f))
    }

    fn with_semicolon_scope<R>(&mut self, terminates: bool, f: impl FnOnce(&mut Self) -> R) -> R {
        let previous = std::mem::replace(&mut self.in_block_item, terminates);
        let result = f(self);
        self.in_block_item = previous;
        result
    }

    /// Parse a type expression following `:` or `as`.
    ///
    /// The RHS of ascriptions, and casts, should not consume infix operators
    /// belonging to the outer expression. Parsing the type with the highest
    /// possible binding power ensures only atomic type expressions are captured.
    pub(super) fn parse_type(&mut self) -> Option<Expr> {
        let ty = self.parse_expr(u8::MAX)?;
        if matches!(
            self.ts.peek_kind(),
            Some(SyntaxKind::T_COLON | SyntaxKind::K_AS)
        ) {
            let sp = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
            self.ts
                .push_error(sp, "chained type operators are not allowed");
        }
        Some(ty)
    }
}
