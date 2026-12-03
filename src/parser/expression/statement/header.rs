//! The header of a top-level `for` statement.
//!
//! Upstream parses `for ( atom False )` with an optional `if expr` guard, where
//! `atom` itself begins with an optional `varIdent <* "in"` binder. The header
//! is therefore `for ( (LcName 'in')? HeaderAtom ('if' Expr)? )`: the iterable
//! is always a relation atom, never an arbitrary expression.

use super::{
    StatementParser,
    delimiter::{TokenView, matching_delimiter, scan_top_level},
};
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{Expr, UnaryOp},
        error_messages::{TOP_LEVEL_FOR_ATOM_ERROR, TOP_LEVEL_FOR_BINDER_ERROR},
    },
};

/// One parsed header.
pub(super) struct Header {
    /// Optional `v in` binder.
    pub(super) binder: Option<String>,
    /// The iterable atom.
    pub(super) atom: Expr,
    /// Span covering only the atom.
    pub(super) atom_span: Span,
    /// Optional `if` guard.
    pub(super) guard: Option<Expr>,
    /// Span covering only the guard.
    pub(super) guard_span: Option<Span>,
}

impl StatementParser<'_> {
    /// Parse a header after the `for` keyword.
    ///
    /// Consumes through the header's closing `)`. Any malformed part reports
    /// one diagnostic and returns `None`.
    pub(super) fn parse_header(&mut self) -> Option<Header> {
        if !self.expect(SyntaxKind::T_LPAREN, "expected `(` after `for`") {
            return None;
        }
        let open = self.cursor - 1;
        let Some(close) = matching_delimiter(self.tokens, open, self.limit) else {
            let span = self.span_of(open, open + 1).unwrap_or(0..0);
            self.report(span, "expected `)` to close the `for` header");
            return None;
        };
        let content_start = open + 1;
        let guard_index = scan_top_level(
            TokenView {
                tokens: self.tokens,
                src: self.src,
            },
            content_start,
            close,
            SyntaxKind::K_IF,
        );
        let binder_in = scan_top_level(
            TokenView {
                tokens: self.tokens,
                src: self.src,
            },
            content_start,
            close,
            SyntaxKind::K_IN,
        );
        let (binder, atom_start) = self.header_binder(content_start, binder_in, guard_index)?;
        let atom_end = guard_index.unwrap_or(close);
        let header_span = self.span_of(open, close + 1).unwrap_or(0..0);
        let (atom, atom_span) = self.header_atom(atom_start, atom_end, header_span)?;
        let (guard, guard_span) = self.header_guard(guard_index, close)?;
        self.cursor = close;
        self.bump();
        Some(Header {
            binder,
            atom,
            atom_span,
            guard,
            guard_span,
        })
    }

    /// Determine the binder and where the atom starts.
    fn header_binder(
        &mut self,
        content_start: usize,
        binder_in: Option<usize>,
        guard_index: Option<usize>,
    ) -> Option<(Option<String>, usize)> {
        match binder_in {
            Some(in_index) if guard_index.is_none_or(|guard| in_index < guard) => {
                let name = self.parse_binder(content_start, in_index)?;
                Some((Some(name), in_index + 1))
            }
            _ => Some((None, content_start)),
        }
    }

    /// Parse and validate the header atom.
    fn header_atom(&mut self, start: usize, end: usize, header_span: Span) -> Option<(Expr, Span)> {
        let atom_span = self.span_of(start, end).unwrap_or(header_span);
        if self.header_atom_is_deferred(start, end) {
            self.report(atom_span, TOP_LEVEL_FOR_ATOM_ERROR);
            return None;
        }
        let before = self.diagnostics.len();
        let parsed_atom = self.parse_atom_range(start, end);
        let Some(atom) = parsed_atom.filter(is_atom) else {
            if self.diagnostics.len() == before {
                self.report(atom_span, TOP_LEVEL_FOR_ATOM_ERROR);
            }
            return None;
        };
        if self.diagnostics.len() > before {
            return None;
        }
        Some((atom, atom_span))
    }

    /// Parse the optional guard and its span.
    fn header_guard(
        &mut self,
        guard_index: Option<usize>,
        close: usize,
    ) -> Option<(Option<Expr>, Option<Span>)> {
        let Some(if_index) = guard_index else {
            return Some((None, None));
        };
        let expr = self.parse_expr_range(if_index + 1, close)?;
        let span = self.span_of(if_index + 1, close)?;
        Some((Some(expr), Some(span)))
    }

    /// Parse and validate the binder tokens before `in`.
    fn parse_binder(&mut self, start: usize, in_index: usize) -> Option<String> {
        let span = self.span_of(start, in_index).unwrap_or(0..0);
        let text = self.text_of(start, in_index).unwrap_or("");
        let is_single_lower_case = in_index == start + 1
            && self.kind_at(start) == Some(SyntaxKind::T_IDENT)
            && text.chars().next().is_some_and(|first| {
                first.is_ascii_lowercase() || (first == '_' && text.len() > 1)
            });
        if !is_single_lower_case {
            self.report(span, TOP_LEVEL_FOR_BINDER_ERROR);
            return None;
        }
        Some(text.to_owned())
    }

    /// Whether the atom uses a form whose support is scheduled elsewhere.
    ///
    /// The bracket-form atom `R[e]` belongs to the bit-slice decision (roadmap
    /// 2.6.14) and a named argument `R(.f = e)` to struct syntax (roadmap
    /// 2.6.11). Both report the atom diagnostic rather than a raw token error
    /// so the deferred claim stays visible.
    fn header_atom_is_deferred(&self, start: usize, end: usize) -> bool {
        let mut depth = 0usize;
        for index in start..end {
            if self.is_deferred_at(index, depth) {
                return true;
            }
            depth = updated_depth(self.kind_at(index), depth);
        }
        false
    }

    /// Whether this index and depth hold a deferred form.
    ///
    /// A bracket-form atom is at the atom's own level; a named argument is
    /// inside its argument list.
    fn is_deferred_at(&self, index: usize, depth: usize) -> bool {
        if depth == 0 {
            return self.kind_at(index) == Some(SyntaxKind::T_LBRACKET);
        }
        if depth == 1 {
            return self.is_named_argument(index);
        }
        false
    }

    /// Whether the tokens at `index` are `.name =`.
    fn is_named_argument(&self, index: usize) -> bool {
        if self.kind_at(index) != Some(SyntaxKind::T_DOT) {
            return false;
        }
        if self.kind_at(index + 1) != Some(SyntaxKind::T_IDENT) {
            return false;
        }
        self.kind_at(index + 2) == Some(SyntaxKind::T_EQ)
    }
}

/// Bracket depth after `kind`.
const fn updated_depth(kind: Option<SyntaxKind>, depth: usize) -> usize {
    match kind {
        Some(SyntaxKind::T_LPAREN | SyntaxKind::T_LBRACE | SyntaxKind::T_LBRACKET) => depth + 1,
        Some(SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACE | SyntaxKind::T_RBRACKET) => {
            depth.saturating_sub(1)
        }
        _ => depth,
    }
}

/// Whether `expr` has the shape of upstream's `atom`.
///
/// A bare relation name, a call, and the delay, diff, and by-reference
/// wrappers around either are atoms. Anything else, including a unary `not`,
/// a literal, or a group, is not. Both the top-level header and an insert head
/// use this shape.
pub(super) fn is_atom(expression: &Expr) -> bool {
    delay_count(expression) <= 1 && atom_shape(expression)
}

/// Whether the expression has an atom's shape, ignoring the delay limit.
fn atom_shape(expression: &Expr) -> bool {
    match expression {
        Expr::Variable(name) => is_relation_name(name),
        Expr::Apply { callee, .. } | Expr::Call { callee, .. } => is_atom_callee(callee),
        Expr::AtomDiff { expr }
        | Expr::AtomDelay { expr, .. }
        | Expr::Unary {
            op: UnaryOp::Ref,
            expr,
        } => atom_shape(expr),
        _ => false,
    }
}

/// Whether `expr` can be the callee of an atom's argument list.
fn is_atom_callee(expression: &Expr) -> bool {
    match expression {
        Expr::Variable(name) => is_relation_name(name),
        Expr::AtomDiff { expr } | Expr::AtomDelay { expr, .. } => is_atom_callee(expr),
        _ => false,
    }
}

/// Whether `name` ends in an upper-case relation name.
fn is_relation_name(name: &str) -> bool {
    name.rsplit("::")
        .next()
        .and_then(|terminal| terminal.chars().next())
        .is_some_and(char::is_uppercase)
}

/// Number of `-<N>` delay wrappers around an atom.
fn delay_count(expression: &Expr) -> usize {
    match expression {
        Expr::AtomDelay { expr, .. } => 1 + delay_count(expr),
        Expr::AtomDiff { expr }
        | Expr::Unary {
            op: UnaryOp::Ref,
            expr,
        } => delay_count(expr),
        Expr::Apply { callee, .. } | Expr::Call { callee, .. } => delay_count(callee),
        _ => 0,
    }
}
