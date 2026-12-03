//! The private statement tree produced by the top-level statement parser.
//!
//! Upstream keeps no statement in its syntax tree: `decl` lowers a statement
//! straight into rules. The tree here is therefore transient. It exists so the
//! lowering pass reads typed, spanned values instead of re-parsing source, and
//! it never becomes a concrete-syntax-tree node.

use chumsky::error::Simple;

use crate::{
    Span,
    SyntaxKind,
    parser::ast::{Expr, Pattern},
};

/// One parsed top-level `for` statement.
#[derive(Debug)]
pub(crate) struct TopLevelStatement {
    /// Source span from the `for` keyword to the statement's last token.
    pub(crate) span: Span,
    /// The statement tree, or `None` when the statement produced diagnostics.
    pub(crate) tree: Option<Statement>,
    /// Diagnostics produced while parsing the statement.
    pub(crate) diagnostics: Vec<Simple<SyntaxKind>>,
}

/// One statement form, mirroring upstream's `Statement`.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Statement {
    /// `for (binder? atom if guard?) body`.
    For {
        /// Optional `v in` binder.
        binder: Option<String>,
        /// The header relation atom.
        atom: Expr,
        /// Span covering only the header atom.
        atom_span: Span,
        /// Optional `if` guard.
        guard: Option<Expr>,
        /// Span covering only the guard expression.
        guard_span: Option<Span>,
        /// The statement executed for each matching element.
        body: Box<Self>,
        /// Span covering the whole statement.
        span: Span,
    },
    /// `if (condition) then_branch (else else_branch)?`.
    If {
        /// The parenthesized condition.
        condition: Expr,
        /// Span covering only the condition expression.
        condition_span: Span,
        /// Statement executed when the condition holds.
        then_branch: Box<Self>,
        /// Statement executed otherwise.
        else_branch: Option<Box<Self>>,
        /// Span covering the whole statement.
        span: Span,
    },
    /// `match (scrutinee) { pattern -> statement, … }`.
    Match {
        /// Expression being scrutinized.
        scrutinee: Expr,
        /// Span covering only the scrutinee.
        scrutinee_span: Span,
        /// Arms in source order, at least one.
        arms: Vec<MatchArmStatement>,
        /// Span covering the whole statement.
        span: Span,
    },
    /// `(pattern '=')? expr in body`.
    Assign {
        /// The clause contributed by the statement.
        term: StatementTerm,
        /// Statement executed after the assignment.
        body: Box<Self>,
        /// Span covering the whole statement.
        span: Span,
    },
    /// A head atom with an optional `@` location.
    Insert {
        /// Rule head, with `&` lowered through `ref_new`.
        head: Expr,
        /// Span covering only the head atom.
        head_span: Span,
        /// Optional `@` location expression.
        location: Option<Expr>,
        /// Span covering the whole statement.
        span: Span,
    },
    /// `{ statement (';' statement)* }`.
    Block {
        /// The block's statements in source order.
        statements: Vec<Self>,
        /// Span covering the whole block.
        span: Span,
    },
    /// `skip`: contributes no rules.
    Skip {
        /// Span of the `skip` keyword.
        span: Span,
    },
}

/// One `match` statement arm.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct MatchArmStatement {
    /// Pattern matched against the scrutinee.
    pub(crate) pattern: Pattern,
    /// Statement executed for this arm.
    pub(crate) body: Statement,
}

/// The clause an assignment statement contributes.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum StatementTerm {
    /// A condition with no depth-zero `=` in it.
    Condition {
        /// The condition expression.
        expr: Expr,
        /// Span covering the expression.
        span: Span,
    },
    /// A pattern assignment.
    Assignment {
        /// Left-hand pattern.
        pattern: Pattern,
        /// Right-hand value.
        value: Expr,
        /// Span covering the pattern and value.
        span: Span,
    },
}
