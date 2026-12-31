//! Semantic rule representation for top-level `for` lowering.
//!
//! Upstream lowers a top-level `for` statement into rules during parsing and
//! keeps no statement in its syntax tree. The same split applies here:
//! [`SemanticRule`] is the only public product of lowering, and it carries the
//! statement's span, its index, and one spanned term per contributed clause so
//! semantic analysis never re-parses source text.

use super::{Expr, RuleAssignment};
use crate::Span;

/// Origin of a semantic rule emitted by the parser.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SemanticRuleOrigin {
    /// Rule produced by lowering a top-level `for` statement.
    TopLevelFor,
}

/// One body term of a lowered rule, in evaluation order.
///
/// The terms are the concatenation of what each statement on the path to the
/// rule's insert statement contributes. Erasing every
/// [`SemanticBodyTerm::Assignment`] to the equivalent `Condition` reproduces
/// upstream's `RHSCondition` term exactly.
#[derive(Debug, Clone, PartialEq)]
pub enum SemanticBodyTerm {
    /// A positive relation atom with an optional `v in` binder.
    Literal(SemanticLiteral),
    /// A guard, an `if` condition or its negation, a `match` arm filter, or an
    /// `expr in` statement without a top-level `=`.
    Condition {
        /// The condition expression.
        expr: Expr,
        /// Source span covering the expression.
        span: Span,
    },
    /// A `pattern = expr in` statement.
    Assignment {
        /// The pattern and its value.
        assignment: RuleAssignment,
        /// Source span covering the pattern and value.
        span: Span,
    },
}

impl SemanticBodyTerm {
    /// Source span covering this term.
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Self::Literal(literal) => literal.span(),
            Self::Condition { span, .. } | Self::Assignment { span, .. } => span.clone(),
        }
    }
}

/// A relation atom read by a lowered rule.
#[derive(Debug, Clone, PartialEq)]
pub struct SemanticLiteral {
    /// Binder introduced by the `for` header, when present.
    binder: Option<String>,
    /// The relation atom.
    atom: Expr,
    /// Source span covering the atom.
    span: Span,
}

impl SemanticLiteral {
    /// Build one literal term.
    pub(crate) const fn new(binder: Option<String>, atom: Expr, span: Span) -> Self {
        Self { binder, atom, span }
    }

    /// Binder introduced by the `for` header, if any.
    #[must_use]
    pub fn binder(&self) -> Option<&str> { self.binder.as_deref() }

    /// The relation atom.
    #[must_use]
    pub const fn atom(&self) -> &Expr { &self.atom }

    /// Source span covering the atom.
    #[must_use]
    pub fn span(&self) -> Span { self.span.clone() }
}

/// Parameters for constructing a semantic rule.
///
/// Only lowering builds one; callers read the accessors on [`SemanticRule`].
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct SemanticRuleSpec {
    /// Origin category of the rule.
    pub(crate) origin: SemanticRuleOrigin,
    /// Index of the top-level statement that produced the rule.
    pub(crate) statement_index: usize,
    /// Span of the whole top-level statement.
    pub(crate) source_span: Span,
    /// Head expression of the rule.
    pub(crate) head: Expr,
    /// Source span covering the head atom.
    pub(crate) head_span: Span,
    /// Optional `@` location expression.
    pub(crate) location: Option<Expr>,
    /// Body terms in evaluation order.
    pub(crate) body: Vec<SemanticBodyTerm>,
}

/// A rule produced by lowering a top-level `for` statement.
///
/// # Examples
///
/// ```rust
/// use ddlint::parse;
///
/// let parsed = parse("for (r in A(a)) B(a)");
/// let rule = parsed.semantic_rules().first().expect("one lowered rule");
/// assert_eq!(rule.statement_index(), 0);
/// assert_eq!(rule.head().to_sexpr(), "(call B a)");
/// assert_eq!(rule.body().len(), 1);
/// assert_eq!(
///     rule.body().first().and_then(|term| match term {
///         ddlint::parser::ast::SemanticBodyTerm::Literal(literal) => literal.binder(),
///         _ => None,
///     }),
///     Some("r"),
/// );
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct SemanticRule {
    origin: SemanticRuleOrigin,
    statement_index: usize,
    source_span: Span,
    head: Expr,
    head_span: Span,
    location: Option<Expr>,
    body: Vec<SemanticBodyTerm>,
}

impl SemanticRule {
    /// Construct a semantic rule.
    pub(crate) fn new(spec: SemanticRuleSpec) -> Self {
        Self {
            origin: spec.origin,
            statement_index: spec.statement_index,
            source_span: spec.source_span,
            head: spec.head,
            head_span: spec.head_span,
            location: spec.location,
            body: spec.body,
        }
    }

    /// Origin category for this rule.
    #[must_use]
    pub const fn origin(&self) -> SemanticRuleOrigin { self.origin }

    /// Index of the top-level statement that produced this rule.
    #[must_use]
    pub const fn statement_index(&self) -> usize { self.statement_index }

    /// Span of the whole top-level statement that produced this rule.
    #[must_use]
    pub fn source_span(&self) -> Span { self.source_span.clone() }

    /// Rule head expression.
    #[must_use]
    pub const fn head(&self) -> &Expr { &self.head }

    /// Source span covering the head atom.
    #[must_use]
    pub fn head_span(&self) -> Span { self.head_span.clone() }

    /// Optional `@` location expression.
    #[must_use]
    pub const fn location(&self) -> Option<&Expr> { self.location.as_ref() }

    /// Body terms in evaluation order.
    #[must_use]
    pub fn body(&self) -> &[SemanticBodyTerm] { &self.body }
}
