//! Typed access to spec-form primary-key clauses.
//!
//! Upstream `DDlog` reads a key clause as exactly one lowercase binder and a
//! required expression that selects the key from the bound row
//! (`Parse.hs`: `KeyExpr nopos <$> (parens varIdent) <*> expr`). The clause
//! already lives in the relation's CST; this module exposes its binder, clause
//! span, and expression text without adding a new node.

mod clause;

use chumsky::error::Simple;

use super::{Relation, RelationParseErrors};
use crate::{
    Span,
    SyntaxKind,
    parser::{ast::Expr, expression::parse_expression, span_utils::shift_errors},
};

/// A spec-form primary-key clause on a relation declaration.
///
/// A clause always carries one binder and one expression. The expression is
/// captured as source text and parsed lazily, so a syntactically valid clause
/// can still expose an expression whose tree is invalid.
///
/// # Examples
///
/// ```
/// # use ddlint::parse;
/// #
/// # let parsed = parse("input relation Book(row: BookRow) primary key (row) row.id");
/// # let relation = parsed
/// #     .root()
/// #     .relations()
/// #     .into_iter()
/// #     .next()
/// #     .expect("relation");
/// # let key = relation
/// #     .primary_key()
/// #     .expect("valid key")
/// #     .expect("key present");
/// assert_eq!(key.binder().name(), "row");
/// assert_eq!(key.expression().text(), "row.id");
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct PrimaryKey {
    binder: PrimaryKeyBinder,
    span: Span,
    expression: PrimaryKeyExpression,
}

impl PrimaryKey {
    /// The single binder that names the row.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let src = "input relation R(x: u32) primary key (x) x.id";
    /// # let parsed = parse(src);
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// assert_eq!(&src[key.binder().span()], "x");
    /// ```
    #[must_use]
    pub const fn binder(&self) -> &PrimaryKeyBinder { &self.binder }

    /// Span from the `primary` keyword through the end of the expression.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let src = "input relation R(x: u32) primary key (x) x.id";
    /// # let parsed = parse(src);
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// assert_eq!(&src[key.span()], "primary key (x) x.id");
    /// ```
    #[must_use]
    pub fn span(&self) -> Span { self.span.clone() }

    /// Expression that selects the key from the bound row.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let parsed = parse("input relation R(row: Row) primary key (row) row.id");
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// assert_eq!(key.expression().text(), "row.id");
    /// ```
    #[must_use]
    pub const fn expression(&self) -> &PrimaryKeyExpression { &self.expression }
}

/// A single binder in a primary-key clause.
///
/// # Examples
///
/// ```
/// # use ddlint::parse;
/// #
/// # let src = "input relation R(row: Row) primary key (row) row.id";
/// # let parsed = parse(src);
/// # let relation = parsed
/// #     .root()
/// #     .relations()
/// #     .into_iter()
/// #     .next()
/// #     .expect("relation");
/// # let key = relation
/// #     .primary_key()
/// #     .expect("valid key")
/// #     .expect("key present");
/// # let binder = key.binder();
/// assert_eq!(binder.name(), "row");
/// assert_eq!(&src[binder.span()], "row");
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct PrimaryKeyBinder {
    name: String,
    span: Span,
}

impl PrimaryKeyBinder {
    /// Name written for this binder.
    #[must_use]
    pub fn name(&self) -> &str { &self.name }

    /// Precise source span for the binder name.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let src = "input relation R(x: u32) primary key (x) x.id";
    /// # let parsed = parse(src);
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// # let binder = key.binder();
    /// assert_eq!(&src[binder.span()], "x");
    /// ```
    #[must_use]
    pub fn span(&self) -> Span { self.span.clone() }
}

/// Source text of the expression that follows a primary-key binder group.
///
/// The text is bounded by non-trivia tokens, so surrounding whitespace and
/// trailing comments are excluded while interior trivia is kept verbatim.
///
/// # Examples
///
/// ```
/// # use ddlint::parse;
/// #
/// # let parsed = parse("input relation R(row: Row) primary key (row) (row.a, row.b)");
/// # let relation = parsed
/// #     .root()
/// #     .relations()
/// #     .into_iter()
/// #     .next()
/// #     .expect("relation");
/// # let key = relation
/// #     .primary_key()
/// #     .expect("valid key")
/// #     .expect("key present");
/// # let expression = key.expression();
/// assert_eq!(expression.text(), "(row.a, row.b)");
/// ```
#[derive(Debug, Clone, PartialEq)]
pub struct PrimaryKeyExpression {
    text: String,
    span: Span,
}

impl PrimaryKeyExpression {
    /// Expression source text.
    #[must_use]
    pub fn text(&self) -> &str { &self.text }

    /// Source span covering [`Self::text`].
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let src = "input relation R(row: Row) primary key (row) row.id";
    /// # let parsed = parse(src);
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// # let expression = key.expression();
    /// assert_eq!(&src[expression.span()], expression.text());
    /// ```
    #[must_use]
    pub fn span(&self) -> Span { self.span.clone() }

    /// Parse the expression text into an [`Expr`].
    ///
    /// Error spans are reported in source-absolute coordinates.
    ///
    /// # Errors
    ///
    /// Returns the expression parser's diagnostics when the text is not a
    /// well-formed `DDlog` expression.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let parsed = parse("input relation R(row: Row) primary key (row) (row.a, row.b)");
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// # let key = relation
    /// #     .primary_key()
    /// #     .expect("valid key")
    /// #     .expect("key present");
    /// let sexpr = key
    ///     .expression()
    ///     .parse()
    ///     .expect("valid expression")
    ///     .to_sexpr();
    /// assert_eq!(sexpr, "(tuple (field row a) (field row b))");
    /// ```
    pub fn parse(&self) -> Result<Expr, Vec<Simple<SyntaxKind>>> {
        parse_expression(&self.text).map_err(|errors| shift_errors(errors, self.span.start))
    }
}

impl Relation {
    /// Primary-key clause if specified.
    ///
    /// `Ok(None)` means no primary-key clause is present, or that the body is
    /// the bracket form, which cannot carry one. For a keyed input relation the
    /// returned [`PrimaryKey`] carries the binder and the expression.
    ///
    /// # Errors
    ///
    /// Returns [`RelationParseErrors`] when a `primary key` clause is present
    /// but does not hold exactly one lowercase binder and a required
    /// expression, or when the relation body is malformed or missing so the
    /// columns cannot be skipped.
    ///
    /// # Examples
    ///
    /// ```
    /// # use ddlint::parse;
    /// #
    /// # let parsed =
    /// #     parse("input relation Book(row: BookRow) primary key (row) (row.author, row.title)");
    /// # let relation = parsed
    /// #     .root()
    /// #     .relations()
    /// #     .into_iter()
    /// #     .next()
    /// #     .expect("relation");
    /// let key = relation
    ///     .primary_key()
    ///     .expect("valid key")
    ///     .expect("key present");
    /// assert_eq!(key.binder().name(), "row");
    /// assert_eq!(key.expression().text(), "(row.author, row.title)");
    /// ```
    pub fn primary_key(&self) -> Result<Option<PrimaryKey>, RelationParseErrors> {
        clause::clause_of(&self.syntax)
    }
}

#[cfg(test)]
mod tests;
