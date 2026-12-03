//! CST construction utilities.
//!
//! Provides [`Parsed`], [`ParsedSpans`] and [`build_green_tree`].

use chumsky::error::Simple;
use rowan::GreenNode;

use super::diagnostics::ParseDiagnostic;
use crate::SyntaxKind;

mod spans;
mod tree;

pub use self::spans::ParsedSpans;
pub(crate) use self::tree::build_green_tree;

/// Result of a parse operation.
#[derive(Debug)]
pub struct Parsed {
    green: GreenNode,
    root: super::ast::Root,
    semantic_rules: Vec<super::ast::SemanticRule>,
    errors: Vec<Simple<SyntaxKind>>,
}

impl Parsed {
    pub(super) const fn new(
        green: GreenNode,
        root: super::ast::Root,
        semantic_rules: Vec<super::ast::SemanticRule>,
        errors: Vec<Simple<SyntaxKind>>,
    ) -> Self {
        Self {
            green,
            root,
            semantic_rules,
            errors,
        }
    }

    /// Access the `rowan` green tree.
    #[must_use]
    pub const fn green(&self) -> &GreenNode { &self.green }

    /// Access the typed AST root.
    #[must_use]
    pub const fn root(&self) -> &super::ast::Root { &self.root }

    /// Access parse-time semantic rules synthesized during parsing.
    ///
    /// This currently contains only desugared top-level `for` rules. Rule-body
    /// aggregation classification is performed later via
    /// `Rule::body_terms()`/`Rule::flattened_body_terms()`. Collection literal
    /// lowering is not implemented as a parse-time or current-generation
    /// semantic helper; it is scheduled work for later lowering layers.
    #[must_use]
    pub fn semantic_rules(&self) -> &[super::ast::SemanticRule] { &self.semantic_rules }

    /// Iterate over program diagnostics in parser emission order.
    ///
    /// The iterator constructs each diagnostic when consumed.
    ///
    /// # Examples
    ///
    /// ```rust
    /// use ddlint::{DiagnosticCode, parse};
    ///
    /// let parsed = parse("input R(id: u32) primary value");
    /// assert!(
    ///     parsed.diagnostics().any(|diagnostic| {
    ///         diagnostic.code() == Some(DiagnosticCode::RelationMalformedPrimaryKey)
    ///     }),
    ///     "the malformed primary key should carry a stable code",
    /// );
    /// ```
    pub fn diagnostics(&self) -> impl ExactSizeIterator<Item = ParseDiagnostic> + '_ {
        self.errors.iter().map(ParseDiagnostic::from_error)
    }

    /// Access parser errors collected during recovery.
    ///
    /// This accessor retains the Chumsky error type for existing callers.
    /// Prefer [`Self::diagnostics`] for the project diagnostic contract.
    #[must_use]
    pub fn errors(&self) -> &[Simple<SyntaxKind>] { &self.errors }
}
