//! Owned semantic model types for symbol tables and scope resolution.
//!
//! The semantic model stores only owned data and opaque identifiers so it can
//! be shared safely across linter worker threads.

use std::collections::{HashMap, HashSet};

pub use super::scope_origin::{ScopeKind, ScopeOrigin};
use crate::Span;

/// Opaque identifier for one scope in a semantic model.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ScopeId(pub(crate) usize);

/// Opaque identifier for one declared symbol in a semantic model.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SymbolId(pub(crate) usize);

/// Declaration category recorded in the symbol table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DeclarationKind {
    /// Top-level relation declaration.
    Relation,
    /// Top-level function declaration.
    Function,
    /// Top-level type declaration.
    Type,
    /// Rule-local binding introduced by a head, assignment, or `for` pattern.
    RuleBinding,
}

/// Provenance for one symbol record.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolOrigin {
    /// Symbol comes from a top-level relation declaration.
    RelationDeclaration,
    /// Symbol comes from a top-level function declaration.
    FunctionDeclaration,
    /// Symbol comes from a top-level type declaration.
    TypeDeclaration,
    /// Symbol comes from a variable in a rule head.
    RuleHead,
    /// Symbol comes from a variable in a desugared semantic rule head.
    SemanticRuleHead,
    /// Symbol comes from an assignment pattern.
    AssignmentPattern,
    /// Symbol comes from a `for`-loop pattern.
    ForPattern,
    /// Symbol comes from a closure parameter.
    ClosureParameter,
}

/// Name-use category recorded by semantic analysis.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UseKind {
    /// Use of a relation-like atom in a rule position.
    Relation,
    /// Use of a rule-local variable.
    Variable,
}

/// Provenance for one recorded use site.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UseOrigin {
    /// Relation use from a rule head, which writes to the relation.
    RelationHead,
    /// Relation use from a normal rule-body atom or semantic-rule body atom.
    RelationBody,
    /// Relation use from a `for` iterable expression.
    ForIterable,
    /// Relation use from a `for` guard expression.
    ForGuard,
    /// Variable use recorded while traversing expressions.
    Variable,
}

impl UseOrigin {
    /// Return `true` when this origin is a read-like relation position.
    #[must_use]
    pub const fn is_relation_read(self) -> bool {
        matches!(
            self,
            Self::RelationBody | Self::ForIterable | Self::ForGuard
        )
    }
}

impl SymbolOrigin {
    /// Return `true` when this binding is user-authored and warning-eligible.
    #[must_use]
    pub const fn is_warning_eligible_rule_binding(self) -> bool {
        matches!(
            self,
            Self::RuleHead | Self::AssignmentPattern | Self::ForPattern
        )
    }
}

/// Final name-resolution result for one use site.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Resolution {
    /// The use resolved to a recorded symbol.
    Resolved(SymbolId),
    /// The use did not resolve to any visible symbol.
    Unresolved,
    /// The use is intentionally ignored, for example `_`.
    Ignored,
}

/// One lexical scope in the semantic model.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Scope {
    pub(crate) kind: ScopeKind,
    pub(crate) parent: Option<ScopeId>,
    pub(crate) origin: ScopeOrigin,
    pub(crate) span: Span,
}

impl Scope {
    /// Category of this scope.
    #[must_use]
    pub const fn kind(&self) -> ScopeKind { self.kind }

    /// Parent scope, if any.
    #[must_use]
    pub const fn parent(&self) -> Option<ScopeId> { self.parent }

    /// Provenance for this scope.
    #[must_use]
    pub const fn origin(&self) -> ScopeOrigin { self.origin }

    /// Source span covering the scope owner.
    #[must_use]
    pub const fn span(&self) -> &Span { &self.span }
}

/// One declaration or binding recorded in the symbol table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Symbol {
    pub(crate) name: String,
    pub(crate) kind: DeclarationKind,
    pub(crate) origin: SymbolOrigin,
    pub(crate) scope: ScopeId,
    pub(crate) span: Span,
    pub(crate) name_span: Option<Span>,
    pub(crate) source_order: usize,
    pub(crate) visible_from_rule_order: usize,
}

impl Symbol {
    /// Symbol name as written in the source.
    #[must_use]
    pub fn name(&self) -> &str { &self.name }

    /// Declaration category.
    #[must_use]
    pub const fn kind(&self) -> DeclarationKind { self.kind }

    /// Provenance for this symbol.
    #[must_use]
    pub const fn origin(&self) -> SymbolOrigin { self.origin }

    /// Scope that owns this symbol.
    #[must_use]
    pub const fn scope(&self) -> ScopeId { self.scope }

    /// Source span that introduced this symbol.
    #[must_use]
    pub const fn span(&self) -> &Span { &self.span }

    /// Precise source span for the identifier token, when captured.
    #[must_use]
    pub const fn name_span(&self) -> Option<&Span> { self.name_span.as_ref() }

    /// Stable source-order index within the owning scope.
    #[must_use]
    pub const fn source_order(&self) -> usize { self.source_order }

    /// First top-level rule-body position where this symbol becomes visible.
    #[must_use]
    pub const fn visible_from_rule_order(&self) -> usize { self.visible_from_rule_order }
}

/// One recorded name use together with its resolution outcome.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UseSite {
    pub(crate) name: String,
    pub(crate) kind: UseKind,
    pub(crate) origin: UseOrigin,
    pub(crate) scope: ScopeId,
    pub(crate) span: Span,
    pub(crate) source_order: usize,
    pub(crate) resolution: Resolution,
}

impl UseSite {
    /// Name text used at this site.
    #[must_use]
    pub fn name(&self) -> &str { &self.name }

    /// Use category.
    #[must_use]
    pub const fn kind(&self) -> UseKind { self.kind }

    /// Provenance for this use site.
    #[must_use]
    pub const fn origin(&self) -> UseOrigin { self.origin }

    /// Scope in which the use occurred.
    #[must_use]
    pub const fn scope(&self) -> ScopeId { self.scope }

    /// Source span covering this use site.
    #[must_use]
    pub const fn span(&self) -> &Span { &self.span }

    /// Stable source-order index for this use site.
    #[must_use]
    pub const fn source_order(&self) -> usize { self.source_order }

    /// Resolution outcome for this use site.
    #[must_use]
    pub const fn resolution(&self) -> Resolution { self.resolution }
}

/// Immutable semantic-analysis result for one parsed `DDlog` program.
///
/// Use scope and symbol identifiers with the model that produced them. The
/// slice accessors iterate in build order, and the indexed accessors resolve
/// individual identifiers within that model.
///
/// # Examples
///
/// ```rust
/// use ddlint::{parse, sema};
///
/// let parsed = parse("input relation Source(x: u32)\nOutput(x) :- Source(x).");
/// let model = sema::build(&parsed);
/// assert!(
///     model.scope(model.program_scope()).is_some(),
///     "the program scope should exist"
/// );
/// for (id, symbol) in model.relation_symbols() {
///     let indexed = model.symbol(id).expect("the relation id should be indexed");
///     assert_eq!(
///         indexed.name(),
///         symbol.name(),
///         "the symbol lookup should agree"
///     );
/// }
/// assert!(
///     model
///         .uses()
///         .iter()
///         .any(|site| model.resolved_symbol(site).is_some()),
///     "the rule should contain a resolved use",
/// );
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SemanticModel {
    pub(crate) program_scope: ScopeId,
    pub(crate) scopes: Vec<Scope>,
    pub(crate) symbols: Vec<Symbol>,
    pub(crate) uses: Vec<UseSite>,
    /// Precomputed index mapping relation declaration spans to symbol IDs.
    pub(crate) span_to_relation_symbol: HashMap<Span, SymbolId>,
    /// Precomputed set of symbol IDs that have at least one resolved read-like use.
    pub(crate) symbols_with_reads: HashSet<SymbolId>,
    /// Precomputed set of rule-binding symbol IDs with resolved variable uses.
    pub(crate) symbols_with_variable_uses: HashSet<SymbolId>,
}

impl SemanticModel {
    /// Return the program scope identifier.
    #[must_use]
    pub const fn program_scope(&self) -> ScopeId { self.program_scope }

    /// Return every recorded scope in stable build order.
    #[must_use]
    pub fn scopes(&self) -> &[Scope] { &self.scopes }

    /// Return every recorded symbol in stable build order.
    #[must_use]
    pub fn symbols(&self) -> &[Symbol] { &self.symbols }

    /// Return every recorded relation declaration together with its symbol id.
    pub fn relation_symbols(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> + '_ {
        self.symbols
            .iter()
            .enumerate()
            .filter(|(_, symbol)| symbol.kind() == DeclarationKind::Relation)
            .map(|(index, symbol)| (SymbolId(index), symbol))
    }

    /// Return every warning-eligible rule-local binding together with its symbol id.
    pub fn rule_binding_symbols(&self) -> impl Iterator<Item = (SymbolId, &Symbol)> + '_ {
        self.symbols
            .iter()
            .enumerate()
            .filter(|(_, symbol)| {
                symbol.kind() == DeclarationKind::RuleBinding
                    && symbol.origin().is_warning_eligible_rule_binding()
            })
            .map(|(index, symbol)| (SymbolId(index), symbol))
    }

    /// Return every recorded use site in stable build order.
    #[must_use]
    pub fn uses(&self) -> &[UseSite] { &self.uses }

    /// Return one scope by opaque identifier.
    #[must_use]
    pub fn scope(&self, id: ScopeId) -> Option<&Scope> { self.scopes.get(id.0) }

    /// Return one symbol by opaque identifier.
    #[must_use]
    pub fn symbol(&self, id: SymbolId) -> Option<&Symbol> { self.symbols.get(id.0) }

    /// Return the relation symbol declared at the given span, if any.
    #[must_use]
    pub fn relation_symbol_at_span(&self, span: &Span) -> Option<SymbolId> {
        self.span_to_relation_symbol.get(span).copied()
    }

    /// Return `true` when the relation has at least one resolved read-like use.
    #[must_use]
    pub fn has_resolved_relation_read(&self, symbol_id: SymbolId) -> bool {
        self.symbols_with_reads.contains(&symbol_id)
    }

    /// Return `true` when the rule-local binding has at least one resolved use.
    #[must_use]
    pub fn has_resolved_variable_use(&self, symbol_id: SymbolId) -> bool {
        debug_assert!(
            matches!(
                self.symbol(symbol_id),
                Some(symbol) if symbol.kind() == DeclarationKind::RuleBinding
            ),
            "has_resolved_variable_use called with non rule-local binding: {symbol_id:?}"
        );

        self.symbols_with_variable_uses.contains(&symbol_id)
    }

    /// Return the resolved symbol for a use site when resolution succeeded.
    #[must_use]
    pub fn resolved_symbol(&self, use_site: &UseSite) -> Option<&Symbol> {
        match use_site.resolution() {
            Resolution::Resolved(symbol_id) => self.symbol(symbol_id),
            Resolution::Unresolved | Resolution::Ignored => None,
        }
    }
}
