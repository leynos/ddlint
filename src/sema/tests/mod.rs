//! Unit tests for semantic-model construction.

use fixture_lints::allow_fixture_expansion_lints;
use rstest::{fixture, rstest};

use super::{
    DeclarationKind,
    Resolution,
    ScopeKind,
    SymbolOrigin,
    UseKind,
    UseOrigin,
    build,
    build_from_root,
};
use crate::parse;

fn parse_ok(source: &str) -> crate::Parsed {
    let parsed = parse(source);
    assert!(
        parsed.errors().is_empty(),
        "semantic test source should parse cleanly: {:?}",
        parsed.errors()
    );
    parsed
}

/// A model item that carries a name and a category.
trait NamedItem {
    /// Category compared by [`named_in`].
    type Kind: PartialEq;

    /// Item name as written in the source.
    fn item_name(&self) -> &str;

    /// Item category.
    fn item_kind(&self) -> Self::Kind;
}

impl NamedItem for super::UseSite {
    type Kind = UseKind;

    fn item_name(&self) -> &str { self.name() }

    fn item_kind(&self) -> Self::Kind { self.kind() }
}

impl NamedItem for super::Symbol {
    type Kind = DeclarationKind;

    fn item_name(&self) -> &str { self.name() }

    fn item_kind(&self) -> Self::Kind { self.kind() }
}

/// Items whose name and kind match the query.
fn named_in<'a, T: NamedItem>(items: &'a [T], name: &str, kind: &T::Kind) -> Vec<&'a T> {
    items
        .iter()
        .filter(|item| item.item_name() == name && item.item_kind() == *kind)
        .collect()
}

pub(super) fn uses_named<'a>(
    model: &'a super::SemanticModel,
    name: &str,
    kind: UseKind,
) -> Vec<&'a super::UseSite> {
    named_in(model.uses(), name, &kind)
}

pub(super) fn symbols_named<'a>(
    model: &'a super::SemanticModel,
    name: &str,
    kind: DeclarationKind,
) -> Vec<&'a super::Symbol> {
    named_in(model.symbols(), name, &kind)
}

fn relation_symbol_id(model: &super::SemanticModel, name: &str) -> Option<crate::sema::SymbolId> {
    model
        .relation_symbols()
        .find_map(|(symbol_id, symbol)| (symbol.name() == name).then_some(symbol_id))
}

#[allow_fixture_expansion_lints]
#[fixture]
fn parsed_case(#[default("")] source: &str) -> crate::Parsed { parse_ok(source) }

#[allow_fixture_expansion_lints]
#[fixture]
pub(super) fn semantic_model(#[default("")] source: &str) -> super::SemanticModel {
    let parsed = parse_ok(source);
    build(&parsed)
}

#[rstest]
#[case("UserId", DeclarationKind::Type)]
#[case("project", DeclarationKind::Function)]
#[case("User", DeclarationKind::Relation)]
fn collects_program_scope_declarations(
    #[with(concat!(
        "type UserId = u32\n",
        "function project(id: UserId): UserId {}\n",
        "input relation User(id: UserId)"
    ))]
    semantic_model: super::SemanticModel,
    #[case] symbol_name: &str,
    #[case] symbol_kind: DeclarationKind,
) {
    let scopes = semantic_model.scopes();

    assert_eq!(scopes.len(), 1);
    assert_eq!(
        scopes.first().map(crate::sema::Scope::kind),
        Some(ScopeKind::Program)
    );
    assert_eq!(
        symbols_named(&semantic_model, symbol_name, symbol_kind).len(),
        1
    );
}

#[rstest]
fn head_bindings_are_visible_from_rule_start(
    #[with("Output(x) :- Source(x).")] semantic_model: super::SemanticModel,
) {
    let x_bindings = symbols_named(&semantic_model, "x", DeclarationKind::RuleBinding);
    let x_uses = uses_named(&semantic_model, "x", UseKind::Variable);

    assert_eq!(x_bindings.len(), 1);
    assert_eq!(
        x_bindings.first().map(|binding| binding.origin()),
        Some(SymbolOrigin::RuleHead)
    );
    assert_eq!(
        x_bindings
            .first()
            .map(|binding| binding.visible_from_rule_order()),
        Some(0)
    );
    assert!(
        x_uses
            .iter()
            .any(|use_site| matches!(use_site.resolution(), Resolution::Resolved(_))),
        "body use of x should resolve to the head binding",
    );
}

#[rstest]
fn assignment_binding_becomes_visible_after_its_literal(
    #[with("Output(x) :- Before(x), var x = Seed(x), After(x).")]
    semantic_model: super::SemanticModel,
) {
    let x_bindings = symbols_named(&semantic_model, "x", DeclarationKind::RuleBinding);
    let maybe_after_use = uses_named(&semantic_model, "x", UseKind::Variable)
        .into_iter()
        .find(|use_site| use_site.source_order() == 2);
    let after_use = maybe_after_use.expect("expected use in the third literal");

    assert_eq!(x_bindings.len(), 2);
    assert!(
        x_bindings
            .iter()
            .any(|binding| binding.origin() == SymbolOrigin::AssignmentPattern),
        "assignment should introduce a new binding",
    );
    let resolved_symbol = semantic_model
        .resolved_symbol(after_use)
        .expect("expected resolved assignment binding");
    assert_eq!(resolved_symbol.origin(), SymbolOrigin::AssignmentPattern);
}

#[rstest]
fn wildcard_variable_uses_are_ignored(
    #[with("Output(_) :- Source(_).")] parsed_case: crate::Parsed,
) {
    let semantic_model = build_from_root(parsed_case.root());
    let wildcard_uses = uses_named(&semantic_model, "_", UseKind::Variable);

    assert!(
        wildcard_uses
            .iter()
            .all(|use_site| use_site.resolution() == Resolution::Ignored),
        "wildcard uses should be ignored",
    );
}

#[rstest]
fn relation_use_prefers_relation_over_function_with_same_name(
    #[with(concat!(
        "input relation Foo(x: u32)\n",
        "function Foo(x: u32): u32 { x }\n",
        "relation Bar(x: u32)\n",
        "Bar(x) :- Foo(x).\n",
    ))]
    semantic_model: super::SemanticModel,
) {
    let foo_relation = symbols_named(&semantic_model, "Foo", DeclarationKind::Relation)
        .into_iter()
        .next()
        .expect("expected relation declaration named Foo");
    let foo_functions = symbols_named(&semantic_model, "Foo", DeclarationKind::Function);
    let foo_relation_uses = uses_named(&semantic_model, "Foo", UseKind::Relation);

    assert_eq!(foo_functions.len(), 1, "expected exactly one function Foo");
    assert!(
        !foo_relation_uses.is_empty(),
        "expected at least one relation-position use of Foo"
    );

    for use_site in foo_relation_uses {
        let resolved_symbol = semantic_model
            .resolved_symbol(use_site)
            .expect("relation-position use of Foo should resolve");
        assert_eq!(resolved_symbol.kind(), DeclarationKind::Relation);
        assert_eq!(resolved_symbol, foo_relation);
    }
}

#[rstest]
fn relation_read_helpers_ignore_head_only_and_unresolved_uses(
    #[with(concat!(
        "input relation Source(x: u32)\n",
        "relation Sink(x: u32)\n",
        "relation HeadOnly(x: u32)\n",
        "relation NeverRead(x: u32)\n",
        "Sink(x) :- Source(x), Missing(x).\n",
        "HeadOnly(x) :- Source(x).\n",
    ))]
    semantic_model: super::SemanticModel,
) {
    let source_id = relation_symbol_id(&semantic_model, "Source").expect("missing Source");
    let sink_id = relation_symbol_id(&semantic_model, "Sink").expect("missing Sink");
    let head_only_id = relation_symbol_id(&semantic_model, "HeadOnly").expect("missing HeadOnly");
    let never_read_id =
        relation_symbol_id(&semantic_model, "NeverRead").expect("missing NeverRead");

    assert!(semantic_model.has_resolved_relation_read(source_id));
    assert!(!semantic_model.has_resolved_relation_read(sink_id));
    assert!(!semantic_model.has_resolved_relation_read(head_only_id));
    assert!(!semantic_model.has_resolved_relation_read(never_read_id));

    let source_span = semantic_model
        .symbol(source_id)
        .expect("missing Source symbol")
        .span()
        .clone();
    assert_eq!(
        semantic_model.relation_symbol_at_span(&source_span),
        Some(source_id)
    );
}

mod name_span;
mod statements;
mod unused_variable;
