//! Semantic-model tests for loop and statement scopes.

use rstest::rstest;

use super::{
    DeclarationKind,
    Resolution,
    ScopeKind,
    SymbolOrigin,
    UseKind,
    UseOrigin,
    semantic_model,
    symbols_named,
    uses_named,
};

#[rstest]
fn relation_use_origins_distinguish_heads_from_reads(
    #[with(concat!(
        "Sink(x) :- ",
        "Source(x), ",
        "for (y in Items(x)) { Check(y) }."
    ))]
    semantic_model: crate::sema::SemanticModel,
) {
    let sink_uses = uses_named(&semantic_model, "Sink", UseKind::Relation);
    let source_uses = uses_named(&semantic_model, "Source", UseKind::Relation);
    let items_uses = uses_named(&semantic_model, "Items", UseKind::Relation);
    let check_uses = uses_named(&semantic_model, "Check", UseKind::Relation);

    let sink_origins: Vec<_> = sink_uses.iter().map(|use_site| use_site.origin()).collect();
    let source_origins: Vec<_> = source_uses
        .iter()
        .map(|use_site| use_site.origin())
        .collect();

    // `Sink` only appears in rule heads.
    assert!(!sink_origins.is_empty(), "expected at least one `Sink` use");
    assert!(
        sink_origins
            .iter()
            .all(|origin| matches!(origin, UseOrigin::RelationHead)),
        "expected all `Sink` uses to be rule heads, got: {sink_origins:?}",
    );

    // `Source` only appears as a body read.
    assert!(
        !source_origins.is_empty(),
        "expected at least one `Source` use"
    );
    assert!(
        source_origins
            .iter()
            .all(|origin| matches!(origin, UseOrigin::RelationBody)),
        "expected all `Source` uses to be body reads, got: {source_origins:?}",
    );

    // The `for` is one expression clause: its iterable and body name
    // relations, but neither position is a rule-body relation read.
    assert!(
        items_uses.is_empty(),
        "a `for` iterable is an expression, not a relation read, got: {items_uses:?}",
    );
    assert!(
        check_uses.is_empty(),
        "a `for` body is part of the loop expression, got: {check_uses:?}",
    );
}

#[rstest]
fn for_expression_bindings_stay_in_loop_body(
    #[with(concat!(
        "Output(x) :- Source(x), ",
        "if (Ready(x)) { for (y in Items(x)) { Inner(y) } }, ",
        "After(y)."
    ))]
    semantic_model: crate::sema::SemanticModel,
) {
    let inner_use = uses_named(&semantic_model, "y", UseKind::Variable)
        .into_iter()
        .find(|use_site| use_site.source_order() == 1)
        .expect("expected the loop body's y use");
    let after_use = uses_named(&semantic_model, "y", UseKind::Variable)
        .into_iter()
        .find(|use_site| use_site.source_order() == 2)
        .expect("expected the post-clause y use");

    assert!(
        semantic_model
            .scopes()
            .iter()
            .any(|scope| scope.kind() == ScopeKind::ForLoop),
        "a loop nested in an `if` branch still opens a loop scope",
    );
    assert!(
        matches!(inner_use.resolution(), Resolution::Resolved(_)),
        "the loop body should see its own binder, got {:?}",
        inner_use.resolution(),
    );
    assert_eq!(
        after_use.resolution(),
        Resolution::Unresolved,
        "the clause after the `if` must not see the loop binder",
    );
}

#[rstest]
fn for_loop_bindings_do_not_escape_loop_scope(
    #[with("Output(x) :- Source(x), for (y in Items(x)) { Inner(y) }, After(y).")]
    semantic_model: crate::sema::SemanticModel,
) {
    let maybe_inner_use = uses_named(&semantic_model, "y", UseKind::Variable)
        .into_iter()
        .find(|use_site| use_site.source_order() == 1);
    let inner_use = maybe_inner_use.expect("expected inner y use");
    let maybe_after_use = uses_named(&semantic_model, "y", UseKind::Variable)
        .into_iter()
        .find(|use_site| use_site.source_order() == 2);
    let after_use = maybe_after_use.expect("expected post-loop y use");

    assert!(
        semantic_model
            .scopes()
            .iter()
            .any(|scope| scope.kind() == ScopeKind::ForLoop)
    );
    assert!(matches!(inner_use.resolution(), Resolution::Resolved(_)));
    assert_eq!(after_use.resolution(), Resolution::Unresolved);
}

#[rstest]
fn top_level_for_semantic_rules_participate_in_analysis(
    #[with("for (x in Source(x)) Output(0)")] semantic_model: crate::sema::SemanticModel,
) {
    let output_uses = uses_named(&semantic_model, "Output", UseKind::Relation);
    let source_uses = uses_named(&semantic_model, "Source", UseKind::Relation);
    let x_uses = uses_named(&semantic_model, "x", UseKind::Variable);

    assert!(
        semantic_model
            .scopes()
            .iter()
            .any(|scope| scope.kind() == ScopeKind::ForStatement),
        "a top-level statement should own a statement scope",
    );
    assert!(
        semantic_model
            .scopes()
            .iter()
            .any(|scope| scope.kind() == ScopeKind::Rule),
        "semantic rule should produce a rule scope",
    );
    assert!(
        !output_uses.is_empty(),
        "semantic rule head should record relation use",
    );
    assert_eq!(
        output_uses.first().map(|use_site| use_site.origin()),
        Some(UseOrigin::RelationHead)
    );
    assert_eq!(
        source_uses
            .first()
            .map(|use_site| use_site.origin().is_relation_read()),
        Some(true)
    );
    assert!(
        x_uses
            .iter()
            .all(|use_site| matches!(use_site.resolution(), Resolution::Resolved(_))),
        "top-level `for` bindings should participate in semantic resolution",
    );
    let binder = symbols_named(&semantic_model, "x", DeclarationKind::RuleBinding)
        .into_iter()
        .find(|symbol| symbol.origin() == SymbolOrigin::ForStatementBinder);
    assert!(
        binder.is_some(),
        "the header binder should be declared once in the statement scope",
    );
}
