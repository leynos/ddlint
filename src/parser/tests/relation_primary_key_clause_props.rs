//! Agreement properties for the shared primary-key clause rules.
//!
//! Each generated clause carries its own label. The scanner is checked through
//! `parse`, and the accessor on a hand-built CST, so each is compared with the
//! label; comparing the two readers with each other would be vacuous.

use std::{cell::RefCell, collections::HashSet};

use chumsky::error::SimpleReason;
use proptest::{prelude::*, test_runner::TestRunner};
use rowan::{GreenNodeBuilder, Language, SyntaxNode};

use crate::{DdlogLanguage, Parsed, SyntaxKind, parse, test_util::tokenize};

/// The contract a generated clause must satisfy.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum ClauseLabel {
    /// Exactly one lowercase binder and an expression.
    Accepted,
    /// One identifier whose name is not lowercase.
    NonLc,
    /// A group that is not exactly one identifier.
    Malformed,
    /// A well-formed group without an expression.
    MissingExpression,
}

/// One generated clause and its expected classification.
#[derive(Debug, Clone)]
struct LabelledClause {
    /// Complete relation declaration handed to the parser.
    source: String,
    /// Binder name written in the clause.
    binder: String,
    /// Expected classification.
    label: ClauseLabel,
}

/// Return whether `name` tokenizes to exactly one identifier.
///
/// Generated names that do not satisfy this are filtered out so the label
/// describes the token the readers actually see.
fn lexes_to_one_ident(name: &str) -> bool {
    matches!(tokenize(name).as_slice(), [(SyntaxKind::T_IDENT, _)])
}

/// Lowercase binder names.
fn lowercase_binder_strategy() -> impl Strategy<Value = String> {
    prop::sample::select(vec!["a", "_b", "row", "rowId"])
        .prop_filter("name must lex to one identifier", |name| {
            lexes_to_one_ident(name)
        })
        .prop_map(str::to_owned)
}

/// Capitalized binder names.
fn uppercase_binder_strategy() -> impl Strategy<Value = String> {
    prop::sample::select(vec!["Foo", "Cd", "SelfType"])
        .prop_filter("name must lex to one identifier", |name| {
            lexes_to_one_ident(name)
        })
        .prop_map(str::to_owned)
}

/// Build the complete declaration for `suffix`.
fn declaration(suffix: &str) -> String { format!("input relation R(a: u32) {suffix}") }

/// A clause that must be accepted.
fn accepted_strategy() -> impl Strategy<Value = LabelledClause> {
    lowercase_binder_strategy().prop_map(|binder| LabelledClause {
        source: declaration(&format!("primary key ({binder}) {binder}.id")),
        binder,
        label: ClauseLabel::Accepted,
    })
}

/// A clause whose only fault is a capitalized binder.
fn non_lc_strategy() -> impl Strategy<Value = LabelledClause> {
    uppercase_binder_strategy().prop_map(|binder| LabelledClause {
        source: declaration(&format!("primary key ({binder}) {binder}.id")),
        binder,
        label: ClauseLabel::NonLc,
    })
}

/// A balanced group that is not exactly one identifier.
fn malformed_strategy() -> impl Strategy<Value = LabelledClause> {
    prop::sample::select(vec![
        "(a, b) a", "() a", "(_) a", "(type) a", "(a,) a", "(a b) a",
    ])
    .prop_map(|group| LabelledClause {
        source: declaration(&format!("primary key {group}")),
        binder: String::new(),
        label: ClauseLabel::Malformed,
    })
}

/// A well-formed group with no expression.
fn missing_expression_strategy() -> impl Strategy<Value = LabelledClause> {
    lowercase_binder_strategy().prop_map(|binder| LabelledClause {
        source: declaration(&format!("primary key ({binder})")),
        binder,
        label: ClauseLabel::MissingExpression,
    })
}

/// Every labelled clause class.
fn labelled_clause_strategy() -> impl Strategy<Value = LabelledClause> {
    prop_oneof![
        accepted_strategy(),
        non_lc_strategy(),
        malformed_strategy(),
        missing_expression_strategy(),
    ]
}

/// Return the custom diagnostic messages reported for `parsed`.
fn messages(parsed: &Parsed) -> Vec<String> {
    parsed
        .errors()
        .iter()
        .map(|error| match error.reason() {
            SimpleReason::Custom(message) => message.clone(),
            reason => format!("{reason:?}"),
        })
        .collect()
}

/// Check the scanner against the generated label.
fn check_scanner(generated: &LabelledClause) -> Result<(), TestCaseError> {
    let parsed = parse(&generated.source);
    if generated.label == ClauseLabel::Accepted {
        prop_assert!(
            parsed.errors().is_empty(),
            "accepted clause reported errors for {:?}: {:?}",
            generated.source,
            messages(&parsed)
        );
        let relations = parsed.root().relations();
        prop_assert_eq!(relations.len(), 1, "source: {:?}", generated.source);
        let key = relations
            .first()
            .ok_or_else(|| TestCaseError::fail("accepted clause exposed no relation"))?
            .primary_key()
            .map_err(|errors| TestCaseError::fail(format!("key query failed: {errors:?}")))?
            .ok_or_else(|| TestCaseError::fail("accepted clause exposed no key"))?;
        prop_assert_eq!(
            key.binder().name(),
            generated.binder.as_str(),
            "source: {:?}",
            generated.source
        );
        return Ok(());
    }

    prop_assert_eq!(
        parsed.errors().len(),
        1,
        "rejected clause must yield one error for {:?}: {:?}",
        generated.source,
        messages(&parsed)
    );
    prop_assert!(
        messages(&parsed)
            .first()
            .is_some_and(|message| message.contains("D-REL-007")),
        "expected D-REL-007 for {:?}: {:?}",
        generated.source,
        messages(&parsed)
    );
    prop_assert!(
        parsed.root().relations().is_empty(),
        "rejected clause exposed a relation for {:?}",
        generated.source
    );
    Ok(())
}

/// Build a synthetic relation node from every token in `source`.
fn synthetic_relation(source: &str) -> SyntaxNode<DdlogLanguage> {
    let mut builder = GreenNodeBuilder::new();
    builder.start_node(DdlogLanguage::kind_to_raw(SyntaxKind::N_RELATION_DECL));
    for (kind, span) in tokenize(source) {
        builder.token(
            DdlogLanguage::kind_to_raw(kind),
            source
                .get(span)
                .expect("token span should index the source"),
        );
    }
    builder.finish_node();
    SyntaxNode::new_root(builder.finish())
}

/// Query the synthetic relation's primary key.
fn synthetic_key(source: &str) -> Result<Option<crate::parser::ast::PrimaryKey>, Vec<String>> {
    crate::parser::ast::Relation {
        syntax: synthetic_relation(source),
    }
    .primary_key()
}

/// Check the accessor against the generated label.
fn check_accessor(generated: &LabelledClause) -> Result<(), TestCaseError> {
    let result = synthetic_key(&generated.source);
    if generated.label == ClauseLabel::Accepted {
        let key = result
            .map_err(|errors| TestCaseError::fail(format!("key query failed: {errors:?}")))?
            .ok_or_else(|| TestCaseError::fail("accepted clause exposed no key"))?;
        prop_assert_eq!(
            key.binder().name(),
            generated.binder.as_str(),
            "source: {:?}",
            generated.source
        );
        return Ok(());
    }
    prop_assert!(
        result.is_err(),
        "accessor accepted the rejected clause {:?}",
        generated.source
    );
    Ok(())
}

/// A deterministic run must cover every labelled class.
#[test]
fn labelled_strategy_covers_every_class() -> Result<(), TestCaseError> {
    let mut runner = TestRunner::deterministic();
    let seen_cells = RefCell::new(HashSet::new());
    runner
        .run(&labelled_clause_strategy(), |generated| {
            seen_cells.borrow_mut().insert(generated.label);
            Ok(())
        })
        .map_err(|error| TestCaseError::fail(format!("class coverage run failed: {error:?}")))?;
    let seen = seen_cells.into_inner();
    for label in [
        ClauseLabel::Accepted,
        ClauseLabel::NonLc,
        ClauseLabel::Malformed,
        ClauseLabel::MissingExpression,
    ] {
        prop_assert!(seen.contains(&label), "strategy missed {label:?}: {seen:?}");
    }
    Ok(())
}

proptest! {
    /// Pins `INV-AGREE` for the scanner: the label and `parse` agree.
    #[test]
    fn scanner_clause_agreement_with_labels(generated in labelled_clause_strategy()) {
        check_scanner(&generated)?;
    }

    /// Pins `INV-AGREE` for the accessor: the label and the CST reader agree.
    #[test]
    fn accessor_clause_agreement_with_labels(generated in labelled_clause_strategy()) {
        check_accessor(&generated)?;
    }
}
