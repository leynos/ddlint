//! Behavioural coverage for the primary-key clause contract.
//!
//! Each scenario drives `ddlint::parse` and asserts the observable error slice
//! and relation list, keeping the feature text as the specification.

use std::cell::{Ref, RefCell};

use chumsky::error::SimpleReason;
use ddlint::{Parsed, Span, parse};
use fixture_lints::allow_fixture_expansion_lints;
use rstest::fixture;
use rstest_bdd::StepResult;
use rstest_bdd_macros::{given, scenario, then, when};

/// What one parse observed through the public API.
struct Inspection {
    relation_names: Vec<String>,
    errors: Vec<(String, Span)>,
}

/// Shared state passed between contract steps.
#[derive(Default)]
struct ContractWorld {
    source: RefCell<String>,
    inspection: RefCell<Option<Inspection>>,
}

impl ContractWorld {
    fn inspection(&self) -> StepResult<Ref<'_, Inspection>, String> {
        Ref::filter_map(self.inspection.borrow(), Option::as_ref)
            .map_err(|_| "the source has not been inspected".to_owned())
    }
}

/// Provides the empty world each scenario fills.
#[allow_fixture_expansion_lints]
#[fixture]
fn world() -> ContractWorld { ContractWorld::default() }

/// Errors rendered as their custom messages or debug reasons.
fn errors_of(parsed: &Parsed) -> Vec<(String, Span)> {
    parsed
        .errors()
        .iter()
        .map(|error| {
            let message = match error.reason() {
                SimpleReason::Custom(message) => message.clone(),
                reason => format!("{reason:?}"),
            };
            (message, error.span().clone())
        })
        .collect()
}

/// Names of the relations the scanner accepted.
fn relation_names(parsed: &Parsed) -> Vec<String> {
    parsed
        .root()
        .relations()
        .into_iter()
        .filter_map(|relation| relation.name())
        .collect()
}

/// Records the source under test for the step that follows.
#[given("the DDlog source {source:string}")]
fn given_source(world: &ContractWorld, source: &str) {
    // Gherkin strings cannot span lines, so the feature writes `\n` escapes.
    source
        .replace("\\n", "\n")
        .clone_into(&mut world.source.borrow_mut());
}

/// Parses the recorded source and stores the scanner's view.
#[when("the relations are listed")]
fn list_relations(world: &ContractWorld) {
    let parsed = parse(&world.source.borrow());
    let inspection = Inspection {
        relation_names: relation_names(&parsed),
        errors: errors_of(&parsed),
    };
    *world.inspection.borrow_mut() = Some(inspection);
}

/// Asserts the relations the scanner accepted.
#[then("the relation names are {expected:string}")]
fn relation_names_are(world: &ContractWorld, expected: &str) -> StepResult<(), String> {
    let inspection = world.inspection()?;
    let actual = inspection.relation_names.join(", ");
    if actual == expected {
        return Ok(());
    }
    Err(format!(
        "expected relation names {expected:?}, got {actual:?}"
    ))
}

/// Asserts the single error's code and anchor.
///
/// The expected span starts at the first occurrence of `text` after the first
/// occurrence of `context`, so a diagnostic anchored at the wrong token fails.
#[then("the parse reports only {code:string} at {text:string} after {context:string}")]
fn reports_only(
    world: &ContractWorld,
    code: &str,
    text: &str,
    context: &str,
) -> StepResult<(), String> {
    let inspection = world.inspection()?;
    let [error] = inspection.errors.as_slice() else {
        return Err(format!(
            "expected exactly one error, got {:?}",
            inspection.errors
        ));
    };
    let (message, span) = error;
    if !message.contains(code) {
        return Err(format!("expected error code {code:?}, got {message:?}"));
    }
    let source = world.source.borrow();
    let request = AnchorRequest {
        source: &source,
        text,
        context,
    };
    let Some(expected_start) = request.resolve() else {
        return Err(format!(
            "source {source:?} has no {text:?} after {context:?}"
        ));
    };
    if span.start != expected_start {
        return Err(format!(
            "expected the diagnostic at byte {expected_start}, got span {span:?}"
        ));
    }
    Ok(())
}

/// A search for `text` within `source`, beginning after `context`.
struct AnchorRequest<'a> {
    source: &'a str,
    text: &'a str,
    context: &'a str,
}

impl AnchorRequest<'_> {
    /// Return the byte offset of the first `text` after the first `context`.
    fn resolve(&self) -> Option<usize> {
        let after = self.source.find(self.context)? + self.context.len();
        self.source
            .get(after..)?
            .find(self.text)
            .map(|found| after + found)
    }
}

/// Assert that the scenario's `When` step recorded an inspection.
fn assert_inspection_recorded(world: ContractWorld) {
    let inspection = world.inspection.into_inner();
    assert!(
        inspection.is_some(),
        "scenario steps must record an inspection"
    );
}

/// Covers the capitalized-binder scenario: the diagnostic points at the binder.
#[scenario(
    path = "tests/features/primary_key_contract.feature",
    name = "A capitalized binder is rejected at the binder"
)]
fn capitalized_binder_is_rejected_at_the_binder(world: ContractWorld) {
    assert_inspection_recorded(world);
}

/// Covers the second-binder scenario: the diagnostic points at the group.
#[scenario(
    path = "tests/features/primary_key_contract.feature",
    name = "A second binder is rejected at the group"
)]
fn second_binder_is_rejected_at_the_group(world: ContractWorld) {
    assert_inspection_recorded(world);
}

/// Covers the missing-expression scenario: the diagnostic points at the `)`.
#[scenario(
    path = "tests/features/primary_key_contract.feature",
    name = "A key without an expression is rejected at the group's end"
)]
fn missing_expression_is_rejected_at_the_group_end(world: ContractWorld) {
    assert_inspection_recorded(world);
}

/// Covers the next-line expression scenario: the relation is accepted.
#[scenario(
    path = "tests/features/primary_key_contract.feature",
    name = "An expression may start on the next line"
)]
fn expression_may_start_on_the_next_line(world: ContractWorld) {
    assert_inspection_recorded(world);
}
