//! Behavioural coverage for `;` sequencing and control-flow tails.
//!
//! Each scenario drives the public expression parser and asserts the
//! observable s-expression or the single diagnostic the source produces,
//! keeping the feature text as the specification of expected behaviour.

use std::cell::{Ref, RefCell};

use chumsky::error::SimpleReason;
use ddlint::{
    SyntaxKind,
    parser::{
        ast::{Expr, RuleBodyTerm},
        expression::parse_expression,
    },
};
use fixture_lints::allow_fixture_expansion_lints;
use rstest::fixture;
use rstest_bdd::StepResult;
use rstest_bdd_macros::{given, scenario, then, when};

/// Shared state passed between sequencing steps.
#[derive(Default)]
struct SequencingWorld {
    /// Source written by the `Given` step.
    source: RefCell<String>,
    /// Parsed expression, when parsing succeeded.
    parsed: RefCell<Option<Expr>>,
    /// Diagnostic messages, when parsing was attempted.
    diagnostics: RefCell<Option<Vec<String>>>,
    /// Program source written by a rule-classification `Given` step.
    program: RefCell<String>,
    /// Classified rule body terms, when classification succeeded.
    terms: RefCell<Option<Vec<RuleBodyTerm>>>,
    /// Classification diagnostics, when classification was attempted.
    classification_errors: RefCell<Option<Vec<String>>>,
}

impl SequencingWorld {
    /// The parsed expression recorded by the `When` step.
    fn parsed(&self) -> StepResult<Ref<'_, Expr>, String> {
        Ref::filter_map(self.parsed.borrow(), Option::as_ref)
            .map_err(|_| "the expression has not been parsed".to_owned())
    }

    /// The diagnostic messages recorded by the `When` step.
    fn diagnostics(&self) -> StepResult<Ref<'_, Vec<String>>, String> {
        Ref::filter_map(self.diagnostics.borrow(), Option::as_ref)
            .map_err(|_| "the expression has not been parsed".to_owned())
    }

    /// The terms recorded by the classification step.
    fn terms(&self) -> StepResult<Ref<'_, Vec<RuleBodyTerm>>, String> {
        Ref::filter_map(self.terms.borrow(), Option::as_ref)
            .map_err(|_| "the rule body has not been classified".to_owned())
    }

    /// The classification diagnostics recorded by the classification step.
    fn classification_errors(&self) -> StepResult<Ref<'_, Vec<String>>, String> {
        Ref::filter_map(self.classification_errors.borrow(), Option::as_ref)
            .map_err(|_| "the rule body has not been classified".to_owned())
    }
}

/// Provides the empty world each scenario fills, letting steps share state
/// without globals.
#[allow_fixture_expansion_lints]
#[fixture]
fn world() -> SequencingWorld { SequencingWorld::default() }

/// Render a diagnostic as its message, so steps compare text rather than the
/// diagnostic's debug form.
fn diagnostic_message(error: &chumsky::error::Simple<SyntaxKind>) -> String {
    match error.reason() {
        SimpleReason::Custom(message) => message.clone(),
        reason => format!("{reason:?}"),
    }
}

/// Records the source under test for the parse step that follows.
#[given("the expression source {source:string}")]
fn given_expression_source(world: &SequencingWorld, source: &str) {
    source.clone_into(&mut world.source.borrow_mut());
}

/// Records the program whose rule body the classification step inspects.
#[given("the program {program:string}")]
fn given_program(world: &SequencingWorld, program: &str) {
    program.clone_into(&mut world.program.borrow_mut());
}

/// Classifies the first rule's body terms, keeping the outcome the scenario
/// asserts.
#[when("the rule body terms are classified")]
fn classify_rule_body(world: &SequencingWorld) {
    let source = world.program.borrow().clone();
    let parsed = ddlint::parse(&source);
    let (terms, errors) = parsed.root().rules().first().cloned().map_or_else(
        || (None, vec!["the program has no rule".to_owned()]),
        |rule| match rule.body_terms() {
            Ok(terms) => (Some(terms), Vec::new()),
            Err(errors) => (None, errors.iter().map(diagnostic_message).collect()),
        },
    );
    *world.terms.borrow_mut() = terms;
    *world.classification_errors.borrow_mut() = Some(errors);
}

/// Asserts that the zero-based term at `index` is a loop expression.
#[then("term {index} is an expression containing a for loop")]
fn term_is_a_for_expression(world: &SequencingWorld, index: usize) -> StepResult<(), String> {
    let terms = world.terms()?;
    let Some(term) = terms.get(index) else {
        return Err(format!("no term at index {index}, terms are {terms:?}"));
    };
    match term {
        RuleBodyTerm::Expression(Expr::ForLoop { .. }) => Ok(()),
        other => Err(format!("term {index} is not a loop expression: {other:?}")),
    }
}

/// Asserts the classification diagnostics contain the expected message.
#[then("classification fails with {message:string}")]
fn classification_fails_with(world: &SequencingWorld, message: &str) -> StepResult<(), String> {
    let errors = world.classification_errors()?;
    if errors.iter().any(|actual| actual == message) {
        Ok(())
    } else {
        Err(format!(
            "expected classification diagnostic {message:?}, got {errors:?}"
        ))
    }
}

/// Parses the recorded source, keeping whichever outcome the scenario asserts.
#[when("the expression is parsed")]
fn parse_the_expression(world: &SequencingWorld) {
    let source = world.source.borrow().clone();
    let (parsed, diagnostics) = match parse_expression(&source) {
        Ok(expr) => (Some(expr), Vec::new()),
        Err(errors) => (None, errors.iter().map(diagnostic_message).collect()),
    };
    *world.parsed.borrow_mut() = parsed;
    *world.diagnostics.borrow_mut() = Some(diagnostics);
}

/// Asserts the parsed expression's s-expression exactly.
#[then("the s-expression is {sexpr:string}")]
fn s_expression_is(world: &SequencingWorld, sexpr: &str) -> StepResult<(), String> {
    let expr = world.parsed()?;
    let actual = expr.to_sexpr();
    if actual == sexpr {
        Ok(())
    } else {
        Err(format!("expected s-expression {sexpr:?}, got {actual:?}"))
    }
}

/// Asserts that the source produced exactly one diagnostic with the expected
/// message, so a single stray `;` cannot also produce a structural error.
#[then("parsing fails with exactly one diagnostic {message:string}")]
fn parsing_fails_with_one_diagnostic(
    world: &SequencingWorld,
    message: &str,
) -> StepResult<(), String> {
    let diagnostics = world.diagnostics()?;
    match diagnostics.as_slice() {
        [actual] if actual == message => Ok(()),
        [actual] => Err(format!(
            "expected exactly one diagnostic {message:?}, got {actual:?}"
        )),
        other => Err(format!(
            "expected exactly one diagnostic {message:?}, got {other:?}"
        )),
    }
}

/// Assert that the scenario's `When` step recorded an outcome.
fn assert_scenario_ran(world: &SequencingWorld) {
    assert!(
        world.diagnostics.borrow().is_some(),
        "scenario steps must parse the expression"
    );
}

/// Covers `{ a; b }`: the separator belongs to the block item list.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "A semicolon sequences items inside a block"
)]
fn semicolon_sequences_items_in_a_block(world: SequencingWorld) { assert_scenario_ran(&world); }

/// Covers the term tail of an `if`: the operator applies to the whole `if`.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "An operator after an if expression applies to the whole if"
)]
fn operator_after_if_applies_to_the_whole_if(world: SequencingWorld) {
    assert_scenario_ran(&world);
}

/// Covers each non-term control-flow form.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "Control-flow tails are single terms"
)]
fn control_flow_tails_are_single_terms(source: String, message: String, world: SequencingWorld) {
    assert!(!source.is_empty(), "each outline row supplies a source");
    assert!(!message.is_empty(), "each outline row supplies a message");
    assert_scenario_ran(&world);
}

/// Covers the expression-clause classification of a rule-body `for`.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "A rule-body for loop is an expression clause"
)]
fn rule_body_for_is_an_expression_clause(world: SequencingWorld) {
    assert!(
        world.classification_errors.borrow().is_some(),
        "the scenario must classify the rule body"
    );
}

/// Covers the assignment-target diagnostic for a loop left-hand side.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "A loop is not an assignment target"
)]
fn loop_is_not_an_assignment_target(world: SequencingWorld) {
    assert!(
        world.classification_errors.borrow().is_some(),
        "the scenario must classify the rule body"
    );
}

/// Covers each non-block position: exactly one diagnostic per separator.
#[scenario(
    path = "tests/features/sequencing_and_control_flow.feature",
    name = "A semicolon outside a block is rejected once"
)]
fn semicolon_outside_a_block_is_rejected_once(
    source: String,
    message: String,
    world: SequencingWorld,
) {
    assert!(!source.is_empty(), "each outline row supplies a source");
    assert!(!message.is_empty(), "each outline row supplies a message");
    assert_scenario_ran(&world);
}
