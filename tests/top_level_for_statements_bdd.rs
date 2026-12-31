//! Behavioural coverage for top-level `for` statement lowering.
//!
//! Each scenario parses a program through the public entry point and asserts
//! the rendered lowered rules or the single diagnostic the program produces.

use std::cell::{Ref, RefCell};

use chumsky::error::SimpleReason;
use ddlint::{Parsed, SyntaxKind, parse, test_util::render_semantic_rule};
use fixture_lints::allow_fixture_expansion_lints;
use rstest::fixture;
use rstest_bdd::StepResult;
use rstest_bdd_macros::{given, scenario, then, when};

#[path = "support/doc_examples.rs"]
mod doc_examples;

/// Shared state passed between statement steps.
#[derive(Default)]
struct StatementWorld {
    /// Program source written by the `Given` step.
    program: RefCell<String>,
    /// Parsed program, when the parse step ran.
    parsed: RefCell<Option<Parsed>>,
    /// Guide examples, when the loader step ran.
    guide_examples: RefCell<Option<Vec<doc_examples::DocExample>>>,
}

impl StatementWorld {
    /// The parsed program, or an error naming what is missing.
    fn parsed(&self) -> StepResult<Ref<'_, Parsed>, String> {
        Ref::filter_map(self.parsed.borrow(), Option::as_ref)
            .map_err(|_| "the program has not been parsed".to_owned())
    }
}

/// Provides the empty world each scenario fills.
#[allow_fixture_expansion_lints]
#[fixture]
fn world() -> StatementWorld { StatementWorld::default() }

/// Render a diagnostic as its message, so steps compare text.
fn diagnostic_message(error: &chumsky::error::Simple<SyntaxKind>) -> String {
    match error.reason() {
        SimpleReason::Custom(message) => message.clone(),
        reason => format!("{reason:?}"),
    }
}

/// Records the program under test.
#[given("the program {program:string}")]
fn given_program(world: &StatementWorld, program: &str) {
    program.clone_into(&mut world.program.borrow_mut());
}

/// Parses the recorded program so later steps can inspect it.
#[when("the program is parsed")]
fn parse_the_program(world: &StatementWorld) {
    let source = world.program.borrow().clone();
    *world.parsed.borrow_mut() = Some(parse(&source));
}

/// Asserts the rendered semantic rules, in order.
#[then("the semantic rules are")]
fn semantic_rules_are(
    world: &StatementWorld,
    datatable: Vec<Vec<String>>,
) -> StepResult<(), String> {
    let parsed = world.parsed()?;
    if !parsed.errors().is_empty() {
        return Err(format!("expected a clean parse, got {:?}", parsed.errors()));
    }
    let actual: Vec<String> = parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect();
    let expected: Vec<String> = datatable
        .iter()
        .skip(1)
        .filter_map(|row| row.first().cloned())
        .collect();
    if actual == expected {
        Ok(())
    } else {
        Err(format!("expected rules {expected:?}, got {actual:?}"))
    }
}

/// Asserts the program parsed without diagnostics.
#[then("there are no diagnostics")]
fn no_diagnostics(world: &StatementWorld) -> StepResult<(), String> {
    let parsed = world.parsed()?;
    let messages: Vec<String> = parsed.errors().iter().map(diagnostic_message).collect();
    if messages.is_empty() {
        Ok(())
    } else {
        Err(format!("expected no diagnostics, got {messages:?}"))
    }
}

/// Asserts the CST rule and semantic rule counts.
#[then("the program has {cst_rules} rule and {semantic_rules} semantic rule")]
fn program_rule_counts(
    world: &StatementWorld,
    cst_rules: usize,
    semantic_rules: usize,
) -> StepResult<(), String> {
    let parsed = world.parsed()?;
    let actual_cst = parsed.root().rules().len();
    let actual_semantic = parsed.semantic_rules().len();
    if (actual_cst, actual_semantic) == (cst_rules, semantic_rules) {
        Ok(())
    } else {
        Err(format!(
            "expected {cst_rules} rule(s) and {semantic_rules} semantic rule(s), got {actual_cst} \
             and {actual_semantic}"
        ))
    }
}

/// Asserts the program produced exactly one diagnostic with the given message.
#[then("parsing fails with exactly one diagnostic {message:string}")]
fn parsing_fails_with_one_diagnostic(
    world: &StatementWorld,
    message: &str,
) -> StepResult<(), String> {
    let parsed = world.parsed()?;
    let messages: Vec<String> = parsed.errors().iter().map(diagnostic_message).collect();
    match messages.as_slice() {
        [actual] if actual == message => Ok(()),
        other => Err(format!(
            "expected exactly one diagnostic {message:?}, got {other:?}"
        )),
    }
}

/// Assert that the scenario's `When` step recorded a parse.
fn assert_scenario_ran(world: &StatementWorld) {
    assert!(
        world.parsed.borrow().is_some(),
        "scenario steps must parse the program"
    );
}

macro_rules! statement_scenario {
    ($fn_name:ident, $name:literal) => {
        #[scenario(
                                    path = "tests/features/top_level_for_statements.feature",
                                    name = $name
                                )]
        fn $fn_name(world: StatementWorld) { assert_scenario_ran(&world); }
    };
}

statement_scenario!(
    atom_header_becomes_one_rule,
    "A for statement over an atom becomes one rule"
);
statement_scenario!(
    binder_guard_and_if_else_lower,
    "A binder, guard, and if-else statement lower into two rules"
);
statement_scenario!(
    block_lowers_each_statement,
    "A statement block lowers each statement in order and skip yields nothing"
);
statement_scenario!(match_filters_each_arm, "A match statement filters each arm");
statement_scenario!(
    assignment_binds_a_pattern,
    "An assignment statement binds a pattern"
);
statement_scenario!(
    declaration_after_statement_parses,
    "A declaration after a statement parses normally"
);

/// Covers the malformed-statement outline.
#[scenario(
    path = "tests/features/top_level_for_statements.feature",
    name = "Malformed statements are rejected once"
)]
fn malformed_statements_are_rejected_once(program: String, message: String, world: StatementWorld) {
    assert!(!program.is_empty(), "each outline row supplies a program");
    assert!(!message.is_empty(), "each outline row supplies a message");
    assert_scenario_ran(&world);
}

/// Loads the published guides through the shared documentation loader.
#[given("the users' guide is loaded")]
fn given_users_guide(world: &StatementWorld) -> StepResult<(), String> {
    let mut examples = Vec::new();
    for document in [
        include_str!("../docs/users-guide.md"),
        include_str!("../docs/users-guide-observability.md"),
    ] {
        examples.extend(doc_examples::load(document).map_err(|error| error.to_string())?);
    }
    *world.guide_examples.borrow_mut() = Some(examples);
    Ok(())
}

/// Checks every `ddlog` guide example against its documented outcome.
#[then("every ddlog example in the guide parses")]
fn then_guide_examples_parse(world: &StatementWorld) -> StepResult<(), String> {
    let examples = world.guide_examples.borrow();
    let loaded = examples
        .as_ref()
        .ok_or_else(|| "the users' guide has not been loaded".to_owned())?;
    doc_examples::check_ddlog_examples(loaded)
}

#[scenario(
    path = "tests/features/top_level_for_statements.feature",
    name = "The published guide examples parse as documented"
)]
fn published_guide_examples_parse(world: StatementWorld) {
    assert!(
        world.guide_examples.borrow().is_some(),
        "the guide scenario must load the published examples"
    );
}
