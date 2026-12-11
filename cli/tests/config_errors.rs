//! Invalid and missing configuration source tests.

mod support;

use ortho_config::MapEnv;
use rstest::rstest;
use support::{ConfigFile, empty_environment, load, no_cli_overrides};

/// Malformed TOML is reported instead of falling back to defaults.
#[rstest]
fn malformed_explicit_file_is_an_error() {
    let file = ConfigFile::new("[cmds.lint\nformat = 'json'\n")
        .expect("the malformed fixture file should be written");
    let error = load(Some(file.path()), empty_environment(), &no_cli_overrides())
        .expect_err("malformed explicit TOML must fail");

    assert!(error.to_string().contains("ddlint.toml"));
}

/// An explicitly selected missing file is required and reported.
#[rstest]
fn missing_explicit_file_is_an_error() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    let missing_path = directory.path().join("missing.toml");
    let error = load(
        Some(&missing_path),
        empty_environment(),
        &no_cli_overrides(),
    )
    .expect_err("an explicitly selected missing file must fail");
    assert!(error.to_string().contains("missing.toml"));
}

/// A selected directory cannot be read as a configuration file.
#[rstest]
fn unreadable_explicit_source_is_an_error() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    let error = load(
        Some(directory.path()),
        empty_environment(),
        &no_cli_overrides(),
    )
    .expect_err("a directory selected as a file must fail");

    assert!(error.to_string().contains("Configuration file"));
}

/// Deserialization rejects invalid formats, severities, and unknown fields.
#[rstest]
#[case("[cmds.lint]\nformat = 'xml'\n")]
#[case("[cmds.lint]\nunknown = true\n")]
#[case("unexpected = true\n")]
#[case("[cmds.lint.rules]\nunused-variable = 'fatal'\n")]
fn invalid_values_and_unknown_keys_fail(#[case] contents: &str) {
    let file = ConfigFile::new(contents).expect("the invalid fixture file should be written");
    let result = load(Some(file.path()), empty_environment(), &no_cli_overrides());

    assert!(result.is_err());
}

/// Rule names this build accepts in `[cmds.lint.rules]`.
///
/// The list is deliberately independent of the production table so that drift
/// is detected in both directions: a rule added to the validator without being
/// recorded here, or a rule advertised by the diagnostic that the validator
/// then rejects.
const EXPECTED_RULES: [&str; 2] = ["unused-relation", "unused-variable"];

/// Render the supported-rule clause the unknown-rule diagnostic must contain.
///
/// Joining with " and " mirrors the diagnostic's own connector, so this also
/// fails if its wording changes rather than merely the rule membership.
fn expected_supported_rules_clause() -> String {
    let rules = EXPECTED_RULES
        .iter()
        .map(|rule| format!("`{rule}`"))
        .collect::<Vec<_>>()
        .join(" and ");

    format!("supported rules are {rules}")
}

/// Render the whole diagnostic an unknown rule must produce.
///
/// Comparing the complete sentence rather than a substring also fails when
/// production advertises extra rules, since a third name changes the rendered
/// clause instead of merely extending it.
fn expected_unknown_rule_message(name: &str) -> String {
    format!(
        "unknown lint rule `{name}` in `[cmds.lint.rules]`; {}",
        expected_supported_rules_clause()
    )
}

/// Unknown rule names are rejected after successful deserialization.
///
/// The diagnostic must name the offending rule and advertise the exact
/// supported-rule list, so drift in either the list or its rendering fails.
#[rstest]
fn unknown_rule_name_is_an_error() {
    let file = ConfigFile::new("[cmds.lint.rules]\nnew-rule = 'error'\n")
        .expect("the configuration fixture must be written");
    let error = load(Some(file.path()), empty_environment(), &no_cli_overrides())
        .expect_err("unknown rule names must fail validation");

    assert_eq!(error.to_string(), expected_unknown_rule_message("new-rule"));
}

/// The validator accepts every advertised rule and rejects an unlisted one.
///
/// Both directions read [`EXPECTED_RULES`], so acceptance coverage grows with
/// the list while the rejection case still proves that names outside it remain
/// errors.
#[rstest]
fn supported_rules_are_enforced_both_ways() -> Result<(), Box<dyn std::error::Error>> {
    for rule in EXPECTED_RULES {
        let contents = format!("[cmds.lint.rules]\n{rule} = 'error'\n");
        let file = ConfigFile::new(&contents)?;
        let settings = load(Some(file.path()), empty_environment(), &no_cli_overrides())?;

        if !settings.rule_levels.contains_key(rule) {
            return Err(format!("{rule} must be accepted").into());
        }
    }

    let unsupported = "new-rule";
    let contents = format!("[cmds.lint.rules]\n{unsupported} = 'error'\n");
    let file = ConfigFile::new(&contents)?;

    if load(Some(file.path()), empty_environment(), &no_cli_overrides()).is_ok() {
        return Err(format!("{unsupported} must be rejected").into());
    }

    Ok(())
}

/// An environment value with an invalid enum spelling is not ignored.
#[rstest]
fn invalid_environment_value_is_an_error() {
    let file = ConfigFile::new("").expect("an empty fixture file should be written");
    let environment = MapEnv::new().with_var("DDLINT_CMDS__LINT__FORMAT", "xml");
    let error = load(Some(file.path()), environment, &no_cli_overrides())
        .expect_err("invalid environment values must fail validation");

    assert!(error.to_string().contains("xml"), "{error:#?}");
}

/// A parent path set as both a scalar and an object is rejected.
#[rstest]
fn scalar_and_object_environment_paths_conflict() {
    let file = ConfigFile::new("").expect("an empty fixture file should be written");
    let environment = MapEnv::new()
        .with_var("DDLINT_CMDS", "scalar")
        .with_var("DDLINT_CMDS__LINT__FORMAT", "json");

    let error = load(Some(file.path()), environment, &no_cli_overrides())
        .expect_err("a scalar and a nested object must not share an environment path");
    let message = error.to_string().to_lowercase();

    assert!(
        message.contains("conflicts") && message.contains("cmds"),
        "the conflict diagnostic must name the overlapping path: {message}"
    );
}

/// A null environment collection value cannot silently reset the vector.
#[rstest]
fn null_environment_collection_value_is_an_error() {
    let file = ConfigFile::new("").expect("an empty fixture file should be written");
    let environment = MapEnv::new().with_var("DDLINT_CMDS__LINT__IGNORE_PATTERNS", "null");

    let error = load(Some(file.path()), environment, &no_cli_overrides())
        .expect_err("null must not silently reset the ignore patterns");
    let message = error.to_string();

    assert!(
        message.contains("JSON string array"),
        "the diagnostic must explain the accepted array shape: {message}"
    );
}
