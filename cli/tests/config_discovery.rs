//! Automatic discovery, selector precedence, and `extends` inheritance tests.
//!
//! These exercise the application-owned wiring to `OrthoConfig` rather than
//! repeating every upstream discovery permutation: the environment selector,
//! command-line selection above it, project-directory discovery, and relative
//! `extends` resolution with child-over-parent values.

mod support;

use std::{
    error::Error,
    io,
    path::{Path, PathBuf},
    process::Command,
};

use cap_std::{ambient_authority, fs::Dir};
use ddlint::linter::RuleLevel;
use ddlint_cli::config::OutputFormat;
use ortho_config::{MAX_EXTENDS_DEPTH, MapEnv};
use rstest::rstest;
use support::{ConfigFile, empty_environment, load, no_cli_overrides};

/// Tells the isolated child process which behaviour to assert.
const PROJECT_DISCOVERY_CHILD: &str = "DDLINT_PROJECT_DISCOVERY_TEST_CHILD";

/// Distinguishes the environment-selector child from the project-discovery one.
const ENVIRONMENT_SELECTION_CHILD: &str = "DDLINT_ENVIRONMENT_SELECTION_TEST_CHILD";

/// Tells the isolated invalid-selector child which behaviour to assert.
const INVALID_SELECTOR_CHILD: &str = "DDLINT_INVALID_SELECTOR_TEST_CHILD";

/// Tells the isolated empty-selector child which behaviour to assert.
const EMPTY_SELECTOR_CHILD: &str = "DDLINT_EMPTY_SELECTOR_TEST_CHILD";

/// Pin every automatic discovery root so only the isolated directory is scanned.
fn pinned_environment(root: &Path) -> MapEnv {
    MapEnv::new()
        .with_var("HOME", root.as_os_str())
        .with_var("USERPROFILE", root.as_os_str())
        .with_var("XDG_CONFIG_HOME", root.as_os_str())
        .with_var("XDG_CONFIG_DIRS", root.as_os_str())
        .with_var("APPDATA", root.as_os_str())
}

/// Write a configuration file into `directory`, returning its full path.
fn write_config(directory: &Path, name: &str, contents: &str) -> Result<PathBuf, Box<dyn Error>> {
    let file_system = Dir::open_ambient_dir(directory, ambient_authority())?;
    file_system.write(name, contents.as_bytes())?;
    Ok(directory.join(name))
}

/// Write a linear `extends` chain of `file_count` files and return its head.
///
/// Every file but the last extends the next, and the last supplies the only
/// lint value, so a successful load proves the whole chain was admitted.
fn write_extends_chain(directory: &Path, file_count: usize) -> Result<PathBuf, Box<dyn Error>> {
    for index in 0..file_count {
        let name = format!("chain-{index}.toml");
        let contents = if index + 1 < file_count {
            let next = index + 1;
            format!("extends = 'chain-{next}.toml'\n")
        } else {
            "[cmds.lint]\nformat = 'json'\n".to_owned()
        };
        write_config(directory, &name, &contents)?;
    }
    Ok(directory.join("chain-0.toml"))
}

/// Run one test in a child process rooted at `directory` with a clean environment.
///
/// Discovery reads the working directory and the process environment, so a
/// child process is the only way to isolate the project rung without mutating
/// shared process state.
fn run_isolated_child(
    directory: &Path,
    marker: &str,
    test_name: &str,
) -> Result<(), Box<dyn Error>> {
    let output = Command::new(std::env::current_exe()?)
        .args(["--exact", test_name, "--nocapture"])
        .current_dir(directory)
        .env_clear()
        .env(marker, "1")
        .output()?;

    if !output.status.success() {
        return Err(io::Error::other(format!(
            "isolated child `{test_name}` failed: stdout={}, stderr={}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        ))
        .into());
    }
    // A renamed test would make `--exact` match nothing while the child still
    // exits successfully, so require the child to report its single pass.
    let stdout = String::from_utf8_lossy(&output.stdout);
    if !stdout.contains("test result: ok. 1 passed;") {
        return Err(io::Error::other(format!(
            "isolated child `{test_name}` did not run exactly one test: stdout={stdout}"
        ))
        .into());
    }
    Ok(())
}

/// `DDLINT_CONFIG_PATH` selects a file that supplies settings.
#[rstest]
fn environment_selected_file_is_loaded() {
    let file =
        ConfigFile::new("[cmds.lint]\nformat = 'json'\nignore_patterns = ['from-env-file']\n")
            .expect("the environment-selected fixture file should be written");
    let environment = MapEnv::new().with_var("DDLINT_CONFIG_PATH", file.path().as_os_str());

    let settings = load(None, environment, &no_cli_overrides())
        .expect("an environment-selected file should load");

    assert_eq!(settings.format, OutputFormat::Json);
    assert_eq!(settings.ignore_patterns, vec!["from-env-file".to_owned()]);
}

/// An environment-selected file is required rather than silently skipped.
#[rstest]
fn missing_environment_selected_file_is_an_error() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    let missing = directory.path().join("missing.toml");
    let environment = MapEnv::new().with_var("DDLINT_CONFIG_PATH", missing.as_os_str());

    let error = load(None, environment, &no_cli_overrides())
        .expect_err("an environment-selected missing file must fail");

    assert!(error.to_string().contains("missing.toml"), "{error:#?}");
}

/// `--config` outranks `DDLINT_CONFIG_PATH` when both name a file.
#[rstest]
fn command_line_selection_overrides_the_environment() {
    let cli_file = ConfigFile::new("[cmds.lint]\nformat = 'compact'\n")
        .expect("the command-line fixture file should be written");
    let environment_file = ConfigFile::new("[cmds.lint]\nformat = 'json'\n")
        .expect("the environment fixture file should be written");
    let environment =
        MapEnv::new().with_var("DDLINT_CONFIG_PATH", environment_file.path().as_os_str());

    let settings = load(Some(cli_file.path()), environment, &no_cli_overrides())
        .expect("the command-line selection should load");

    assert_eq!(settings.format, OutputFormat::Compact);
}

/// `ddlint.toml` in the working directory is discovered without a selector.
#[rstest]
fn project_file_in_the_working_directory_is_discovered() {
    const TEST_NAME: &str = "project_file_in_the_working_directory_is_discovered";

    if std::env::var_os(PROJECT_DISCOVERY_CHILD).is_some() {
        let isolated_root =
            std::env::current_dir().expect("the child working directory is readable");
        let settings = load(
            None,
            pinned_environment(isolated_root.as_path()),
            &no_cli_overrides(),
        )
        .expect("the discovered project file should load");

        assert_eq!(settings.format, OutputFormat::Json);
        assert_eq!(settings.ignore_patterns, vec!["generated/".to_owned()]);
    } else {
        let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
        write_config(
            directory.path(),
            "ddlint.toml",
            "[cmds.lint]\nformat = 'json'\nignore_patterns = ['generated/']\n",
        )
        .expect("the project fixture file should be written");
        run_isolated_child(directory.path(), PROJECT_DISCOVERY_CHILD, TEST_NAME)
            .expect("the isolated discovery child should pass");
    }
}

/// An environment-selected file suppresses discovery of the project file.
#[rstest]
fn environment_selection_suppresses_project_discovery() {
    const TEST_NAME: &str = "environment_selection_suppresses_project_discovery";

    if std::env::var_os(ENVIRONMENT_SELECTION_CHILD).is_some() {
        let isolated_root =
            std::env::current_dir().expect("the child working directory is readable");
        let selected = isolated_root.join("selected.toml");
        let environment = pinned_environment(isolated_root.as_path())
            .with_var("DDLINT_CONFIG_PATH", selected.as_os_str());
        let settings = load(None, environment, &no_cli_overrides())
            .expect("the environment-selected file should load");

        assert_eq!(settings.format, OutputFormat::Json);
    } else {
        let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
        write_config(
            directory.path(),
            "ddlint.toml",
            "[cmds.lint]\nformat = 'compact'\n",
        )
        .expect("the project fixture file should be written");
        write_config(
            directory.path(),
            "selected.toml",
            "[cmds.lint]\nformat = 'json'\n",
        )
        .expect("the selected fixture file should be written");
        run_isolated_child(directory.path(), ENVIRONMENT_SELECTION_CHILD, TEST_NAME)
            .expect("the isolated environment child should pass");
    }
}

/// A relative `extends` parent contributes values beneath the child.
#[rstest]
fn relative_extends_layers_the_parent_under_the_child() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    write_config(
        directory.path(),
        "parent.toml",
        "[cmds.lint]\nformat = 'json'\nignore_patterns = \
         ['parent-only']\n[cmds.lint.rules]\nunused-variable = 'error'\n",
    )
    .expect("the parent fixture file should be written");
    let child = write_config(
        directory.path(),
        "child.toml",
        "extends = 'parent.toml'\n[cmds.lint]\nignore_patterns = \
         ['child-only']\n[cmds.lint.rules]\nunused-relation = 'hint'\n",
    )
    .expect("the child fixture file should be written");

    let settings = load(Some(&child), empty_environment(), &no_cli_overrides())
        .expect("the extended configuration should load");

    // The child does not restate `format`, so the parent value survives.
    assert_eq!(settings.format, OutputFormat::Json);
    assert_eq!(
        settings.rule_levels.get("unused-variable"),
        Some(&RuleLevel::Error)
    );
    assert_eq!(
        settings.rule_levels.get("unused-relation"),
        Some(&RuleLevel::Hint)
    );
    assert_eq!(settings.ignore_patterns, vec!["child-only".to_owned()]);
}

/// A non-empty selector must fail even when a project file could load.
#[rstest]
fn invalid_environment_selector_fails_with_a_valid_project_file() {
    const TEST_NAME: &str = "invalid_environment_selector_fails_with_a_valid_project_file";

    if std::env::var_os(INVALID_SELECTOR_CHILD).is_some() {
        let isolated_root =
            std::env::current_dir().expect("the child working directory is readable");
        let missing = isolated_root.join("missing.toml");
        let environment = pinned_environment(isolated_root.as_path())
            .with_var("DDLINT_CONFIG_PATH", missing.as_os_str());
        let error = load(None, environment, &no_cli_overrides()).expect_err(
            "an invalid explicit selector must fail even when a valid project file exists",
        );

        assert!(
            error.to_string().contains("missing.toml"),
            "the selector error must name the missing file: {error:#?}"
        );
    } else {
        let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
        write_config(
            directory.path(),
            "ddlint.toml",
            "[cmds.lint]\nformat = 'json'\n",
        )
        .expect("the project fixture file should be written");
        run_isolated_child(directory.path(), INVALID_SELECTOR_CHILD, TEST_NAME)
            .expect("the isolated invalid-selector child should pass");
    }
}

/// An empty environment selector selects nothing and defers to discovery.
#[rstest]
fn empty_environment_selector_defers_to_automatic_discovery() {
    const TEST_NAME: &str = "empty_environment_selector_defers_to_automatic_discovery";

    if std::env::var_os(EMPTY_SELECTOR_CHILD).is_some() {
        let isolated_root =
            std::env::current_dir().expect("the child working directory is readable");
        let environment =
            pinned_environment(isolated_root.as_path()).with_var("DDLINT_CONFIG_PATH", "");
        let settings = load(None, environment, &no_cli_overrides())
            .expect("an empty selector should allow automatic discovery to load");

        assert_eq!(
            settings.format,
            OutputFormat::Json,
            "the project file's format should load when the selector is empty"
        );
    } else {
        let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
        write_config(
            directory.path(),
            "ddlint.toml",
            "[cmds.lint]\nformat = 'json'\n",
        )
        .expect("the project fixture file should be written");
        run_isolated_child(directory.path(), EMPTY_SELECTOR_CHILD, TEST_NAME)
            .expect("the isolated empty-selector child should pass");
    }
}

/// A chain at `MAX_EXTENDS_DEPTH` files loads.
#[rstest]
fn extends_chain_at_the_depth_limit_loads() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    let head = write_extends_chain(directory.path(), MAX_EXTENDS_DEPTH)
        .expect("the chain fixtures should be written");

    let settings = load(Some(&head), empty_environment(), &no_cli_overrides())
        .expect("a chain at the documented depth limit should load");

    assert_eq!(
        settings.format,
        OutputFormat::Json,
        "the root ancestor's format should survive the full chain"
    );
}

/// A chain beyond `MAX_EXTENDS_DEPTH` files is rejected.
#[rstest]
fn extends_chain_beyond_the_depth_limit_is_an_error() {
    let directory = tempfile::TempDir::new().expect("a temporary directory should be created");
    let head = write_extends_chain(directory.path(), MAX_EXTENDS_DEPTH + 1)
        .expect("the chain fixtures should be written");

    let error = load(Some(&head), empty_environment(), &no_cli_overrides())
        .expect_err("a chain beyond the documented depth limit must fail");
    let message = error.to_string();

    assert!(
        message.contains(&format!(
            "extends chain exceeds the maximum depth of {MAX_EXTENDS_DEPTH} files"
        )),
        "the depth error must name the documented limit: {message}"
    );
}
