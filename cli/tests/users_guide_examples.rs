//! Validates the configuration examples published in the users' guides.
//!
//! The shared documentation loader reads the shipped Markdown, so this test
//! exercises the guides' TOML fences rather than a copied fixture.

#[path = "../../tests/support/doc_examples.rs"]
mod doc_examples;

use doc_examples::{check_ddlog_examples, load};

/// The published users' guide.
const USERS_GUIDE: &str = include_str!("../../docs/users-guide.md");
/// The published observability adapter guide.
const OBSERVABILITY_GUIDE: &str = include_str!("../../docs/users-guide-observability.md");

#[test]
fn toml_examples_parse() {
    for document in [USERS_GUIDE, OBSERVABILITY_GUIDE] {
        let examples = load(document).expect("the guide fences should load");
        for example in examples.iter().filter(|example| example.language == "toml") {
            if let Err(error) =
                ortho_config::toml::from_str::<ortho_config::toml::Value>(&example.source)
            {
                panic!("example {} should parse as TOML: {error}", example.id);
            }
        }
    }
}

#[test]
fn ddlog_examples_parse_as_documented() {
    for document in [USERS_GUIDE, OBSERVABILITY_GUIDE] {
        let examples = load(document).expect("the guide fences should load");
        if let Err(message) = check_ddlog_examples(&examples) {
            panic!("{message}");
        }
    }
}
