//! Validates the configuration examples published in the users' guide.
//!
//! The shared documentation loader reads the shipped Markdown, so this test
//! exercises the guide's TOML fences rather than a copied fixture.

#[path = "../../tests/support/doc_examples.rs"]
mod doc_examples;

use doc_examples::load;

/// The published users' guide.
const USERS_GUIDE: &str = include_str!("../../docs/users-guide.md");

#[test]
fn toml_examples_parse() {
    let examples = load(USERS_GUIDE).expect("the users guide fences should load");
    for example in examples.iter().filter(|example| example.language == "toml") {
        if let Err(error) =
            ortho_config::toml::from_str::<ortho_config::toml::Value>(&example.source)
        {
            panic!("example {} should parse as TOML: {error}", example.id);
        }
    }
}
