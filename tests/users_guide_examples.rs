//! Exercises the examples published in the users' guide.
//!
//! The guide's fences are loaded from the shipped Markdown by the shared
//! documentation loader, so these assertions run the published text rather
//! than a copied fixture. The Rust fences are executed separately as doctests
//! through the crate's `cfg(doctest)` carrier.

#[path = "support/doc_examples.rs"]
mod doc_examples;

use doc_examples::{DocExample, load};

/// The published users' guide.
const USERS_GUIDE: &str = include_str!("../docs/users-guide.md");

/// Load the guide's examples, failing with the structural error.
fn examples() -> Vec<DocExample> { load(USERS_GUIDE).expect("the users guide fences should load") }

#[test]
fn every_users_guide_fence_is_marked() {
    let examples = examples();
    assert!(
        !examples.is_empty(),
        "the users guide should contain marked examples"
    );
}

#[test]
fn ddlog_examples_parse_as_documented() {
    for example in examples()
        .iter()
        .filter(|example| example.language.starts_with("ddlog"))
    {
        assert_ddlog_example(example);
    }
}

/// Assert one `ddlog` fence line by line.
fn assert_ddlog_example(example: &DocExample) {
    for (offset, line) in example.source.lines().enumerate() {
        let trimmed = line.trim();
        if trimmed.is_empty() || trimmed.starts_with("//") {
            continue;
        }
        let expects_error = trimmed.contains("// error:");
        let accepted = accepts(example, trimmed);
        assert_eq!(
            accepted,
            !expects_error,
            "example {} line {} should {}: {line:?}",
            example.id,
            offset + 1,
            if expects_error {
                "be rejected"
            } else {
                "be accepted"
            }
        );
    }
}

/// Whether the example's line is accepted by its documented grammar.
fn accepts(example: &DocExample, line: &str) -> bool {
    if example.id.contains("expression") || example.id.contains("control-flow") {
        return ddlint::parser::expression::parse_expression(line).is_ok();
    }
    ddlint::parse(&format!("{line}\n")).errors().is_empty()
}
