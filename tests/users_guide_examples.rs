//! Exercises the examples published in the users' guides.
//!
//! Both guides are loaded from the shipped Markdown by the shared loader, so
//! these assertions run the published text rather than a copied fixture. The
//! Rust fences are executed separately as doctests through the crate's
//! `cfg(doctest)` carriers.

#[path = "support/doc_examples.rs"]
mod doc_examples;

use doc_examples::{DocExample, check_ddlog_examples, load};

/// The published users' guide.
const USERS_GUIDE: &str = include_str!("../docs/users-guide.md");
/// The published observability adapter guide.
const OBSERVABILITY_GUIDE: &str = include_str!("../docs/users-guide-observability.md");

/// Load every guide, failing with the structural error.
fn guide_examples() -> Vec<Vec<DocExample>> {
    [USERS_GUIDE, OBSERVABILITY_GUIDE]
        .into_iter()
        .map(|document| load(document).expect("the guide fences should load"))
        .collect()
}

#[test]
fn every_guide_fence_is_marked() {
    for examples in guide_examples() {
        assert!(
            !examples.is_empty(),
            "each guide should contain marked examples"
        );
    }
}

#[test]
fn ddlog_examples_parse_as_documented() {
    for examples in guide_examples() {
        if let Err(message) = check_ddlog_examples(&examples) {
            panic!("{message}");
        }
    }
}

#[test]
fn text_examples_match_their_contracts() {
    let examples: Vec<DocExample> = guide_examples().into_iter().flatten().collect();
    let text = |identifier: &str| {
        examples
            .iter()
            .find(|example| example.id == identifier)
            .map_or("", |example| example.source.trim())
    };
    assert_eq!(
        text("users-guide-config-precedence"),
        "defaults < files < environment < command line",
        "the precedence example should state the documented source order"
    );
    let spec = include_str!("../docs/differential-datalog-parser-syntax-spec-updated.md");
    let production = spec
        .lines()
        .map(str::trim)
        .find(|line| line.starts_with("RelationDecl ::="))
        .expect("the specification should define RelationDecl");
    assert_eq!(
        text("users-guide-relation-grammar"),
        production,
        "the relation grammar example should match the specification"
    );
}
