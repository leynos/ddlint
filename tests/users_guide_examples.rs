//! Exercises the examples published in the users' guides and migration guides.
//!
//! Each guide is loaded from the shipped Markdown by the shared loader, so
//! these assertions run the published text rather than a copied fixture. The
//! Rust fences are executed separately as doctests through the crate's
//! `cfg(doctest)` carriers.

#[path = "support/doc_examples.rs"]
mod doc_examples;

use doc_examples::{DocExample, check_ddlog_examples, load};

/// The published documents with marked examples.
const GUIDES: &[&str] = &[
    include_str!("../docs/users-guide.md"),
    include_str!("../docs/users-guide-observability.md"),
    include_str!("../docs/v0-2-0-migration-guide.md"),
];

/// Load every guide, failing with the structural error.
fn guide_examples() -> Vec<Vec<DocExample>> {
    GUIDES
        .iter()
        .copied()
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
fn text_fences_have_content() {
    for examples in guide_examples() {
        for example in examples.iter().filter(|example| example.language == "text") {
            assert!(
                example.source.lines().any(|line| !line.trim().is_empty()),
                "text example {} should have content",
                example.id
            );
        }
    }
}
