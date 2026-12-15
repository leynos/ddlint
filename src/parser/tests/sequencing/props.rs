//! Property tests for stray `;` separators.
//!
//! Every generated case splices one or two `;`-separated items at a recorded
//! point of a template. The template's class is its nearest enclosing
//! delimiter: a block boundary keeps the separators, and everywhere else each
//! separator is reported once at its own span. The insertion point is the
//! oracle, so the property does not depend on the parser to find the
//! separators.

use chumsky::error::SimpleReason;
use proptest::prelude::*;

use crate::{parser::expression::parse_expression, test_util::SEMICOLON_OUTSIDE_BLOCK_ERROR};

/// One insertion point and the class of its nearest enclosing delimiter.
#[derive(Debug, Clone, Copy)]
struct Template {
    /// Source with a single `@` placeholder for the inserted items.
    source: &'static str,
    /// Class name used by [`every_template_matches_its_expected_outcome`].
    class: &'static str,
    /// Whether the placeholder sits directly in a block item list.
    keeps_separators: bool,
}

/// Every delimiter class the generator must cover.
///
/// The list is total over the contexts where `;` can appear in an expression,
/// so a new class is a deliberate edit rather than a generator accident.
const TEMPLATES: &[Template] = &[
    Template {
        source: "{ @; z }",
        class: "block boundary",
        keeps_separators: true,
    },
    Template {
        source: "(@)",
        class: "parenthesized group",
        keeps_separators: false,
    },
    Template {
        source: "f(@)",
        class: "call argument",
        keeps_separators: false,
    },
    Template {
        source: "[@]",
        class: "vector item",
        keeps_separators: false,
    },
    Template {
        source: "S { x: @ }",
        class: "struct field",
        keeps_separators: false,
    },
    Template {
        source: "match (x) { _ -> @ }",
        class: "match arm",
        keeps_separators: false,
    },
    Template {
        source: "for (x in @) { a }",
        class: "iterable",
        keeps_separators: false,
    },
    Template {
        source: "|x| @",
        class: "closure body",
        keeps_separators: false,
    },
    Template {
        source: "if c { d } else @",
        class: "if tail",
        keeps_separators: false,
    },
    Template {
        source: "for (x in xs) @",
        class: "for tail",
        keeps_separators: false,
    },
    Template {
        source: "@",
        class: "top level",
        keeps_separators: false,
    },
];

/// Render `template` with `extra` separators spliced at its placeholder.
///
/// Returns the source and the byte offset of each inserted `;`. One separator
/// splices `a; b`; two splice `a; b; c`, so offsets are one and four bytes
/// past the placeholder.
fn render(template: Template, extra: usize) -> (String, Vec<usize>) {
    let placeholder = template
        .source
        .find('@')
        .expect("every template contains its placeholder");
    let body = match extra {
        1 => "a; b",
        _ => "a; b; c",
    };
    let mut source = String::with_capacity(template.source.len() + body.len());
    source.push_str(template.source.get(..placeholder).unwrap_or(""));
    source.push_str(body);
    source.push_str(template.source.get(placeholder + 1..).unwrap_or(""));
    let offsets = (1..=extra)
        .map(|index| placeholder + 1 + 3 * (index - 1))
        .collect();
    (source, offsets)
}

proptest! {
    /// Every spliced separator is reported once, in source order, unless the
    /// placeholder is a block item list.
    #[test]
    fn stray_separators_are_reported_once(
        template in prop::sample::select(TEMPLATES),
        extra in 1usize..=2,
    ) {
        let (source, offsets) = render(template, extra);
        let result = parse_expression(&source);
        if template.keeps_separators {
            prop_assert!(
                result.is_ok(),
                "source {:?} ({}) should parse, got {:?}",
                source,
                template.class,
                result.err()
            );
            return Ok(());
        }
        let errors = result.expect_err("a stray `;` should be rejected");
        prop_assert_eq!(
            errors.len(),
            offsets.len(),
            "source {:?} ({}) should report one diagnostic per separator, got {:?}",
            source,
            template.class,
            errors
        );
        for (error, offset) in errors.iter().zip(offsets) {
            match error.reason() {
                SimpleReason::Custom(message) => prop_assert_eq!(
                    message.as_str(),
                    SEMICOLON_OUTSIDE_BLOCK_ERROR,
                    "source {:?} ({}) ", source, template.class
                ),
                other => prop_assert!(false, "unexpected reason {other:?} for {:?}", source),
            }
            prop_assert_eq!(
                error.span(),
                offset..offset + 1,
                "source {:?} ({}) should point at the separator",
                source,
                template.class
            );
        }
    }
}

/// The deterministic counterpart of the property: every template, at both
/// separator counts, matches its recorded outcome.
///
/// Iterating the constant covers every class rather than sampling, and the
/// class-name assertion fails when two templates are accidentally merged.
#[test]
fn every_template_matches_its_expected_outcome() {
    let mut classes: Vec<&str> = Vec::new();
    for &template in TEMPLATES {
        classes.push(template.class);
        for extra in 1..=2 {
            let (source, offsets) = render(template, extra);
            let result = parse_expression(&source);
            if template.keeps_separators {
                assert!(
                    result.is_ok(),
                    "source {source:?} ({}) should parse, got {:?}",
                    template.class,
                    result.err()
                );
            } else {
                let errors = result.expect_err("a stray `;` should be rejected");
                assert_eq!(
                    errors.len(),
                    offsets.len(),
                    "source {source:?} ({}) diagnostic count",
                    template.class
                );
            }
        }
    }
    classes.sort_unstable();
    classes.dedup();
    assert_eq!(
        classes.len(),
        TEMPLATES.len(),
        "every template needs a distinct class name"
    );
}
