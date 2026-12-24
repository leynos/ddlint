//! Shared CST token fixtures for the parameter and type-expression tests.

use fixture_lints::allow_fixture_expansion_lints;
use rowan::SyntaxElement;
use rstest::fixture;

use crate::{
    DdlogLanguage,
    parser::{ast::AstNode, parse},
};

/// Collect the syntax elements beneath the item selected from `src`.
///
/// The fixture prefers the first function, then the first relation, and
/// otherwise falls back to the root's children. That order matches the item
/// kinds exercised by the parameter and type-expression cases, so each case can place its
/// annotation in whichever position it needs.
#[allow_fixture_expansion_lints]
#[fixture]
pub(super) fn tokens_for(
    #[default("function t() {}")] src: &str,
) -> Vec<SyntaxElement<DdlogLanguage>> {
    let parsed = parse(src);
    let functions = parsed.root().functions();
    functions.first().map_or_else(
        || {
            let relations = parsed.root().relations();
            relations.first().map_or_else(
                || parsed.root().syntax().children_with_tokens().collect(),
                |rel| rel.syntax().children_with_tokens().collect(),
            )
        },
        |func| func.syntax().children_with_tokens().collect(),
    )
}
