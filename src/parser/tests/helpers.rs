//! Shared helpers for parser tests.
//!
//! Utilities here support concise feature-focused parser tests.

use crate::{
    SyntaxKind,
    parse,
    parser::ast::{AstNode, Function, Import, Index, PrimaryKey, Relation, Transformer},
};

/// Binder names of a primary-key clause as owned strings.
///
/// `PrimaryKey::binder_names` borrows from the key, so comparisons that keep
/// the names alive past the key need owned copies.
pub(super) fn owned_binder_names(key: &PrimaryKey) -> Vec<String> {
    key.binder_names().into_iter().map(str::to_owned).collect()
}

type SyntaxNode = rowan::SyntaxNode<crate::DdlogLanguage>;
type SyntaxElement = rowan::SyntaxElement<crate::DdlogLanguage>;

/// Test-only source text wrapper for flexible input conversion.
///
/// This standardizes test input types and lets helpers accept `&str`, `String`,
/// and other string-like values without callers needing explicit `.to_string()`.
/// Conversions remain ergonomic via the `From<&str>` and `From<String>` impls.
#[derive(Debug, Clone)]
pub(super) struct SourceText(String);

impl From<&str> for SourceText {
    fn from(src: &str) -> Self { Self(src.to_owned()) }
}

impl From<String> for SourceText {
    fn from(src: String) -> Self { Self(src) }
}

impl AsRef<str> for SourceText {
    fn as_ref(&self) -> &str { &self.0 }
}

/// Collect the text of a syntax subtree.
///
/// This helper iteratively traverses the tree using an explicit stack,
/// ensuring deeply nested inputs do not risk recursion overflow. It enables
/// round-trip tests that assert the printed output matches the original
/// source.
pub(super) fn pretty_print(node: &SyntaxNode) -> String {
    let mut out = String::new();
    let mut stack = vec![SyntaxElement::Node(node.clone())];

    while let Some(item) = stack.pop() {
        match item {
            SyntaxElement::Token(t) => out.push_str(t.text()),
            SyntaxElement::Node(n) => {
                let children: Vec<SyntaxElement> = n.children_with_tokens().collect();
                for child in children.into_iter().rev() {
                    stack.push(child);
                }
            }
        }
    }

    out
}

/// End offset of the first relation declaration node in `parsed`.
///
/// `None` means the source produced no relation, which lets callers decide
/// whether that is a test failure or a skipped case.
pub(super) fn first_relation_end(parsed: &crate::Parsed) -> Option<u32> {
    parsed
        .root()
        .relations()
        .into_iter()
        .next()
        .map(|relation| u32::from(relation.syntax().text_range().end()))
}

/// CST kinds and token texts for elements that start at or after `start`.
///
/// Comparing this sequence is how `INV-TERM` checks that a key clause changes
/// nothing after the relation. Token text is included so a difference in
/// trivia ownership is visible rather than hidden by a kinds-only comparison.
pub(super) fn structure_after(parsed: &crate::Parsed, start: u32) -> Vec<String> {
    parsed
        .root()
        .syntax()
        .descendants_with_tokens()
        .filter(|element| u32::from(element.text_range().start()) >= start)
        .map(|element| match element {
            rowan::NodeOrToken::Node(node) => format!("{:?}", node.kind()),
            rowan::NodeOrToken::Token(token) => format!("{:?} {:?}", token.kind(), token.text()),
        })
        .collect()
}

/// Count descendant nodes of a given `SyntaxKind`.
///
/// Signature: `count_nodes_by_kind(node: &SyntaxNode, kind: SyntaxKind) -> usize`.
/// The count includes `node` itself because `SyntaxNode::descendants()` yields
/// the node followed by its descendants. Intended for tests, this lets modules
/// quickly assert node counts without repeating traversal logic.
///
/// # Examples
///
/// ```no_run
/// # use ddlint::{SyntaxKind, parse};
/// # use super::count_nodes_by_kind;
/// let root = parse("import foo").root();
/// let count = count_nodes_by_kind(root.syntax(), SyntaxKind::N_IMPORT_STMT);
/// assert_eq!(count, 1);
/// ```
pub(super) fn count_nodes_by_kind(node: &SyntaxNode, kind: SyntaxKind) -> usize {
    node.descendants().filter(|n| n.kind() == kind).count()
}

/// Collapse runs of whitespace into single spaces.
///
/// ```
/// assert_eq!(normalize_whitespace("a  b\n c"), "a b c");
/// ```
pub(super) fn normalize_whitespace(text: &str) -> String {
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// Parse `src`, and assert that the program is well formed.
#[track_caller]
pub(super) fn parse_ok(src: impl Into<SourceText>) -> crate::Parsed {
    let source = src.into();
    let parsed = parse(source.as_ref());
    crate::test_util::assert_no_parse_errors(parsed.errors());
    assert_eq!(parsed.root().kind(), SyntaxKind::N_DATALOG_PROGRAM);
    parsed
}

/// Parse `src` expecting at least one error.
#[track_caller]
pub(super) fn parse_err(src: impl Into<SourceText>) -> crate::Parsed {
    let source = src.into();
    let parsed = parse(source.as_ref());
    assert!(
        !parsed.errors().is_empty(),
        "expected parse to fail but it succeeded"
    );
    // Keep CST shape invariant even on error paths.
    assert_eq!(parsed.root().kind(), SyntaxKind::N_DATALOG_PROGRAM);
    parsed
}

/// Parse and ensure the source round-trips via `pretty_print`.
#[track_caller]
pub(super) fn round_trip(src: impl Into<SourceText>) {
    let source = src.into();
    let parsed = parse_ok(source.as_ref());
    assert_eq!(pretty_print(parsed.root().syntax()), source.as_ref());
}

/// Parse a program and extract the first item produced by `extractor`.
///
/// The helper asserts that parsing succeeds without errors, then reports
/// whether the extractor yielded anything. Arranging state is allowed to
/// fail, so the absence of an item is returned rather than raised here: the
/// caller is a test body, and a failure there is the test's verdict with the
/// test's own line number.
fn parse_single_item<T: Clone, F: FnOnce(&crate::parser::ast::Root) -> Vec<T>>(
    src: impl Into<SourceText>,
    extractor: F,
) -> Option<T> {
    let source = src.into();
    let parsed = parse(source.as_ref());
    crate::test_util::assert_no_parse_errors(parsed.errors());
    assert_eq!(parsed.root().kind(), SyntaxKind::N_DATALOG_PROGRAM);
    let items = extractor(parsed.root());
    items.first().cloned()
}

/// Parse a program and return its first rule, if it has one.
///
/// Arrangement, not assertion: the absence of a rule is reported to the
/// caller so the panic, when it comes, carries the calling test's line.
pub(super) fn parse_single_rule(src: &str) -> Option<crate::parser::ast::rule::Rule> {
    parse_ok(src).root().rules().first().cloned()
}

/// Parse a program containing a single relation and return it.
pub(super) fn parse_relation(src: impl Into<SourceText>) -> Option<Relation> {
    parse_single_item(src, crate::parser::ast::Root::relations)
}

/// Parse a program containing a single index and return it.
pub(super) fn parse_index(src: impl Into<SourceText>) -> Option<Index> {
    parse_single_item(src, crate::parser::ast::Root::indexes)
}

/// Parse a program containing a single function and return it.
pub(super) fn parse_function(src: impl Into<SourceText>) -> Option<Function> {
    parse_single_item(src, crate::parser::ast::Root::functions)
}

/// Parse a program containing a single transformer and return it.
pub(super) fn parse_transformer(src: impl Into<SourceText>) -> Option<Transformer> {
    parse_single_item(src, crate::parser::ast::Root::transformers)
}

/// Parse a program containing a single import and return it.
pub(super) fn parse_import(src: impl Into<SourceText>) -> Option<Import> {
    parse_single_item(src, crate::parser::ast::Root::imports)
}

/// Parse a program containing a single apply statement and return it.
pub(super) fn parse_apply(src: impl Into<SourceText>) -> Option<crate::parser::ast::Apply> {
    parse_single_item(src, crate::parser::ast::Root::applies)
}
