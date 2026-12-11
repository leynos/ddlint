//! Strategies for typed primary-key access property tests.
//!
//! The generated source text is the oracle for `INV-AGREE`, `INV-INDEP`, and
//! `INV-SHIFT`: properties compare the accessor's output with the binder and
//! expression text recorded here, never with values read back from the same
//! CST tokens. Each value also carries a coverage class so the class-coverage
//! test can prove the properties are not exercised by one shape only.

use proptest::prelude::*;

/// Coverage class of one generated key.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum KeyClass {
    /// A key with a well-formed expression.
    WithExpression,
    /// An expression followed by a trailing line comment.
    TrailingComment,
    /// An expression that spans lines inside open delimiters.
    MultilineDelimiter,
    /// A balanced but syntactically invalid expression.
    InvalidMutation,
}

/// Relation prefix shared by a keyed declaration and its keyless twin.
#[derive(Debug, Clone)]
struct Prefix {
    /// Prefix that introduces the key clause, including separating trivia.
    keyed: String,
    /// Prefix used when the key clause is removed.
    keyless: String,
}

/// One generated relation declaration and the values it must expose.
#[derive(Debug, Clone)]
pub(super) struct GeneratedKey {
    /// Source text handed to the parser.
    pub(super) source: String,
    /// The same declaration with its key clause removed, for `INV-TERM`.
    pub(super) keyless_source: String,
    /// Binder name written in the clause.
    pub(super) binder: String,
    /// Expression text the accessor must report.
    pub(super) expression: String,
    /// Coverage class used by the class-coverage test.
    pub(super) class: KeyClass,
}

impl GeneratedKey {
    /// The generated source followed by `suffix`.
    pub(super) fn source_with_suffix(&self, suffix: &str) -> String {
        format!("{}{suffix}", self.source)
    }
}

/// A relation name whose length varies the expression's start offset.
fn relation_name_strategy() -> impl Strategy<Value = String> {
    prop::sample::select(vec!["R", "Rel", "Relation", "BookRowSource"]).prop_map(str::to_owned)
}

/// Column list spellings that keep the same columns but vary layout.
fn columns_strategy() -> impl Strategy<Value = &'static str> {
    prop::sample::select(vec![
        "a: u32, b: u32, c: u32",
        "a: u32,b: u32,c: u32",
        "a: u32 ,b: u32 ,c: u32",
    ])
}

/// Trivia between the column list and the `primary` keyword.
fn clause_gap_strategy() -> impl Strategy<Value = &'static str> {
    prop::sample::select(vec![" ", "  ", "\t", " /* gap */ "])
}

/// Prefix shared by both arms of a keyed and keyless declaration.
fn prefix_strategy() -> impl Strategy<Value = Prefix> {
    (
        relation_name_strategy(),
        columns_strategy(),
        clause_gap_strategy(),
    )
        .prop_map(|(name, columns, gap)| Prefix {
            keyed: format!("input relation {name}({columns}){gap}"),
            keyless: format!("input relation {name}({columns})"),
        })
}

/// A binder name that lexes to one lowercase identifier.
fn binder_strategy() -> impl Strategy<Value = String> {
    prop::sample::select(vec!["a", "b", "c", "_a"]).prop_map(str::to_owned)
}

/// A leaf expression: a bare variable or a field access on a variable.
fn leaf_strategy() -> impl Strategy<Value = String> {
    prop_oneof![
        prop::sample::select(vec!["a", "b", "c"]).prop_map(str::to_owned),
        (
            prop::sample::select(vec!["a", "b", "c"]),
            prop::sample::select(vec!["id", "name", "value"]),
        )
            .prop_map(|(binder, field)| format!("{binder}.{field}")),
    ]
}

/// A well-formed expression from the `DDlog` expression core.
///
/// Depth is bounded at three and every form closes its delimiters, so the
/// scanner can continue across interior line breaks.
fn expression_strategy() -> impl Strategy<Value = String> {
    leaf_strategy().prop_recursive(3, 16, 4, |inner| {
        prop_oneof![
            (leaf_strategy(), leaf_strategy())
                .prop_map(|(left, right)| format!("({left}, {right})")),
            (leaf_strategy(), inner.clone()).prop_map(|(left, right)| format!("({left}, {right})")),
            (inner.clone(), leaf_strategy()).prop_map(|(left, right)| format!("({left}, {right})")),
            (leaf_strategy(), leaf_strategy())
                .prop_map(|(function, argument)| format!("{function}({argument})")),
        ]
    })
}

/// Build a generated key, including its keyless twin.
fn build_key(prefix: &Prefix, binder: String, expression: String, class: KeyClass) -> GeneratedKey {
    GeneratedKey {
        source: format!("{}primary key ({binder}) {expression}", prefix.keyed),
        keyless_source: prefix.keyless.clone(),
        binder,
        expression,
        class,
    }
}

/// A key carrying a well-formed expression.
fn with_expression_strategy() -> impl Strategy<Value = GeneratedKey> {
    (prefix_strategy(), binder_strategy(), expression_strategy()).prop_map(
        |(prefix, binder, expression)| {
            build_key(&prefix, binder, expression, KeyClass::WithExpression)
        },
    )
}

/// An expression followed by a trailing line comment.
fn trailing_comment_strategy() -> impl Strategy<Value = GeneratedKey> {
    (prefix_strategy(), binder_strategy(), expression_strategy()).prop_map(
        |(prefix, binder, expression)| {
            let mut key = build_key(&prefix, binder, expression, KeyClass::TrailingComment);
            key.source.push_str(" // trailing note");
            key
        },
    )
}

/// An expression that spans lines inside open delimiters.
fn multiline_strategy() -> impl Strategy<Value = GeneratedKey> {
    (
        prefix_strategy(),
        binder_strategy(),
        leaf_strategy(),
        leaf_strategy(),
    )
        .prop_map(|(prefix, binder, left, right)| {
            let expression = format!("({left},\n {right})");
            build_key(&prefix, binder, expression, KeyClass::MultilineDelimiter)
        })
}

/// A balanced expression that the expression parser rejects.
fn invalid_expression_strategy() -> impl Strategy<Value = String> {
    prop_oneof![Just("a + * 1".to_owned()), Just("(a.id,, b.id)".to_owned())]
}

/// A balanced expression that the expression parser rejects.
fn invalid_mutation_strategy() -> impl Strategy<Value = GeneratedKey> {
    (
        prefix_strategy(),
        binder_strategy(),
        invalid_expression_strategy(),
    )
        .prop_map(|(prefix, binder, expression)| {
            build_key(&prefix, binder, expression, KeyClass::InvalidMutation)
        })
}

/// One pair of sources that share a binder but differ in expression validity.
#[derive(Debug, Clone)]
pub(super) struct IndependencePair {
    /// Binder name shared by both sources.
    pub(super) binder: String,
    /// Source whose expression parses.
    pub(super) valid_source: String,
    /// Source whose expression is balanced but does not parse.
    pub(super) invalid_source: String,
}

/// Draw a valid expression and an invalid mutation for the same binder.
pub(super) fn independence_pair_strategy() -> impl Strategy<Value = IndependencePair> {
    (
        prefix_strategy(),
        binder_strategy(),
        expression_strategy(),
        invalid_expression_strategy(),
    )
        .prop_map(|(prefix, binder, valid, invalid)| {
            let valid_key = build_key(&prefix, binder.clone(), valid, KeyClass::WithExpression);
            let invalid_key =
                build_key(&prefix, binder.clone(), invalid, KeyClass::InvalidMutation);
            IndependencePair {
                binder,
                valid_source: valid_key.source,
                invalid_source: invalid_key.source,
            }
        })
}

/// Every valid coverage class, used by the class-coverage test.
pub(super) const VALID_CLASSES: [KeyClass; 3] = [
    KeyClass::WithExpression,
    KeyClass::TrailingComment,
    KeyClass::MultilineDelimiter,
];

/// Keys whose expressions must parse.
pub(super) fn valid_key_strategy() -> impl Strategy<Value = GeneratedKey> {
    prop_oneof![
        with_expression_strategy(),
        trailing_comment_strategy(),
        multiline_strategy(),
    ]
}

/// Keys with a balanced but invalid expression.
pub(super) fn invalid_key_strategy() -> impl Strategy<Value = GeneratedKey> {
    invalid_mutation_strategy()
}

/// Keys that can be followed directly by a statement terminator.
///
/// A trailing line comment would swallow the `;`, so that class is excluded
/// from `INV-TERM`.
pub(super) fn terminator_key_strategy() -> impl Strategy<Value = GeneratedKey> {
    prop_oneof![with_expression_strategy(), multiline_strategy()]
}

/// Every generated class.
pub(super) fn generated_key_strategy() -> impl Strategy<Value = GeneratedKey> {
    prop_oneof![valid_key_strategy(), invalid_key_strategy()]
}
