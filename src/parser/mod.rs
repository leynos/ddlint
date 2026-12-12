//! Chumsky-based parser producing a rowan CST.
//!
//! This module contains the entry point for parsing `DDlog` source code.
//! The parser tokenizes the input and wraps tokens into a `rowan::GreenNode`,
//! with support for parsing imports, typedefs, relations, indexes, functions,
//! and rules. It lays down the framework for integrating `chumsky` combinators
//! and error recovery in later stages.

use crate::tokenize_with_trivia;

#[macro_use]
mod lexer_helpers;

mod token_stream;

pub(crate) mod error_messages;
pub(crate) mod reserved_tokens;
pub(crate) mod span_utils;

mod span_collector;

mod span_scanners;

mod span_scanner;
use span_scanner::{merge_spans, parse_tokens};
mod cst_builder;
use cst_builder::build_green_tree;
mod delimiter;
pub mod diagnostics;
pub mod expression;
mod expression_span;
mod ident_case;
pub mod observability;
pub mod pattern;
mod primary_key_clause;
mod top_level_for;
pub use cst_builder::{Parsed, ParsedSpans};
use diagnostics::DiagnosticCategory;
use observability::{NoopParseObserver, ParseAttemptContext, ParseObserver, complete_attempt};
use top_level_for::collect_desugared_top_level_for_rules;

use crate::Span;

/// Parse the provided source string.
///
/// The function tokenizes the source using [`tokenize_with_trivia`], collects
/// top-level spans, builds a lossless CST-backed [`Parsed`] result, gathers
/// top-level `for` semantic rules, and runs parser-level validators such as
/// name-uniqueness checks.
///
/// Rule-body aggregation classification and collection literal lowering are
/// intentionally not part of this base parse pipeline. Callers that need
/// `group_by` or legacy `Aggregate` normalization should use
/// [`Rule::body_terms()`](crate::parser::ast::Rule::body_terms) or
/// [`Rule::flattened_body_terms()`](crate::parser::ast::Rule::flattened_body_terms)
/// on a parsed rule. Collection literals (`Expr::VecLit` and `Expr::MapLit`)
/// remain as raw AST nodes; any future builder-call desugaring belongs to
/// later lowering stages, not the parser.
///
/// Syntactic error recovery will insert `N_ERROR` nodes when grammar rules
/// fail once they exist.
///
/// # Examples
///
/// ```rust,no_run
/// # use ddlint::parse;
/// let parsed = parse("input relation R(x: u32);");
/// assert!(parsed.errors().is_empty());
/// assert_eq!(parsed.root().relations().len(), 1);
/// ```
#[must_use]
pub fn parse(src: &str) -> Parsed { parse_with_observer(src, &NoopParseObserver) }

/// Parse source while reporting attempts and diagnostics to `observer`.
///
/// The observer receives a deterministic event sequence and cannot affect
/// parser recovery or the returned [`Parsed`] value.
///
/// # Examples
///
/// ```rust,no_run
/// # use ddlint::{NoopParseObserver, parse_with_observer};
/// let parsed = parse_with_observer("input relation R(x: u32);", &NoopParseObserver);
/// assert!(parsed.errors().is_empty());
/// ```
#[must_use]
pub fn parse_with_observer(src: &str, observer: &dyn ParseObserver) -> Parsed {
    observer.parse_attempt_started(DiagnosticCategory::Parser);
    let tokens = tokenize_with_trivia(src);
    let (spans, skipped, mut errors) = parse_tokens(&tokens, src, observer);
    let exclusions = top_level_for_exclusions(&spans, &skipped);

    observer.parse_attempt_started(DiagnosticCategory::TopLevelFor);
    let (semantic_rules, top_level_for_errors) =
        collect_desugared_top_level_for_rules(&tokens, src, &exclusions);
    complete_attempt(
        observer,
        DiagnosticCategory::TopLevelFor,
        &top_level_for_errors,
    );
    errors.extend(top_level_for_errors);

    let green = build_green_tree(&tokens, src, &spans);
    let root = ast::Root::from_green(green.clone());

    observer.parse_attempt_started(DiagnosticCategory::NameUniqueness);
    let name_errors = validators::validate_name_uniqueness(&root);
    complete_attempt(observer, DiagnosticCategory::NameUniqueness, &name_errors);
    errors.extend(name_errors);
    let appended_start = reserved_tokens::complete_reserved_token_errors(&tokens, &mut errors);
    observability::report_diagnostics(
        observer,
        DiagnosticCategory::Parser,
        errors.get(appended_start..).unwrap_or_default(),
    );

    observer.parse_attempt_completed(ParseAttemptContext::new(
        DiagnosticCategory::Parser,
        errors.len(),
    ));
    Parsed::new(green, root, semantic_rules, errors)
}

fn top_level_for_exclusions(spans: &ParsedSpans, skipped: &[Span]) -> Vec<Span> {
    let mut exclusions = Vec::new();
    exclusions.extend(spans.attributes().iter().cloned());
    exclusions.extend(spans.imports().iter().cloned());
    exclusions.extend(spans.typedefs().iter().cloned());
    exclusions.extend(spans.relations().iter().cloned());
    exclusions.extend(skipped.iter().cloned());
    exclusions.extend(spans.indexes().iter().cloned());
    exclusions.extend(spans.functions().iter().cloned());
    exclusions.extend(spans.transformers().iter().cloned());
    exclusions.extend(spans.applys().iter().cloned());
    exclusions.extend(spans.rules().iter().cloned());
    merge_spans(exclusions)
}

pub mod ast;
mod validators;

#[cfg(test)]
mod tests;
