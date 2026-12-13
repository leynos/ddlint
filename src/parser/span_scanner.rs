//! Orchestrates top-level span scanning across statement categories.
//!
//! This module delegates to specialised scanners for imports, typedefs,
//! relations, indexes, functions, transformers, and rules. It merges their
//! results into a single `ParsedSpans` structure used by later CST building
//! stages.

use super::{
    ParsedSpans,
    cst_builder::ParsedSpansBuilder,
    diagnostics::DiagnosticCategory,
    observability::{ParseObserver, complete_attempt},
    span_categories::SPAN_CATEGORIES,
    span_scanners::collect_rule_spans,
};
use crate::{Span, SyntaxKind};

/// Scan the token stream and collect spans for each statement category.
pub(super) fn parse_tokens(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> (ParsedSpans, Vec<chumsky::error::Simple<SyntaxKind>>) {
    let mut scanned = scan_non_rule_spans(tokens, src, observer);
    let excluded_spans = merge_spans(std::mem::take(&mut scanned.exclusions));
    let (rule_spans, expr_spans, rule_errors) = observe_rule_scan(observer, || {
        collect_rule_spans(tokens, src, &excluded_spans)
    });
    let mut errors = rule_errors;
    errors.extend(observe_error_scan(observer, || lexer_errors(tokens)));

    build_parsed_spans(
        observer,
        SpanBuildInput {
            scanned,
            rule_spans,
            expr_spans,
            errors,
        },
    )
}

type ScanErrors = Vec<chumsky::error::Simple<SyntaxKind>>;

/// Results from non-rule scanners, consumed within one parser invocation.
///
/// This carrier keeps scan results and their errors together until rule
/// scanning and span construction finish; it must not be retained across calls.
struct NonRuleScanResults {
    builder: ParsedSpansBuilder,
    exclusions: Vec<Span>,
    errors: ScanErrors,
}

/// Inputs consumed by one parsed-span construction attempt.
///
/// The value is a single-call carrier so spans and errors cannot leak between
/// parser invocations.
struct SpanBuildInput {
    scanned: NonRuleScanResults,
    rule_spans: Vec<Span>,
    expr_spans: Vec<Span>,
    errors: ScanErrors,
}

fn scan_non_rule_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> NonRuleScanResults {
    let mut builder = ParsedSpans::builder();
    let mut exclusions = Vec::new();
    let mut errors = Vec::new();
    for scanner in SPAN_CATEGORIES
        .iter()
        .filter_map(|category| category.scanner.as_ref())
    {
        let (spans, diagnostics) =
            observe_span_scan(observer, scanner.diagnostic, || (scanner.scan)(tokens, src));
        exclusions.extend(spans.iter().cloned());
        errors.extend(diagnostics);
        builder = (scanner.set)(builder, spans);
    }

    NonRuleScanResults {
        builder,
        exclusions,
        errors,
    }
}

fn build_parsed_spans(
    observer: &dyn ParseObserver,
    input: SpanBuildInput,
) -> (ParsedSpans, ScanErrors) {
    let mut all_errors = input.scanned.errors;
    all_errors.extend(input.errors);

    observer.parse_attempt_started(DiagnosticCategory::SpanBuilder);
    let span_result = input
        .scanned
        .builder
        .rules(input.rule_spans)
        .expressions(input.expr_spans)
        .build();

    let spans = match span_result {
        Ok(spans) => {
            complete_attempt(observer, DiagnosticCategory::SpanBuilder, &[]);
            spans
        }
        Err(err) => {
            let span_errors = [chumsky::error::Simple::custom(0..0, err.to_string())];
            complete_attempt(observer, DiagnosticCategory::SpanBuilder, &span_errors);
            all_errors.extend(span_errors);
            ParsedSpans::default()
        }
    };

    (spans, all_errors)
}

fn observe_span_scan(
    observer: &dyn ParseObserver,
    category: DiagnosticCategory,
    scan: impl FnOnce() -> (Vec<Span>, ScanErrors),
) -> (Vec<Span>, ScanErrors) {
    observer.parse_attempt_started(category);
    let result = scan();
    complete_attempt(observer, category, &result.1);
    result
}

fn observe_rule_scan(
    observer: &dyn ParseObserver,
    scan: impl FnOnce() -> (Vec<Span>, Vec<Span>, ScanErrors),
) -> (Vec<Span>, Vec<Span>, ScanErrors) {
    observer.parse_attempt_started(DiagnosticCategory::Rule);
    let result = scan();
    complete_attempt(observer, DiagnosticCategory::Rule, &result.2);
    result
}

fn observe_error_scan(
    observer: &dyn ParseObserver,
    scan: impl FnOnce() -> ScanErrors,
) -> ScanErrors {
    observer.parse_attempt_started(DiagnosticCategory::Lexer);
    let errors = scan();
    complete_attempt(observer, DiagnosticCategory::Lexer, &errors);
    errors
}

fn lexer_errors(tokens: &[(SyntaxKind, Span)]) -> Vec<chumsky::error::Simple<SyntaxKind>> {
    tokens
        .iter()
        .filter(|(kind, _)| *kind == SyntaxKind::N_ERROR)
        .map(|(_, span)| chumsky::error::Simple::custom(span.clone(), "unrecognized token"))
        .collect()
}

/// Return a sorted, merged copy of the provided spans.
///
/// Adjacent or overlapping spans are coalesced to minimise skip checks during
/// rule scanning.
pub(super) fn merge_spans(mut spans: Vec<Span>) -> Vec<Span> {
    spans.sort_by_key(|sp| sp.start);
    let mut merged: Vec<Span> = Vec::with_capacity(spans.len());
    for span in spans {
        if let Some(last) = merged.last_mut()
            && span.start <= last.end
        {
            last.end = last.end.max(span.end);
            continue;
        }
        merged.push(span);
    }
    merged
}

#[cfg(test)]
#[path = "span_scanner_tests.rs"]
mod tests;
