//! Orchestrates top-level span scanning across statement categories.
//!
//! This module delegates to specialised scanners for imports, typedefs,
//! relations, indexes, functions, transformers, and rules. It merges their
//! results into a single `ParsedSpans` structure used by later CST building
//! stages.

use super::{
    ParsedSpans,
    diagnostics::DiagnosticCategory,
    observability::{ParseObserver, complete_attempt},
    span_scanners::{
        collect_apply_spans,
        collect_attribute_spans,
        collect_function_spans,
        collect_import_spans,
        collect_index_spans,
        collect_relation_spans,
        collect_rule_spans,
        collect_transformer_spans,
        collect_typedef_spans,
    },
};
use crate::{Span, SyntaxKind};

/// Scan the token stream and collect spans for each statement category.
///
/// Returns the accepted statement spans, the recovery ranges that later
/// scanners must exclude, and any diagnostics.
pub(super) fn parse_tokens(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> (
    ParsedSpans,
    Vec<Span>,
    Vec<chumsky::error::Simple<SyntaxKind>>,
) {
    let scanned = scan_non_rule_spans(tokens, src, observer);
    let excluded_spans = scanned.merged_for_rule_scanning();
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
    attributes: Vec<Span>,
    imports: Vec<Span>,
    typedefs: Vec<Span>,
    relations: Vec<Span>,
    /// Ranges skipped while recovering relations; excluded from later scans
    /// but never recorded as CST nodes.
    skipped: Vec<Span>,
    indexes: Vec<Span>,
    functions: Vec<Span>,
    transformers: Vec<Span>,
    applys: Vec<Span>,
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

impl NonRuleScanResults {
    fn merged_for_rule_scanning(&self) -> Vec<Span> {
        let span_capacity = self.attributes.len()
            + self.imports.len()
            + self.typedefs.len()
            + self.relations.len()
            + self.skipped.len()
            + self.indexes.len()
            + self.functions.len()
            + self.transformers.len()
            + self.applys.len();

        let mut spans = Vec::with_capacity(span_capacity);
        spans.extend(self.attributes.iter().cloned());
        spans.extend(self.imports.iter().cloned());
        spans.extend(self.typedefs.iter().cloned());
        spans.extend(self.relations.iter().cloned());
        spans.extend(self.skipped.iter().cloned());
        spans.extend(self.indexes.iter().cloned());
        spans.extend(self.functions.iter().cloned());
        spans.extend(self.transformers.iter().cloned());
        spans.extend(self.applys.iter().cloned());
        merge_spans(spans)
    }
}

fn scan_non_rule_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> NonRuleScanResults {
    // Relations run first so their accepted and rejected ranges can hide their
    // own tokens from the declaration scanners. Observer events are still
    // emitted in the documented category order below.
    let relation_results = collect_relation_spans(tokens, src);
    let masked = mask_rejected_ranges(tokens, &relation_results);

    let attribute_result = collect_attribute_spans(&masked, src);
    let import_result = collect_import_spans(&masked, src);
    let typedef_result = collect_typedef_spans(&masked, src);
    let index_result = collect_index_spans(&masked, src);
    let function_result = collect_function_spans(&masked, src);
    let transformer_result = collect_transformer_spans(&masked, src);
    let apply_result = collect_apply_spans(&masked, src);

    let (attribute_spans, attribute_errors) =
        observe_span_scan(observer, DiagnosticCategory::Attribute, || attribute_result);
    let (import_spans, import_errors) =
        observe_span_scan(observer, DiagnosticCategory::Import, || import_result);
    let (typedef_spans, typedef_errors) =
        observe_span_scan(observer, DiagnosticCategory::Typedef, || typedef_result);
    let relation_scan = observe_relation_scan(observer, || relation_results);
    let (index_spans, index_errors) =
        observe_span_scan(observer, DiagnosticCategory::Index, || index_result);
    let (function_spans, function_errors) =
        observe_span_scan(observer, DiagnosticCategory::Function, || function_result);
    let (transformer_spans, transformer_errors) =
        observe_span_scan(observer, DiagnosticCategory::Transformer, || {
            transformer_result
        });
    let (apply_spans, apply_errors) =
        observe_span_scan(observer, DiagnosticCategory::Apply, || apply_result);

    let mut errors = attribute_errors;
    errors.extend(import_errors);
    errors.extend(typedef_errors);
    errors.extend(relation_scan.errors);
    errors.extend(index_errors);
    errors.extend(function_errors);
    errors.extend(transformer_errors);
    errors.extend(apply_errors);

    NonRuleScanResults {
        attributes: attribute_spans,
        imports: import_spans,
        typedefs: typedef_spans,
        relations: relation_scan.spans,
        skipped: relation_scan.skipped,
        indexes: index_spans,
        functions: function_spans,
        transformers: transformer_spans,
        applys: apply_spans,
        errors,
    }
}

/// Replace every token inside a rejected relation range with whitespace.
///
/// Rejected text belongs to no CST node. Hiding it from the other declaration
/// scanners prevents phantom imports or functions inside a malformed clause.
fn mask_rejected_ranges(
    tokens: &[(SyntaxKind, Span)],
    relation_scan: &crate::parser::span_scanners::RelationScan,
) -> Vec<(SyntaxKind, Span)> {
    let ranges = merge_spans(relation_scan.skipped.clone());

    tokens
        .iter()
        .map(|(kind, span)| {
            let is_hidden = ranges
                .iter()
                .any(|range| range.start <= span.start && span.end <= range.end);
            if is_hidden {
                (SyntaxKind::T_WHITESPACE, span.clone())
            } else {
                (*kind, span.clone())
            }
        })
        .collect()
}

/// Observe a relation scan, reporting its diagnostics under the relation
/// category while retaining its skipped ranges.
fn observe_relation_scan(
    observer: &dyn ParseObserver,
    scan: impl FnOnce() -> crate::parser::span_scanners::RelationScan,
) -> crate::parser::span_scanners::RelationScan {
    observer.parse_attempt_started(DiagnosticCategory::Relation);
    let result = scan();
    complete_attempt(observer, DiagnosticCategory::Relation, &result.errors);
    result
}

fn build_parsed_spans(
    observer: &dyn ParseObserver,
    input: SpanBuildInput,
) -> (ParsedSpans, Vec<Span>, ScanErrors) {
    let SpanBuildInput {
        scanned,
        rule_spans,
        expr_spans,
        errors,
    } = input;
    let skipped = scanned.skipped;
    let mut all_errors = scanned.errors;
    all_errors.extend(errors);

    observer.parse_attempt_started(DiagnosticCategory::SpanBuilder);
    let span_result = ParsedSpans::builder()
        .attributes(scanned.attributes)
        .imports(scanned.imports)
        .typedefs(scanned.typedefs)
        .relations(scanned.relations)
        .indexes(scanned.indexes)
        .functions(scanned.functions)
        .transformers(scanned.transformers)
        .applys(scanned.applys)
        .rules(rule_spans)
        .expressions(expr_spans)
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

    (spans, skipped, all_errors)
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
