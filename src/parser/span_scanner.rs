//! Orchestrates top-level span scanning across statement categories.
//!
//! This module delegates to specialised scanners for imports, typedefs,
//! relations, indexes, functions, transformers, and rules. It merges their
//! results into a single `ParsedSpans` structure used by later CST building
//! stages.

use super::{
    ParsedSpans,
    diagnostics::DiagnosticCategory,
    expression::{TopLevelStatement, parse_top_level_statements},
    observability::{ParseObserver, complete_attempt},
    span_scanners::{
        RelationScan,
        collect_apply_spans,
        collect_attribute_spans,
        collect_function_spans,
        collect_import_spans,
        collect_index_spans,
        collect_relation_spans,
        collect_relation_spans_with_boundaries,
        collect_rule_spans,
        collect_transformer_spans,
        collect_typedef_spans,
    },
};
use crate::{Span, SyntaxKind};

/// Everything one token scan produces.
///
/// Top-level statement trees and their diagnostics travel beside the spans so
/// the parse entry point can lower the statements and report their diagnostics
/// inside the existing top-level `for` attempt.
pub(super) struct TokenScan {
    /// Statement spans for the CST builder.
    pub(super) spans: ParsedSpans,
    /// Parsed top-level statements in source order.
    pub(super) statements: Vec<TopLevelStatement>,
    /// Diagnostics from parsing top-level statements.
    pub(super) statement_errors: Vec<chumsky::error::Simple<SyntaxKind>>,
    /// Scanner diagnostics.
    pub(super) errors: Vec<chumsky::error::Simple<SyntaxKind>>,
}

impl TokenScan {
    /// Drop the statement trees, keeping the spans and diagnostics.
    ///
    /// Test helpers that build a CST from spans need only these two parts.
    #[cfg(test)]
    pub(super) fn spans_and_errors(self) -> (ParsedSpans, Vec<chumsky::error::Simple<SyntaxKind>>) {
        (self.spans, self.errors)
    }
}

/// Scan the token stream and collect spans, statements, and diagnostics.
pub(super) fn parse_tokens_full(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> TokenScan {
    // The relation scan runs first: its rejected ranges hide their tokens from
    // the other declaration scanners, and the statement prescan steps over them
    // because its forward read cannot recover from rejected text. The scan then
    // repeats with the statements as boundaries, so a declaration that follows
    // a statement on the same line is still found.
    //
    // One observer attempt spans the whole sequence, including the prescan that
    // reads the first scan's result, because that is the work the category
    // costs. Only the second scan's diagnostics are reported, so each diagnostic
    // and completion event is emitted once.
    let (relations, statements) = observe_relation_scan(observer, || {
        let skipped = discover_rejected_ranges(tokens, src);
        let statements = parse_top_level_statements(tokens, src, &skipped);
        let statement_spans: Vec<Span> = statements
            .iter()
            .map(|statement| statement.span.clone())
            .collect();
        let scan = collect_relation_spans_with_boundaries(tokens, src, &statement_spans);
        (scan, statements)
    });
    let statement_errors = statements
        .iter()
        .flat_map(|statement| statement.diagnostics.iter().cloned())
        .collect();
    let scanned = scan_masked_spans(tokens, src, observer, relations);
    let excluded_spans = scanned.merged_for_rule_scanning();
    let rule_scan = observe_rule_scan(observer, || {
        collect_rule_spans(tokens, src, &excluded_spans, &statements)
    });
    let mut scan_errors = rule_scan.errors;
    scan_errors.extend(observe_error_scan(observer, || lexer_errors(tokens)));

    let (spans, errors) = build_parsed_spans(
        observer,
        SpanBuildInput {
            scanned,
            rule_spans: rule_scan.spans,
            expr_spans: rule_scan.expressions,
            errors: scan_errors,
        },
    );
    TokenScan {
        spans,
        statements,
        statement_errors,
        errors,
    }
}

/// Scan the token stream and collect spans for each statement category.
///
/// Returns the accepted statement spans, the recovery ranges that later
/// scanners must exclude, and any diagnostics.
#[cfg(test)]
pub(super) fn parse_tokens(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
) -> (ParsedSpans, Vec<chumsky::error::Simple<SyntaxKind>>) {
    parse_tokens_full(tokens, src, observer).spans_and_errors()
}

type ScanErrors = Vec<chumsky::error::Simple<SyntaxKind>>;

/// Results from non-rule scanners, consumed within one parser invocation.
///
/// This carrier keeps scan results and their errors together until rule
/// scanning and span construction finish; it must not be retained across calls.
#[derive(Default)]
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
#[derive(Default)]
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

/// Scan every other category over a view with the rejected ranges masked, then
/// splice the relation scan's own results and errors back in.
///
/// `relations` was scanned before the prescan ran; its observer event is
/// reported first, and its errors stay in the category order below.
fn scan_masked_spans(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
    relations: RelationScan,
) -> NonRuleScanResults {
    let masked = mask_rejected_ranges(tokens, &relations);
    let mut scanned = scan_masked_body(&masked, src, observer, relations.errors);
    scanned.relations = relations.spans;
    scanned.skipped = relations.skipped;
    scanned
}

/// Scan every non-relation category, in documented observability order.
fn scan_masked_body(
    masked: &[(SyntaxKind, Span)],
    src: &str,
    observer: &dyn ParseObserver,
    relation_errors: ScanErrors,
) -> NonRuleScanResults {
    use DiagnosticCategory::{Apply, Attribute, Function, Import, Index, Transformer, Typedef};
    let (attributes, attribute_errors) =
        observed(observer, Attribute, || collect_attribute_spans(masked, src));
    let (imports, import_errors) = observed(observer, Import, || collect_import_spans(masked, src));
    let (typedefs, typedef_errors) =
        observed(observer, Typedef, || collect_typedef_spans(masked, src));
    let (indexes, index_errors) = observed(observer, Index, || collect_index_spans(masked, src));
    let (functions, function_errors) =
        observed(observer, Function, || collect_function_spans(masked, src));
    let (transformers, transformer_errors) = observed(observer, Transformer, || {
        collect_transformer_spans(masked, src)
    });
    let (applys, apply_errors) = observed(observer, Apply, || collect_apply_spans(masked, src));

    let mut errors = attribute_errors;
    errors.extend(import_errors);
    errors.extend(typedef_errors);
    errors.extend(relation_errors);
    errors.extend(index_errors);
    errors.extend(function_errors);
    errors.extend(transformer_errors);
    errors.extend(apply_errors);
    NonRuleScanResults {
        attributes,
        imports,
        typedefs,
        indexes,
        functions,
        transformers,
        applys,
        errors,
        ..NonRuleScanResults::default()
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

/// Run the relation stage inside one observer attempt.
///
/// The stage both discovers the rejected ranges and re-scans with the statement
/// boundaries; the closure returns the observed scan with the statements it
/// needed, and only that scan's diagnostics are reported.
fn observe_relation_scan(
    observer: &dyn ParseObserver,
    scan: impl FnOnce() -> (RelationScan, Vec<TopLevelStatement>),
) -> (RelationScan, Vec<TopLevelStatement>) {
    observer.parse_attempt_started(DiagnosticCategory::Relation);
    let (result, statements) = scan();
    complete_attempt(observer, DiagnosticCategory::Relation, &result.errors);
    (result, statements)
}

/// The ranges the first relation scan rejected.
///
/// The scan runs without an observer because its diagnostics are reported by
/// the observed scan that follows it; only its rejected ranges are used, to
/// keep the statement prescan out of text that no construct owns.
fn discover_rejected_ranges(tokens: &[(SyntaxKind, Span)], src: &str) -> Vec<Span> {
    collect_relation_spans(tokens, src).skipped
}

fn build_parsed_spans(
    observer: &dyn ParseObserver,
    input: SpanBuildInput,
) -> (ParsedSpans, ScanErrors) {
    let SpanBuildInput {
        scanned,
        rule_spans,
        expr_spans,
        errors,
    } = input;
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

    (spans, all_errors)
}

fn observed(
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
    scan: impl FnOnce() -> super::span_scanners::rules::RuleScan,
) -> super::span_scanners::rules::RuleScan {
    observer.parse_attempt_started(DiagnosticCategory::Rule);
    let result = scan();
    complete_attempt(observer, DiagnosticCategory::Rule, &result.errors);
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
