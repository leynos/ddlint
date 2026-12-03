//! Registry of parser span categories, their scanners, and their CST kinds.

use chumsky::error::Simple;

use super::{
    ParsedSpans,
    cst_builder::ParsedSpansBuilder,
    diagnostics::DiagnosticCategory,
    span_scanners,
};
use crate::{Span, SyntaxKind};

type Scan = fn(&[(SyntaxKind, Span)], &str) -> (Vec<Span>, Vec<Simple<SyntaxKind>>);

pub(super) struct DeclarationScanner {
    pub(super) diagnostic: DiagnosticCategory,
    pub(super) scan: Scan,
    pub(super) set: fn(ParsedSpansBuilder, Vec<Span>) -> ParsedSpansBuilder,
}

pub(super) struct SpanCategory {
    pub(super) kind: SyntaxKind,
    pub(super) get: fn(&ParsedSpans) -> &[Span],
    pub(super) scanner: Option<DeclarationScanner>,
}

/// Order determines both scan diagnostics and the order of competing CST spans.
pub(super) const SPAN_CATEGORIES: &[SpanCategory] = &[
    SpanCategory {
        kind: SyntaxKind::N_ATTRIBUTE,
        get: ParsedSpans::attributes,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Attribute,
            scan: span_scanners::collect_attribute_spans,
            set: ParsedSpansBuilder::attributes,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_IMPORT_STMT,
        get: ParsedSpans::imports,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Import,
            scan: span_scanners::collect_import_spans,
            set: ParsedSpansBuilder::imports,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_TYPE_DEF,
        get: ParsedSpans::typedefs,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Typedef,
            scan: span_scanners::collect_typedef_spans,
            set: ParsedSpansBuilder::typedefs,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_RELATION_DECL,
        get: ParsedSpans::relations,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Relation,
            scan: span_scanners::collect_relation_spans,
            set: ParsedSpansBuilder::relations,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_INDEX,
        get: ParsedSpans::indexes,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Index,
            scan: span_scanners::collect_index_spans,
            set: ParsedSpansBuilder::indexes,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_FUNCTION,
        get: ParsedSpans::functions,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Function,
            scan: span_scanners::collect_function_spans,
            set: ParsedSpansBuilder::functions,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_TRANSFORMER,
        get: ParsedSpans::transformers,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Transformer,
            scan: span_scanners::collect_transformer_spans,
            set: ParsedSpansBuilder::transformers,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_APPLY,
        get: ParsedSpans::applys,
        scanner: Some(DeclarationScanner {
            diagnostic: DiagnosticCategory::Apply,
            scan: span_scanners::collect_apply_spans,
            set: ParsedSpansBuilder::applys,
        }),
    },
    SpanCategory {
        kind: SyntaxKind::N_RULE,
        get: ParsedSpans::rules,
        scanner: None,
    },
    SpanCategory {
        kind: SyntaxKind::N_EXPR_NODE,
        get: ParsedSpans::expressions,
        scanner: None,
    },
];
