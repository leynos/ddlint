//! The typed diagnostic interface exposed by whole-program parsing.

use ddlint::{DiagnosticCategory, DiagnosticCode, DiagnosticSeverity, ParseDiagnosticKind, parse};

#[test]
fn exposes_coded_diagnostics_without_chumsky_types() {
    let source = "input R(id: u32) primary value\noutput R(id: u32)";
    let parsed = parse(source);
    let diagnostic = parsed
        .diagnostics()
        .find(|diagnostic| diagnostic.code() == Some(DiagnosticCode::RelationMalformedPrimaryKey))
        .expect("the invalid key should have a stable diagnostic code");

    assert_eq!(
        diagnostic.span(),
        &(25..30),
        "the span should cover 'value'"
    );
    assert_eq!(
        diagnostic.category(),
        DiagnosticCategory::Relation,
        "the code belongs to relations"
    );
    assert_eq!(
        diagnostic.kind(),
        ParseDiagnosticKind::Reported,
        "the scanner reported a specific failure"
    );
    assert_eq!(
        diagnostic.severity(),
        DiagnosticSeverity::Error,
        "the malformed declaration is an error"
    );
    assert!(
        diagnostic.message().contains("D-REL-007"),
        "the display text should retain the code"
    );
}

#[test]
fn exposes_a_kind_when_no_specific_code_exists() {
    let parsed = parse("import as missing_path");
    let diagnostic = parsed
        .diagnostics()
        .next()
        .expect("the import path is missing");
    assert_eq!(
        diagnostic.code(),
        None,
        "the generic error has no assigned code"
    );
    assert_eq!(
        diagnostic.kind(),
        ParseDiagnosticKind::UnexpectedToken,
        "the alias keyword is unexpected here"
    );
    assert_eq!(
        diagnostic.span(),
        &(7..9),
        "the diagnostic should point to 'as'"
    );
    assert_eq!(
        diagnostic.category(),
        DiagnosticCategory::Parser,
        "uncoded failures use the program category"
    );
}
