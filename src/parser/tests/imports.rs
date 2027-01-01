//! Import statement parsing tests.
//!
//! Covers standard and aliased imports along with basic error recovery.

use rstest::rstest;

use super::helpers::parse_import;
use crate::{
    ast::Import,
    parse,
    test_util::{assert_no_parse_errors, assert_parse_error},
};

#[rstest]
#[case::standard("import standard_library", "standard_library", None)]
#[case::with_alias(
    "import collections::vector as vec",
    "collections::vector",
    Some("vec")
)]
#[case::multi_segment("import foo::bar::baz", "foo::bar::baz", None)]
#[case::whitespace("  import  foo  as  f  ", "foo", Some("f"))]
fn import_statement_parses(#[case] src: &str, #[case] path: &str, #[case] alias: Option<&str>) {
    let imp = parse_import(src).expect("expected a single import");
    assert_eq!(imp.path(), path);
    assert_eq!(imp.alias().as_deref(), alias);
}

#[rstest]
fn import_statement_invalid_missing_path() {
    let src = "import as missing_path";
    let parsed = parse(src);
    assert_parse_error(parsed.errors(), "identifier", 7, 9);
    let imports = parsed.root().imports();
    assert!(imports.is_empty());
}

#[rstest]
fn import_invalid_then_valid() {
    let src = "import as\nimport foo";
    let parsed = parse(src);
    assert_ne!(parsed.errors().len(), 0);
    let imports = parsed.root().imports();
    assert_eq!(imports.len(), 1);
    assert_eq!(imports.first().map(Import::path), Some("foo".to_owned()));
}

#[rstest]
fn import_multiple_statements() {
    let src = "import a\nimport b as c";
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());
    let imports = parsed.root().imports();
    let paths: Vec<_> = imports.iter().map(|i| (i.path(), i.alias())).collect();
    assert_eq!(paths, [("a".into(), None), ("b".into(), Some("c".into()))]);
}

/// Upstream reads declarations with `many`, so any declaration may follow an
/// import on the same line without a separator.
#[rstest]
#[case::import("import foo import bar", &["foo", "bar"])]
#[case::extern_function("import foo extern function f()", &["foo"])]
#[case::typedef("import foo type T = u32", &["foo"])]
#[case::attributed("import foo #[cold] extern function f()", &["foo"])]
fn adjacent_declarations_do_not_invalidate_the_import(#[case] src: &str, #[case] imports: &[&str]) {
    let parsed = parse(src);
    assert_no_parse_errors(parsed.errors());
    let paths: Vec<String> = parsed.root().imports().iter().map(Import::path).collect();
    assert_eq!(paths, imports, "unexpected imports for {src:?}");
}

/// An import ends before the remaining upstream forms.
///
/// Upstream `decl` admits the legacy `typedef` keyword (reported later) and a
/// top-level `for` after an import, so `foo` stays a valid import in both. The
/// `for` must also lower, which only a same-line statement boundary allows;
/// asserting the import alone would pass while the statement was lost.
#[rstest]
#[case::legacy_typedef("import foo typedef T = u32", false)]
#[case::for_statement("import foo for (A(a)) B(a)", true)]
fn imports_end_before_remaining_declaration_forms(#[case] src: &str, #[case] is_clean: bool) {
    let parsed = parse(src);
    let paths: Vec<String> = parsed.root().imports().iter().map(Import::path).collect();
    assert_eq!(paths, ["foo"], "the import must survive in {src:?}");
    assert_eq!(
        parsed.errors().is_empty(),
        is_clean,
        "unexpected diagnostics for {src:?}: {:?}",
        parsed.errors()
    );
    let rules = parsed.semantic_rules().len();
    assert_eq!(
        rules,
        usize::from(is_clean),
        "a same-line statement must lower for {src:?}"
    );
}

/// Aliases follow upstream `modname`: any case and an optional `::` path.
#[rstest]
#[case::lowercase("import foo as baz", "baz")]
#[case::uppercase("import foo as Baz", "Baz")]
#[case::underscore("import foo as _baz", "_baz")]
#[case::scoped_lower("import foo as a::b", "a::b")]
#[case::scoped_upper_start("import foo as A::b", "A::b")]
#[case::scoped_upper_middle("import foo as a::B", "a::B")]
fn import_aliases_preserve_the_whole_path(#[case] src: &str, #[case] expected: &str) {
    let imp = parse_import(src).expect("expected a single import");
    assert_eq!(imp.alias().as_deref(), Some(expected));
}

/// A malformed import reports exactly one error and exposes no import.
///
/// The `as` at the end of a line is the recovery case: the declaration on the
/// next line must survive as a valid import.
#[rstest]
#[case::trailing_separator("import foo::", 0)]
#[case::trailing_separator_after_alias("import foo as a::", 0)]
#[case::bare_as("import foo as", 0)]
#[case::keyword_alias("import foo as type", 0)]
#[case::unexpected_token("import foo bar", 0)]
#[case::newline_string("import foo [|first\nsecond|]", 0)]
#[case::as_at_end_of_line("import foo as\nimport bar", 1)]
fn malformed_imports_are_rejected(#[case] src: &str, #[case] expected_imports: usize) {
    let parsed = parse(src);
    assert_eq!(
        parsed.errors().len(),
        1,
        "expected one error for {src:?}, got {:?}",
        parsed.errors()
    );
    assert_eq!(
        parsed.root().imports().len(),
        expected_imports,
        "unexpected imports for {src:?}"
    );
}
