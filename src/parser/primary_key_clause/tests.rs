//! Unit tests for the shared primary-key clause rules.

use rstest::rstest;

use super::{BinderFault, binder_group, expression_start};
use crate::test_util::tokenize;

/// Tokenize `src` and return the tokens with their source.
fn tokens(src: &str) -> (String, Vec<(crate::SyntaxKind, crate::Span)>) {
    (src.to_owned(), tokenize(src))
}

/// The text of `span` in `src`.
fn text<'a>(src: &'a str, span: &crate::Span) -> &'a str {
    src.get(span.clone()).expect("span should index the source")
}

#[test]
fn accepts_one_lowercase_binder() {
    let (src, tokens) = tokens("(row) row.id");
    let group = binder_group(&tokens, &src, 0).expect("lowercase binder should be accepted");

    assert_eq!(
        text(&src, &group.binder),
        "row",
        "binder span should cover the name"
    );
    assert_eq!(
        text(&src, &group.close),
        ")",
        "close span should cover the paren"
    );
    assert_eq!(group.next, 3, "the next token is the separating whitespace");
}

#[test]
fn ignores_comments_and_whitespace_inside_the_group() {
    let (src, tokens) = tokens("( /* note */ row )");
    let group = binder_group(&tokens, &src, 0).expect("trivia must be ignored");

    assert_eq!(
        text(&src, &group.binder),
        "row",
        "comments must not enter the binder"
    );
}

#[rstest]
#[case::capitalised("(Row)", "Row")]
#[case::mixed_case("(RowId2)", "RowId2")]
fn rejects_capitalised_binder_at_the_binder(#[case] clause: &str, #[case] binder: &str) {
    let (src, tokens) = tokens(&format!("{clause} {binder}.id"));
    let fault = binder_group(&tokens, &src, 0).expect_err("capitalised binder must be rejected");

    match fault {
        BinderFault::NonLc { anchor, .. } => assert_eq!(
            text(&src, &anchor),
            binder,
            "the fault should anchor at the binder"
        ),
        other => panic!("expected a non-lowercase fault at {binder}, got {other:?}"),
    }
}

#[rstest]
#[case::empty("()")]
#[case::two_binders("(a, b)")]
#[case::trailing_comma("(a,)")]
#[case::underscore("(_)")]
#[case::keyword("(type)")]
#[case::self_type("(Self)")]
#[case::dotted("(x.y)")]
#[case::space_separated("(a b)")]
fn rejects_anything_but_one_identifier_at_the_group(#[case] clause: &str) {
    let (src, tokens) = tokens(&format!("{clause} x"));
    let fault = binder_group(&tokens, &src, 0).expect_err("malformed group must be rejected");

    match fault {
        BinderFault::Malformed { anchor, close, .. } => {
            assert_eq!(
                text(&src, &anchor),
                "(",
                "anchor should be the opening paren"
            );
            assert_eq!(text(&src, &close), ")", "close should be the group's paren");
        }
        other => panic!("expected a malformed fault for {clause}, got {other:?}"),
    }
}

#[test]
fn reports_an_unclosed_group() {
    let (src, tokens) = tokens("(row");
    let fault = binder_group(&tokens, &src, 0).expect_err("unclosed group must be rejected");

    assert_eq!(
        fault,
        BinderFault::Unclosed,
        "an unterminated group is unclosed"
    );
}

#[test]
fn reports_a_missing_open_paren() {
    let (src, tokens) = tokens("row");
    let fault = binder_group(&tokens, &src, 0).expect_err("a missing paren must be rejected");

    match fault {
        BinderFault::MissingOpen { anchor, next } => {
            assert_eq!(text(&src, &anchor), "row", "anchor at the offending token");
            assert_eq!(next, 0, "recovery should start at the offending token");
        }
        other => panic!("expected a missing-open fault, got {other:?}"),
    }
}

/// Suffixes that begin an expression on the clause's own line, each led by
/// a space: 30 token shapes that must be accepted there.
#[rustfmt::skip]
const SAME_LINE: [&str; 30] = [
    " x", " x.id", " 1", " \"s\"", " 'x", " (x.id)", " { x }", " [x]", " |x|", " -x",
    " ~x", " &x", " _", " true", " false", " match x", " if x", " for x", " var x",
    " continue", " break", " return x", " function f", " not x", " index", " on",
    " Row", " Foo::Bar", " y in R(x)", " foo::bar(y)",
];

/// Suffixes that begin an expression on the line after the clause, each led
/// by a newline.
#[rustfmt::skip]
const NEXT_LINE: [&str; 23] = [
    "\n  x", "\n  x.id", "\n  1", "\n  \"s\"", "\n  'x", "\n  (x.id)", "\n  { x }",
    "\n  [x]", "\n  |x|", "\n  -x", "\n  ~x", "\n  _", "\n  true", "\n  false",
    "\n  match x", "\n  if x", "\n  var x", "\n  continue", "\n  break", "\n  return x",
    "\n  not x", "\n  on", "\n  foo::bar(y)",
];

/// Rejected later-line decisions, each of which also starts a declaration or
/// rule, plus the `;` terminator and the empty suffix.
#[rstest]
#[case::next_line_amp("\n  &x", false)]
#[case::next_line_for("\n  for x", false)]
#[case::next_line_function("\n  function f", false)]
#[case::next_line_index_keyword("\n  index", false)]
#[case::next_line_uppercase_ident("\n  R2(y) :- S(y).", false)]
#[case::next_line_uppercase_path("\n  Foo::Bar(y)", false)]
#[case::next_line_ident_before_in("\n  y in R(x)", false)]
#[case::next_line_semicolon(";", false)]
#[case::empty("", false)]
fn later_line_declaration_tokens_do_not_start_an_expression(
    #[case] suffix: &str,
    #[case] expected: bool,
) {
    let src = format!("(x){suffix}");
    let tokens = tokenize(&src);
    let close = src.find(')').expect("closing paren");
    let after = close + 1;

    assert_eq!(
        expression_start(&tokens, &src, after).is_some(),
        expected,
        "unexpected expression-start decision for {suffix:?}"
    );
}

#[test]
fn a_newline_inside_a_comment_makes_the_next_token_later_line() {
    let src = "(x) /* a\n b */ R2(y) :- S(y).";
    let tokens = tokenize(src);
    let after = src.find(')').expect("closing paren") + 1;

    assert!(
        expression_start(&tokens, src, after).is_none(),
        "a newline in a comment must make the next token later-line"
    );
}

/// Every token that can begin an expression is accepted on the clause's line,
/// and every token that can begin one on a later line is accepted there too.
#[test]
fn expression_tokens_are_accepted_on_either_line() {
    for suffix in SAME_LINE.iter().chain(&NEXT_LINE) {
        let src = format!("(x){suffix}");
        let tokens = tokenize(&src);
        let after = src.find(')').expect("closing paren") + 1;

        assert!(
            expression_start(&tokens, &src, after).is_some(),
            "expression rejected for {suffix:?}"
        );
    }
}

/// One token in the binder-group enumeration alphabet.
#[derive(Clone, Copy)]
enum Piece {
    Lc(&'static str),
    Uc(&'static str),
    Comma,
    Comment,
    Underscore,
    TypeKeyword,
}

impl Piece {
    const fn text(self) -> &'static str {
        match self {
            Self::Lc(name) | Self::Uc(name) => name,
            Self::Comma => ",",
            Self::Comment => "/* c */",
            Self::Underscore => "_",
            Self::TypeKeyword => "type",
        }
    }
}

const PIECES: [Piece; 7] = [
    Piece::Lc("a"),
    Piece::Lc("_b"),
    Piece::Uc("Cd"),
    Piece::Comma,
    Piece::Comment,
    Piece::Underscore,
    Piece::TypeKeyword,
];

/// Expected classification of one enumerated group.
#[derive(Debug, PartialEq, Eq)]
enum Expected {
    Lowercase(&'static str),
    NonLc(&'static str),
    Malformed,
}

/// Classify a token sequence without consulting `binder_group`.
fn oracle(sequence: &[Piece]) -> Expected {
    let mut identifiers: Vec<(bool, &'static str)> = Vec::new();
    let mut has_extra = false;
    for piece in sequence {
        match *piece {
            Piece::Lc(name) => {
                if identifiers.is_empty() {
                    identifiers.push((true, name));
                } else {
                    has_extra = true;
                }
            }
            Piece::Uc(name) => {
                if identifiers.is_empty() {
                    identifiers.push((false, name));
                } else {
                    has_extra = true;
                }
            }
            Piece::Comment => {}
            Piece::Comma | Piece::Underscore | Piece::TypeKeyword => has_extra = true,
        }
    }
    match identifiers.as_slice() {
        [(true, name)] if !has_extra => Expected::Lowercase(name),
        [(false, name)] if !has_extra => Expected::NonLc(name),
        _ => Expected::Malformed,
    }
}

/// Visit every sequence of up to four pieces.
fn for_each_sequence(visit: &mut impl FnMut(&[Piece])) {
    fn recurse(depth: usize, current: &mut Vec<Piece>, visit: &mut impl FnMut(&[Piece])) {
        visit(current);
        if depth == 4 {
            return;
        }
        for piece in PIECES {
            current.push(piece);
            recurse(depth + 1, current, visit);
            current.pop();
        }
    }
    recurse(0, &mut Vec::new(), visit);
}

/// The binder function agrees with a label oracle over every short sequence.
///
/// Seven token classes up to length four give 2,801 cases, which covers every
/// combination of identifier, separator, comment, and keyword tokens that can
/// appear inside a binder group.
#[test]
fn binder_group_matches_the_token_label_oracle() {
    let mut cases = 0usize;
    for_each_sequence(&mut |sequence| {
        let group = sequence
            .iter()
            .map(|piece| piece.text())
            .collect::<Vec<_>>()
            .join(" ");
        let src = format!("( {group} )");
        let tokens = tokenize(&src);
        let expected = oracle(sequence);
        let actual = binder_group(&tokens, &src, 0);

        match (expected, actual) {
            (Expected::Lowercase(name), Ok(parsed_group)) => {
                assert_eq!(text(&src, &parsed_group.binder), name, "case {src:?}");
                assert_eq!(parsed_group.next, tokens.len(), "case {src:?}");
            }
            (Expected::NonLc(name), Err(BinderFault::NonLc { anchor, .. })) => {
                assert_eq!(text(&src, &anchor), name, "case {src:?}");
            }
            (Expected::Malformed, Err(BinderFault::Malformed { anchor, .. })) => {
                assert_eq!(text(&src, &anchor), "(", "case {src:?}");
            }
            (oracle_expected, parser_actual) => {
                panic!(
                    concat!(
                        "unexpected classification for {src:?}: {oracle_expected:?} vs ",
                        "{parser_actual:?}"
                    ),
                    src = src,
                    oracle_expected = oracle_expected,
                    parser_actual = parser_actual
                );
            }
        }
        cases += 1;
    });

    assert_eq!(
        cases, 2_801,
        "the enumeration must cover every short sequence"
    );
}
