//! Unit tests for the shared primary-key clause rules.

use rstest::rstest;

use super::{BinderFault, binder_group, expression_start, expression_starts};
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
        "close span should cover the closing paren"
    );
    assert_eq!(
        group.next, 3,
        "the token after the group is the separating whitespace"
    );
}

#[test]
fn ignores_comments_and_whitespace_inside_the_group() {
    let (src, tokens) = tokens("( /* note */ row )");
    let group = binder_group(&tokens, &src, 0).expect("trivia must be ignored");

    assert_eq!(
        text(&src, &group.binder),
        "row",
        "comments must not enter the binder span"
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
        "an unterminated group should be reported as unclosed"
    );
}

#[test]
fn reports_a_missing_open_paren() {
    let (src, tokens) = tokens("row");
    let fault = binder_group(&tokens, &src, 0).expect_err("a missing paren must be rejected");

    match fault {
        BinderFault::MissingOpen { anchor, next } => {
            assert_eq!(
                text(&src, &anchor),
                "row",
                "the fault should anchor at the offending token"
            );
            assert_eq!(next, 0, "recovery should start at the offending token");
        }
        other => panic!("expected a missing-open fault, got {other:?}"),
    }
}

#[rstest]
#[case::same_line_ident(" x", true)]
#[case::same_line_ident_field(" x.id", true)]
#[case::same_line_number(" 1", true)]
#[case::same_line_string(" \"s\"", true)]
#[case::same_line_apostrophe(" 'x", true)]
#[case::same_line_paren(" (x.id)", true)]
#[case::same_line_brace(" { x }", true)]
#[case::same_line_bracket(" [x]", true)]
#[case::same_line_pipe(" |x|", true)]
#[case::same_line_minus(" -x", true)]
#[case::same_line_tilde(" ~x", true)]
#[case::same_line_amp(" &x", true)]
#[case::same_line_underscore_keyword(" _", true)]
#[case::same_line_true(" true", true)]
#[case::same_line_false(" false", true)]
#[case::same_line_match(" match x", true)]
#[case::same_line_if(" if x", true)]
#[case::same_line_for(" for x", true)]
#[case::same_line_var(" var x", true)]
#[case::same_line_continue(" continue", true)]
#[case::same_line_break(" break", true)]
#[case::same_line_return(" return x", true)]
#[case::same_line_function(" function f", true)]
#[case::same_line_not(" not x", true)]
#[case::same_line_index_keyword(" index", true)]
#[case::same_line_on_keyword(" on", true)]
#[case::same_line_uppercase_ident(" Row", true)]
#[case::same_line_uppercase_path(" Foo::Bar", true)]
#[case::same_line_ident_before_in(" y in R(x)", true)]
#[case::same_line_lowercase_path(" foo::bar(y)", true)]
#[case::next_line_ident("\n  x", true)]
#[case::next_line_ident_field("\n  x.id", true)]
#[case::next_line_number("\n  1", true)]
#[case::next_line_string("\n  \"s\"", true)]
#[case::next_line_apostrophe("\n  'x", true)]
#[case::next_line_paren("\n  (x.id)", true)]
#[case::next_line_brace("\n  { x }", true)]
#[case::next_line_bracket("\n  [x]", true)]
#[case::next_line_pipe("\n  |x|", true)]
#[case::next_line_minus("\n  -x", true)]
#[case::next_line_tilde("\n  ~x", true)]
#[case::next_line_amp("\n  &x", false)]
#[case::next_line_underscore_keyword("\n  _", true)]
#[case::next_line_true("\n  true", true)]
#[case::next_line_false("\n  false", true)]
#[case::next_line_match("\n  match x", true)]
#[case::next_line_if("\n  if x", true)]
#[case::next_line_for("\n  for x", false)]
#[case::next_line_var("\n  var x", true)]
#[case::next_line_continue("\n  continue", true)]
#[case::next_line_break("\n  break", true)]
#[case::next_line_return("\n  return x", true)]
#[case::next_line_function("\n  function f", false)]
#[case::next_line_not("\n  not x", true)]
#[case::next_line_index_keyword("\n  index", false)]
#[case::next_line_on_keyword("\n  on", true)]
#[case::next_line_uppercase_ident("\n  R2(y) :- S(y).", false)]
#[case::next_line_uppercase_path("\n  Foo::Bar(y)", false)]
#[case::next_line_lowercase_path("\n  foo::bar(y)", true)]
#[case::next_line_ident_before_in("\n  y in R(x)", false)]
#[case::next_line_semicolon(";", false)]
#[case::empty("", false)]
fn decides_whether_an_expression_starts(#[case] suffix: &str, #[case] expected: bool) {
    let src = format!("(x){suffix}");
    let tokens = tokenize(&src);
    let close = src.find(')').expect("closing paren");
    let after = close + 1;

    assert_eq!(
        expression_starts(&tokens, &src, after),
        expected,
        "unexpected expression-start decision for {suffix:?}"
    );
    assert_eq!(
        expression_start(&tokens, &src, after).is_some(),
        expected,
        "unexpected expression-start index for {suffix:?}"
    );
}

#[test]
fn a_newline_inside_a_comment_makes_the_next_token_later_line() {
    let src = "(x) /* a\n b */ R2(y) :- S(y).";
    let tokens = tokenize(src);
    let after = src.find(')').expect("closing paren") + 1;

    assert!(
        !expression_starts(&tokens, src, after),
        "a newline in a comment must make the next token later-line"
    );
}

/// One token in the binder-group enumeration alphabet.
#[derive(Clone, Copy)]
enum Piece {
    /// A lowercase identifier.
    Lc(&'static str),
    /// A capitalized identifier.
    Uc(&'static str),
    /// The comma separator.
    Comma,
    /// A block comment.
    Comment,
    /// The `_` keyword token.
    Underscore,
    /// The `type` keyword token.
    TypeKeyword,
}

impl Piece {
    /// Source text for this token.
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

/// The enumeration alphabet.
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
    /// A single lowercase binder with this name.
    Lowercase(&'static str),
    /// A single capitalized binder with this name.
    NonLc(&'static str),
    /// Anything else.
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
                    "unexpected classification for {src:?}: {oracle_expected:?} vs                      {parser_actual:?}"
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
