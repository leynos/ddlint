//! Token parsing helpers used by the lexer and span collectors.
//!
//! This module groups small parsers and utilities shared across the
//! parsing pipeline. They operate on token streams produced by the
//! tokenizer, keeping them lightweight for easy reuse in different parsing
//! contexts.

use chumsky::prelude::*;

use crate::{Span, SyntaxKind, parser::delimiter::is_access_follower};

/// Convert a punctuation [`SyntaxKind`] to a printable character.
///
/// Diagnostic messages use symbolic token kinds which are not human
/// readable. This helper maps those kinds to the punctuation displayed in
/// errors.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::{parser::lexer_helpers::token_display, SyntaxKind};
/// use chumsky::error::Simple;
///
/// let err = Simple::custom(0..0, format!(
///     "expected '{}'", token_display(SyntaxKind::T_RPAREN)
/// ));
/// ```
pub(super) const fn token_display(kind: SyntaxKind) -> &'static str {
    match kind {
        SyntaxKind::T_LPAREN => "(",
        SyntaxKind::T_RPAREN => ")",
        SyntaxKind::T_LBRACE => "{",
        SyntaxKind::T_RBRACE => "}",
        SyntaxKind::T_LBRACKET => "[",
        SyntaxKind::T_RBRACKET => "]",
        SyntaxKind::T_COMMA => ",",
        SyntaxKind::T_COLON => ":",
        SyntaxKind::T_SEMI => ";",
        _ => "",
    }
}

/// Iterate over the token stream and dispatch handlers by [`SyntaxKind`].
///
/// The macro expects a parsing context `ctx` with a `stream` field. It loops
/// until the stream is exhausted, invoking the handler associated with each
/// recognized kind. Handlers must advance the stream to consume the tokens they
/// process. Any unhandled kind is skipped.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::parser::token_stream::TokenStream;
/// use ddlint::parser::lexer_helpers::token_dispatch;
/// use ddlint::{Span, SyntaxKind};
///
/// struct State<'a> {
///     stream: TokenStream<'a>,
/// }
///
/// fn handle_kw(st: &mut State<'_>, _span: Span) {
///     st.stream.advance();
/// }
///
/// # let tokens = crate::test_util::tokenize("extern type Foo;");
/// # let src = "extern type Foo;";
/// let mut st = State { stream: TokenStream::new(&tokens, src) };
/// token_dispatch!(st, {
///     SyntaxKind::K_EXTERN => handle_kw,
/// });
/// ```
macro_rules! token_dispatch {
    ( $ctx:ident, {
        $( $kind:path => $handler:ident ),* $(,)?
    } ) => {{
        while let Some(&(kind, ref span_ref)) = $ctx.stream.peek() {
            let span = span_ref.clone();
            match kind {
                $( $kind => $handler(&mut $ctx, span.clone()), )*
                _ => $ctx.stream.advance(),
            }
        }
    }};
}

/// Parser recognizing whitespace and comment tokens.
///
/// The combinator is useful when padding other parsers that allow whitespace.
/// It matches [`SyntaxKind::T_WHITESPACE`] and
/// [`SyntaxKind::T_COMMENT`] tokens and discards them.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::parser::lexer_helpers::inline_ws;
/// let parser = inline_ws().repeated();
/// ```
pub(super) fn inline_ws() -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    filter(|kind: &SyntaxKind| matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT))
        .ignored()
}

/// Parser for an identifier padded by optional inline whitespace.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::parser::lexer_helpers::ident;
/// let parser = ident();
/// ```
pub(super) fn ident() -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    just(SyntaxKind::T_IDENT)
        .ignored()
        .padded_by(inline_ws().repeated())
}

/// Parser for a rule atom: `Ident` with optional argument list.
///
/// A module path continues after `::`. A dot continues the name only when the
/// following identifier is an access field under [`is_access_follower`]. An
/// upper-case name after a dot makes the dot a rule terminator, so the next
/// declaration is not swallowed into this atom.
///
/// # Examples
///
/// ```rust,ignore
/// use ddlint::parser::lexer_helpers::atom;
/// let parser = atom(src);
/// ```
#[expect(
    clippy::result_large_err,
    reason = "the scanner's chumsky `Simple` error is large and `try_map` must return it unchanged"
)]
pub(super) fn atom(
    src: &str,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone + '_ {
    let ws = inline_ws().repeated();

    let module_sep = just(SyntaxKind::T_COLON_COLON)
        .padded_by(ws.clone())
        .ignore_then(ident());
    // A rejected dot must stay for the rule terminator, so `try_map` reports
    // the failure without consuming input: `repeated` rewinds each failed
    // iteration.
    let access_sep = just(SyntaxKind::T_DOT).padded_by(ws.clone()).ignore_then(
        just(SyntaxKind::T_IDENT)
            .map_with_span(|_, span: Span| span)
            .try_map(move |span, _| {
                let text = src.get(span.clone()).unwrap_or("");
                if is_access_follower(SyntaxKind::T_IDENT, text) {
                    Ok(())
                } else {
                    Err(Simple::custom(
                        span,
                        "a dot after a name must introduce a field access",
                    ))
                }
            })
            .padded_by(ws.clone()),
    );

    let scoped_ident = ident()
        .then(choice((module_sep, access_sep)).repeated())
        .ignored()
        .padded_by(ws.clone());

    let ref_mark = just(SyntaxKind::T_AMP)
        .ignored()
        .padded_by(ws.clone())
        .or_not();
    let diff_mark = just(SyntaxKind::T_APOSTROPHE)
        .ignored()
        .padded_by(ws.clone())
        .or_not();

    let args = choice((
        balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN),
        balanced_block(SyntaxKind::T_LBRACKET, SyntaxKind::T_RBRACKET),
        balanced_block(SyntaxKind::T_LBRACE, SyntaxKind::T_RBRACE),
    ))
    .or_not();

    ref_mark
        .then(scoped_ident)
        .then(diff_mark)
        .then(args)
        .ignored()
        .padded_by(ws)
}

/// Parser for a balanced token block such as parentheses or braces.
///
/// The parser consumes the opening delimiter, then all tokens until the
/// matching closing delimiter while tracking nested pairs. Whitespace, and
/// comments, are permitted between tokens. An error is produced if a closing
/// token appears without a corresponding opener.
#[expect(
    clippy::result_large_err,
    reason = "chumsky's `Simple` error is large and `filter_map` fixes the closure's error type"
)]
fn balanced_block_with_min(
    open: SyntaxKind,
    close: SyntaxKind,
    min: usize,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    use std::cell::Cell;

    let depth = Cell::new(0usize);
    just(open)
        .padded_by(inline_ws().repeated())
        .ignore_then(
            filter_map(move |span, kind| match kind {
                k if k == open => {
                    depth.set(depth.get() + 1);
                    Ok(())
                }
                k if k == close => {
                    if depth.get() == 0 {
                        Err(Simple::custom(
                            span,
                            format!("unexpected '{}'", token_display(close)),
                        ))
                    } else {
                        depth.set(depth.get() - 1);
                        Ok(())
                    }
                }
                _ => Ok(()),
            })
            .padded_by(inline_ws().repeated())
            .repeated()
            .at_least(min),
        )
        .then_ignore(just(close))
        .ignored()
}

pub(super) fn balanced_block(
    open: SyntaxKind,
    close: SyntaxKind,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    balanced_block_with_min(open, close, 0)
}

/// As [`balanced_block`] but requires at least one token inside the delimiters.
#[cfg(test)]
pub(super) fn balanced_block_nonempty(
    open: SyntaxKind,
    close: SyntaxKind,
) -> impl Parser<SyntaxKind, (), Error = Simple<SyntaxKind>> + Clone {
    balanced_block_with_min(open, close, 1)
}

#[cfg(test)]
mod tests {
    //! Unit tests for the lexer helper utilities.
    use chumsky::Stream;
    use rstest::rstest;

    use super::*;
    use crate::{Span, parser::token_stream::TokenStream, test_util::tokenize};

    #[rstest]
    #[case(SyntaxKind::T_LPAREN, "(")]
    #[case(SyntaxKind::T_RPAREN, ")")]
    #[case(SyntaxKind::T_LBRACE, "{")]
    #[case(SyntaxKind::T_RBRACE, "}")]
    #[case(SyntaxKind::T_LBRACKET, "[")]
    #[case(SyntaxKind::T_RBRACKET, "]")]
    #[case(SyntaxKind::T_COMMA, ",")]
    #[case(SyntaxKind::T_COLON, ":")]
    #[case(SyntaxKind::T_SEMI, ";")]
    #[case(SyntaxKind::K_IMPORT, "")]
    fn display_matches(#[case] kind: SyntaxKind, #[case] expected: &str) {
        assert_eq!(token_display(kind), expected);
    }

    #[test]
    fn dispatch_invokes_handlers() {
        struct State<'a> {
            stream: TokenStream<'a>,
            out: Vec<&'static str>,
        }

        fn lp(st: &mut State<'_>, _span: Span) {
            st.stream.advance();
            st.out.push("lp");
        }

        fn rp(st: &mut State<'_>, _span: Span) {
            st.stream.advance();
            st.out.push("rp");
        }

        let src = "()";
        let tokens = tokenize(src);
        let mut st = State {
            stream: TokenStream::new(&tokens, src),
            out: Vec::new(),
        };

        token_dispatch!(st, {
            SyntaxKind::T_LPAREN => lp,
            SyntaxKind::T_RPAREN => rp,
        });

        assert_eq!(st.out, vec!["lp", "rp"]);
    }

    #[test]
    fn inline_ws_consumes_ws_and_comments() {
        let src = " \t//c";
        let tokens = tokenize(src);
        let parser = inline_ws().repeated();
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_ok());
    }

    #[test]
    fn ident_parses_with_padding() {
        let src = "  foo  ";
        let tokens = tokenize(src);
        let res = ident().parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_ok());
    }

    #[test]
    fn atom_accepts_optional_args() {
        let src = "foo(bar)";
        let tokens = tokenize(src);
        let parser = atom(src);
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_ok());
    }

    #[test]
    fn atom_consumes_an_access_dot() {
        let src = "y.f";
        let tokens = tokenize(src);
        let parser = atom(src).then_ignore(end());
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_ok(), "access dot should stay inside the atom");
    }

    #[test]
    fn atom_stops_before_a_rule_terminator_dot() {
        let src = "x.C(y)";
        let tokens = tokenize(src);
        let parser = atom(src).then_ignore(just(SyntaxKind::T_DOT));
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(
            res.is_ok(),
            "an upper-case name after a dot should leave the dot as a terminator"
        );
    }

    #[test]
    fn balanced_block_parses_nested() {
        let src = "(a(b)c)";
        let tokens = tokenize(src);
        let parser = balanced_block(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN);
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_ok());
    }

    #[test]
    fn balanced_block_nonempty_fails_on_empty() {
        let src = "()";
        let tokens = tokenize(src);
        let parser = balanced_block_nonempty(SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN);
        let res = parser.parse(Stream::from_iter(0..src.len(), tokens.into_iter()));
        assert!(res.is_err());
    }
}
