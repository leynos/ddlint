//! CST readers behind typed primary-key access.
//!
//! A spec-form key is stored in the relation CST as plain tokens: `primary`,
//! `key`, a parenthesized binder group, and a required expression. These
//! helpers locate those tokens and slice the source text that the public
//! [`super::PrimaryKey`] view exposes. Acceptance is delegated to
//! [`crate::parser::primary_key_clause`].

use rowan::{SyntaxElement, SyntaxNode};

use super::{
    super::{RelationParseErrors, body_inspection_error, inspect},
    PrimaryKey,
    PrimaryKeyBinder,
    PrimaryKeyExpression,
};
use crate::{
    DdlogLanguage,
    Span,
    SyntaxKind,
    parser::{
        ast::{
            parse_utils::extract_delimited,
            rule::text_range_to_span,
            skip_whitespace_and_comments,
        },
        diagnostics::DiagnosticCode,
        primary_key_clause::{binder_group, expression_start},
    },
    tokenize_with_trivia,
};

/// Diagnostic reported for an uninterpretable primary-key clause.
const D_REL_007: &str = DiagnosticCode::RelationMalformedPrimaryKey.message_text();

/// Read the primary-key clause of a record-body relation declaration.
///
/// Returns `Ok(None)` for a keyless declaration and for bracket bodies, which
/// cannot carry a key. A present-but-malformed clause yields an error, as does
/// a relation whose body cannot be inspected at all.
pub(super) fn clause_of(
    syntax: &SyntaxNode<DdlogLanguage>,
) -> Result<Option<PrimaryKey>, RelationParseErrors> {
    let inspection = inspect::inspect_body(syntax);
    body_inspection_error(&inspection)?;
    if matches!(inspection, inspect::BodyInspection::Bracket(_)) {
        return Ok(None);
    }

    let mut iter = syntax.children_with_tokens().peekable();
    skip_to_end_of_columns(&mut iter)?;
    let elements: Vec<_> = iter.collect();
    if elements.is_empty() {
        return Ok(None);
    }
    interpret_suffix(&elements)
}

/// Interpret the CST elements that follow a record body's closing `)`.
///
/// Returns `Ok(None)` when the suffix does not begin with a `primary` token,
/// which is the keyless case. A suffix that does begin with `primary` must
/// carry one lowercase binder and an expression, otherwise an error is
/// returned.
fn interpret_suffix(
    elements: &[SyntaxElement<DdlogLanguage>],
) -> Result<Option<PrimaryKey>, RelationParseErrors> {
    let Some(rest_start) = elements.first().map(element_start) else {
        return Ok(None);
    };
    let rest = concat_text(elements);
    let tokens = tokenize_with_trivia(&rest);
    let Some(prefix) = parse_prefix(&tokens, &rest)? else {
        return Ok(None);
    };
    let group =
        binder_group(&tokens, &rest, prefix.open).map_err(|_| vec![D_REL_007.to_owned()])?;
    let Some(expression_index) = expression_start(&tokens, &rest, group.next) else {
        return Err(vec![D_REL_007.to_owned()]);
    };
    let expression = capture_expression(&tokens, &rest, expression_index)?;
    let primary_start = rest_start + token_start(&tokens, prefix.primary);

    Ok(Some(build_key(KeyParts {
        rest: &rest,
        rest_start,
        primary_start,
        binder: group.binder,
        expression,
    })?))
}

/// The validated parts needed to assemble a [`PrimaryKey`].
struct KeyParts<'a> {
    /// The clause suffix text, with spans relative to the relation suffix.
    rest: &'a str,
    /// Source offset of the suffix's first CST element.
    rest_start: usize,
    /// Source-absolute start of the `primary` token.
    primary_start: usize,
    /// Relative span of the binder name.
    binder: Span,
    /// The captured expression.
    expression: CapturedExpression,
}

/// The clause prefix: the `primary` token and the binder group's `(`.
struct ClausePrefix {
    /// Token index of `primary`.
    primary: usize,
    /// Token index of the group's opening `(`.
    open: usize,
}

/// Parse `primary key (` and return the token indices it occupies.
///
/// Returns `Ok(None)` when the suffix does not begin with `primary`.
fn parse_prefix(
    tokens: &[(SyntaxKind, Span)],
    rest: &str,
) -> Result<Option<ClausePrefix>, RelationParseErrors> {
    let Some(primary) = next_significant(tokens, 0) else {
        return Ok(None);
    };
    if token_text(rest, tokens.get(primary)) != Some("primary") {
        return Ok(None);
    }
    let key = expect_word(tokens, rest, primary + 1, "key")?;
    let open = expect_open(tokens, rest, key + 1)?;
    Ok(Some(ClausePrefix { primary, open }))
}

/// Assemble the typed key once every part has been validated.
fn build_key(parts: KeyParts<'_>) -> Result<PrimaryKey, RelationParseErrors> {
    let KeyParts {
        rest,
        rest_start,
        primary_start,
        binder,
        expression,
    } = parts;
    let binder_name = rest
        .get(binder.clone())
        .ok_or_else(|| vec![D_REL_007.to_owned()])?
        .to_owned();
    let binder_span = shift(&binder, rest_start);
    let expression_span = shift(&expression.relative, rest_start);

    Ok(PrimaryKey {
        binder: PrimaryKeyBinder {
            name: binder_name,
            span: binder_span,
        },
        span: primary_start..expression_span.end,
        expression: PrimaryKeyExpression {
            text: expression.text,
            span: expression_span,
        },
    })
}

/// A captured expression's text and relative span.
struct CapturedExpression {
    text: String,
    relative: Span,
}

/// Capture the non-trivia hull of the expression at `first`.
fn capture_expression(
    tokens: &[(SyntaxKind, Span)],
    rest: &str,
    first: usize,
) -> Result<CapturedExpression, RelationParseErrors> {
    let last = tokens
        .iter()
        .rposition(|(kind, _)| !is_trivia_kind(*kind))
        .ok_or_else(|| vec![D_REL_007.to_owned()])?;
    let start = token_start(tokens, first);
    let end = tokens
        .get(last)
        .map(|(_, span)| span.end)
        .ok_or_else(|| vec![D_REL_007.to_owned()])?;
    let text = rest
        .get(start..end)
        .ok_or_else(|| vec![D_REL_007.to_owned()])?
        .to_owned();
    Ok(CapturedExpression {
        text,
        relative: start..end,
    })
}

/// Require the next significant token to be the identifier `expected`.
fn expect_word(
    tokens: &[(SyntaxKind, Span)],
    rest: &str,
    after: usize,
    expected: &'static str,
) -> Result<usize, RelationParseErrors> {
    let Some(index) = next_significant(tokens, after) else {
        return Err(vec![D_REL_007.to_owned()]);
    };
    let (kind, span) = tokens
        .get(index)
        .ok_or_else(|| vec![D_REL_007.to_owned()])?;
    let found = rest.get(span.clone()).unwrap_or("<none>");
    if *kind == SyntaxKind::T_IDENT && found == expected {
        return Ok(index);
    }
    Err(vec![format!(
        "expected `{expected}`, but found `{found}` at span {span:?}"
    )])
}

/// Require the next significant token to be the binder group's `(`.
fn expect_open(
    tokens: &[(SyntaxKind, Span)],
    rest: &str,
    after: usize,
) -> Result<usize, RelationParseErrors> {
    let Some(index) = next_significant(tokens, after) else {
        return Err(vec![D_REL_007.to_owned()]);
    };
    let (kind, span) = tokens
        .get(index)
        .ok_or_else(|| vec![D_REL_007.to_owned()])?;
    if *kind == SyntaxKind::T_LPAREN {
        return Ok(index);
    }
    let found = rest.get(span.clone()).unwrap_or("<none>");
    Err(vec![format!(
        "expected `(`, but found `{found}` at span {span:?}"
    )])
}

/// Return the index of the next non-trivia token at or after `after`.
fn next_significant(tokens: &[(SyntaxKind, Span)], after: usize) -> Option<usize> {
    tokens
        .iter()
        .enumerate()
        .skip(after)
        .find(|(_, (kind, _))| !is_trivia_kind(*kind))
        .map(|(index, _)| index)
}

/// Return the source text for the token at `index`.
fn token_text<'a>(rest: &'a str, token: Option<&(SyntaxKind, Span)>) -> Option<&'a str> {
    token.and_then(|(_, span)| rest.get(span.clone()))
}

/// Return the start offset of the token at `index`.
fn token_start(tokens: &[(SyntaxKind, Span)], index: usize) -> usize {
    tokens.get(index).map_or(0, |(_, span)| span.start)
}

/// Return whether `kind` is trivia for clause interpretation.
const fn is_trivia_kind(kind: SyntaxKind) -> bool {
    matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT)
}

/// Shift a relative span into source-absolute coordinates.
const fn shift(span: &Span, offset: usize) -> Span { offset + span.start..offset + span.end }

/// Skip over the column declaration list and stop on the closing `)`.
///
/// Returns an error when the parenthesized column list is absent or unclosed,
/// so the primary-key suffix cannot be located.
fn skip_to_end_of_columns<I>(iter: &mut std::iter::Peekable<I>) -> Result<(), RelationParseErrors>
where
    I: Iterator<Item = SyntaxElement<DdlogLanguage>>,
{
    // Consume the first parenthesized list and discard content.
    skip_whitespace_and_comments(iter);
    extract_delimited(iter, SyntaxKind::T_LPAREN, SyntaxKind::T_RPAREN)
        .map(|_| ())
        .map_err(|err| vec![err.to_string()])
}

/// Concatenate the source text of `elements`.
fn concat_text(elements: &[SyntaxElement<DdlogLanguage>]) -> String {
    elements.iter().map(ToString::to_string).collect()
}

/// Return the source start offset for an element.
fn element_start(element: &SyntaxElement<DdlogLanguage>) -> usize {
    text_range_to_span(element.text_range()).start
}
