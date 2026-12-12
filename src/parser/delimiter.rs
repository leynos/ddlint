//! Shared helpers for delimiter depth tracking across parser utilities.
//!
//! These helpers centralise the logic for keeping delimiter depth in sync with
//! the token stream, for detecting top-level assignment operators, and for
//! classifying an access dot from its follower token. Keeping the behaviour
//! here avoids divergence between rule parsing, expression validation, and the
//! scanner grammar when the delimiter set or access rule changes.

use crate::{Span, SyntaxKind, tokenize_without_trivia};

/// Tracks nested delimiter depth while scanning tokens.
#[derive(Default, Debug, Clone, Copy)]
pub(crate) struct DelimiterDepths {
    paren: usize,
    brace: usize,
    bracket: usize,
    angle: usize,
}

impl DelimiterDepths {
    /// Update the tracked depths for `kind`, ignoring tokens that are not
    /// parentheses, braces, brackets, or angle brackets.
    pub(crate) const fn apply(&mut self, kind: SyntaxKind) {
        match kind {
            SyntaxKind::T_LPAREN => self.paren += 1,
            SyntaxKind::T_RPAREN => self.paren = self.paren.saturating_sub(1),
            SyntaxKind::T_LBRACE => self.brace += 1,
            SyntaxKind::T_RBRACE => self.brace = self.brace.saturating_sub(1),
            SyntaxKind::T_LBRACKET => self.bracket += 1,
            SyntaxKind::T_RBRACKET => self.bracket = self.bracket.saturating_sub(1),
            SyntaxKind::T_LT => self.angle += 1,
            SyntaxKind::T_GT => self.angle = self.angle.saturating_sub(1),
            _ => {}
        }
    }

    /// Return `true` when all tracked delimiter depths are zero.
    #[must_use]
    pub(crate) const fn is_top_level(&self) -> bool {
        self.paren == 0 && self.brace == 0 && self.bracket == 0 && self.angle == 0
    }
}

/// Return the span of a top-level `=` token if present.
#[must_use]
pub(crate) fn find_top_level_eq_span(raw: &str) -> Option<Span> {
    let mut depths = DelimiterDepths::default();
    for (kind, span) in tokenize_without_trivia(raw) {
        depths.apply(kind);
        if depths.is_top_level() && kind == SyntaxKind::T_EQ {
            return Some(span);
        }
    }
    None
}

/// Whether `kind` with source `text` can follow an access dot.
///
/// A number, or an identifier starting with a lower-case letter or `_`, is a
/// field or tuple index; every other token makes the dot a terminator. Shared
/// by the statement extent scanners, Pratt's postfix loop, and the rule-body
/// scanner's atom grammar.
pub(crate) fn is_access_follower(kind: SyntaxKind, text: &str) -> bool {
    match kind {
        SyntaxKind::T_NUMBER => true,
        SyntaxKind::T_IDENT => text
            .chars()
            .next()
            .is_some_and(|first| first.is_ascii_lowercase() || first == '_'),
        _ => false,
    }
}

/// Whether the `.` at `index` is a field or tuple-index access.
///
/// Access requires a following number or lower-case identifier; whitespace and
/// comments after the dot are allowed, as in upstream's lexer. A dotted
/// upper-case name is a module path, not an access, so its dot terminates the
/// rule or statement. The lookahead stops at the byte offset `end`, so a dot at
/// the end of one rule cannot borrow the next rule's first token.
pub(crate) fn is_access_dot(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    index: usize,
    end: usize,
) -> bool {
    let Some((SyntaxKind::T_DOT, _)) = tokens.get(index) else {
        return false;
    };
    let Some((next_kind, next_span)) = tokens
        .iter()
        .skip(index + 1)
        .take_while(|(_, span)| span.start < end)
        .find(|(kind, _)| !matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT))
    else {
        return false;
    };
    let text = src.get(next_span.clone()).unwrap_or("");
    is_access_follower(*next_kind, text)
}
