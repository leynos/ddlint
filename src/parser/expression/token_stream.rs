//! Minimal token stream with error tracking for the Pratt parser.
//!
//! Provides lookahead, expectation, and span slicing helpers over an iterator
//! of lexical tokens.

use std::iter::Peekable;

use chumsky::error::Simple;

use crate::{Span, SyntaxKind, parser::reserved_tokens::reserved_token_error};

// Token-stream accesses by the current test thread.
#[cfg(test)]
thread_local! {
    static TOKEN_VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Record one direct token-slice inspection by a scan.
#[cfg(test)]
pub(crate) fn record_scan_visit() { TOKEN_VISITS.with(|visits| visits.set(visits.get() + 1)); }

/// Return and reset the current test thread's token-stream visit count.
#[cfg(test)]
pub(crate) fn take_token_visits() -> usize { TOKEN_VISITS.with(std::cell::Cell::take) }

/// A point a speculative parse can return to.
///
/// Holds the remaining tokens, the diagnostics recorded so far, and the last
/// consumed token's end, so a rewound stream is indistinguishable from one
/// that never speculated.
pub(super) struct Checkpoint<I>
where
    I: Iterator<Item = (SyntaxKind, Span)>,
{
    iter: Peekable<I>,
    error_count: usize,
    last_end: usize,
}

pub(super) struct TokenStream<'a, I>
where
    I: Iterator<Item = (SyntaxKind, Span)>,
{
    iter: Peekable<I>,
    src: &'a str,
    errors: Vec<Simple<SyntaxKind>>,
    /// End offset of the last token `next_tok` returned.
    ///
    /// The statement parser reports an extent from this rather than from the
    /// next token's start, so trailing trivia cannot extend a statement.
    last_end: usize,
    /// End offset reported for an unfinished expression.
    eof_end: usize,
}

impl<'a, I> TokenStream<'a, I>
where
    I: Iterator<Item = (SyntaxKind, Span)>,
{
    pub(super) fn new(iter: I, src: &'a str) -> Self {
        Self {
            iter: iter.peekable(),
            src,
            errors: Vec::new(),
            last_end: 0,
            eof_end: src.len(),
        }
    }

    pub(super) fn next_tok(&mut self) -> Option<(SyntaxKind, Span)> {
        #[cfg(test)]
        Self::record_visit();
        let token = self.iter.next();
        if let Some((_, span)) = token.as_ref() {
            self.last_end = span.end;
        }
        token
    }

    /// End offset of the last consumed token, or 0 before any token.
    pub(super) const fn last_end(&self) -> usize { self.last_end }

    /// Capture the stream so a speculative term parse can be undone.
    pub(super) fn checkpoint(&self) -> Checkpoint<I>
    where
        I: Clone,
    {
        Checkpoint {
            iter: self.iter.clone(),
            error_count: self.errors.len(),
            last_end: self.last_end,
        }
    }

    /// Return to `checkpoint`, discarding tokens and diagnostics since it.
    pub(super) fn rewind(&mut self, checkpoint: Checkpoint<I>) {
        self.iter = checkpoint.iter;
        self.errors.truncate(checkpoint.error_count);
        self.last_end = checkpoint.last_end;
    }

    pub(super) fn peek_kind(&mut self) -> Option<SyntaxKind> { self.iter.peek().map(|(k, _)| *k) }

    pub(super) fn peek_span(&mut self) -> Option<Span> {
        self.iter.peek().map(|(_, sp)| sp.clone())
    }

    /// Performs an O(n) traversal by cloning the iterator and using `nth`.
    ///
    /// Avoid large lookaheads on hot paths; prefer caching or specialized
    /// peekers for repeated deep inspection.
    pub(super) fn peek_nth_kind(&mut self, n: usize) -> Option<SyntaxKind>
    where
        I: Clone,
    {
        self.peek_nth(n).map(|(kind, _)| kind)
    }

    /// Kind and span of the token `n` positions ahead.
    pub(super) fn peek_nth(&mut self, n: usize) -> Option<(SyntaxKind, Span)>
    where
        I: Clone,
    {
        #[cfg(test)]
        Self::record_visit();
        let mut iter = self.iter.clone();
        iter.nth(n)
    }

    pub(super) fn expect(&mut self, kind: SyntaxKind) -> bool {
        if self.peek_kind() == Some(kind) {
            self.next_tok();
            true
        } else {
            let span = self.peek_span().unwrap_or_else(|| self.eof_span());
            if self.peek_kind() == Some(SyntaxKind::K_ELSE) {
                self.push_error(span, crate::parser::error_messages::DANGLING_ELSE_ERROR);
            } else {
                self.push_error(span, format!("expected {kind:?}"));
            }
            false
        }
    }

    /// Drain and return any remaining tokens after a parsed expression.
    pub(super) fn drain_unexpected_tokens(&mut self) -> Vec<(SyntaxKind, Span)> {
        let mut rest = Vec::new();
        while let Some(tok) = self.next_tok() {
            rest.push(tok);
        }
        rest
    }

    pub(super) const fn error_count(&self) -> usize { self.errors.len() }

    pub(super) const fn has_errors(&self) -> bool { self.error_count() > 0 }

    pub(super) fn take_errors(&mut self) -> Vec<Simple<SyntaxKind>> {
        std::mem::take(&mut self.errors)
    }

    pub(super) fn extend_errors(&mut self, errors: Vec<Simple<SyntaxKind>>) {
        self.errors.extend(errors);
    }

    /// Keep only the diagnostics from the first `len` that satisfy `keep`.
    ///
    /// Speculative parses use this to discard follow-on errors from the text
    /// they recover over, while retaining diagnostics that describe an
    /// independent defect in that text.
    pub(super) fn retain_errors_from(
        &mut self,
        len: usize,
        keep: impl Fn(&Simple<SyntaxKind>) -> bool,
    ) {
        let mut index = 0usize;
        self.errors.retain(|error| {
            let position = index;
            index += 1;
            position < len || keep(error)
        });
    }

    pub(super) fn push_error(&mut self, span: Span, msg: impl Into<String>) {
        self.errors.push(Simple::custom(span, msg.into()));
    }

    /// Append a reserved-token diagnostic already classified by the parser.
    ///
    /// Classification stays in `reserved_tokens`; this method only records the
    /// supplied span and policy message in the expression parser's errors.
    pub(super) fn push_reserved_error(&mut self, span: Span, msg: &'static str) {
        self.errors.push(reserved_token_error(span, msg));
    }

    pub(super) fn slice(&self, span: &Span) -> String {
        debug_assert!(span.end <= self.src.len(), "lexer produced invalid span");
        self.src.get(span.clone()).unwrap_or("").to_owned()
    }

    /// Record one token-stream access for scaling tests.
    #[cfg(test)]
    fn record_visit() { TOKEN_VISITS.with(|visits| visits.set(visits.get() + 1)); }

    pub(super) const fn eof_span(&self) -> Span { self.eof_end..self.eof_end }

    /// Set the offset reported for an unfinished expression.
    pub(super) const fn set_eof_end(&mut self, end: usize) { self.eof_end = end; }

    pub(super) const fn src(&self) -> &'a str { self.src }
}
