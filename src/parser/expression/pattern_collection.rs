//! Shared pattern-collection utilities for control-flow parsing.
//!
//! Provides delimiter depth tracking and typed collection decisions used
//! by `match` arm and `for` header parsing. The routines here coordinate with
//! the delimiter-handling helpers to keep module responsibilities focused.

use super::pratt::Pratt;
use crate::{Span, SyntaxKind, parser::ast::Pattern};

/// Tracks delimiter depth and pattern span during pattern collection.
pub(super) struct DelimiterState {
    pub(super) paren_depth: usize,
    pub(super) brace_depth: usize,
    pub(super) bracket_depth: usize,
    pub(super) start: Option<usize>,
    pub(super) end: Option<usize>,
}

impl DelimiterState {
    pub(super) const fn new() -> Self {
        Self {
            paren_depth: 0,
            brace_depth: 0,
            bracket_depth: 0,
            start: None,
            end: None,
        }
    }

    pub(super) const fn is_at_top_level(&self) -> bool {
        type EmptyIter = std::iter::Empty<(SyntaxKind, Span)>;
        Pratt::<EmptyIter>::is_at_top_level(self.paren_depth, self.brace_depth, self.bracket_depth)
    }
}

/// The construct whose pattern is being collected.
#[derive(Clone, Copy)]
enum PatternSite {
    MatchArm,
    ForLoop,
}

impl PatternSite {
    /// Returns the diagnostic for a pattern that ends without the terminator
    /// that closes it (`->` for a match arm, `in` for a for-loop header).
    const fn missing_terminator_msg(self) -> &'static str {
        match self {
            Self::MatchArm => "expected '->' in match arm",
            Self::ForLoop => "expected 'in' in for-loop header",
        }
    }

    /// Returns the diagnostic for a closing delimiter that has no matching
    /// opener in this site's pattern.
    const fn unmatched_delimiter_msg(self, delimiter: DelimiterKind) -> &'static str {
        match (self, delimiter) {
            (Self::MatchArm, DelimiterKind::Paren) => {
                "unmatched closing parenthesis in match pattern"
            }
            (Self::MatchArm, DelimiterKind::Brace) => "unmatched closing brace in match pattern",
            (Self::MatchArm, DelimiterKind::Bracket) => {
                "unmatched closing bracket in match pattern"
            }
            (Self::ForLoop, DelimiterKind::Paren) => {
                "unmatched closing parenthesis in for-loop pattern"
            }
            (Self::ForLoop, DelimiterKind::Brace) => "unmatched closing brace in for-loop pattern",
            (Self::ForLoop, DelimiterKind::Bracket) => {
                "unmatched closing bracket in for-loop pattern"
            }
        }
    }

    /// Returns the diagnostic for input that ends while the pattern is still
    /// incomplete.
    const fn unexpected_end_msg(self) -> &'static str {
        match self {
            Self::MatchArm => "unexpected end of input in match pattern",
            Self::ForLoop => "unexpected end of input in for-loop pattern",
        }
    }
}

/// A closing delimiter that may appear inside a pattern.
#[derive(Clone, Copy)]
pub(super) enum DelimiterKind {
    Paren,
    Brace,
    Bracket,
}

/// Describes context-specific diagnostics and behaviour for pattern collection.
pub(super) struct PatternContext {
    site: PatternSite,
}

impl PatternContext {
    /// Creates the context for a `match` arm pattern, which ends at `->`.
    pub(super) const fn for_match_pattern() -> Self {
        Self {
            site: PatternSite::MatchArm,
        }
    }

    /// Creates the context for a `for` header pattern, which ends at `in`.
    pub(super) const fn for_for_loop_pattern() -> Self {
        Self {
            site: PatternSite::ForLoop,
        }
    }

    /// Returns whether delimiter balance must be checked when input ends
    /// before the terminator.
    ///
    /// A for-loop header must have balanced delimiters, so an unbalanced
    /// header is diagnosed before the missing `in`; a match arm only needs the
    /// missing `->` diagnostic.
    pub(super) const fn validate_on_eof(&self) -> bool { matches!(self.site, PatternSite::ForLoop) }

    /// Returns whether a closing parenthesis may close the for-loop header's
    /// wrapping delimiter instead of counting as unmatched.
    ///
    /// Only for-loop headers accept the `for (x) in xs` form.
    pub(super) const fn use_for_paren(&self) -> bool { matches!(self.site, PatternSite::ForLoop) }

    /// Returns the site-specific diagnostic for a missing terminator.
    pub(super) const fn missing_terminator_msg(&self) -> &'static str {
        self.site.missing_terminator_msg()
    }

    /// Returns the site-specific diagnostic for an unmatched closing
    /// delimiter.
    pub(super) const fn unmatched_delimiter_msg(&self, delimiter: DelimiterKind) -> &'static str {
        self.site.unmatched_delimiter_msg(delimiter)
    }

    /// Returns the site-specific diagnostic for input ending mid-pattern.
    pub(super) const fn unexpected_end_msg(&self) -> &'static str { self.site.unexpected_end_msg() }
}

/// Which action to take at the pattern cursor.
enum CollectionStep {
    CollectToken,
    Finish,
    MissingTerminator,
    EndOfInput,
}

impl PatternContext {
    const fn next_step(&self, next: Option<SyntaxKind>, state: &DelimiterState) -> CollectionStep {
        let Some(kind) = next else {
            return CollectionStep::EndOfInput;
        };
        if !state.is_at_top_level() {
            return CollectionStep::CollectToken;
        }
        match (self.site, kind) {
            (PatternSite::MatchArm, SyntaxKind::T_ARROW)
            | (PatternSite::ForLoop, SyntaxKind::K_IN) => CollectionStep::Finish,
            (PatternSite::MatchArm, SyntaxKind::T_RBRACE | SyntaxKind::T_COMMA) => {
                CollectionStep::MissingTerminator
            }
            _ => CollectionStep::CollectToken,
        }
    }

    const fn missing_pattern_msg(&self) -> &'static str {
        match self.site {
            PatternSite::MatchArm => "expected pattern before '->' in match arm",
            PatternSite::ForLoop => "expected binding before 'in' in for-loop header",
        }
    }
}

/// A token being processed during delimiter tracking.
pub(super) struct DelimiterToken {
    pub(super) kind: SyntaxKind,
    pub(super) span: Span,
}

impl DelimiterToken {
    pub(super) const fn new(kind: SyntaxKind, span: Span) -> Self { Self { kind, span } }
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    pub(super) fn collect_match_pattern(&mut self) -> Option<(Pattern, Span)> {
        self.collect_pattern(&PatternContext::for_match_pattern())
    }

    pub(super) fn collect_for_pattern(&mut self) -> Option<(Pattern, Span)> {
        self.collect_pattern(&PatternContext::for_for_loop_pattern())
    }

    fn parse_collected_pattern_tokens(
        &mut self,
        tokens: Vec<(SyntaxKind, Span)>,
        span: Span,
    ) -> Option<(Pattern, Span)> {
        let parsed = crate::parser::pattern::parse_pattern_tokens(&tokens, self.ts.src());
        drop(tokens);

        match parsed {
            Ok(pattern) => Some((pattern, span)),
            Err(errs) => {
                self.ts.extend_errors(errs);
                None
            }
        }
    }

    fn collect_pattern(&mut self, context: &PatternContext) -> Option<(Pattern, Span)> {
        let mut state = DelimiterState::new();
        let mut collected: Vec<(SyntaxKind, Span)> = Vec::new();
        loop {
            let last_span = collected.last().map(|(_, span)| span);
            match context.next_step(self.ts.peek_kind(), &state) {
                CollectionStep::CollectToken => {
                    collected.push(self.collect_pattern_token(&mut state, context)?);
                }
                CollectionStep::Finish => {
                    let span = self.finish_pattern(context, &state, last_span)?;
                    return self.parse_collected_pattern_tokens(collected, span);
                }
                CollectionStep::MissingTerminator => {
                    let span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
                    self.ts.push_error(span, context.missing_terminator_msg());
                    return None;
                }
                CollectionStep::EndOfInput => {
                    self.report_pattern_eof(context, &state, last_span);
                    return None;
                }
            }
        }
    }

    fn collect_pattern_token(
        &mut self,
        state: &mut DelimiterState,
        context: &PatternContext,
    ) -> Option<(SyntaxKind, Span)> {
        let Some((kind, span)) = self.ts.next_tok() else {
            self.ts
                .push_error(self.ts.eof_span(), context.unexpected_end_msg());
            return None;
        };
        let token = DelimiterToken::new(kind, span);
        self.process_delimiter_token(&token, state, context)?;
        Some((token.kind, token.span))
    }

    fn finish_pattern(
        &mut self,
        context: &PatternContext,
        state: &DelimiterState,
        last_span: Option<&Span>,
    ) -> Option<Span> {
        if !self.validate_delimiter_balance(
            (state.paren_depth, state.brace_depth, state.bracket_depth),
            last_span,
        ) {
            return None;
        }

        let terminator_span = self.ts.peek_span().unwrap_or_else(|| self.ts.eof_span());
        // The for header continues with its iterable. The match-arm parser
        // still owns consumption of its arrow.
        if matches!(context.site, PatternSite::ForLoop) {
            self.ts.next_tok();
        }
        let Some((start, end)) = state.start.zip(state.end) else {
            self.ts
                .push_error(terminator_span, context.missing_pattern_msg());
            return None;
        };
        Some(start..end)
    }

    fn report_pattern_eof(
        &mut self,
        context: &PatternContext,
        state: &DelimiterState,
        last_span: Option<&Span>,
    ) {
        if context.validate_on_eof()
            && !self.validate_delimiter_balance(
                (state.paren_depth, state.brace_depth, state.bracket_depth),
                last_span,
            )
        {
            return;
        }
        self.ts
            .push_error(self.ts.eof_span(), context.missing_terminator_msg());
    }
}
