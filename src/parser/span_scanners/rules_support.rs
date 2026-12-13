//! Line-boundary helpers for the rule declaration scanner.
//!
//! Determines whether a token begins a new logical line so the `rules`
//! scanner only treats line-initial tokens as rule or `for` statement starts.

use super::super::utils::State;
use crate::{Span, parser::scanner_tokens};

/// Return `true` if `span` begins a new logical line in the source.
///
/// Multiple rules on one physical line are recognised by treating a preceding
/// `.` as a line start boundary. Otherwise, only trivia containing a newline
/// counts; inline whitespace or comments keep the current line “open” so
/// continuations are not misclassified.
pub(super) fn is_at_line_start(st: &State<'_>, span: &Span) -> bool {
    scanner_tokens::is_at_line_start(
        st.stream.tokens(),
        st.stream.src(),
        st.stream.cursor(),
        span.start,
    )
}
