//! Test-only instrumentation for expression parsing.
//!
//! The parser tests measure token-visit growth without exposing a counter in
//! production builds. The counter is thread-local so parallel tests do not
//! interfere with one another.

use std::cell::Cell;

thread_local! {
    static TOKEN_VISITS: Cell<usize> = const { Cell::new(0) };
}

/// Record one token access or direct token-slice inspection.
pub(crate) fn record_visit() { TOKEN_VISITS.with(|visits| visits.set(visits.get() + 1)); }

/// Return and reset the current test thread's visit count.
pub(crate) fn take_token_visits() -> usize { TOKEN_VISITS.with(Cell::take) }
