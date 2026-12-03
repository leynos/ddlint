//! Span storage and validation helpers used when building the CST.
//!
//! `ParsedSpans` groups the byte ranges for each statement category after
//! scanning the token stream. During [`build_green_tree`](super::tree::build_green_tree)
//! these spans determine where nodes start and end so the resulting tree
//! mirrors the source layout. The builder enforces that every span list is
//! sorted and free from overlaps, catching mistakes early.

use crate::Span;

/// A single span ordering issue within a named span list.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SpanListIssue {
    list: String,
    prev: Span,
    next: Span,
}

impl SpanListIssue {
    fn new(list: impl Into<String>, prev: Span, next: Span) -> Self {
        Self {
            list: list.into(),
            prev,
            next,
        }
    }

    /// The span list name that failed validation.
    #[must_use]
    pub fn list(&self) -> &str { &self.list }

    /// The earlier span in the invalid ordering.
    #[must_use]
    pub const fn prev(&self) -> &Span { &self.prev }

    /// The later span in the invalid ordering.
    #[must_use]
    pub const fn next(&self) -> &Span { &self.next }
}

impl std::fmt::Display for SpanListIssue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{} not sorted: spans overlap or are unsorted: {:?} then {:?}",
            self.list, self.prev, self.next
        )
    }
}

/// Errors returned when span list validation fails.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
#[error("{message}")]
pub struct SpanListValidationError {
    message: String,
    issues: Vec<SpanListIssue>,
}

impl SpanListValidationError {
    /// Create a validation error from the collected span list issues.
    #[must_use]
    pub fn new(issues: Vec<SpanListIssue>) -> Self {
        let message = issues
            .iter()
            .map(SpanListIssue::to_string)
            .collect::<Vec<_>>()
            .join("\n");
        Self { message, issues }
    }

    /// Access the underlying validation issues.
    #[must_use]
    pub fn issues(&self) -> &[SpanListIssue] { &self.issues }
}

// Keep the declarations, setters, getters and validation order in agreement.
macro_rules! define_parsed_spans {
    ($($field:ident => $description:literal),+ $(,)?) => {
        /// Spans for each parsed statement category.
        ///
        /// Instances are constructed via [`ParsedSpans::builder`] to ensure span
        /// lists are sorted and non-overlapping.
        #[non_exhaustive]
        #[derive(Debug, Default, Clone, PartialEq)]
        pub struct ParsedSpans {
            $(
                #[doc = concat!("Spans for ", $description, ".")]
                $field: Vec<Span>,
            )+
        }

        /// Builder for [`ParsedSpans`].
        #[derive(Default)]
        pub struct ParsedSpansBuilder {
            $($field: Vec<Span>,)+
        }

        impl ParsedSpansBuilder {
            $(
                #[doc = concat!("Set spans for ", $description, ".")]
                #[must_use]
                pub fn $field(mut self, spans: Vec<Span>) -> Self {
                    self.$field = spans;
                    self
                }
            )+

            /// Build the [`ParsedSpans`], returning an error for invalid span lists.
            pub fn build(self) -> Result<ParsedSpans, SpanListValidationError> {
                enforce_valid_span_lists(&[
                    $((stringify!($field), self.$field.as_slice()),)+
                ])?;
                Ok(ParsedSpans { $($field: self.$field,)+ })
            }
        }

        impl ParsedSpans {
            $(
                #[doc = concat!("Access spans for ", $description, ".")]
                #[must_use]
                pub fn $field(&self) -> &[Span] { &self.$field }
            )+
        }
    };
}

define_parsed_spans! {
    imports => "`import` statements",
    typedefs => "`typedef` statements",
    relations => "`relation` declarations",
    indexes => "`index` declarations",
    functions => "`function` definitions",
    transformers => "`transformer` declarations",
    applys => "`apply` statements",
    rules => "rules",
    expressions => "expressions",
    attributes => "attributes",
}

impl ParsedSpans {
    /// Start building a [`ParsedSpans`] instance.
    #[must_use]
    pub fn builder() -> ParsedSpansBuilder { ParsedSpansBuilder::default() }
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct SpanOrderError {
    prev: Span,
    next: Span,
}

impl std::fmt::Display for SpanOrderError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "spans overlap or are unsorted: {:?} then {:?}",
            self.prev, self.next
        )
    }
}

impl std::error::Error for SpanOrderError {}

fn validate_spans_sorted(spans: &[Span]) -> Result<(), SpanOrderError> {
    for pair in spans.windows(2) {
        let [first, second] = pair else { continue };
        if first.end > second.start {
            return Err(SpanOrderError {
                prev: first.clone(),
                next: second.clone(),
            });
        }
    }
    Ok(())
}

// Wrapper keeps the "enforce" intent explicit at call sites and leaves room for
// additional validation steps without duplicating checks.
fn enforce_valid_span_lists(lists: &[(&str, &[Span])]) -> Result<(), SpanListValidationError> {
    validate_span_lists_sorted(lists)
}

fn validate_span_lists_sorted(lists: &[(&str, &[Span])]) -> Result<(), SpanListValidationError> {
    let mut issues = Vec::new();
    for &(name, spans) in lists {
        if let Err(e) = validate_spans_sorted(spans) {
            let SpanOrderError { prev, next } = e;
            issues.push(SpanListIssue::new(name, prev, next));
        }
    }
    if issues.is_empty() {
        Ok(())
    } else {
        Err(SpanListValidationError::new(issues))
    }
}

#[cfg(test)]
mod tests;
