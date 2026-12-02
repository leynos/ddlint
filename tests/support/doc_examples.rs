//! Shared loader for the marked examples in published documentation.
//!
//! The documentation style guide requires every user-facing fenced example to
//! carry a stable marker and to be exercised from the shipped text. This
//! loader is the single reader of those fences: it enforces a marker on every
//! fence, a non-empty unique identifier, and a terminated fence, then returns
//! the fence bodies for the calling test to execute.

use std::collections::HashSet;

/// One fenced example from a published document.
pub struct DocExample {
    /// Stable identifier from the immediately preceding marker comment.
    pub id: String,
    /// Fence info string, such as `ddlog`, `rust`, or `rust,no_run`.
    pub language: String,
    /// Fence body, without the marker or fence lines.
    pub source: String,
}

/// Why a document's fenced examples could not be loaded.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DocExampleError {
    /// A fence has no marker immediately before it.
    UnmarkedFence {
        /// One-based line number of the fence.
        line: usize,
    },
    /// A marker has no identifier.
    MissingIdentifier {
        /// One-based line number of the marker.
        line: usize,
    },
    /// A fence is not closed.
    UnterminatedFence {
        /// One-based line number of the opening fence.
        line: usize,
    },
    /// Two fences share an identifier.
    DuplicateIdentifier {
        /// The repeated identifier.
        id: String,
        /// One-based line number of the repeated marker.
        line: usize,
    },
}

impl std::fmt::Display for DocExampleError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::UnmarkedFence { line } => {
                write!(
                    formatter,
                    "fence at line {line} has no tested-example marker"
                )
            }
            Self::MissingIdentifier { line } => {
                write!(formatter, "marker at line {line} has no identifier")
            }
            Self::UnterminatedFence { line } => {
                write!(formatter, "fence at line {line} is not terminated")
            }
            Self::DuplicateIdentifier { id, line } => {
                write!(formatter, "identifier {id:?} is repeated at line {line}")
            }
        }
    }
}

impl std::error::Error for DocExampleError {}

/// Identifier of one marker line, if the line is a marker with an identifier.
fn marker_identifier(line: &str) -> Result<Option<&str>, DocExampleError> {
    let Some(rest) = line.trim().strip_prefix("<!-- tested-example:") else {
        return Ok(None);
    };
    let Some(identifier) = rest.strip_suffix("-->").map(str::trim) else {
        return Ok(None);
    };
    if identifier.is_empty() {
        return Err(DocExampleError::MissingIdentifier { line: 0 });
    }
    Ok(Some(identifier))
}

/// Load every marked fenced example from `document`.
///
/// # Errors
///
/// Returns the first structural problem: an unmarked fence, a marker without
/// an identifier, an unterminated fence, or a repeated identifier.
pub fn load(document: &str) -> Result<Vec<DocExample>, DocExampleError> {
    let lines: Vec<&str> = document.lines().collect();
    let mut examples = Vec::new();
    let mut seen = HashSet::new();
    let mut index = 0usize;
    while let Some(line) = lines.get(index).map(|line| line.trim()) {
        if !line.starts_with("```") {
            index += 1;
            continue;
        }
        let marker = index
            .checked_sub(1)
            .and_then(|previous| lines.get(previous))
            .map_or("", |previous_line| previous_line.trim());
        let identifier =
            marker_identifier(marker)?.ok_or(DocExampleError::UnmarkedFence { line: index + 1 })?;
        if !seen.insert(identifier.to_owned()) {
            return Err(DocExampleError::DuplicateIdentifier {
                id: identifier.to_owned(),
                line: index,
            });
        }
        let close = (index + 1..lines.len())
            .find(|candidate| {
                lines
                    .get(*candidate)
                    .is_some_and(|candidate_line| candidate_line.trim().starts_with("```"))
            })
            .ok_or(DocExampleError::UnterminatedFence { line: index + 1 })?;
        examples.push(DocExample {
            id: identifier.to_owned(),
            language: line.trim_start_matches("```").trim().to_owned(),
            source: lines
                .get(index + 1..close)
                .map_or_else(String::new, |body| body.join("\n")),
        });
        index = close + 1;
    }
    Ok(examples)
}
