//! Shared loader for the marked examples in published documentation.
//!
//! The documentation style guide requires every user-facing fenced example to
//! carry a stable marker and to be exercised from the shipped text. This
//! loader is the single reader of those fences: it enforces a marker on every
//! fence, a non-empty unique identifier, and a terminated fence, then returns
//! the fence bodies for the calling test to execute.

use std::collections::HashSet;

/// One fenced example from a published document.
#[derive(Debug)]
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

/// An opening fence's marker character, length, and info string.
fn opening_fence(line: &str) -> Option<(char, usize, &str)> {
    let trimmed = line.trim();
    let marker = trimmed
        .chars()
        .next()
        .filter(|ch| *ch == '`' || *ch == '~')?;
    let length = trimmed.chars().take_while(|ch| *ch == marker).count();
    (length >= 3).then(|| {
        let info = trimmed.get(length..).unwrap_or("").trim();
        (marker, length, info)
    })
}

/// Whether `line` closes a fence opened with `marker` repeated `length` times.
fn closing_fence(line: &str, marker: char, length: usize) -> bool {
    let trimmed = line.trim();
    let count = trimmed.chars().take_while(|ch| *ch == marker).count();
    count >= length
        && trimmed
            .get(count..)
            .is_some_and(|rest| rest.trim().is_empty())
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
    while let Some(line) = lines.get(index) {
        let Some((fence_marker, fence_length, language)) = opening_fence(line) else {
            index += 1;
            continue;
        };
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
                lines.get(*candidate).is_some_and(|candidate_line| {
                    closing_fence(candidate_line, fence_marker, fence_length)
                })
            })
            .ok_or(DocExampleError::UnterminatedFence { line: index + 1 })?;
        examples.push(DocExample {
            id: identifier.to_owned(),
            language: language.to_owned(),
            source: lines
                .get(index + 1..close)
                .map_or_else(String::new, |body| body.join("\n")),
        });
        index = close + 1;
    }
    Ok(examples)
}

#[cfg(test)]
mod tests {
    //! Structural tests for the documentation loader.
    use super::{DocExampleError, load};

    /// A tilde fence and a longer backtick fence both load.
    #[test]
    fn tilde_and_longer_fences_load() {
        let document = "<!-- tested-example: tilde -->\n~~~ddlog\nA(x).\n~~~\n<!-- \
                        tested-example: long -->\n````toml\nkey = 1\n````\n";
        let examples = load(document).expect("both fences should load");
        assert_eq!(examples.len(), 2, "expected two examples");
        assert_eq!(
            examples.first().map(|example| example.id.as_str()),
            Some("tilde")
        );
        assert_eq!(
            examples.get(1).map(|example| example.id.as_str()),
            Some("long")
        );
    }

    /// A fence closed by the other marker character is unterminated.
    #[test]
    fn a_mismatched_closer_is_not_a_close() {
        let document = "<!-- tested-example: mixed -->\n~~~ddlog\nA(x).\n```\n";
        let error = load(document).expect_err("the tilde fence should stay open");
        assert_eq!(
            error,
            DocExampleError::UnterminatedFence { line: 2 },
            "the backtick line must not close a tilde fence"
        );
    }

    /// An unmarked fence is rejected.
    #[test]
    fn an_unmarked_fence_is_rejected() {
        let error = load("```ddlog\nA(x).\n```\n").expect_err("the fence is unmarked");
        assert_eq!(
            error,
            DocExampleError::UnmarkedFence { line: 1 },
            "the first line should be reported"
        );
    }

    /// A repeated identifier is rejected.
    #[test]
    fn a_duplicate_identifier_is_rejected() {
        let document = "<!-- tested-example: same -->\n```text\na\n```\n<!-- tested-example: same \
                        -->\n```text\nb\n```\n";
        let error = load(document).expect_err("the identifier repeats");
        assert_eq!(
            error,
            DocExampleError::DuplicateIdentifier {
                id: "same".to_owned(),
                line: 5,
            },
            "the second marker should be reported"
        );
    }
}
