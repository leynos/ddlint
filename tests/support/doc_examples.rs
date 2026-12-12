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

/// One document line, trimmed once so the fence checks share the same view.
#[derive(Clone, Copy)]
struct Line<'a>(&'a str);

impl<'a> Line<'a> {
    /// Trim `text` for fence and marker checks.
    fn new(text: &'a str) -> Self { Self(text.trim()) }

    /// The trimmed line.
    const fn text(self) -> &'a str { self.0 }

    /// An opening fence's marker character, length, and info string.
    fn opening(self) -> Option<(char, usize, &'a str)> {
        let marker = self
            .0
            .chars()
            .next()
            .filter(|ch| *ch == '`' || *ch == '~')?;
        let length = self.0.chars().take_while(|ch| *ch == marker).count();
        (length >= 3).then(|| {
            let info = self.0.get(length..).unwrap_or("").trim();
            (marker, length, info)
        })
    }

    /// Whether this line closes a fence opened with `marker` `length` times.
    fn closes(self, marker: char, length: usize) -> bool {
        let count = self.0.chars().take_while(|ch| *ch == marker).count();
        count >= length
            && self
                .0
                .get(count..)
                .is_some_and(|rest| rest.trim().is_empty())
    }

    /// The identifier of a marker line, when the line is a marked example.
    fn identifier(self) -> Option<&'a str> {
        let rest = self.0.strip_prefix("<!-- tested-example:")?;
        rest.strip_suffix("-->")
            .map(str::trim)
            .filter(|identifier| !identifier.is_empty())
    }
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
    while let Some(raw) = lines.get(index) {
        let line = Line::new(raw);
        let Some((fence_marker, fence_length, language)) = line.opening() else {
            index += 1;
            continue;
        };
        let marker = index
            .checked_sub(1)
            .and_then(|previous| lines.get(previous).copied())
            .map_or_else(|| Line::new(""), Line::new);
        let Some(identifier) = marker.identifier() else {
            return Err(if marker.text().starts_with("<!-- tested-example:") {
                DocExampleError::MissingIdentifier { line: index }
            } else {
                DocExampleError::UnmarkedFence { line: index + 1 }
            });
        };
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
                    .is_some_and(|text| Line::new(text).closes(fence_marker, fence_length))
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

/// Check every `ddlog` fence line against its documented outcome.
///
/// A line marked `// error:` must be rejected; every other non-comment line
/// must be accepted, as a program or as an expression for the expression
/// fences.
///
/// # Errors
///
/// Returns the first line whose observed outcome differs from the document.
pub fn check_ddlog_examples(examples: &[DocExample]) -> Result<(), String> {
    examples
        .iter()
        .filter(|example| example.language.starts_with("ddlog"))
        .try_for_each(check_ddlog_fence)
}

/// Check every content line of one `ddlog` fence.
fn check_ddlog_fence(example: &DocExample) -> Result<(), String> {
    example
        .source
        .lines()
        .enumerate()
        .try_for_each(|(offset, text)| check_ddlog_line(example, offset, Line::new(text)))
}

/// Check one fence line, skipping blank and comment-only lines.
fn check_ddlog_line(example: &DocExample, offset: usize, line: Line<'_>) -> Result<(), String> {
    if line.text().is_empty() || line.text().starts_with("//") {
        return Ok(());
    }
    let text = line.text();
    let expects_error = text.contains("// error:");
    if accepts_ddlog(example, line) == expects_error {
        return Err(format!(
            "example {} line {} should {}: {text:?}",
            example.id,
            offset + 1,
            if expects_error {
                "be rejected"
            } else {
                "be accepted"
            }
        ));
    }
    Ok(())
}

/// Whether the example's line is accepted by its documented grammar.
fn accepts_ddlog(example: &DocExample, line: Line<'_>) -> bool {
    if example.id.contains("expression") || example.id.contains("control-flow") {
        return ddlint::parser::expression::parse_expression(line.text()).is_ok();
    }
    ddlint::parse(&format!("{}\n", line.text()))
        .errors()
        .is_empty()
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
