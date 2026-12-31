//! Explicit statement boundaries for the rules scanner.
//!
//! A recorded top-level statement contributes one boundary. The rules scanner
//! skips the statement's extent and treats a successfully parsed statement as
//! a same-line boundary, without mixing that logic into rule or expression
//! span collection.

use crate::parser::expression::TopLevelStatement;

/// An explicit boundary of a recorded statement.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct StatementBoundary {
    /// End offset of the statement's extent.
    pub(super) end: usize,
    /// Whether the statement parsed a tree and so starts a same-line boundary.
    pub(super) has_tree: bool,
}

/// The recorded statement boundary that starts at `start`, if any.
///
/// Statements are recorded in source order, so the lookup is a binary search.
pub(super) fn statement_boundary(
    statements: &[TopLevelStatement],
    start: usize,
) -> Option<StatementBoundary> {
    debug_assert!(
        statements.windows(2).all(|window| match window {
            [first, second] => first.span.start <= second.span.start,
            _ => true,
        }),
        "statements must be sorted by start offset"
    );
    statements
        .binary_search_by_key(&start, |statement| statement.span.start)
        .ok()
        .and_then(|position| statements.get(position))
        .map(|statement| StatementBoundary {
            end: statement.span.end,
            has_tree: statement.tree.is_some(),
        })
}

#[cfg(test)]
mod tests {
    //! Unit tests for the statement-boundary lookup.
    use super::{StatementBoundary, statement_boundary};
    use crate::parser::expression::{Statement, TopLevelStatement};

    /// A recorded statement with the given extent and tree status.
    fn statement(start: usize, end: usize, tree: Option<Statement>) -> TopLevelStatement {
        TopLevelStatement {
            span: start..end,
            tree,
            diagnostics: Vec::new(),
        }
    }

    /// A boundary is returned with the statement's end and tree status.
    #[test]
    fn a_matching_start_returns_its_boundary() {
        let statements = [
            statement(0, 5, Some(Statement::Skip { span: 0..0 })),
            statement(10, 18, None),
        ];
        assert_eq!(
            statement_boundary(&statements, 10),
            Some(StatementBoundary {
                end: 18,
                has_tree: false
            }),
            "the second statement should define the boundary"
        );
        assert_eq!(
            statement_boundary(&statements, 0),
            Some(StatementBoundary {
                end: 5,
                has_tree: true
            }),
            "the first statement should define the boundary"
        );
    }

    /// A start that is not a recorded statement has no boundary.
    #[test]
    fn an_unknown_start_has_no_boundary() {
        let statements = [statement(0, 5, None)];
        assert_eq!(
            statement_boundary(&statements, 3),
            None,
            "only a statement's start offset matches"
        );
    }
}
