//! Statement blocks.
//!
//! Upstream's block statement is `braces (semiSep statement)`: items are
//! separated by `;`, the empty block is valid, and a trailing `;` is rejected
//! because `semiSep` has no trailing separator. This differs from an
//! expression block, which accepts a trailing `;` (`eseq`).

use super::{Statement, StatementParser, delimiter::matching_delimiter};
use crate::{SyntaxKind, parser::error_messages::STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR};

impl StatementParser<'_> {
    /// Parse `{ statement (';' statement)* }`.
    pub(super) fn parse_block_statement(&mut self, depth: usize) -> Option<Statement> {
        let start = self.peek_span()?.start;
        self.bump();
        let open = self.cursor - 1;
        let Some(close) = matching_delimiter(self.tokens, open, self.limit) else {
            self.report_at_cursor("expected `}` to close the statement block");
            return None;
        };
        let mut statements = Vec::new();
        loop {
            if self.cursor >= close {
                self.cursor = close;
                self.bump();
                return Some(Statement::Block {
                    statements,
                    span: start..self.last_end(),
                });
            }
            if self.peek_kind() == Some(SyntaxKind::T_SEMI) {
                self.report_at_cursor(STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR);
                return None;
            }
            statements.push(self.parse_statement_within(depth + 1, close)?);
            self.finish_block_item(close)?;
        }
    }

    /// Consume the separator after a block item, or close the item list.
    fn finish_block_item(&mut self, close: usize) -> Option<()> {
        if self.peek_kind() == Some(SyntaxKind::T_SEMI) {
            self.bump();
            if self.cursor >= close {
                self.report_at_cursor(STATEMENT_BLOCK_TRAILING_SEPARATOR_ERROR);
                return None;
            }
            return Some(());
        }
        if self.cursor < close {
            self.report_at_cursor("expected `;` or `}` after a statement");
            return None;
        }
        Some(())
    }
}
