//! Infix operator handling for the Pratt parser.

use super::pratt::Pratt;
use crate::{
    Span,
    SyntaxKind,
    parser::{
        ast::{BinaryOp, Expr, infix_binding_power},
        error_messages::SEMICOLON_OUTSIDE_BLOCK_ERROR,
        reserved_tokens::rejection_for,
    },
};

/// Whether `error` is this module's stray-separator diagnostic.
///
/// Recovery keeps these from the discarded item because each one describes a
/// different separator, and suppresses every other diagnostic it produced.
fn is_stray_separator(error: &chumsky::error::Simple<SyntaxKind>) -> bool {
    matches!(
        error.reason(),
        chumsky::error::SimpleReason::Custom(message)
            if message == SEMICOLON_OUTSIDE_BLOCK_ERROR
    )
}

/// One infix operator application.
#[derive(Clone, Copy)]
struct InfixOperator {
    /// Token that introduced the operator, which selects the type parse.
    kind: SyntaxKind,
    /// Operator variant folded into the tree.
    op: BinaryOp,
    /// Binding power for the right-hand operand.
    r_bp: u8,
}

impl<I> Pratt<'_, I>
where
    I: Iterator<Item = (SyntaxKind, Span)> + Clone,
{
    /// Fold infix operators into `lhs` until the next token binds no tighter
    /// than `min_bp`.
    ///
    /// A `;` inside a block item terminates the item, and the block parser
    /// consumes it as the separator. Anywhere else `;` is not an operator:
    /// one diagnostic is reported at its own span, and the item that follows
    /// is consumed and discarded so the enclosing delimiter still closes
    /// normally.
    pub(super) fn parse_infix(&mut self, mut lhs: Expr, min_bp: u8) -> Option<Expr> {
        while let Some(op_kind) = self.ts.peek_kind() {
            if op_kind == SyntaxKind::T_SEMI && self.in_block_item() {
                break;
            }
            if op_kind == SyntaxKind::T_SEMI {
                return self.recover_stray_separator(lhs, min_bp);
            }

            if let Some(message) = rejection_for(op_kind) {
                let (_, op_span) = self.ts.next_tok()?;
                self.ts.push_reserved_error(op_span, message);
                return None;
            }

            let Some((l_bp, r_bp, op)) = infix_binding_power(op_kind) else {
                break;
            };
            if l_bp < min_bp {
                break;
            }
            lhs = self.apply_infix_operator(
                lhs,
                InfixOperator {
                    kind: op_kind,
                    op,
                    r_bp,
                },
            )?;
        }
        Some(lhs)
    }

    /// Consume one infix operator and fold it into `lhs`.
    fn apply_infix_operator(&mut self, lhs: Expr, operator: InfixOperator) -> Option<Expr> {
        let (_, op_span) = self.ts.next_tok()?;
        let parsed = match operator.kind {
            SyntaxKind::T_COLON | SyntaxKind::K_AS => self.parse_type(),
            _ => self.parse_expr(operator.r_bp),
        };
        let Some(rhs) = parsed else {
            self.ts
                .push_error(op_span, "missing right-hand side for operator");
            return None;
        };
        Some(Expr::Binary {
            op: operator.op,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        })
    }

    /// Consume a `;` outside a block item and recover past the item it starts.
    ///
    /// The separator is reported once at its own span. Follow-on errors from
    /// the discarded item would double-report it, but a further stray
    /// separator inside that item is an independent defect and keeps its
    /// diagnostic.
    fn recover_stray_separator(&mut self, lhs: Expr, min_bp: u8) -> Option<Expr> {
        while self.ts.peek_kind() == Some(SyntaxKind::T_SEMI) {
            let (_, semi_span) = self.ts.next_tok()?;
            self.ts.push_error(semi_span, SEMICOLON_OUTSIDE_BLOCK_ERROR);
        }
        let reported = self.ts.error_count();
        self.parse_expr(min_bp);
        self.ts.retain_errors_from(reported, is_stray_separator);
        Some(lhs)
    }
}
