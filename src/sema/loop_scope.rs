//! Lexical scope for a `for` expression.
//!
//! A rule-body `for` is an expression clause, so the loop's iterable and guard
//! are uses in the enclosing scope and only its pattern declares names, for
//! the body alone. One walk serves every `Expr::ForLoop`, wherever it appears,
//! so a loop nested in an `if` branch or a call argument scopes its binder the
//! same way as a top-level body clause.

use super::{
    builder::{ScopeSpec, SemanticModelBuilder, SymbolSpec},
    resolve::collect_pattern_binding_names,
    variables::{ForLoopExprs, VariableUseContext},
};
use crate::sema::model::{DeclarationKind, ScopeKind, ScopeOrigin, SymbolOrigin};

impl SemanticModelBuilder {
    /// Walk a `for` expression: enclosing uses first, then the body in a child
    /// scope that owns the pattern bindings.
    pub(crate) fn walk_for_loop_scope(
        &mut self,
        exprs: ForLoopExprs<'_>,
        context: VariableUseContext<'_>,
    ) {
        self.walk_variable_uses(exprs.iterable, context);
        if let Some(guard) = exprs.guard {
            self.walk_variable_uses(guard, context);
        }

        let child_scope = self.new_scope(ScopeSpec {
            kind: ScopeKind::ForLoop,
            parent: Some(context.current_scope()),
            origin: ScopeOrigin::ForLoop {
                literal_index: context.literal_index(),
            },
            span: context.span().clone(),
        });
        for binding_name in collect_pattern_binding_names(exprs.pattern) {
            self.declare_symbol(SymbolSpec {
                name: binding_name,
                kind: DeclarationKind::RuleBinding,
                origin: SymbolOrigin::ForPattern,
                scope: child_scope,
                span: context.span().clone(),
                name_span: None,
                source_order: self.symbols.len(),
                visible_from_rule_order: 0,
            });
        }

        self.walk_variable_uses(
            exprs.body,
            VariableUseContext::new(
                child_scope,
                context.literal_index(),
                context.span(),
                context.rule_order_limit(),
            ),
        );
    }
}
