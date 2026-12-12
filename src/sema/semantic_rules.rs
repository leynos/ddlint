//! Semantic collection for rules lowered from top-level `for` statements.
//!
//! One statement can lower into several rules, so the binders it declares
//! belong to a statement scope rather than to any one rule. Each rule's scope
//! is a child of that statement scope: a binder is declared once, every rule
//! sees it, and a rule that does not use it cannot produce a duplicate
//! `unused-variable` report.

use std::collections::HashMap;

use super::{
    builder::{ScopeSpec, SemanticModelBuilder, SymbolSpec},
    resolve::{collect_head_binding_names, collect_pattern_binding_names},
    traverse::RuleHeadContext,
    variables::VariableUseContext,
};
use crate::{
    Span,
    parser::ast::{SemanticBodyTerm, SemanticRule},
    sema::model::{DeclarationKind, ScopeId, ScopeKind, ScopeOrigin, SymbolOrigin, UseOrigin},
};

impl SemanticModelBuilder {
    /// Collect scopes, symbols, and uses for every lowered rule.
    pub(crate) fn collect_semantic_rules(&mut self, semantic_rules: &[SemanticRule]) {
        let statement_scopes = self.create_statement_scopes(semantic_rules);
        for (rule_index, rule) in semantic_rules.iter().enumerate() {
            let Some(statement) = statement_scopes.get(&rule.statement_index()) else {
                continue;
            };
            self.collect_semantic_rule(rule_index, rule, statement);
        }
    }

    /// Create one scope per statement and declare its binders once.
    fn create_statement_scopes(
        &mut self,
        semantic_rules: &[SemanticRule],
    ) -> HashMap<usize, StatementScope> {
        let mut scopes = HashMap::new();
        for (statement_index, binders) in statement_binders(semantic_rules) {
            let scope = self.new_scope(ScopeSpec {
                kind: ScopeKind::ForStatement,
                parent: Some(self.program_scope),
                origin: ScopeOrigin::TopLevelForStatement {
                    index: statement_index,
                },
                span: binders.span.clone(),
            });
            let mut names = Vec::with_capacity(binders.names.len());
            for (name, span) in binders.names {
                names.push(name.clone());
                self.declare_symbol(SymbolSpec {
                    name,
                    kind: DeclarationKind::RuleBinding,
                    origin: SymbolOrigin::ForStatementBinder,
                    scope,
                    span,
                    name_span: None,
                    source_order: self.symbols.len(),
                    visible_from_rule_order: 0,
                });
            }
            scopes.insert(statement_index, StatementScope { scope, names });
        }
        scopes
    }

    /// Collect one lowered rule in a child scope of its statement scope.
    fn collect_semantic_rule(
        &mut self,
        rule_index: usize,
        rule: &SemanticRule,
        statement: &StatementScope,
    ) {
        let rule_span = rule.source_span();
        let head_span = rule.head_span();
        let rule_scope = self.new_scope(ScopeSpec {
            kind: ScopeKind::Rule,
            parent: Some(statement.scope),
            origin: ScopeOrigin::SemanticRule {
                index: rule_index,
                origin: rule.origin(),
            },
            span: rule_span.clone(),
        });

        self.collect_head_expr(
            rule.head(),
            RuleHeadContext {
                scope: rule_scope,
                span: &head_span,
                origin: SymbolOrigin::SemanticRuleHead,
            },
        );
        self.collect_statement_bound_head(
            rule,
            HeadBindingContext {
                scope: rule_scope,
                span: &head_span,
                statement_names: &statement.names,
            },
        );
        if let Some(location) = rule.location() {
            self.walk_variable_uses(
                location,
                VariableUseContext::new(rule_scope, 0, &rule_span, 0),
            );
        }
        self.collect_rule_terms(rule, rule_scope);
    }

    /// Declare the head's own bindings and record statement binders as uses.
    ///
    /// A head occurrence of a statement binder is a use, not a fresh
    /// declaration: the loop pattern already declared the name. Parse-time
    /// lowering keeps no CST handle for the head, so the remaining head
    /// bindings carry no precise identifier span.
    fn collect_statement_bound_head(&mut self, rule: &SemanticRule, head: HeadBindingContext<'_>) {
        let context = VariableUseContext::new(head.scope, 0, head.span, 0);
        for binding_name in collect_head_binding_names(rule.head()) {
            if head
                .statement_names
                .iter()
                .any(|name| name == &binding_name)
            {
                self.record_variable_use(&binding_name, context);
                continue;
            }
            self.declare_symbol(SymbolSpec {
                name: binding_name,
                kind: DeclarationKind::RuleBinding,
                origin: SymbolOrigin::SemanticRuleHead,
                scope: head.scope,
                span: head.span.clone(),
                name_span: None,
                source_order: self.symbols.len(),
                visible_from_rule_order: 0,
            });
        }
    }

    /// Collect every body term of one lowered rule.
    fn collect_rule_terms(&mut self, rule: &SemanticRule, rule_scope: ScopeId) {
        for (term_index, term) in rule.body().iter().enumerate() {
            let span = term.span();
            let context = VariableUseContext::new(rule_scope, term_index, &span, term_index);
            match term {
                SemanticBodyTerm::Literal(literal) => {
                    self.record_top_level_relation_use(
                        context,
                        UseOrigin::RelationBody,
                        literal.atom(),
                    );
                    self.walk_variable_uses(literal.atom(), context);
                }
                SemanticBodyTerm::Condition { expr, .. } => {
                    self.walk_variable_uses(expr, context);
                }
                SemanticBodyTerm::Assignment { assignment, .. } => {
                    self.collect_assignment(context, assignment);
                }
            }
        }
    }

    /// Walk an assignment's value and declare its pattern for later terms.
    fn collect_assignment(
        &mut self,
        context: VariableUseContext<'_>,
        assignment: &crate::parser::ast::RuleAssignment,
    ) {
        self.walk_variable_uses(&assignment.value, context);
        for binding_name in collect_pattern_binding_names(&assignment.pattern) {
            self.declare_symbol(SymbolSpec {
                name: binding_name,
                kind: DeclarationKind::RuleBinding,
                origin: SymbolOrigin::AssignmentPattern,
                scope: context.current_scope(),
                span: context.span().clone(),
                name_span: None,
                source_order: self.symbols.len(),
                visible_from_rule_order: context.literal_index() + 1,
            });
        }
    }
}

/// Inputs for declaring one rule head's bindings.
#[derive(Clone, Copy)]
struct HeadBindingContext<'a> {
    /// Scope owning the rule's bindings.
    scope: ScopeId,
    /// Span covering the head atom.
    span: &'a Span,
    /// Names already declared by the statement.
    statement_names: &'a [String],
}

/// A statement's scope and the binder names it declares.
struct StatementScope {
    /// Scope owning the statement's binders.
    scope: ScopeId,
    /// Names declared in that scope.
    names: Vec<String>,
}

/// The binders one statement declares, with the statement's span.
struct StatementBinders {
    /// Statement span, used for the scope and for symbol spans.
    span: Span,
    /// Binder names, each declared once even when several rules carry it.
    names: Vec<(String, Span)>,
}

/// Collect each statement's binders in first-rule order.
fn statement_binders(semantic_rules: &[SemanticRule]) -> Vec<(usize, StatementBinders)> {
    let mut statements: Vec<(usize, StatementBinders)> = Vec::new();
    let mut positions: HashMap<usize, usize> = HashMap::new();
    for rule in semantic_rules {
        let index = rule.statement_index();
        let position = positions.get(&index).copied().unwrap_or_else(|| {
            statements.push((
                index,
                StatementBinders {
                    span: rule.source_span(),
                    names: Vec::new(),
                },
            ));
            let position = statements.len() - 1;
            positions.insert(index, position);
            position
        });
        if let Some((_, binders)) = statements.get_mut(position) {
            collect_binders(rule, &mut binders.names);
        }
    }
    statements
}

/// Append the rule's literal binders that are not already recorded.
fn collect_binders(rule: &SemanticRule, names: &mut Vec<(String, Span)>) {
    for term in rule.body() {
        let SemanticBodyTerm::Literal(literal) = term else {
            continue;
        };
        let Some(binder) = literal.binder() else {
            continue;
        };
        if names.iter().any(|(seen, _)| seen == binder) {
            continue;
        }
        names.push((binder.to_owned(), literal.span()));
    }
}
