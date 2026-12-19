//! Visitor-based parallel rule runner.
//!
//! The [`Runner`] walks a concrete syntax tree (CST) and invokes applicable
//! lint rules from a [`CstRuleStore`], dispatching rule evaluations across a
//! `rayon` thread pool for concurrent execution.
//!
//! Small rule sets share one tree walk. Larger runs index candidate locations
//! and resolve them against thread-local red trees, keeping `rowan`
//! nodes on the thread that owns them.

use std::sync::Arc;

use rayon::prelude::*;
use rowan::{GreenNode, NodeOrToken};

use crate::{
    DdlogLanguage,
    Parsed,
    SyntaxKind,
    linter::{
        rule::{CstRule, LintDiagnostic, RuleConfig, RuleCtx},
        store::CstRuleStore,
    },
    parser::ast::Root,
    sema::SemanticModel,
};

mod candidates;

use candidates::Candidates;

/// Visitor-based parallel rule runner.
///
/// Walks the concrete syntax tree (CST) and invokes applicable lint rules
/// from a [`CstRuleStore`], dispatching rule evaluations across a `rayon`
/// thread pool for concurrent execution.
///
/// # Thread safety
///
/// `Runner` is `Send + Sync`. Rule evaluations resolve candidate locations
/// in thread-local red trees built from the shared [`GreenNode`].
///
/// # Deterministic output
///
/// Diagnostics are sorted by `(span.start, span.end, rule_name)` before
/// being returned, ensuring deterministic output regardless of thread
/// scheduling.
///
/// # Examples
///
/// ```rust,no_run
/// use ddlint::{
///     linter::{CstRuleStore, RuleConfig, Runner},
///     parse,
/// };
///
/// let source = "input relation R(x: u32);";
/// let parsed = parse(source);
/// let store = CstRuleStore::new();
/// let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
/// let diagnostics = runner.run();
/// assert!(diagnostics.is_empty()); // No rules registered.
/// ```
pub struct Runner<'a> {
    store: &'a CstRuleStore,
    green: GreenNode,
    has_parse_errors: bool,
    source_text: Arc<str>,
    semantic_model: Arc<SemanticModel>,
    config: RuleConfig,
}

impl<'a> Runner<'a> {
    /// Create a runner from a rule store, source text, parsed result, and
    /// per-rule configuration.
    ///
    /// The runner clones the [`GreenNode`] from `parsed` internally, so the
    /// caller may continue to use the parse result after construction.
    #[must_use]
    pub fn new(
        store: &'a CstRuleStore,
        source_text: impl Into<Arc<str>>,
        parsed: &Parsed,
        config: RuleConfig,
    ) -> Self {
        Self {
            store,
            green: parsed.green().clone(),
            has_parse_errors: !parsed.errors().is_empty(),
            source_text: source_text.into(),
            semantic_model: Arc::new(crate::sema::build(parsed)),
            config,
        }
    }

    /// Execute all registered rules against the CST. Larger rule sets use Rayon.
    ///
    /// Returns no diagnostics when parsing failed, because recovery CST nodes
    /// must not trigger lint rules.
    ///
    /// Returns diagnostics sorted by span start, then span end, then rule
    /// name, ensuring deterministic output regardless of thread scheduling.
    #[must_use]
    pub fn run(&self) -> Vec<LintDiagnostic> {
        if self.has_parse_errors || self.store.is_empty() {
            return Vec::new();
        }

        let rules: Vec<_> = self
            .store
            .all_rules()
            .iter()
            .map(|rule| (rule.as_ref(), rule.target_kinds()))
            .filter(|(_, kinds)| !kinds.is_empty())
            .collect();
        let mut diagnostics = match rules.as_slice() {
            [] => Vec::new(),
            [_, _, _, _, ..] => self.run_indexed(&rules),
            _ => self.run_direct(&rules),
        };
        sort_diagnostics(&mut diagnostics);
        diagnostics
    }

    fn run_direct(&self, rules: &[(&dyn CstRule, &[SyntaxKind])]) -> Vec<LintDiagnostic> {
        let context = self.rule_context();
        let mut diagnostics = vec![Vec::new(); rules.len()];
        for element in context.cst_root().descendants_with_tokens() {
            let kind = element.kind();
            let matching = rules
                .iter()
                .zip(&mut diagnostics)
                .filter(|((_, kinds), _)| kinds.contains(&kind));
            for ((rule, _), output) in matching {
                Self::check_element(*rule, &context, &element, output);
            }
        }
        diagnostics.into_iter().flatten().collect()
    }

    fn run_indexed(&self, rules: &[(&dyn CstRule, &[SyntaxKind])]) -> Vec<LintDiagnostic> {
        let root = Root::from_green(self.green.clone());
        let index = Candidates::build(
            root.syntax(),
            rules.iter().flat_map(|(_, kinds)| kinds.iter().copied()),
        );
        rules
            .par_iter()
            .map_init(
                || self.rule_context(),
                |context, (rule, kinds)| {
                    // Resolve the whole selection before callbacks so an
                    // ambiguous location cannot trigger a second invocation.
                    index.resolve(context.cst_root(), kinds).map_or_else(
                        || Self::run_rule(*rule, context, matching_elements(context, kinds)),
                        |elements| Self::run_rule(*rule, context, elements),
                    )
                },
            )
            .flatten_iter()
            .collect()
    }

    fn rule_context(&self) -> RuleCtx {
        RuleCtx::with_semantic_model(
            Arc::clone(&self.source_text),
            Root::from_green(self.green.clone()),
            Arc::clone(&self.semantic_model),
            self.config.clone(),
        )
    }

    fn run_rule(
        rule: &dyn CstRule,
        context: &RuleCtx,
        elements: impl IntoIterator<Item = rowan::SyntaxElement<DdlogLanguage>>,
    ) -> Vec<LintDiagnostic> {
        let mut diagnostics = Vec::new();
        for element in elements {
            Self::check_element(rule, context, &element, &mut diagnostics);
        }
        diagnostics
    }

    fn check_element(
        rule: &dyn CstRule,
        context: &RuleCtx,
        element: &rowan::SyntaxElement<DdlogLanguage>,
        diagnostics: &mut Vec<LintDiagnostic>,
    ) {
        match element {
            NodeOrToken::Node(node) => rule.check_node(node, context, diagnostics),
            NodeOrToken::Token(token) => rule.check_token(token, context, diagnostics),
        }
    }
}

fn matching_elements<'a>(
    context: &'a RuleCtx,
    kinds: &'a [SyntaxKind],
) -> impl Iterator<Item = rowan::SyntaxElement<DdlogLanguage>> + 'a {
    context
        .cst_root()
        .descendants_with_tokens()
        .filter(|element| kinds.contains(&element.kind()))
}

/// Sort diagnostics deterministically by span position then rule name.
fn sort_diagnostics(diagnostics: &mut [LintDiagnostic]) {
    diagnostics.sort_by(|a, b| {
        a.span()
            .start()
            .cmp(&b.span().start())
            .then_with(|| a.span().end().cmp(&b.span().end()))
            .then_with(|| a.rule_name().cmp(b.rule_name()))
    });
}

#[cfg(test)]
mod tests {
    //! Tests for the lint runner.
    use fixture_lints::allow_fixture_expansion_lints;
    use rowan::TextRange;
    use rstest::{fixture, rstest};

    use super::*;
    use crate::{SyntaxKind, linter::Rule, parse};

    // -- stub rules -----------------------------------------------------------

    struct StubRule {
        name: &'static str,
        kinds: &'static [SyntaxKind],
    }

    impl Rule for StubRule {
        fn name(&self) -> &'static str { self.name }
        fn group(&self) -> &'static str { "test" }
        fn docs(&self) -> &'static str { "Stub rule for testing." }
    }

    impl StubRule {
        fn push_diagnostic(
            &self,
            message: &str,
            range: rowan::TextRange,
            diagnostics: &mut Vec<LintDiagnostic>,
        ) {
            diagnostics.push(LintDiagnostic::new(self.name(), message, range));
        }
    }

    impl CstRule for StubRule {
        fn target_kinds(&self) -> &'static [SyntaxKind] { self.kinds }

        fn check_node(
            &self,
            node: &rowan::SyntaxNode<crate::DdlogLanguage>,
            _ctx: &RuleCtx,
            diagnostics: &mut Vec<LintDiagnostic>,
        ) {
            self.push_diagnostic("node hit", node.text_range(), diagnostics);
        }

        fn check_token(
            &self,
            token: &rowan::SyntaxToken<crate::DdlogLanguage>,
            _ctx: &RuleCtx,
            diagnostics: &mut Vec<LintDiagnostic>,
        ) {
            self.push_diagnostic("token hit", token.text_range(), diagnostics);
        }
    }

    fn stub(name: &'static str, kinds: &'static [SyntaxKind]) -> Box<dyn CstRule> {
        Box::new(StubRule { name, kinds })
    }

    // -- fixtures -------------------------------------------------------------

    #[allow_fixture_expansion_lints]
    #[fixture]
    fn store() -> CstRuleStore { CstRuleStore::new() }

    // -- tests ----------------------------------------------------------------

    fn assert_send_sync<T: Send + Sync>() {}

    #[test]
    fn runner_is_send_and_sync() { assert_send_sync::<Runner<'_>>(); }

    #[rstest]
    fn empty_store_produces_no_diagnostics(store: CstRuleStore) {
        let source = "input relation R(x: u32);";
        let parsed = parse(source);
        let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
        let diagnostics = runner.run();
        assert_eq!(diagnostics.len(), 0);
    }

    #[rstest]
    fn single_rule_produces_diagnostics(mut store: CstRuleStore) {
        store.register(stub("alpha", &[SyntaxKind::N_RELATION_DECL]));

        let source = "input relation R(x: u32);";
        let parsed = parse(source);
        let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
        let diagnostics = runner.run();

        assert!(
            !diagnostics.is_empty(),
            "a rule targeting N_RELATION_DECL should produce diagnostics",
        );
        assert!(
            diagnostics.iter().all(|d| d.rule_name() == "alpha"),
            "all diagnostics should be attributed to 'alpha'",
        );
    }

    #[rstest]
    fn diagnostics_are_sorted_by_span(mut store: CstRuleStore) {
        // Two rules targeting the same kind produce diagnostics at the same
        // span; the sort tiebreaker is rule name.
        store.register(stub("beta", &[SyntaxKind::N_RELATION_DECL]));
        store.register(stub("alpha", &[SyntaxKind::N_RELATION_DECL]));

        let source = "input relation R(x: u32);";
        let parsed = parse(source);
        let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
        let diagnostics = runner.run();

        let names: Vec<&str> = diagnostics.iter().map(LintDiagnostic::rule_name).collect();
        // Both target N_RELATION_DECL; "alpha" sorts before "beta".
        assert_eq!(names, vec!["alpha", "beta"]);
    }

    #[rstest]
    fn multiple_rules_produce_merged_diagnostics(mut store: CstRuleStore) {
        store.register(stub("node-rule", &[SyntaxKind::N_RELATION_DECL]));
        store.register(stub("token-rule", &[SyntaxKind::K_RELATION]));

        let source = "input relation R(x: u32);";
        let parsed = parse(source);
        let runner = Runner::new(&store, source, &parsed, RuleConfig::new());
        let diagnostics = runner.run();

        let node_hits = diagnostics
            .iter()
            .filter(|d| d.rule_name() == "node-rule")
            .count();
        let token_hits = diagnostics
            .iter()
            .filter(|d| d.rule_name() == "token-rule")
            .count();

        assert!(node_hits > 0, "node-rule should produce diagnostics");
        assert!(token_hits > 0, "token-rule should produce diagnostics");
        assert_eq!(diagnostics.len(), node_hits + token_hits);
    }

    #[test]
    fn sort_diagnostics_orders_by_start_then_end_then_name() {
        let span_a = TextRange::new(0.into(), 5.into());
        let span_b = TextRange::new(0.into(), 10.into());
        let span_c = TextRange::new(5.into(), 10.into());

        let mut diagnostics = vec![
            LintDiagnostic::new("z-rule", "msg", span_c),
            LintDiagnostic::new("b-rule", "msg", span_a),
            LintDiagnostic::new("a-rule", "msg", span_a),
            LintDiagnostic::new("a-rule", "msg", span_b),
        ];

        sort_diagnostics(&mut diagnostics);

        let result: Vec<(&str, u32, u32)> = diagnostics
            .iter()
            .map(|d| {
                (
                    d.rule_name(),
                    u32::from(d.span().start()),
                    u32::from(d.span().end()),
                )
            })
            .collect();

        assert_eq!(
            result,
            vec![
                ("a-rule", 0, 5),
                ("b-rule", 0, 5),
                ("a-rule", 0, 10),
                ("z-rule", 5, 10),
            ]
        );
    }
}
