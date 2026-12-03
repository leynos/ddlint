//! Candidate dispatch preserves CST coverage when a rule targets several kinds.

use ddlint::{
    DdlogLanguage,
    SyntaxKind,
    linter::{CstRule, CstRuleStore, LintDiagnostic, Rule, RuleConfig, RuleCtx, Runner},
    parse,
};
use rowan::{NodeOrToken, SyntaxNode, SyntaxToken};
use rstest::rstest;

struct RecordingRule(&'static str);

impl Rule for RecordingRule {
    fn name(&self) -> &'static str { self.0 }
    fn group(&self) -> &'static str { "candidate-coverage" }
    fn docs(&self) -> &'static str { "Records each matched location." }
}

impl CstRule for RecordingRule {
    fn target_kinds(&self) -> &'static [SyntaxKind] {
        &[
            SyntaxKind::T_IDENT,
            SyntaxKind::N_RELATION_DECL,
            SyntaxKind::T_IDENT,
        ]
    }

    fn check_node(
        &self,
        node: &SyntaxNode<DdlogLanguage>,
        _: &RuleCtx,
        diagnostics: &mut Vec<LintDiagnostic>,
    ) {
        diagnostics.push(LintDiagnostic::new(self.name(), "node", node.text_range()));
    }

    fn check_token(
        &self,
        token: &SyntaxToken<DdlogLanguage>,
        _: &RuleCtx,
        diagnostics: &mut Vec<LintDiagnostic>,
    ) {
        diagnostics.push(LintDiagnostic::new(
            self.name(),
            "token",
            token.text_range(),
        ));
    }
}

#[rstest]
#[case(&["a", "b"])]
#[case(&["a", "b", "c", "d"])]
fn candidate_dispatch_matches_cst_traversal(#[case] names: &[&'static str]) {
    let source = "input relation R(x: u32)\noutput relation S(x: u32)\nS(x) :- R(x).";
    let parsed = parse(source);
    let mut store = CstRuleStore::new();
    assert!(parsed.errors().is_empty(), "the fixture should parse");
    for &name in names {
        store.register(Box::new(RecordingRule(name)));
    }
    let diagnostics = Runner::new(&store, source, &parsed, RuleConfig::new()).run();

    let kinds = RecordingRule("unused").target_kinds();
    let mut expected: Vec<_> = parsed
        .root()
        .syntax()
        .descendants_with_tokens()
        .filter(|element| kinds.contains(&element.kind()))
        .flat_map(|element| {
            let message = match element {
                NodeOrToken::Node(_) => "node",
                NodeOrToken::Token(_) => "token",
            };

            let span = element.text_range();
            names.iter().map(move |&name| (span, name, message))
        })
        .collect();
    expected.sort_by_key(|(span, name, _)| (span.start(), span.end(), *name));
    let actual: Vec<_> = diagnostics
        .iter()
        .map(|diagnostic| {
            (
                diagnostic.span(),
                diagnostic.rule_name(),
                diagnostic.message(),
            )
        })
        .collect();

    assert!(
        !expected.is_empty(),
        "the fixture should provide candidates"
    );
    assert_eq!(actual, expected, "each rule should see each element once");
}
