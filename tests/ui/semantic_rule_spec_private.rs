//! External-consumer fixture: `SemanticRuleSpec` is not public.

use ddlint::parser::ast::SemanticRuleSpec;

fn main() {
    let _: Option<SemanticRuleSpec> = None;
}
