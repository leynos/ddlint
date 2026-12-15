//! External-consumer fixture: removed expression and rule-body items fail.

use ddlint::parser::ast::{BinaryOp, Rule, RuleBodyTerm, RuleForLoop};

fn main() {
    let _ = BinaryOp::Seq;
    let _ = RuleBodyTerm::ForLoop;
    let _: Option<RuleForLoop> = None;
    let rule: Option<Rule> = None;
    if let Some(rule) = rule {
        let _ = rule.flattened_body_terms();
    }
}
