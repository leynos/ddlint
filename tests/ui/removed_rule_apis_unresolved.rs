//! External-consumer fixture: removed expression and rule-body items fail.
//!
//! Every case is an unresolved import or an unresolved method, so the
//! snapshot does not depend on whether the runner has Rust's standard
//! library sources installed.

use ddlint::parser::ast::{BinaryOp::Seq, RuleBodyTerm::ForLoop, RuleForLoop};

fn main() {
    let _ = (Seq, ForLoop);
    let _: Option<RuleForLoop> = None;
    let rule: Option<ddlint::parser::ast::Rule> = None;
    if let Some(rule) = rule {
        let _ = rule.flattened_body_terms();
    }
}
