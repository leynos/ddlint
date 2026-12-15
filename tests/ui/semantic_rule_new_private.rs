//! External-consumer fixture: `SemanticRule::new` is not public.

use ddlint::parser::ast::SemanticRule;

fn main() {
    let _constructor = SemanticRule::new;
}
