//! Lowering of top-level `for` statements into semantic rules.
//!
//! The statement parser produces a private statement tree; this module turns
//! it into the semantic rules that the rest of the crate consumes. No
//! statement reaches the concrete syntax tree, matching upstream's `decl`,
//! which lowers through `convertStatement` and keeps only the rules.

mod lowering;

pub(crate) use lowering::lower_top_level_statements;
