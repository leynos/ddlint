//! Pratt parser for `DDlog` expressions.
//!
//! Provides [`parse_expression`], a hand-rolled Pratt parser for arithmetic and
//! logical expressions used across the project. The implementation is split
//! across focused submodules for clarity: `pratt` hosts the core parser,
//! `prefix` dispatches prefix forms, `literals` handles literal tokens,
//! `data_structures` covers identifiers, structs, closures, groupings, and
//! collection literals, `control_flow` parses `if`/`match`/`for`, `infix`
//! folds infix operators, and `numeric` parses width-qualified numeric
//! literals (e.g., `8'hFF`, `16'sd-1`, `3.14'f32`). The public API is
//! re-exported here, including [`parse_numeric_literal`] for standalone numeric
//! literal parsing.
mod block;
mod control_flow;
mod data_structures;
mod delimiter_handling;
mod delimiter_utils;
mod infix;
mod literals;
pub(crate) mod numeric;
mod numeric_newtypes;
mod pattern_collection;
mod pratt;
mod prefix;
mod qualified;
mod statement;
#[cfg(test)]
mod test_support;
#[cfg(test)]
pub(crate) use test_support::take_token_visits;
mod token_stream;

pub use numeric::parse_numeric_literal;
pub use pratt::parse_expression;
pub(crate) use pratt::parse_rule_body_expression;
#[cfg(test)]
pub(crate) use statement::parse_top_level_statement;
pub(crate) use statement::{
    MatchArmStatement,
    Statement,
    StatementTerm,
    TopLevelStatement,
    parse_top_level_statements,
};
