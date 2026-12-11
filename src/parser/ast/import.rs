//!
//! AST wrapper for `import` statements in `DDlog`.
//!
//! This module provides the `Import` struct for reading module paths such as
//! `foo::bar` and optional aliases introduced with the `as` keyword. It allows
//! consumers to navigate import statements without reimplementing token logic.

use super::AstNode;
use crate::{DdlogLanguage, SyntaxKind};

/// Typed wrapper for an `import` statement.
#[derive(Debug, Clone)]
pub struct Import {
    pub(crate) syntax: rowan::SyntaxNode<DdlogLanguage>,
}

impl Import {
    /// The module path text as written in the source.
    #[must_use]
    pub fn path(&self) -> String {
        self.syntax
            .children_with_tokens()
            .skip_while(|e| !matches!(e.kind(), SyntaxKind::K_IMPORT))
            .skip(1)
            .take_while(|e| !matches!(e.kind(), SyntaxKind::K_AS))
            .filter_map(|e| match e {
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::T_IDENT => {
                    Some(t.text().to_owned())
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::T_COLON_COLON => {
                    Some("::".to_owned())
                }
                _ => None,
            })
            .collect::<String>()
    }

    /// The alias assigned with `as`, if any.
    ///
    /// Upstream alias syntax is a full module path, so a scoped alias such as
    /// `import tinyset as TS::set` is returned whole. The case of each segment
    /// is preserved.
    #[must_use]
    pub fn alias(&self) -> Option<String> {
        let mut alias = String::new();
        let mut saw_identifier = false;
        for element in self
            .syntax
            .children_with_tokens()
            .skip_while(|e| !matches!(e.kind(), SyntaxKind::K_AS))
            .skip(1)
        {
            match element {
                rowan::NodeOrToken::Token(token) if token.kind() == SyntaxKind::T_IDENT => {
                    alias.push_str(token.text());
                    saw_identifier = true;
                }
                rowan::NodeOrToken::Token(token)
                    if token.kind() == SyntaxKind::T_COLON_COLON && saw_identifier =>
                {
                    alias.push_str("::");
                }
                rowan::NodeOrToken::Token(token)
                    if matches!(
                        token.kind(),
                        SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT
                    ) => {}
                _ => break,
            }
        }
        saw_identifier.then_some(alias)
    }
}

impl_ast_node!(Import);

#[cfg(test)]
mod tests {

    //! Tests for import node parsing.
    use crate::parse;
    #[test]
    fn parses_simple_import() {
        let parsed = parse("import foo");
        let first = parsed
            .root()
            .imports()
            .first()
            .cloned()
            .expect("import missing");
        assert_eq!(first.path(), "foo");
        assert!(first.alias().is_none());
    }

    #[test]
    fn parses_import_with_alias() {
        let parsed = parse("import foo::bar as baz");
        let first = parsed
            .root()
            .imports()
            .first()
            .cloned()
            .expect("import missing");
        assert_eq!(first.path(), "foo::bar");
        assert_eq!(first.alias(), Some("baz".to_owned()));
    }

    #[test]
    fn parses_complex_path() {
        let parsed = parse("import std::collections::HashMap");
        let first = parsed
            .root()
            .imports()
            .first()
            .cloned()
            .expect("import missing");
        assert_eq!(first.path(), "std::collections::HashMap");
        assert!(first.alias().is_none());
    }

    #[test]
    fn parses_uppercase_alias() {
        let parsed = parse("import tinyset as TS");
        let first = parsed
            .root()
            .imports()
            .first()
            .cloned()
            .expect("import missing");
        assert_eq!(first.alias(), Some("TS".to_owned()));
    }

    #[test]
    fn parses_scoped_alias_as_a_whole_path() {
        let parsed = parse("import foo as a::B");
        let first = parsed
            .root()
            .imports()
            .first()
            .cloned()
            .expect("import missing");
        assert_eq!(first.alias(), Some("a::B".to_owned()));
    }
}
