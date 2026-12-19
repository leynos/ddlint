//! Source-ordered candidate locations shared by a run's lint rules.
//!
//! Locations contain only syntax kinds and byte ranges, so Rayon workers
//! resolve them against their own thread-local red trees.

use std::collections::{HashMap, HashSet};

use rowan::{NodeOrToken, TextRange, ast::SyntaxNodePtr};

use crate::{DdlogLanguage, SyntaxKind};

type Node = rowan::SyntaxNode<DdlogLanguage>;
type Element = rowan::SyntaxElement<DdlogLanguage>;
type NodePointer = SyntaxNodePtr<DdlogLanguage>;

enum Location {
    Node(NodePointer),
    Token(TextRange, SyntaxKind),
}

impl Location {
    fn resolve(&self, root: &Node) -> Option<Element> {
        match *self {
            Self::Node(pointer) => pointer.try_to_node(root).map(NodeOrToken::Node),
            Self::Token(range, kind) => {
                let element = root.covering_element(range);
                (element.as_token().is_some()
                    && element.text_range() == range
                    && element.kind() == kind)
                    .then_some(element)
            }
        }
    }
}

struct Candidate {
    order: usize,
    location: Location,
}

#[derive(Default)]
pub(super) struct Candidates {
    by_kind: HashMap<SyntaxKind, Vec<Candidate>>,
    ambiguous_kinds: HashSet<SyntaxKind>,
}

impl Candidates {
    pub(super) fn build(root: &Node, targets: impl IntoIterator<Item = SyntaxKind>) -> Self {
        let requested: HashSet<_> = targets.into_iter().collect();
        let mut indexed = Self::default();
        let mut seen_nodes = HashSet::new();

        for (order, element) in root.descendants_with_tokens().enumerate() {
            let kind = element.kind();
            if !requested.contains(&kind) {
                continue;
            }
            if element.text_range().is_empty() {
                indexed.ambiguous_kinds.insert(kind);
                continue;
            }
            let location = indexed.locate(element, &mut seen_nodes);
            indexed
                .by_kind
                .entry(kind)
                .or_default()
                .push(Candidate { order, location });
        }

        indexed
    }

    fn locate(&mut self, element: Element, seen_nodes: &mut HashSet<NodePointer>) -> Location {
        match element {
            NodeOrToken::Node(node) => {
                let pointer = SyntaxNodePtr::new(&node);
                if !seen_nodes.insert(pointer) {
                    self.ambiguous_kinds.insert(node.kind());
                }
                Location::Node(pointer)
            }
            NodeOrToken::Token(token) => Location::Token(token.text_range(), token.kind()),
        }
    }

    pub(super) fn resolve(&self, root: &Node, kinds: &[SyntaxKind]) -> Option<Vec<Element>> {
        if kinds.iter().any(|kind| self.ambiguous_kinds.contains(kind)) {
            return None;
        }

        let mut candidates: Vec<_> = kinds
            .iter()
            .filter_map(|kind| self.by_kind.get(kind))
            .flatten()
            .collect();
        candidates.sort_unstable_by_key(|candidate| candidate.order);
        candidates.dedup_by_key(|candidate| candidate.order);
        candidates
            .into_iter()
            .map(|candidate| candidate.location.resolve(root))
            .collect()
    }
}
