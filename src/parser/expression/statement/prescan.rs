//! Finding top-level statements before the other span scanners run.
//!
//! A statement must be located before the other scanners run: its body can begin
//! with a bare atom, and a declaration can follow on the same line. A candidate
//! is a `for` at depth zero that starts a line or follows a declaration.

use chumsky::error::Simple;

use super::{TopLevelStatement, parse_top_level_statement};
use crate::{
    Span,
    SyntaxKind,
    parser::{
        delimiter::is_access_dot,
        error_messages::STATEMENT_ATTRIBUTE_ERROR,
        span_scanners::parse_import,
    },
};

/// Parse every top-level `for` statement in `tokens`.
pub(crate) fn parse_top_level_statements(
    tokens: &[(SyntaxKind, Span)],
    src: &str,
    ignored: &[Span],
) -> Vec<TopLevelStatement> {
    let significant = significant_tokens(tokens);
    let mut scan = PreScan {
        tokens: &significant,
        src,
        ignored,
        statements: Vec::new(),
        index: 0,
        depth: 0,
        after_statement: false,
        rule_state: OpenRule::default(),
        last_import: None,
        import_end: None,
        ignored_cursor: 0,
    };
    scan.run();
    scan.statements
}

/// Cursor state for the pre-scan.
struct PreScan<'a> {
    tokens: &'a [(SyntaxKind, Span)],
    src: &'a str,
    /// Rejected text the prescan must not read as nesting.
    ignored: &'a [Span],
    statements: Vec<TopLevelStatement>,
    index: usize,
    depth: usize,
    after_statement: bool,
    /// Whether the tokens scanned so far are inside a rule body.
    rule_state: OpenRule,
    /// Index of a recent `import`, which outlives lines as a path may continue.
    last_import: Option<usize>,
    /// Cached `(import index, end index)` for the boundary check. The end is
    /// `None` when the import is malformed, and is cached anyway.
    import_end: Option<(usize, Option<usize>)>,
    /// Index of the next rejected range the scan may reach.
    ignored_cursor: usize,
}

impl PreScan<'_> {
    /// Walk every token, parsing the statements it finds.
    fn run(&mut self) {
        while let Some((kind, span)) = self.tokens.get(self.index).cloned() {
            #[cfg(test)]
            super::super::test_support::record_visit();
            let boundary = self.take_boundary();
            if self.skip_ignored(span.clone()) {
                continue;
            }
            if kind == SyntaxKind::K_IMPORT {
                self.last_import = Some(self.index);
            }
            if kind == SyntaxKind::K_FOR && self.starts_top_level(boundary) {
                self.read_statement(span);
                self.rule_state = OpenRule::default();
                continue;
            }
            self.rule_state.observe(self.tokens, self.src, self.index);
            self.track_depth(kind);
            self.index += 1;
        }
    }

    /// Step over rejected text, restarting at depth zero: its delimiter may be
    /// unmatched, so nesting it would hide later statements. Ranges and tokens
    /// share source order, so a cursor keeps the lookup linear.
    fn skip_ignored(&mut self, span: Span) -> bool {
        while self
            .ignored
            .get(self.ignored_cursor)
            .is_some_and(|range| range.end <= span.start)
        {
            self.ignored_cursor += 1;
        }
        let Some(range) = self
            .ignored
            .get(self.ignored_cursor)
            .filter(|range| range.start <= span.start && span.start < range.end)
        else {
            return false;
        };
        self.index = self
            .tokens
            .partition_point(|(_, token)| token.end <= range.end);
        self.depth = 0;
        self.rule_state = OpenRule::default();
        self.after_statement = false;
        true
    }

    /// Whether a `for` here is a top-level statement rather than a rule body.
    const fn starts_top_level(&self, boundary: bool) -> bool {
        begins_statement(self.depth, boundary) && !self.rule_state.open
    }

    /// Consume this token's boundary status. Upstream reads declarations with
    /// `many`, so `import foo for (A) B` is an import then a statement.
    fn take_boundary(&mut self) -> bool {
        let boundary = self.after_statement
            || is_line_start(self.tokens, self.src, self.index)
            || self.follows_declaration();
        self.after_statement = false;
        boundary
    }

    /// Whether a completed top-level declaration ends where the cursor is. Only
    /// an import ends at another token; its end is cached, so a scoped path is
    /// parsed once and the line's tokens read a constant.
    fn follows_declaration(&mut self) -> bool {
        let Some(previous) = self.index.checked_sub(1) else {
            return false;
        };
        let Some(import) = self.last_import else {
            return false;
        };
        #[cfg(test)]
        super::super::test_support::record_visit();
        if self.import_end.is_none_or(|(cached, _)| cached != import) {
            #[cfg(test)]
            for _ in import..=previous {
                super::super::test_support::record_visit();
            }
            // A failed parse is cached too: retrying it per token rescans it.
            let end = parse_import(self.tokens, self.src, import)
                .ok()
                .map(|end| self.tokens.partition_point(|(_, token)| token.end <= end));
            self.import_end = Some((import, end));
        }
        self.import_end
            .is_some_and(|(_, end)| end == Some(previous + 1))
    }

    /// Parse the statement at the cursor and advance past it.
    fn read_statement(&mut self, span: Span) {
        if let Some(attribute_span) = preceding_attribute(self.tokens, self.index) {
            // Claim only the statement's extent, so a nested `for` in its body
            // is not scanned independently; the attribute error replaces its own.
            let mut statement =
                parse_top_level_statement(self.tokens, self.src, self.index, self.tokens.len());
            if statement.tree.is_none() {
                statement.span.end = self.recovery_end(statement.span.end);
            }
            // Advance before clearing the tree: a successfully parsed
            // statement keeps its same-line boundary for the next `for`.
            self.advance_past(&statement, span);
            statement.tree = None;
            statement.diagnostics = vec![Simple::custom(attribute_span, STATEMENT_ATTRIBUTE_ERROR)];
            self.statements.push(statement);
            return;
        }
        let mut statement =
            parse_top_level_statement(self.tokens, self.src, self.index, self.tokens.len());
        if statement.tree.is_none() {
            // Cover the malformed region so no later scanner re-reads its
            // tokens as a declaration.
            statement.span.end = self.recovery_end(statement.span.end);
        }
        self.advance_past(&statement, span);
        self.statements.push(statement);
    }

    /// Start of the next declaration after `end`, or the end of input.
    fn recovery_end(&self, end: usize) -> usize {
        let start = self.tokens.partition_point(|(_, token)| token.end <= end);
        let recovery = recovery_index(self.tokens, self.src, start);
        self.tokens
            .get(recovery)
            .map_or(self.src.len(), |(_, token)| token.start)
    }

    /// Move the cursor past `statement`, recovering from a failed parse.
    fn advance_past(&mut self, statement: &TopLevelStatement, span: Span) {
        let end = statement.span.end.max(span.end);
        self.index = self
            .tokens
            .partition_point(|(_, token)| token.end <= end)
            .max(self.index + 1);
        self.after_statement = statement.tree.is_some();
        if statement.tree.is_none() {
            self.index = recovery_index(self.tokens, self.src, self.index);
            // A failed statement gives no trustworthy delimiter depth: the
            // token that broke it may be an unmatched opener. Restart at depth
            // zero so a later top-level `for` is still found.
            self.depth = 0;
        }
    }

    /// Track bracket depth so a nested `for` is not a top-level statement.
    const fn track_depth(&mut self, kind: SyntaxKind) {
        self.depth = depth_after(kind, self.depth);
    }
}

/// Whether a `for` at this depth and boundary starts a top-level statement.
const fn begins_statement(depth: usize, boundary: bool) -> bool { depth == 0 && boundary }

/// Whether a rule is open, tracked while the pre-scan walks forwards.
///
/// A rule opens at a depth-zero `:-` and closes at the next depth-zero `.`
/// that is a statement terminator, not a field or tuple-index access.
#[derive(Default)]
struct OpenRule {
    depth: usize,
    open: bool,
}

impl OpenRule {
    /// Update the state from one significant token.
    fn observe(&mut self, tokens: &[(SyntaxKind, Span)], src: &str, index: usize) {
        let Some((kind, _)) = tokens.get(index) else {
            return;
        };
        if self.depth == 0 {
            self.update(*kind, is_access_dot(tokens, src, index, src.len()));
        }
        self.depth = depth_after(*kind, self.depth);
    }

    /// Open on a rule's `:-` and close at its terminating `.`.
    fn update(&mut self, kind: SyntaxKind, access_dot: bool) {
        if kind == SyntaxKind::T_IMPLIES {
            self.open = true;
        } else if kind == SyntaxKind::T_DOT && !access_dot {
            self.open = false;
        }
    }
}

/// Bracket depth after `kind`.
const fn depth_after(kind: SyntaxKind, depth: usize) -> usize {
    if matches!(
        kind,
        SyntaxKind::T_LPAREN | SyntaxKind::T_LBRACE | SyntaxKind::T_LBRACKET
    ) {
        return depth + 1;
    }
    if matches!(
        kind,
        SyntaxKind::T_RPAREN | SyntaxKind::T_RBRACE | SyntaxKind::T_RBRACKET
    ) {
        return depth.saturating_sub(1);
    }
    depth
}

/// Significant (non-trivia) tokens, in source order.
fn significant_tokens(tokens: &[(SyntaxKind, Span)]) -> Vec<(SyntaxKind, Span)> {
    tokens
        .iter()
        .filter(|(kind, _)| !matches!(kind, SyntaxKind::T_WHITESPACE | SyntaxKind::T_COMMENT))
        .cloned()
        .collect()
}

/// Whether the token at `index` begins a new logical line.
fn is_line_start(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> bool {
    if index == 0 {
        return true;
    }
    let Some((previous_kind, previous_span)) = tokens.get(index - 1) else {
        return true;
    };
    let Some((_, span)) = tokens.get(index) else {
        return true;
    };
    (*previous_kind == SyntaxKind::T_DOT && !is_access_dot(tokens, src, index - 1, src.len()))
        || src
            .get(previous_span.end..span.start)
            .is_some_and(|gap| gap.contains('\n'))
}

/// First significant token after `index` that can start a declaration.
fn recovery_index(tokens: &[(SyntaxKind, Span)], src: &str, index: usize) -> usize {
    let mut candidate = index;
    while let Some((kind, _)) = tokens.get(candidate) {
        if is_line_start(tokens, src, candidate) && can_start_declaration(*kind) {
            return candidate;
        }
        candidate += 1;
    }
    tokens.len()
}

/// Whether `kind` can begin a declaration or a top-level statement.
const fn can_start_declaration(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::T_IDENT
            | SyntaxKind::T_IMPLIES
            | SyntaxKind::T_AMP
            | SyntaxKind::T_HASH
            | SyntaxKind::K_FOR
            | SyntaxKind::K_IMPORT
            | SyntaxKind::K_INPUT
            | SyntaxKind::K_OUTPUT
            | SyntaxKind::K_RELATION
            | SyntaxKind::K_STREAM
            | SyntaxKind::K_MULTISET
            | SyntaxKind::K_TYPEDEF
            | SyntaxKind::K_FUNCTION
            | SyntaxKind::K_INDEX
            | SyntaxKind::K_TRANSFORMER
            | SyntaxKind::K_APPLY
            | SyntaxKind::K_EXTERN
    )
}

/// Span of an attribute that directly precedes the token at `index`.
///
/// Upstream permits attributes only on type, function, and relation
/// declarations, so an attribute before a statement is an error rather than an
/// adornment. The check looks for `# [ … ]` ending at the previous token.
fn preceding_attribute(tokens: &[(SyntaxKind, Span)], index: usize) -> Option<Span> {
    let previous = index.checked_sub(1)?;
    if tokens.get(previous).map(|(kind, _)| *kind) != Some(SyntaxKind::T_RBRACKET) {
        return None;
    }
    let mut depth = 0usize;
    let mut cursor = previous;
    loop {
        let (kind, _) = tokens.get(cursor)?;
        match kind {
            SyntaxKind::T_RBRACKET => depth += 1,
            SyntaxKind::T_LBRACKET => {
                depth = depth.checked_sub(1)?;
                if depth == 0 {
                    let hash = cursor.checked_sub(1)?;
                    let (hash_kind, hash_span) = tokens.get(hash)?;
                    return (*hash_kind == SyntaxKind::T_HASH).then(|| hash_span.clone());
                }
            }
            _ => {}
        }
        cursor = cursor.checked_sub(1)?;
    }
}
