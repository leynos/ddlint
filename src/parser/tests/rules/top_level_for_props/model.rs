//! Generated statement trees, the vocabulary they draw on, and rendering.
//!
//! The generator is deliberately small: every form the grammar has, with a
//! fixed vocabulary of atoms, conditions, patterns, and values. Rendering is a
//! direct traversal, so the source the properties parse is unambiguous.

use proptest::prelude::*;

use crate::test_util::render_semantic_rule;

/// One generated statement form.
#[derive(Clone, Debug)]
pub(super) enum GenStmt {
    For {
        binder: Option<&'static str>,
        atom: &'static str,
        guard: Option<&'static str>,
        body: Box<Self>,
    },
    If {
        cond: &'static str,
        then_branch: Box<Self>,
        else_branch: Option<Box<Self>>,
    },
    Match {
        scrutinee: &'static str,
        arms: Vec<(&'static str, Self)>,
    },
    Assign {
        pattern: &'static str,
        value: &'static str,
        body: Box<Self>,
    },
    CondAssign {
        expr: &'static str,
        body: Box<Self>,
    },
    Insert {
        head: &'static str,
        location: Option<&'static str>,
    },
    Block(Vec<Self>),
    Skip,
}

/// Atoms a generated header or insert may use, with their s-expressions.
pub(super) const ATOMS: &[(&str, &str)] = &[
    ("Z(z)", "(call Z z)"),
    ("A(a)", "(call A a)"),
    ("B(b)", "(call B b)"),
    ("C(a, b)", "(call C a b)"),
    ("A", "A"),
];

/// Conditions, as source and s-expression.
pub(super) const CONDITIONS: &[(&str, &str)] = &[("c(a)", "(call c a)"), ("d(b)", "(call d b)")];

/// Header binders.
pub(super) const BINDERS: &[&str] = &["r", "s"];

/// Insert locations, as source and s-expression.
pub(super) const LOCATIONS: &[(&str, &str)] = &[("l(a)", "(call l a)")];

/// Assignment patterns.
pub(super) const PATTERNS: &[&str] = &["x", "var v", "_"];

/// Assignment values, as source and s-expression.
pub(super) const VALUES: &[(&str, &str)] = &[("f(a)", "(call f a)"), ("g(b)", "(call g b)")];

/// Look up the s-expression of a vocabulary entry.
pub(super) fn sexpr<'a>(table: &'a [(&'a str, &'a str)], source: &str) -> &'a str {
    table
        .iter()
        .find_map(|(entry, rendered)| (*entry == source).then_some(*rendered))
        .expect("generated entry is in the vocabulary")
}

/// Strategy producing one statement tree up to `depth` nesting levels.
pub(super) fn statement(depth: u32) -> BoxedStrategy<GenStmt> {
    if depth == 0 {
        return prop_oneof![
            (
                prop::sample::select(ATOMS),
                prop::option::of(prop::sample::select(LOCATIONS))
            )
                .prop_map(|((head, _), location)| GenStmt::Insert {
                    head,
                    location: location.map(|(source, _)| source),
                }),
            Just(GenStmt::Skip),
        ]
        .boxed();
    }
    let child = statement(depth - 1);
    prop_oneof![
        (
            prop::option::of(prop::sample::select(BINDERS)),
            prop::sample::select(ATOMS),
            prop::option::of(prop::sample::select(CONDITIONS)),
            child.clone(),
        )
            .prop_map(|(binder, (atom, _), guard, body)| GenStmt::For {
                binder,
                atom,
                guard: guard.map(|(source, _)| source),
                body: Box::new(body),
            }),
        (
            prop::sample::select(CONDITIONS),
            child.clone(),
            prop::option::of(child.clone()),
        )
            .prop_map(|((cond, _), then_branch, else_branch)| GenStmt::If {
                cond,
                then_branch: Box::new(then_branch),
                else_branch: else_branch.map(Box::new),
            }),
        prop::collection::vec((prop::sample::select(PATTERNS), child.clone()), 1..=3).prop_map(
            |arms| GenStmt::Match {
                scrutinee: "a",
                arms,
            }
        ),
        (
            prop::sample::select(PATTERNS),
            prop::sample::select(VALUES),
            child.clone(),
        )
            .prop_map(|(pattern, (value, _), body)| GenStmt::Assign {
                pattern,
                value,
                body: Box::new(body),
            }),
        (prop::sample::select(CONDITIONS), child.clone()).prop_map(|((expr, _), body)| {
            GenStmt::CondAssign {
                expr,
                body: Box::new(body),
            }
        }),
        prop::collection::vec(child, 0..=3).prop_map(GenStmt::Block),
    ]
    .boxed()
}

/// Render a statement as source. Every nested body is braced.
pub(super) fn render(stmt: &GenStmt) -> String {
    match stmt {
        GenStmt::For { .. } => render_for(stmt),
        GenStmt::If { .. } => render_if(stmt),
        GenStmt::Match { .. } => render_match(stmt),
        GenStmt::Assign {
            pattern,
            value,
            body,
        } => format!("{pattern} = {value} in {}", render_block(body)),
        GenStmt::CondAssign { expr, body } => format!("{expr} in {}", render_block(body)),
        GenStmt::Insert { head, location } => {
            location.map_or_else(|| (*head).to_owned(), |target| format!("{head} @ {target}"))
        }
        GenStmt::Block(_) => render_block(stmt),
        GenStmt::Skip => "skip".to_owned(),
    }
}

/// Render a `for` statement.
fn render_for(stmt: &GenStmt) -> String {
    let GenStmt::For {
        binder,
        atom,
        guard,
        body,
    } = stmt
    else {
        return String::new();
    };
    let binder_prefix = binder.map_or_else(String::new, |name| format!("{name} in "));
    let guard_suffix = guard.map_or_else(String::new, |cond| format!(" if {cond}"));
    format!(
        "for ({binder_prefix}{atom}{guard_suffix}) {}",
        render_block(body)
    )
}

/// Render an `if` statement.
fn render_if(stmt: &GenStmt) -> String {
    let GenStmt::If {
        cond,
        then_branch,
        else_branch,
    } = stmt
    else {
        return String::new();
    };
    let otherwise = else_branch.as_ref().map_or_else(String::new, |branch| {
        format!(" else {}", render_block(branch))
    });
    format!("if ({cond}) {}{otherwise}", render_block(then_branch))
}

/// Render a `match` statement.
fn render_match(stmt: &GenStmt) -> String {
    let GenStmt::Match { scrutinee, arms } = stmt else {
        return String::new();
    };
    let arm_sources = arms
        .iter()
        .map(|(pattern, body)| format!("{pattern} -> {}", render_block(body)))
        .collect::<Vec<_>>()
        .join(", ");
    format!("match ({scrutinee}) {{ {arm_sources} }}")
}

/// Render a statement as a braced block.
pub(super) fn render_block(stmt: &GenStmt) -> String {
    match stmt {
        GenStmt::Block(children) => {
            let body = children.iter().map(render).collect::<Vec<_>>().join("; ");
            format!("{{ {body} }}")
        }
        other => format!("{{ {} }}", render(other)),
    }
}

/// Wrap a generated body in the top-level `for` a statement must sit under.
pub(super) fn wrap_program(stmt: &GenStmt) -> GenStmt {
    GenStmt::For {
        binder: None,
        atom: "Z(z)",
        guard: None,
        body: Box::new(GenStmt::Block(vec![stmt.clone()])),
    }
}

/// Parse a wrapped statement and return its rendered rules.
pub(super) fn parse_and_render(stmt: &GenStmt) -> Result<Vec<String>, String> {
    let source = render(&wrap_program(stmt));
    let parsed = crate::parse(&source);
    if !parsed.errors().is_empty() {
        return Err(format!("source {source:?} reported {:?}", parsed.errors()));
    }
    Ok(parsed
        .semantic_rules()
        .iter()
        .map(render_semantic_rule)
        .collect())
}
