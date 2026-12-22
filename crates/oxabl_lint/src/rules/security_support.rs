//! Shared by the `security` rules that report a database write: the effects
//! give one write for each field, and the finding is one for each statement.

use std::collections::BTreeSet;

use oxabl_ast::{Span, Statement, StmtList};
use oxabl_effects::{Effect, FileEffects, Op};
use oxabl_semantic::AnalysisContext;

use super::syntactic::{Visitor, walk_block};

/// The statements of a file, to find the one that holds an offset.
struct Statements(Vec<Span>);

impl Visitor for Statements {
    fn statement(&mut self, stmt: &Statement) -> bool {
        self.0.push(stmt.span);
        true
    }
}

impl Statements {
    /// The innermost statement that holds the byte at `at`. Statements nest, so
    /// it is the last to start among those that hold it.
    fn holding(&self, at: u32) -> Option<Span> {
        let before = self.0.partition_point(|s| s.start <= at);
        self.0[..before].iter().rev().find(|s| at < s.end).copied()
    }
}

/// One write of a table by a statement.
pub(super) struct Write<'a, T> {
    pub effect: &'a Effect,
    pub statement: Span,
    /// What `select` gave for the write.
    pub what: T,
}

/// The writes that `select` picks, one for each statement, operation and
/// picked value.
pub(super) fn writes<'a, T: Ord + Clone>(
    effects: &'a FileEffects,
    program: StmtList,
    ctx: &AnalysisContext,
    select: impl Fn(&'a Effect) -> Option<T>,
) -> Vec<Write<'a, T>> {
    let picked: Vec<(&Effect, T)> = effects
        .effects()
        .iter()
        .filter(|e| e.op.writes())
        .filter_map(|e| Some((e, select(e)?)))
        .collect();
    if picked.is_empty() {
        return Vec::new();
    }
    let mut statements = Statements(Vec::new());
    walk_block(&mut statements, ctx.pools, program);
    statements
        .0
        .sort_unstable_by_key(|s| (s.start, u32::MAX - s.end));

    let mut seen: BTreeSet<(u32, Op, T)> = BTreeSet::new();
    picked
        .into_iter()
        .filter_map(|(effect, what)| {
            let statement = statements.holding(effect.at.start).unwrap_or(effect.at);
            seen.insert((statement.start, effect.op, what.clone()))
                .then_some(Write {
                    effect,
                    statement,
                    what,
                })
        })
        .collect()
}

/// What a write does, as a verb of which the statement is the subject.
pub(super) fn verb(op: Op) -> &'static str {
    match op {
        Op::Create => "creates a record of",
        Op::Delete => "deletes a record of",
        Op::Update | Op::Read => "updates",
    }
}
