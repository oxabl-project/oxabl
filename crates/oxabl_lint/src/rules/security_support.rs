//! Shared by the `security` rules.

use std::collections::BTreeSet;
use std::path::Path;

use oxabl_ast::{Span, Statement, StmtList};
use oxabl_effects::{Effect, FileEffects, Op};
use oxabl_scope::Table;
use oxabl_semantic::AnalysisContext;

use super::syntactic::{Visitor, walk_block};

/// The file that holds `statement`, which a policy judges: the include file
/// for a statement that an include brought in.
pub(super) fn file_of<'a>(ctx: &'a AnalysisContext, statement: Span) -> Option<&'a Path> {
    ctx.included
        .and_then(|i| i.included_path(statement.start))
        .or_else(|| ctx.lint_severities.file())
}

fn assigns_a_record(ctx: &AnalysisContext, effect: &Effect) -> bool {
    effect.op == Op::Update
        && effect.fields.written.is_empty()
        && names_a_value(ctx, &effect.table, effect.at)
}

/// Whether the record name at `at` stands in `name = value`. No statement
/// assigns a record that way, so the name is a field, of a record that the
/// analysis did not see, and it was read as the table of the same name.
fn names_a_value(ctx: &AnalysisContext, table: &Table, at: Span) -> bool {
    let (Table::Database { name: table, .. } | Table::Unknown(table)) = table else {
        return false;
    };
    let (start, end) = (at.start as usize, at.end as usize);
    let name = ctx.source.get(start..end).unwrap_or_default();
    let name = name.split('[').next().unwrap_or_default().trim_end();
    let last = name.rsplit('.').next().unwrap_or_default();
    let table = table.rsplit('.').next().unwrap_or_default();
    // A name shorter than the table is its abbreviation.
    let names_the_table = !last.is_empty()
        && table
            .get(..last.len())
            .is_some_and(|head| head.eq_ignore_ascii_case(last));
    let mut after = ctx.source.get(end..).unwrap_or_default().trim_start();
    if after.starts_with('[') {
        after = after
            .split_once(']')
            .map_or("", |(_, rest)| rest.trim_start());
    }
    names_the_table
        && ["=", "+=", "-=", "*=", "/="]
            .iter()
            .any(|op| after.starts_with(op))
}

/// Whether the effects read a record that `statement` does not name: the two
/// ways in which a name of a field reads as a record.
pub(super) fn is_misread_record(
    ctx: &AnalysisContext,
    table: &Table,
    at: Span,
    statement: Span,
) -> bool {
    names_a_value(ctx, table, at) || lost_qualifier(ctx, statement)
}

/// Whether a `{...}` reference qualifies a `.name` in `statement`, or the `.`
/// just before it. An include run alone reads `{1}.f` as `.f`, and so does the
/// compiler for an argument that is empty, so the statement does not say what
/// it writes. The includer, which has the argument, reports such a write.
fn lost_qualifier(ctx: &AnalysisContext, statement: Span) -> bool {
    let source = ctx.source.as_bytes();
    let from = statement.start.saturating_sub(1) as usize;
    let text = source.get(from..statement.end as usize).unwrap_or_default();
    text.iter().enumerate().any(|(i, &byte)| {
        let at = from + i;
        let qualifies = byte == b'.'
            && source
                .get(at + 1)
                .is_some_and(|&next| next.is_ascii_alphabetic() || next == b'_');
        qualifies
            && (source[..at].ends_with(b"}")
                || u32::try_from(at).is_ok_and(|at| ctx.elided.binary_search(&at).is_ok()))
    })
}

/// The statements of a file, to find the one that holds an offset.
struct Statements(Vec<Span>);

impl Visitor for Statements {
    const EXPRESSIONS: bool = false;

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

/// One write of a table by a statement. The effects give one for each field,
/// and a finding is one for each statement.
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
        .filter(|e| e.op.writes() && !assigns_a_record(ctx, e))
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
            let new = seen.insert((statement.start, effect.op, what.clone()))
                && !lost_qualifier(ctx, statement);
            new.then_some(Write {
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
