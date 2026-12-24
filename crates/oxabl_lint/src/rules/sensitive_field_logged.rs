//! `sensitive-field-logged` lint (ABLSEC020), group `security`.
//!
//! Fires on a statement that writes the value of a classified field to a log,
//! a message or a file.
//!
//! # Why
//!
//! A log and an export file have other readers than the database has, and
//! they stay after the record is gone.
//!
//! ```toml
//! [workspace.schema.classes]
//! pii = ["Customer.Email"]
//! ```
//!
//! # What is and is not reported
//!
//! The sinks are `MESSAGE`, `PUT`, `EXPORT`, `LOG-MANAGER:WRITE-MESSAGE`, and
//! `DISPLAY` with a stream or after an `OUTPUT TO` of the same routine. The
//! value is the field, a part or another form of it that a built-in function
//! gives, or a local variable that every path gives such a value: after
//! `v = IF x THEN field ELSE "n/a"` the variable holds the field, which
//! leaves the program on one path of the `IF`.
//!
//! Not reported:
//!
//! - a `DISPLAY` to the screen;
//! - a `PUT`, `EXPORT` or `DISPLAY` whose stream the routine sends to
//!   `TERMINAL` on every path, with no call after that;
//! - what a comparison, `LENGTH` or a routine of the project returns;
//! - a variable that another routine names, or that may hold something else;
//! - a value that leaves the routine first: a parameter, a shared variable;
//! - a variable after text that did not arrive (an include that was not
//!   found), and anything in a file whose parse recovered.

use std::collections::btree_map::Entry;
use std::collections::{BTreeMap, BTreeSet};

use oxabl_ast::{
    ExprId, ExpressionKind, Identifier, NodeId, Span, Statement, StatementKind, StmtList,
};
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{FileEffects, RecordUseKind};
use oxabl_flow::NodeIx;
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::ABLSEC020;
use super::handle_support::warning;
use super::local_values::{Entries, Locals, NOTHING, Solved, SourceId};
use super::sensitive_support::Classified;
use super::syntactic::{Visitor, walk_block};
use crate::groups;
use crate::shared::RunShared;

pub const NAME: &str = "sensitive-field-logged";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "A classified field written to a log, a message or a file";
pub const HELP: &str = "Leave the field out, or write a masked form of it that a routine of the \
                        project makes.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Sink {
    Message,
    Put,
    Export,
    DisplayStream,
    Display,
    Log,
}

impl Sink {
    fn label(self) -> &'static str {
        match self {
            Sink::Message => "`MESSAGE`",
            Sink::Put => "`PUT`",
            Sink::Export => "`EXPORT`",
            Sink::DisplayStream => "`DISPLAY STREAM`",
            Sink::Display => "`DISPLAY` after `OUTPUT TO`",
            Sink::Log => "`LOG-MANAGER:WRITE-MESSAGE`",
        }
    }
}

struct Site {
    id: NodeId,
    span: Span,
    sink: Sink,
    items: Vec<ExprId>,
    /// The stream that the statement writes to, `Some(None)` for the unnamed
    /// one; `None` when it writes to no stream.
    output: Option<Option<String>>,
}

struct Sites<'a, 'c> {
    ctx: &'a AnalysisContext<'c>,
    tokens: &'a [Token],
    found: Vec<Site>,
}

impl Visitor for Sites<'_, '_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.ctx.pools;
        let stream =
            |name: &Option<Identifier>| Some(name.map(|n| pools.name(n.name).to_ascii_lowercase()));
        let (sink, items, output) = match &stmt.kind {
            StatementKind::Message { items, .. } => {
                (Sink::Message, pools.exprs(*items).to_vec(), None)
            }
            StatementKind::Put {
                stream_name, items, ..
            } if !self.writes_the_screen(stmt.span) => {
                (Sink::Put, pools.exprs(*items).to_vec(), stream(stream_name))
            }
            StatementKind::Export {
                stream_name, items, ..
            } => (
                Sink::Export,
                pools.exprs(*items).to_vec(),
                stream(stream_name),
            ),
            StatementKind::Display {
                stream_name, items, ..
            } => (
                if stream_name.is_some() {
                    Sink::DisplayStream
                } else {
                    Sink::Display
                },
                items.iter().map(|i| i.expression).collect(),
                stream(stream_name),
            ),
            StatementKind::ExpressionStatement(e) => match self.logged(*e) {
                Some(message) => (Sink::Log, vec![message], None),
                None => return true,
            },
            _ => return true,
        };
        self.found.push(Site {
            id: stmt.id,
            span: stmt.span,
            sink,
            items,
            output,
        });
        true
    }
}

impl Sites<'_, '_> {
    /// `PUT SCREEN` and `PUT CURSOR` write the terminal, not the output.
    fn writes_the_screen(&self, statement: Span) -> bool {
        let from = self.tokens.partition_point(|t| t.start < statement.start);
        matches!(
            self.tokens.get(from + 1).map(|t| t.kind),
            Some(Kind::Screen | Kind::Cursor)
        )
    }

    /// The message of `LOG-MANAGER:WRITE-MESSAGE(message, ...)`.
    fn logged(&self, expr: ExprId) -> Option<ExprId> {
        let pools = self.ctx.pools;
        let ExpressionKind::MethodCall {
            object,
            method,
            arguments,
        } = &pools.expr(expr).kind
        else {
            return None;
        };
        let ExpressionKind::Identifier(object) = &pools.expr(*object).kind else {
            return None;
        };
        let logs = pools.name(object.name).eq_ignore_ascii_case("LOG-MANAGER")
            && pools
                .name(method.name)
                .eq_ignore_ascii_case("WRITE-MESSAGE");
        logs.then(|| pools.exprs(*arguments).first().copied())?
    }
}

/// Run the check over one file.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if ctx.lint_severities.field_classes().is_empty() || ctx.parse_recovered {
        return Vec::new();
    }
    let tokens = shared.tokens(ctx);
    let mut sites = Sites {
        ctx,
        tokens,
        found: Vec::new(),
    };
    walk_block(&mut sites, ctx.pools, program);
    if sites.found.is_empty() {
        return Vec::new();
    }
    let effects = shared.effects(program, ctx);
    let mut data = Classified::new(program, ctx, shared.scopes(program, ctx), effects);
    let records = record_sources(&mut data, effects);
    if data.reads_nothing() && records.is_empty() {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let locals = Locals::new(program, ctx, flow, tokens, Entries::default());
    let value_of = |expr: ExprId, held: &dyn Fn(&str) -> SourceId| {
        let mut out = BTreeMap::new();
        data.carried(ctx.pools, expr, held, &mut out);
        out.keys().next().copied().unwrap_or(NOTHING)
    };
    let mut solved = FxHashMap::default();
    let mut out = Vec::new();
    for site in &sites.found {
        let (unit, nodes) = flow
            .find_stmt(site.id)
            .map_or((None, &[][..]), |(cfg, nodes)| (Some(cfg), nodes));
        let facts = unit.and_then(|cfg| {
            solved
                .entry(cfg.id())
                .or_insert_with(|| locals.solve(cfg, &value_of))
                .as_ref()
        });
        let Some(mut found) = written(ctx, &data, site, facts, nodes) else {
            continue;
        };
        for id in records.get(&site.span.start).into_iter().flatten() {
            if let Entry::Vacant(entry) = found.entry(*id) {
                entry.insert(None);
            }
        }
        if !found.is_empty() {
            out.push(diagnostic(ctx, &data, site, &found));
        }
    }
    out
}

/// The classified values that one statement writes, or `None` when it writes
/// the screen or the terminal. `nodes` are the statement in the graph that `facts` solved.
fn written(
    ctx: &AnalysisContext,
    data: &Classified,
    site: &Site,
    facts: Option<&Solved>,
    nodes: &[NodeIx],
) -> Option<BTreeMap<SourceId, Option<String>>> {
    let proven = |holds: &dyn Fn(&Solved, NodeIx) -> bool| {
        facts.is_some_and(|f| !nodes.is_empty() && nodes.iter().all(|&n| holds(f, n)))
    };
    if let Some(stream) = &site.output
        && proven(&|f, n| f.on_terminal(n, stream.as_deref()))
    {
        return None;
    }
    if site.sink == Sink::Display && !proven(&|f, n| f.redirected(n)) {
        return None;
    }
    // Every node of the statement must give the same source.
    let held = |name: &str| {
        facts.map_or(NOTHING, |f| {
            nodes
                .iter()
                .map(|&n| f.held(n, name))
                .min()
                .unwrap_or(NOTHING)
        })
    };
    let mut found = BTreeMap::new();
    for &item in &site.items {
        data.carried(ctx.pools, item, &held, &mut found);
    }
    if site.sink == Sink::Put {
        // The options of `PUT` and the items after them are not in the tree.
        // Every field named there is written.
        let after = site
            .items
            .iter()
            .map(|&e| ctx.pools.expr(e).span.end)
            .max()
            .unwrap_or(site.span.start);
        for id in data.reads_after(site.span, after) {
            found.entry(id).or_insert(None);
        }
    }
    Some(found)
}

/// The classified fields of the whole records that a statement writes out, by
/// the start of the statement.
fn record_sources(
    data: &mut Classified,
    effects: &FileEffects,
) -> FxHashMap<u32, BTreeSet<SourceId>> {
    let mut out: FxHashMap<u32, BTreeSet<SourceId>> = FxHashMap::default();
    for used in effects.record_uses() {
        if !matches!(used.kind, RecordUseKind::Export | RecordUseKind::Display) {
            continue;
        }
        let sources = data.of_record(&used.table, &used.fields);
        if !sources.is_empty() {
            out.entry(used.statement.start).or_default().extend(sources);
        }
    }
    out
}

fn diagnostic(
    ctx: &AnalysisContext,
    data: &Classified,
    site: &Site,
    found: &BTreeMap<SourceId, Option<String>>,
) -> Diagnostic {
    let mut fields: Vec<String> = found
        .iter()
        .map(|(&id, variable)| {
            let field = data.field(id);
            let through = variable
                .as_ref()
                .map_or_else(String::new, |v| format!(", held by `{v}`"));
            format!("`{}` ({}{through})", field.name, field.classes.names())
        })
        .collect();
    fields.sort_unstable();
    let noun = if fields.len() == 1 { "field" } else { "fields" };
    warning(
        ctx,
        ABLSEC020,
        format!(
            "This {} writes the classified {noun} {}",
            site.sink.label(),
            fields.join(", ")
        ),
        HELP.to_string(),
        site.span,
    )
}
