//! What the local variables of a routine hold on every path to a statement,
//! and where its output streams go.
//!
//! A rule names a source with a number from 1, and says which source an
//! expression holds. A variable holds a source only when every path gives it
//! one, so a finding through a variable is no guess. Where paths give two
//! sources, the first of them is kept: both are sources.
//!
//! A variable is followed when the routine declares it, every other routine
//! that names it declares its own, it is `NO-UNDO`, and it is no array and not
//! shared. Any statement that names it and is not known to only read it ends
//! what it holds. Text that the preprocessor replaced with nothing ends every
//! fact where it stands: it may have assigned or redirected. A rule can also name a source for a parameter at the start of
//! its routine, and for a variable that the screen fills ([`Entries`]).

use oxabl_ast::{
    ExprId, ExprList, ExpressionKind, NodeId, Span, Statement, StatementKind, StreamDirection,
};
use oxabl_ast::{ParameterDirection, ParameterType, StmtList, StreamOperation, StreamTarget};
use oxabl_flow::dataflow::{Analysis, Direction, Limits, Solution, default_budget, solve_bounded};
use oxabl_flow::{Cfg, Edge, EdgeKind, FileFlow, NodeIx, NodeKind, UnitId};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::AnalysisContext;
use rustc_hash::{FxHashMap, FxHashSet};

use super::syntactic::{Visitor, walk_block};

/// The number of a source; [`NOTHING`] for none.
pub(super) type SourceId = u32;
/// No source.
pub(super) const NOTHING: SourceId = 0;
/// A node that no path reaches. It is the identity of the join, a minimum.
const UNREACHED: SourceId = SourceId::MAX;

/// The variables of one routine that are followed.
const LOCALS_PER_UNIT_MAX: usize = 1024;
/// The work of one solve: the facts it may copy.
const SOLVE_WORK_MAX: usize = 1 << 22;
/// The named streams of one file that are followed.
const STREAMS_MAX: usize = 64;

// Where a stream goes. [`NOTHING`] when the routine does not show it.
const TO_FILE: SourceId = 1;
const TO_TERMINAL: SourceId = 2;

/// The source that an expression holds, where `local` gives the source of a
/// variable by its name.
pub(super) type ValueOf<'a> = dyn Fn(ExprId, &dyn Fn(&str) -> SourceId) -> SourceId + 'a;

/// The sources that no expression shows. [`NOTHING`] for one that the rule
/// does not count.
#[derive(Clone, Copy, Default)]
pub(super) struct Entries {
    /// What an `INPUT` or `INPUT-OUTPUT` parameter holds at the start.
    pub parameter: SourceId,
    /// What `UPDATE`, `SET` and `ASSIGN name.` give a variable.
    pub screen: SourceId,
}

/// What a statement does to the variables it names.
#[derive(Debug)]
enum Shape {
    Assign(Vec<(ExprId, ExprId)>),
    /// `UPDATE` or `SET`: the screen fills these.
    Input(Vec<String>),
    /// `ASSIGN name.`: the screen fills each variable that it names.
    ScreenAssign,
    /// It reads the variables it names, other than these.
    Reads(Vec<String>),
    /// `OUTPUT TO` or `OUTPUT CLOSE`: where the stream of `slot` then goes.
    /// Slot 0 is the unnamed stream, and slot n the n-th of
    /// [`Collect::streams`].
    Redirect {
        slot: usize,
        to: SourceId,
    },
    /// `RUN` or a call, which may redirect or close any stream.
    Call,
    /// `APPLY`, `PUBLISH` or `WAIT-FOR`: handlers may run.
    Event,
    Other,
}

#[derive(Debug)]
struct Stmt {
    span: Span,
    shape: Shape,
    /// Text that did not arrive stands just before the statement or in its
    /// head.
    lost_before: bool,
    /// It stands between this statement and the next one.
    lost_after: bool,
}

#[derive(Default)]
struct Collect {
    statements: FxHashMap<NodeId, Stmt>,
    starts: Vec<u32>,
    /// The variables and parameters that can be followed.
    declared: Vec<Declared>,
    /// The named streams that an `OUTPUT` statement names, folded.
    streams: Vec<String>,
}

struct Declared {
    name: String,
    at: Span,
    parameter: bool,
}

struct Walk<'a, 'c> {
    ctx: &'a AnalysisContext<'c>,
    /// Whether a parameter is followed.
    parameters: bool,
    out: Collect,
}

impl Walk<'_, '_> {
    fn variable(&mut self, stmt: &Statement) {
        let StatementKind::VariableDeclaration {
            name,
            no_undo,
            extent,
            is_new_shared,
            is_shared,
            is_new_global_shared,
            ..
        } = &stmt.kind
        else {
            return;
        };
        let shared = *is_new_shared || *is_shared || *is_new_global_shared;
        if *no_undo && extent.is_none() && !shared {
            let name = self.ctx.pools.name(name.name).to_ascii_lowercase();
            self.out.declared.push(Declared {
                name,
                at: stmt.span,
                parameter: false,
            });
        }
    }

    /// The effect of an `OUTPUT` statement on `stream`.
    fn redirect(&mut self, stream: Option<&str>, operation: &StreamOperation) -> Shape {
        let to = match operation {
            StreamOperation::To { target, .. } if is_terminal(self.ctx, target) => TO_TERMINAL,
            StreamOperation::To { .. } | StreamOperation::Through(_) => TO_FILE,
            StreamOperation::Close | StreamOperation::From(_) => NOTHING,
        };
        let Some(name) = stream else {
            return Shape::Redirect { slot: 0, to };
        };
        let streams = &mut self.out.streams;
        let found = streams.iter().position(|s| s.eq_ignore_ascii_case(name));
        match found {
            Some(at) => Shape::Redirect { slot: at + 1, to },
            None if streams.len() < STREAMS_MAX => {
                streams.push(name.to_ascii_lowercase());
                Shape::Redirect {
                    slot: streams.len(),
                    to,
                }
            }
            None => Shape::Other,
        }
    }

    /// The names among `targets` that stand alone.
    fn variables_of(&self, targets: ExprList) -> Vec<String> {
        let pools = self.ctx.pools;
        pools
            .exprs(targets)
            .iter()
            .filter_map(|&target| match &pools.expr(target).kind {
                ExpressionKind::Identifier(i) => Some(pools.name(i.name).to_ascii_lowercase()),
                _ => None,
            })
            .collect()
    }

    fn parameter(&mut self, stmt: &Statement) {
        let StatementKind::DefineParameter {
            direction: ParameterDirection::Input | ParameterDirection::InputOutput,
            param_type: ParameterType::Variable { name, extent, .. },
        } = &stmt.kind
        else {
            return;
        };
        if self.parameters && extent.is_none() {
            let name = self.ctx.pools.name(name.name).to_ascii_lowercase();
            self.out.declared.push(Declared {
                name,
                at: stmt.span,
                parameter: true,
            });
        }
    }
}

impl Visitor for Walk<'_, '_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.ctx.pools;
        let name = |id| pools.name(id).to_ascii_lowercase();
        self.out.starts.push(stmt.span.start);
        let shape = match &stmt.kind {
            StatementKind::VariableDeclaration { .. } => {
                self.variable(stmt);
                Shape::Reads(Vec::new())
            }
            StatementKind::DefineParameter { .. } => {
                self.parameter(stmt);
                Shape::Reads(Vec::new())
            }
            StatementKind::Method { parameters, .. }
            | StatementKind::Constructor { parameters, .. } => {
                // The walk does not visit the parameters of a signature.
                for parameter in pools.stmt_iter(*parameters) {
                    self.parameter(parameter);
                }
                Shape::Other
            }
            StatementKind::Update { targets, .. } | StatementKind::Set { targets, .. } => {
                Shape::Input(self.variables_of(*targets))
            }
            StatementKind::Assignment { target, value } => Shape::Assign(vec![(*target, *value)]),
            StatementKind::Assign { assignments } if pools.assigns(*assignments).is_empty() => {
                Shape::ScreenAssign
            }
            StatementKind::Assign { assignments } => Shape::Assign(
                pools
                    .assigns(*assignments)
                    .iter()
                    .map(|a| (a.target, a.value))
                    .collect(),
            ),
            StatementKind::Message { set_targets, .. } => {
                Shape::Reads(set_targets.iter().map(|t| name(t.name)).collect())
            }
            StatementKind::Do { loop_var, .. } => {
                Shape::Reads(loop_var.iter().map(|v| name(v.name)).collect())
            }
            StatementKind::StreamIo {
                direction: StreamDirection::Output | StreamDirection::InputOutput,
                stream_name,
                operation,
                ..
            } => {
                let stream = stream_name.map(|s| pools.name(s.name));
                self.redirect(stream, operation)
            }
            StatementKind::Run { .. } | StatementKind::ExpressionStatement(_) => Shape::Call,
            StatementKind::Apply { .. }
            | StatementKind::Publish { .. }
            | StatementKind::WaitFor { .. } => Shape::Event,
            StatementKind::Put { .. }
            | StatementKind::Export { .. }
            | StatementKind::Display { .. }
            | StatementKind::If { .. }
            | StatementKind::Case { .. }
            | StatementKind::Return { .. } => Shape::Reads(Vec::new()),
            _ => Shape::Other,
        };
        self.out.statements.insert(
            stmt.id,
            Stmt {
                span: stmt.span,
                shape,
                lost_before: false,
                lost_after: false,
            },
        );
        true
    }
}

fn is_terminal(ctx: &AnalysisContext, target: &StreamTarget) -> bool {
    let StreamTarget::Expression(e) = target else {
        return false;
    };
    matches!(&ctx.pools.expr(*e).kind,
        ExpressionKind::Identifier(i) if ctx.pools.name(i.name).eq_ignore_ascii_case("TERMINAL"))
}

/// The facts of one file, ready to solve a routine.
pub(super) struct Locals<'a, 'c> {
    ctx: &'a AnalysisContext<'c>,
    tokens: &'a [Token],
    collect: Collect,
    /// The followed variables of each routine.
    units: FxHashMap<UnitId, Vec<Followed>>,
    entries: Entries,
}

struct Followed {
    name: String,
    parameter: bool,
}

impl<'a, 'c> Locals<'a, 'c> {
    pub(super) fn new(
        program: StmtList,
        ctx: &'a AnalysisContext<'c>,
        flow: &FileFlow,
        tokens: &'a [Token],
        entries: Entries,
    ) -> Self {
        let mut walk = Walk {
            ctx,
            parameters: entries.parameter != NOTHING,
            out: Collect::default(),
        };
        walk_block(&mut walk, ctx.pools, program);
        let mut collect = walk.out;
        collect.starts.sort_unstable();
        mark_lost(&mut collect, ctx.elided);
        let units = followed(ctx, flow, tokens, &collect.declared);
        Locals {
            ctx,
            tokens,
            collect,
            units,
            entries,
        }
    }

    /// Solve one routine. `None` when the work bound was hit: nothing is
    /// known then.
    pub(super) fn solve<'s>(
        &'s self,
        cfg: &'s Cfg,
        value_of: &'s ValueOf<'s>,
    ) -> Option<Solved<'s, 'a, 'c>> {
        let names = self.units.get(&cfg.id()).map_or(&[][..], Vec::as_slice);
        let index: FxHashMap<&str, usize> = names
            .iter()
            .enumerate()
            .map(|(i, local)| (local.name.as_str(), i))
            .collect();
        let mut start: Vec<SourceId> = names
            .iter()
            .map(|local| {
                if local.parameter {
                    self.entries.parameter
                } else {
                    NOTHING
                }
            })
            .collect();
        // A caller can have redirected any stream.
        start.resize(start.len() + 1 + self.collect.streams.len(), NOTHING);
        let problem = Problem {
            locals: self,
            value_of,
            index,
            start,
        };
        let limits = Limits {
            visits: default_budget(cfg),
            work: SOLVE_WORK_MAX,
        };
        let solution = solve_bounded(cfg, &problem, limits).ok()?;
        Some(Solved {
            problem,
            solution,
            cfg,
        })
    }

    fn statement(&self, cfg: &Cfg, node: NodeIx) -> Option<&Stmt> {
        let id = cfg.node(node).stmt?;
        self.collect.statements.get(&id)
    }

    /// The tokens of a statement up to the first statement that it holds.
    fn head(&self, span: Span) -> &'a [Token] {
        let next = self.collect.starts.partition_point(|&s| s <= span.start);
        let end = self
            .collect
            .starts
            .get(next)
            .map_or(span.end, |&s| s.min(span.end));
        let from = self.tokens.partition_point(|t| t.start < span.start);
        let to = self.tokens.partition_point(|t| t.start < end);
        &self.tokens[from..to.max(from)]
    }
}

/// Mark the statements next to each offset of `lost`, which is sorted. A fact
/// holds only when every path gives it, so ending it next to the lost text ends
/// it for what follows, also where a `RETURN` or a loop stands between.
fn mark_lost(collect: &mut Collect, lost: &[u32]) {
    if lost.is_empty() {
        return;
    }
    let starts = &collect.starts;
    let lost_from = |from: u32, before: u32| {
        let first = lost.partition_point(|&at| at < from);
        lost.get(first).is_some_and(|&at| at < before)
    };
    for stmt in collect.statements.values_mut() {
        let Span { start, end } = stmt.span;
        let previous = starts.partition_point(|&s| s < start);
        let previous = previous.checked_sub(1).map(|i| starts[i]);
        let next = starts.get(starts.partition_point(|&s| s <= start));
        let next = next.copied().unwrap_or(u32::MAX);
        let head_end = next.min(end);
        stmt.lost_before = lost_from(previous.map_or(0, |p| p.saturating_add(1)), head_end);
        stmt.lost_after = lost_from(start.saturating_add(1), next.saturating_add(1));
    }
}

/// Where each stretch of text with one innermost routine starts, ascending.
/// Routines nest or are apart.
fn stretches_of(flow: &FileFlow) -> Vec<(u32, Option<UnitId>)> {
    let mut spans: Vec<(Span, UnitId)> = flow
        .units()
        .iter()
        .map(|cfg| (cfg.unit().span, cfg.id()))
        .collect();
    spans.sort_by_key(|(span, _)| (span.start, u32::MAX - span.end));
    let mut out = Vec::with_capacity(2 * spans.len());
    let mut open: Vec<(u32, UnitId)> = Vec::new();
    let close_up_to = |at: u32, open: &mut Vec<(u32, UnitId)>, out: &mut Vec<_>| {
        while let Some(&(end, _)) = open.last()
            && end <= at
        {
            open.pop();
            out.push((end, open.last().map(|&(_, unit)| unit)));
        }
    };
    for &(span, unit) in &spans {
        close_up_to(span.start, &mut open, &mut out);
        open.push((span.end, unit));
        out.push((span.start, Some(unit)));
    }
    close_up_to(u32::MAX, &mut open, &mut out);
    out
}

/// The variables that each routine declares, where every routine that names
/// one declares its own.
fn followed(
    ctx: &AnalysisContext,
    flow: &FileFlow,
    tokens: &[Token],
    declared: &[Declared],
) -> FxHashMap<UnitId, Vec<Followed>> {
    let stretches = stretches_of(flow);
    let unit_at = |at: u32| {
        let before = stretches.partition_point(|&(start, _)| {
            oxabl_common::test_tally::count("local_values.unit_search");
            start <= at
        });
        stretches.get(before.checked_sub(1)?)?.1
    };
    // For each name: the routines that declare it, and whether as a parameter.
    let mut owners: FxHashMap<&str, FxHashMap<Option<UnitId>, bool>> = FxHashMap::default();
    for one in declared {
        let units = owners.entry(one.name.as_str()).or_default();
        units.insert(unit_at(one.at.start), one.parameter);
    }
    let mut shared: FxHashSet<&str> = FxHashSet::default();
    let mut folded = String::new();
    for token in tokens {
        if matches!(token.kind, Kind::Comment | Kind::StringLiteral) {
            continue;
        }
        folded.clear();
        folded.push_str(
            ctx.source
                .get(token.start as usize..token.end as usize)
                .unwrap_or_default(),
        );
        folded.make_ascii_lowercase();
        if let Some((name, units)) = owners.get_key_value(folded.as_str())
            && !units.contains_key(&unit_at(token.start))
        {
            shared.insert(name);
        }
    }
    let mut out: FxHashMap<UnitId, Vec<Followed>> = FxHashMap::default();
    for (name, units) in owners.iter().filter(|(name, _)| !shared.contains(*name)) {
        for (unit, &parameter) in units {
            let Some(unit) = unit else {
                continue;
            };
            let names = out.entry(*unit).or_default();
            if names.len() < LOCALS_PER_UNIT_MAX {
                names.push(Followed {
                    name: name.to_string(),
                    parameter,
                });
            }
        }
    }
    out
}

/// One slot for each followed variable, then one for each stream.
struct Problem<'s, 'a, 'c> {
    locals: &'s Locals<'a, 'c>,
    value_of: &'s ValueOf<'s>,
    index: FxHashMap<&'s str, usize>,
    /// The facts at the start of the routine.
    start: Vec<SourceId>,
}

/// The facts before each node of one routine.
pub(super) struct Solved<'s, 'a, 'c> {
    problem: Problem<'s, 'a, 'c>,
    solution: Solution<Vec<SourceId>>,
    cfg: &'s Cfg,
}

impl Solved<'_, '_, '_> {
    /// The source that the variable `name` holds just before `node`.
    pub(super) fn held(&self, node: NodeIx, name: &str) -> SourceId {
        if self.lost_before(node) {
            return NOTHING;
        }
        self.problem.held(self.solution.before(node), name)
    }

    fn lost_before(&self, node: NodeIx) -> bool {
        let stmt = self.problem.locals.statement(self.cfg, node);
        stmt.is_some_and(|s| s.lost_before)
    }

    /// Whether the unnamed output goes to a file or a program just before
    /// `node`, on every path.
    pub(super) fn redirected(&self, node: NodeIx) -> bool {
        self.goes_to(node, 0, TO_FILE)
    }

    /// Whether `stream` (`None` for the unnamed one) goes to the terminal
    /// just before `node`, on every path.
    pub(super) fn on_terminal(&self, node: NodeIx, stream: Option<&str>) -> bool {
        let streams = &self.problem.locals.collect.streams;
        let slot = match stream {
            None => Some(0),
            Some(name) => streams
                .iter()
                .position(|s| s.eq_ignore_ascii_case(name))
                .map(|at| at + 1),
        };
        slot.is_some_and(|slot| self.goes_to(node, slot, TO_TERMINAL))
    }

    fn goes_to(&self, node: NodeIx, slot: usize, to: SourceId) -> bool {
        let at = self.problem.index.len() + slot;
        !self.lost_before(node) && self.solution.before(node).get(at) == Some(&to)
    }
}

impl Problem<'_, '_, '_> {
    /// The slot of a followed variable, in any letter case.
    fn slot_of(&self, name: &str) -> Option<usize> {
        let found = if name.bytes().any(|b| b.is_ascii_uppercase()) {
            self.index.get(name.to_ascii_lowercase().as_str())
        } else {
            self.index.get(name)
        };
        found.copied()
    }

    fn held(&self, fact: &[SourceId], name: &str) -> SourceId {
        match self.slot_of(name) {
            Some(i) if fact[i] != UNREACHED => fact[i],
            _ => NOTHING,
        }
    }

    fn slot(&self, token: &Token) -> Option<usize> {
        let source = self.locals.ctx.source;
        self.slot_of(source.get(token.start as usize..token.end as usize)?)
    }

    fn assign(&self, target: ExprId, value: ExprId, conditional: bool, fact: &mut [SourceId]) {
        let pools = self.locals.ctx.pools;
        let target = pools.expr(target);
        if let ExpressionKind::Identifier(name) = &target.kind {
            if let Some(i) = self.slot_of(pools.name(name.name)) {
                let held = (self.value_of)(value, &|name| self.held(fact, name));
                fact[i] = if conditional { fact[i].min(held) } else { held };
            }
            return;
        }
        // `ENTRY(1, v) = x` and the like change a part of `v`.
        let tokens = self.locals.tokens;
        let from = tokens.partition_point(|t| t.start < target.span.start);
        for token in tokens[from..]
            .iter()
            .take_while(|t| t.start < target.span.end)
        {
            if let Some(i) = self.slot(token) {
                fact[i] = NOTHING;
            }
        }
    }

    /// End what each variable that `tokens` name holds.
    fn end_named(&self, tokens: &[Token], fact: &mut [SourceId]) {
        for token in tokens {
            if let Some(i) = self.slot(token) {
                fact[i] = NOTHING;
            }
        }
    }

    fn step(&self, stmt: &Stmt, is_end: bool, fact: &mut [SourceId]) {
        if is_end {
            return;
        }
        let head = self.locals.head(stmt.span);
        let streams = self.index.len();
        match &stmt.shape {
            Shape::Assign(pairs) => {
                // The `WHEN` of a pair is not in the tree.
                let conditional = head.iter().any(|t| t.kind == Kind::When);
                for &(target, value) in pairs {
                    self.assign(target, value, conditional, fact);
                }
            }
            Shape::Reads(writes) => {
                for name in writes {
                    if let Some(i) = self.slot_of(name) {
                        fact[i] = NOTHING;
                    }
                }
            }
            Shape::Input(targets) => {
                self.end_named(head, fact);
                for name in targets {
                    if let Some(i) = self.slot_of(name) {
                        fact[i] = self.locals.entries.screen;
                    }
                }
            }
            Shape::ScreenAssign => {
                for token in head {
                    if let Some(i) = self.slot(token) {
                        fact[i] = self.locals.entries.screen;
                    }
                }
            }
            Shape::Redirect { slot, to } => fact[streams + slot] = *to,
            Shape::Call => fact[streams..].fill(NOTHING),
            Shape::Event => {
                self.end_named(head, fact);
                fact[streams..].fill(NOTHING);
            }
            Shape::Other => self.end_named(head, fact),
        }
        // An `OUTPUT` argument of any call writes the variable.
        let mut passes = false;
        for token in head.iter().filter(|t| t.kind != Kind::Comment) {
            if passes && let Some(i) = self.slot(token) {
                fact[i] = NOTHING;
            }
            passes = matches!(token.kind, Kind::Output | Kind::InputOutput);
        }
    }
}

impl Analysis for Problem<'_, '_, '_> {
    type Fact = Vec<SourceId>;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _cfg: &Cfg) -> Self::Fact {
        vec![UNREACHED; self.start.len()]
    }

    fn boundary(&self, _cfg: &Cfg) -> Self::Fact {
        self.start.clone()
    }

    fn join(&self, acc: &mut Self::Fact, other: &Self::Fact) {
        let locals = self.index.len();
        for (at, (a, &b)) in acc.iter_mut().zip(other).enumerate() {
            // Two sources are both sources, but a stream that goes two ways
            // goes to neither.
            if at < locals || *a == UNREACHED || b == UNREACHED {
                *a = (*a).min(b);
            } else if *a != b {
                *a = NOTHING;
            }
        }
    }

    fn transfer(&self, cfg: &Cfg, node: NodeIx, fact: &mut Self::Fact) {
        if let Some(stmt) = self.locals.statement(cfg, node) {
            let is_end = !matches!(cfg.node(node).kind, NodeKind::Stmt | NodeKind::Head);
            if stmt.lost_before {
                fact.fill(NOTHING);
            }
            self.step(stmt, is_end, fact);
            if stmt.lost_after {
                fact.fill(NOTHING);
            }
        }
    }

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut Self::Fact) {
        let before = matches!(edge.kind, EdgeKind::Raise(_)).then(|| fact.clone());
        self.transfer(cfg, node, fact);
        // A statement that raised may not have stored its value.
        if let Some(before) = before {
            self.join(fact, &before);
        }
    }

    fn fact_cost(&self, fact: &Self::Fact) -> usize {
        fact.len()
    }
}
