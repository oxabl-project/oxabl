//! `condition-always-false` lint (DB010), group `strict.access`.
//!
//! Fires on an `IF` or `WHILE` condition that no run can make true: a test of
//! `AVAILABLE` for a buffer that every path released, or a `FALSE` written by
//! hand.
//!
//! # Why
//!
//! The code the condition guards never runs, and the reads that lead to it
//! still cost. A `FIND` followed by `RELEASE` and a test of the record is a read
//! whose answer is thrown away.
//!
//! ```abl
//! CLASS Lines:
//!     METHOD PUBLIC INTEGER firstLine():
//!         DEFINE BUFFER bLine FOR OrderLine.
//!         FIND FIRST bLine NO-LOCK NO-ERROR.
//!         RELEASE bLine.
//!         IF AVAILABLE bLine THEN RETURN bLine.LineNum.
//!         RETURN 0.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! Fixed: the record is tested while the buffer still holds it.
//!
//! ```abl
//! CLASS Lines:
//!     METHOD PUBLIC INTEGER firstLine():
//!         DEFINE BUFFER bLine FOR OrderLine.
//!         FIND FIRST bLine NO-LOCK NO-ERROR.
//!         IF AVAILABLE bLine THEN RETURN bLine.LineNum.
//!         RETURN 0.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! The whole condition is false. `AND`, `OR` and `NOT` are followed; any part
//! other than a logical literal or an `AVAILABLE` test is unknown. One finding
//! for each condition.
//!
//! Not reported:
//!
//! - a condition that is always true;
//! - a `TRUE`, `FALSE`, `YES` or `NO` that a `{&name}` or an include argument
//!   gives, or that stands in a branch of an `&IF`: it is a build choice, not a
//!   defect;
//! - a condition that holds a reference with no value, or an `&IF` or `&ENDIF`:
//!   another build can have other text there;
//! - `AVAILABLE` after `RELEASE ... NO-ERROR` or `DELETE`, which can fail;
//! - a buffer that some path to the test did not release, or names again after
//!   the release (a `FIND`, a `FOR`, `CREATE`, an argument, any field);
//! - a buffer of the file that other routines can use, after a call, an object
//!   or handle member, an input statement or an `UNDO`;
//! - a buffer that a query, a data source, a buffer handle, a trigger or a
//!   property accessor can move;
//! - a released buffer in a file the scope analysis cannot judge: a recovered
//!   parse, an unexpanded include, or a file past its work budget.

use oxabl_ast::{AstPools, ExprId, ExpressionKind, Literal, NodeId, Span, StmtList};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_flow::{
    Cfg, Edge, EdgeKind, NodeIx, NodeKind, UnitId, UnitKind,
    dataflow::{Analysis, Direction, default_budget, solve_within},
};
use oxabl_lexer::{Kind, Token};
use oxabl_scope::{BufferId, BufferKind, FileScopes};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::DB010;
use super::handle_support::warning;
use super::lock_support::not_judged;
use super::record_state::{
    Event, Followed, MAX_CONDITION_DEPTH, Records, Shape, Statements, available_argument,
    buffer_at, events, moved_elsewhere,
};
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "condition-always-false";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "An IF or WHILE condition that is never true: AVAILABLE after RELEASE, or a literal FALSE";

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check_shared(program, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    let statements = shared.statements(program, ctx);
    let mut out = literal(ctx, statements, shared);
    let releases: Vec<(NodeId, Span)> = statements
        .shapes()
        .filter_map(|(id, shape)| match shape {
            Shape::Release {
                buffer,
                no_error: false,
            } => Some((id, buffer)),
            _ => None,
        })
        .collect();
    if !releases.is_empty() {
        released(program, ctx, shared, &releases, &mut out);
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// The condition of an `IF` or `WHILE`.
fn condition_of(shape: Shape) -> Option<ExprId> {
    match shape {
        Shape::If { condition, .. } | Shape::While(condition) => Some(condition),
        _ => None,
    }
}

/// The conditions that are false whatever the database holds.
fn literal(
    ctx: &AnalysisContext,
    statements: &Statements,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    statements
        .shapes()
        .filter_map(|(_, shape)| condition_of(shape))
        .filter_map(|condition| {
            let span = ctx.pools.expr(condition).span;
            let false_alone = value(ctx, condition, &|_| false) == Some(false);
            (false_alone && !cut_by_preprocessor(ctx, shared.tokens(ctx), span)).then(|| {
                warning(
                    ctx,
                    DB010,
                    "this condition is always false".to_string(),
                    "The code it guards never runs. Remove it, or make the switch a \
                     preprocessor name."
                        .to_string(),
                    span,
                )
            })
        })
        .collect()
}

/// Whether the condition at `span` may not be all that was written: a reference
/// that gave no text, or an `&IF` chain, stands in it or between it and the
/// words around it.
fn cut_by_preprocessor(ctx: &AnalysisContext, tokens: &[Token], span: Span) -> bool {
    let before = tokens.partition_point(|t| t.start < span.start);
    let after = tokens.partition_point(|t| t.start < span.end);
    let from = before.checked_sub(1).map_or(0, |i| tokens[i].end);
    let to = tokens.get(after).map_or(u32::MAX, |t| t.start);
    if ctx
        .build_choices
        .is_some_and(|c| c.chain_between(from.saturating_sub(1), to))
    {
        return true;
    }
    [ctx.elided, ctx.elided_includes].iter().any(|offsets| {
        let at = offsets.partition_point(|&o| o < from);
        offsets.get(at).is_some_and(|&o| o <= to)
    })
}

/// The value of a condition, when literals and the buffers that hold no record
/// decide it. `absent` says whether the buffer named at a span holds none.
fn value(ctx: &AnalysisContext, condition: ExprId, absent: &dyn Fn(Span) -> bool) -> Option<bool> {
    fn of(
        ctx: &AnalysisContext,
        pools: &AstPools,
        condition: ExprId,
        absent: &dyn Fn(Span) -> bool,
        depth: u8,
    ) -> Option<bool> {
        let depth = depth.checked_sub(1)?;
        let expr = pools.expr(condition);
        let sub = |e| of(ctx, pools, e, absent, depth);
        match &expr.kind {
            ExpressionKind::Literal(Literal::Boolean(b)) => {
                let chosen = ctx.build_choices.is_some_and(|c| c.chosen(expr.span.start));
                (!chosen).then_some(b.value)
            }
            ExpressionKind::Not(inner) => sub(*inner).map(|v| !v),
            ExpressionKind::And(l, r) => match (sub(*l), sub(*r)) {
                (Some(false), _) | (_, Some(false)) => Some(false),
                (Some(true), Some(true)) => Some(true),
                _ => None,
            },
            ExpressionKind::Or(l, r) => match (sub(*l), sub(*r)) {
                (Some(true), _) | (_, Some(true)) => Some(true),
                (Some(false), Some(false)) => Some(false),
                _ => None,
            },
            ExpressionKind::FunctionCall { .. } => available_argument(pools, condition)
                .filter(|&buffer| absent(buffer))
                .map(|_| false),
            _ => None,
        }
    }
    of(ctx, ctx.pools, condition, absent, MAX_CONDITION_DEPTH)
}

/// The conditions that are false because every path released a buffer.
fn released(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
    releases: &[(NodeId, Span)],
    out: &mut Vec<Diagnostic>,
) {
    let scopes = shared.scopes(program, ctx);
    if not_judged(scopes, ctx) {
        return;
    }
    let statements = shared.statements(program, ctx);
    let tokens = shared.tokens(ctx);
    let elsewhere = moved_elsewhere(ctx, tokens, scopes);
    let named: Vec<BufferId> = releases
        .iter()
        .filter_map(|&(_, at)| buffer_at(scopes, at.start))
        .collect();
    let followed = Followed::new(scopes, |id| {
        named.contains(&id) && !elsewhere[id.index()] && !scopes.buffer(id).unread
    });
    if followed.ids.is_empty() {
        return;
    }
    let calls = shared.calls(program, ctx);
    let file = File {
        ctx,
        scopes,
        tokens,
        statements,
        runs_code: code_points(ctx.source, tokens, calls.sites.iter().map(|s| s.at.start)),
        followed,
    };
    let flow = shared.flow(program, ctx);
    let mut verdicts = Verdicts::default();
    for unit in scopes.units() {
        let cfg = flow.unit(unit.unit);
        if cfg
            .nodes()
            .any(|(_, n)| n.stmt.is_some_and(|s| releases.iter().any(|r| r.0 == s)))
        {
            file.judge(cfg, unit.unit, unit.kind, &mut verdicts);
        }
    }
    for stmt in verdicts.open {
        verdicts.conditions.remove(&stmt);
    }
    for (condition, unit, buffer) in verdicts.conditions.into_values() {
        out.extend(file.finding(condition, unit, buffer, releases));
    }
}

/// Whether each condition is false at every node that evaluates it.
#[derive(Default)]
struct Verdicts {
    conditions: FxHashMap<NodeId, (ExprId, UnitId, BufferId)>,
    /// Some node can find the condition true.
    open: Vec<NodeId>,
}

impl File<'_> {
    /// Add what the nodes of one routine say about its conditions.
    fn judge(&self, cfg: &Cfg, unit: UnitId, kind: UnitKind, verdicts: &mut Verdicts) {
        let (ctx, scopes) = (self.ctx, self.scopes);
        let events = events(
            &Records {
                ctx,
                scopes,
                tokens: self.tokens,
                followed: &self.followed,
                statements: self.statements,
            },
            cfg,
        );
        let analysis = Released {
            events: &events,
            steps: steps(self, cfg, unit, kind, &events),
        };
        let Ok(solution) = solve_within(cfg, &analysis, default_budget(cfg)) else {
            return;
        };
        let reachable = cfg.reachable();
        for (n, node) in cfg.nodes() {
            if !reachable.contains(n.index())
                || !matches!(node.kind, NodeKind::Stmt | NodeKind::Head)
            {
                continue;
            }
            let Some(stmt) = node.stmt else { continue };
            let Some(condition) = self.statements.shape(stmt).and_then(condition_of) else {
                continue;
            };
            let state = *solution.before(n) & !analysis.steps[n.index()].before;
            let gone = |at: Span| {
                buffer_at(scopes, at.start).filter(|&b| state & self.followed.bit(b) != 0)
            };
            let always = value(ctx, condition, &|at| gone(at).is_some()) == Some(false)
                && value(ctx, condition, &|_| false) != Some(false);
            let used = always
                .then(|| released_buffer(ctx, condition, &gone))
                .flatten();
            match used {
                Some(buffer) => {
                    verdicts.conditions.insert(stmt, (condition, unit, buffer));
                }
                None => verdicts.open.push(stmt),
            }
        }
    }

    fn finding(
        &self,
        condition: ExprId,
        unit: UnitId,
        buffer: BufferId,
        releases: &[(NodeId, Span)],
    ) -> Option<Diagnostic> {
        let (ctx, scopes) = (self.ctx, self.scopes);
        let span = ctx.pools.expr(condition).span;
        if cut_by_preprocessor(ctx, self.tokens, span) {
            return None;
        }
        let released = scopes.buffer(buffer);
        let (name, label) = (&released.name, released.label());
        let mut d = warning(
            ctx,
            DB010,
            format!("`{label}` was released, so AVAILABLE is always false"),
            "The code it guards never runs. Remove it, or test the record before the \
             RELEASE."
                .to_string(),
            span,
        )
        .unless_skipped_text_holds(name.clone());
        let unit = scopes.unit(unit).span;
        let release = releases
            .iter()
            .map(|r| r.1)
            .filter(|at| {
                unit.start <= at.start
                    && at.start < unit.end
                    && buffer_at(scopes, at.start) == Some(buffer)
            })
            .max_by_key(|at| (at.start < span.start, at.start));
        if let Some(release) = release {
            d.labels.push(Label {
                span: file_span(ctx, release),
                message: "released here".to_string(),
            });
        }
        Some(d)
    }
}

/// The first released buffer that an `AVAILABLE` test of the condition names.
fn released_buffer(
    ctx: &AnalysisContext,
    condition: ExprId,
    released: &dyn Fn(Span) -> Option<BufferId>,
) -> Option<BufferId> {
    let mut stack = vec![condition];
    // A condition has no more operators than the value of it follows.
    for _ in 0..usize::from(MAX_CONDITION_DEPTH) * 4 {
        let next = stack.pop()?;
        match &ctx.pools.expr(next).kind {
            ExpressionKind::Not(inner) => stack.push(*inner),
            ExpressionKind::And(l, r) | ExpressionKind::Or(l, r) => stack.extend([*r, *l]),
            _ => {
                if let Some(found) = available_argument(ctx.pools, next).and_then(released) {
                    return Some(found);
                }
            }
        }
    }
    None
}

/// Where the text may run code that no statement of the routine shows: a call,
/// an event, an input statement, or a member of an object or a handle. Sorted.
fn code_points(source: &str, tokens: &[Token], calls: impl Iterator<Item = u32>) -> Vec<u32> {
    let mut points: Vec<u32> = calls.collect();
    points.extend(tokens.iter().filter_map(|t| {
        let runs = match t.kind {
            Kind::Run
            | Kind::Publish
            | Kind::Apply
            | Kind::WaitFor
            | Kind::Process
            | Kind::DynamicInvoke
            | Kind::DynamicFunction
            | Kind::New
            | Kind::Update
            | Kind::Set
            | Kind::PromptFor => true,
            // `h:member`, not the colon that ends a block header.
            Kind::Colon => source[t.end as usize..]
                .chars()
                .next()
                .is_some_and(|c| !c.is_whitespace()),
            _ => t.slice(source).eq_ignore_ascii_case("super"),
        };
        runs.then_some(t.start)
    }));
    points.sort_unstable();
    points
}

/// What one node does to the released buffers.
#[derive(Clone, Copy, Default)]
struct Step {
    /// Forgotten before the node evaluates its condition.
    before: u64,
    /// Forgotten when the node is done.
    after: u64,
    /// Released when the node is done without an error.
    release: u64,
}

/// What [`steps`] reads for every routine of a file.
struct File<'a> {
    ctx: &'a AnalysisContext<'a>,
    scopes: &'a FileScopes,
    tokens: &'a [Token],
    followed: Followed,
    statements: &'a Statements,
    runs_code: Vec<u32>,
}

fn steps(file: &File, cfg: &Cfg, unit: UnitId, kind: UnitKind, events: &[Event]) -> Vec<Step> {
    let File {
        ctx: _,
        scopes,
        tokens,
        ref followed,
        statements,
        ref runs_code,
    } = *file;
    // A buffer this routine defines is its own; every other one can be moved
    // by code that the routine calls.
    let shared = followed
        .ids
        .iter()
        .filter(|&&id| {
            let buffer = scopes.buffer(id);
            !(buffer.kind == BufferKind::Defined && buffer.owner == unit && kind != UnitKind::Main)
        })
        .fold(0, |mask, &id| mask | followed.bit(id));
    let mut steps = vec![Step::default(); cfg.node_count()];
    for (n, node) in cfg.nodes() {
        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) {
            continue;
        }
        let event = &events[n.index()];
        let step = &mut steps[n.index()];
        let at = runs_code.partition_point(|&p| p < node.span.start);
        if runs_code.get(at).is_some_and(|&p| p < node.span.end) {
            step.before = shared;
        }
        step.before |= event.escapes;
        let used = event.uses.iter().fold(0, |a, u| a | u.buffer);
        step.after = step.before | event.positions | event.continues | (used & !event.tested);
        let first = tokens.partition_point(|t| t.start < node.span.start);
        if tokens.get(first).is_some_and(|t| t.kind == Kind::Undo) {
            step.after = u64::MAX;
        }
        if let Some(Shape::Release {
            buffer,
            no_error: false,
        }) = node.stmt.and_then(|s| statements.shape(s))
        {
            step.release = buffer_at(scopes, buffer.start).map_or(0, |b| followed.bit(b));
            step.after &= !step.release;
        }
    }
    steps
}

/// The buffers that every path to a node has released.
struct Released<'a> {
    events: &'a [Event],
    steps: Vec<Step>,
}

impl Analysis for Released<'_> {
    type Fact = u64;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _: &Cfg) -> u64 {
        u64::MAX
    }

    fn boundary(&self, _: &Cfg) -> u64 {
        0
    }

    fn join(&self, acc: &mut u64, other: &u64) {
        *acc &= *other;
    }

    fn transfer(&self, _: &Cfg, node: NodeIx, fact: &mut u64) {
        debug_assert_eq!(self.events.len(), self.steps.len());
        *fact &= !self.steps[node.index()].after;
    }

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut u64) {
        self.transfer(cfg, node, fact);
        // An error leaves by another kind of edge, with the record still held.
        if matches!(
            edge.kind,
            EdgeKind::Normal | EdgeKind::LoopBack | EdgeKind::LoopDone
        ) {
            *fact |= self.steps[node.index()].release;
        }
    }
}
