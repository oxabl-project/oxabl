//! The class default buffers of a class file: the routine that positions each
//! one, and what a call of a method of the class does to it.
//! `class-buffer-moved` (DB008) and `class-buffer-unpositioned` (DB009) read
//! it. A buffer is followed when it is the default buffer of a database table
//! and nothing but the statements of the class's methods can move it.

use oxabl_ast::{Span, StatementKind, StmtList};
use oxabl_flow::{
    Cfg, Edge, NodeIx, NodeKind, UnitId, UnitKind,
    dataflow::{Analysis, Direction, default_budget, solve_within},
};
use oxabl_index::calls::{CallTarget, FileCalls};
use oxabl_lexer::{Kind, Lexer, Token};
use oxabl_scope::{BufferId, BufferKind, FileScopes, ReadKind, Table};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::lock_support::not_judged;
use super::record_state::{Event, Followed, Shape, Statements, Use, emptied_on, events};

/// Levels of calls that a positioning is followed through.
const MAX_DEPTH: usize = 16;
/// Calls of one routine that move one buffer, which the fact can name.
const MAX_CALLS: usize = 63;

pub(crate) struct ClassBuffers {
    statements: Statements,
    followed: Followed,
    routines: Vec<Routine>,
    methods: Vec<Method>,
    /// Buffers that an `OVERRIDE` method of a subclass positions: code of a
    /// superclass can then position them at any call.
    called_back: u64,
}

struct Routine {
    unit: UnitId,
    kind: UnitKind,
    method: Option<usize>,
    overrides: bool,
    events: Vec<Event>,
    /// Calls of methods of the class, in source order.
    calls: Vec<Call>,
}

#[derive(Clone, Copy)]
struct Call {
    node: NodeIx,
    method: usize,
    at: Span,
}

#[derive(Default)]
struct Method {
    name: String,
    /// Buffers a call may leave with another record than the caller's.
    moves: u64,
    /// Buffers a call may position at all, a load of an empty buffer included.
    touches: u64,
    /// Where each buffer of `moves` is positioned, by bit.
    moved_at: FxHashMap<u8, Span>,
}

/// A read or write of a record that a call of a method of the class moved.
pub(crate) struct Moved {
    pub buffer: BufferId,
    pub method: String,
    pub at: Span,
    pub written: bool,
    pub call: Span,
    pub positioned: Span,
}

/// A read of a record before the method positions it.
pub(crate) struct Unpositioned {
    pub buffer: BufferId,
    pub at: Span,
    pub tested: bool,
    pub positioned: Span,
}

impl ClassBuffers {
    /// `None` for a file that is no class, that is not judged, or that has no
    /// buffer to follow.
    pub(crate) fn of(
        program: StmtList,
        ctx: &AnalysisContext,
        shared: &crate::RunShared,
    ) -> Option<ClassBuffers> {
        let class = ctx.pools.stmt_iter(program).find_map(|s| match &s.kind {
            StatementKind::Class { inherits, .. } => Some(inherits.is_some()),
            _ => None,
        })?;
        let scopes = shared.scopes(program, ctx);
        if not_judged(scopes, ctx) {
            return None;
        }
        let tokens = shared.tokens(ctx);
        let followed = followed(ctx, scopes, tokens);
        if followed.ids.is_empty() {
            return None;
        }
        let flow = shared.flow(program, ctx);
        let statements = Statements::new(program, ctx.pools, scopes);
        let mut methods: Vec<Method> = Vec::new();
        let mut by_name: FxHashMap<String, usize> = FxHashMap::default();
        let mut routines = Vec::new();
        for unit in scopes.units() {
            if !matches!(
                unit.kind,
                UnitKind::Method | UnitKind::Constructor | UnitKind::Destructor
            ) {
                continue;
            }
            let method = unit
                .name
                .as_ref()
                .filter(|_| unit.kind == UnitKind::Method)
                .map(|name| {
                    *by_name.entry(name.to_ascii_lowercase()).or_insert_with(|| {
                        methods.push(Method {
                            name: name.clone(),
                            ..Method::default()
                        });
                        methods.len() - 1
                    })
                });
            let cfg = flow.unit(unit.unit);
            routines.push(Routine {
                unit: unit.unit,
                kind: unit.kind,
                method,
                overrides: header_has(ctx.source, unit.span, Kind::Override),
                events: events(ctx, scopes, tokens, cfg, &followed, &statements),
                calls: Vec::new(),
            });
        }
        place_calls(
            ctx,
            scopes,
            shared.calls(program, ctx),
            tokens,
            flow,
            &by_name,
            &mut routines,
        );
        let mut out = ClassBuffers {
            statements,
            followed,
            routines,
            methods,
            called_back: 0,
        };
        out.summarize(flow)?;
        if class {
            out.called_back = out
                .routines
                .iter()
                .filter(|r| r.overrides)
                .filter_map(|r| r.method)
                .fold(0, |mask, m| mask | out.methods[m].touches);
        }
        Some(out)
    }

    /// Follow each method's positions through the calls between methods.
    fn summarize(&mut self, flow: &oxabl_flow::FileFlow) -> Option<()> {
        let mut holding = Vec::with_capacity(self.routines.len());
        for routine in &self.routines {
            let cfg = flow.unit(routine.unit);
            let analysis = Holding {
                events: &routine.events,
            };
            let solution = solve_within(cfg, &analysis, default_budget(cfg)).ok()?;
            holding.push(
                cfg.nodes()
                    .map(|(n, _)| *solution.before(n))
                    .collect::<Vec<u64>>(),
            );
        }
        for _ in 0..MAX_DEPTH {
            let mut changed = false;
            for (routine, holding) in self.routines.iter().zip(&holding) {
                let Some(m) = routine.method else { continue };
                let cfg = flow.unit(routine.unit);
                let mut touches = 0;
                let mut moves = Vec::new();
                let remembered = routine.events.iter().fold(0, |a, e| a | e.remembered);
                for (n, node) in cfg.nodes() {
                    let event = &routine.events[n.index()];
                    let direct = event.positions | event.drops;
                    touches |= direct;
                    moves.push((direct & holding[n.index()], Err(node.span)));
                }
                for call in &routine.calls {
                    let callee = &self.methods[call.method];
                    touches |= callee.touches;
                    moves.push((callee.moves & holding[call.node.index()], Ok(call.method)));
                }
                for (mask, from) in moves {
                    for bit in bits(mask & !remembered & !self.methods[m].moves) {
                        let at = match from {
                            Ok(callee) => self.methods[callee].moved_at.get(&bit).copied(),
                            Err(span) => Some(span),
                        };
                        let Some(at) = at else { continue };
                        self.methods[m].moves |= 1 << bit;
                        self.methods[m].moved_at.insert(bit, at);
                        changed = true;
                    }
                }
                changed |= touches & !self.methods[m].touches != 0;
                self.methods[m].touches |= touches;
            }
            if !changed {
                break;
            }
        }
        Some(())
    }

    /// The reads and writes, in a method that positioned a buffer, of the
    /// record a later call of a method of the class put there.
    pub(crate) fn moved(&self, flow: &oxabl_flow::FileFlow) -> Vec<Moved> {
        let mut found = Vec::new();
        for routine in &self.routines {
            let own = routine.events.iter().fold(0, |a, e| a | e.positions);
            let called = routine
                .calls
                .iter()
                .fold(0, |a, c| a | self.methods[c.method].moves);
            for bit in bits(own & called) {
                self.moved_in(routine, flow.unit(routine.unit), bit, &mut found);
            }
        }
        found
    }

    fn moved_in(&self, routine: &Routine, cfg: &Cfg, bit: u8, found: &mut Vec<Moved>) {
        let mask = 1 << bit;
        let calls: Vec<Call> = routine
            .calls
            .iter()
            .filter(|c| self.methods[c.method].moves & mask != 0)
            .take(MAX_CALLS)
            .copied()
            .collect();
        let analysis = State {
            events: &routine.events,
            calls: &calls,
            mask,
        };
        let Ok(solution) = solve_within(cfg, &analysis, default_budget(cfg)) else {
            return;
        };
        let mut reported = 0u64;
        let mut seen: Vec<Moved> = Vec::new();
        for (n, _) in cfg.nodes() {
            let event = &routine.events[n.index()];
            // A test of `AVAILABLE` reads what the call left on purpose.
            if event.tested & mask != 0 {
                continue;
            }
            let before = *solution.before(n);
            let after = analysis.after_calls(n, before);
            for u in event.uses.iter().filter(|u| u.buffer == mask) {
                let state = if u.written_last { after } else { before };
                if state >> 1 == 0 {
                    continue;
                }
                let index = (state >> 1).trailing_zeros() as usize;
                let call = calls[index];
                let method = &self.methods[call.method];
                let Some(&positioned) = method.moved_at.get(&bit) else {
                    continue;
                };
                seen.push(Moved {
                    buffer: self.followed.ids[bit as usize],
                    method: method.name.clone(),
                    at: u.at,
                    written: u.written_last,
                    call: call.at,
                    positioned,
                });
            }
        }
        // One finding for each call, at the first place in the text.
        seen.sort_by_key(|m| m.at.start);
        for moved in seen {
            let index = calls.partition_point(|c| c.at.start < moved.call.start);
            if reported & (1 << index) == 0 {
                reported |= 1 << index;
                found.push(moved);
            }
        }
    }

    /// The reads, in a method, of a record that no path of the method has
    /// positioned, and that another routine of the class positions.
    pub(crate) fn unpositioned(&self, flow: &oxabl_flow::FileFlow) -> Vec<Unpositioned> {
        let mut outside_constructors: FxHashMap<u8, Span> = FxHashMap::default();
        let mut positioned = Vec::with_capacity(self.routines.len());
        for routine in &self.routines {
            let cfg = flow.unit(routine.unit);
            if routine.kind != UnitKind::Constructor {
                for (n, node) in cfg.nodes() {
                    let event = &routine.events[n.index()];
                    for bit in bits(event.positions | event.drops) {
                        outside_constructors.entry(bit).or_insert(node.span);
                    }
                }
            }
            let analysis = Positioned {
                events: &routine.events,
                calls: &routine.calls,
                methods: &self.methods,
            };
            let Ok(solution) = solve_within(cfg, &analysis, default_budget(cfg)) else {
                return Vec::new();
            };
            positioned.push(
                cfg.nodes()
                    .map(|(n, _)| *solution.before(n))
                    .collect::<Vec<u64>>(),
            );
        }
        let supplied = self.supplied(&positioned);
        let mut found = Vec::new();
        for (routine, positioned) in self.routines.iter().zip(&positioned) {
            let (UnitKind::Method, Some(m)) = (routine.kind, routine.method) else {
                continue;
            };
            let cfg = flow.unit(routine.unit);
            let candidates = outside_constructors.keys().fold(0u64, |a, &b| a | (1 << b))
                & !supplied[m]
                & !self.called_back
                & !self.reused(routine, cfg);
            if candidates == 0 {
                continue;
            }
            let reachable = cfg.reachable();
            let mut reads: Vec<(Use, bool)> = Vec::new();
            for (n, _) in cfg.nodes() {
                if !reachable.contains(n.index()) {
                    continue;
                }
                let event = &routine.events[n.index()];
                let empty = candidates & !positioned[n.index()];
                for u in &event.uses {
                    if u.buffer & empty != 0 && !u.written_last {
                        reads.push((*u, event.tested & u.buffer != 0));
                    }
                }
            }
            reads.sort_by_key(|(u, _)| u.at.start);
            let mut reported = 0u64;
            for (u, tested) in reads {
                if reported & u.buffer != 0 {
                    continue;
                }
                reported |= u.buffer;
                let bit = u.buffer.trailing_zeros() as u8;
                found.push(Unpositioned {
                    buffer: self.followed.ids[bit as usize],
                    at: u.at,
                    tested,
                    positioned: outside_constructors[&bit],
                });
            }
        }
        found
    }

    /// The buffers of each method that every call of it from the class has
    /// positioned: the method is a helper that reads its caller's record.
    fn supplied(&self, positioned: &[Vec<u64>]) -> Vec<u64> {
        let mut supplied = vec![0u64; self.methods.len()];
        for _ in 0..MAX_DEPTH {
            let mut every: Vec<Option<u64>> = vec![None; self.methods.len()];
            for (routine, positioned) in self.routines.iter().zip(positioned) {
                let inherited = routine.method.map_or(0, |m| supplied[m]);
                for call in &routine.calls {
                    let held = positioned[call.node.index()] | inherited;
                    let slot = &mut every[call.method];
                    *slot = Some(slot.map_or(held, |a| a & held));
                }
            }
            let next: Vec<u64> = every.into_iter().map(|e| e.unwrap_or(0)).collect();
            if next == supplied {
                break;
            }
            supplied = next;
        }
        supplied
    }

    /// The buffers the routine reads on purpose as an earlier call left them:
    /// a condition tests `AVAILABLE` and its branches position the buffer, or
    /// a `FIND NEXT`, `PREV` or `CURRENT` starts from the record.
    fn reused(&self, routine: &Routine, cfg: &Cfg) -> u64 {
        let mut reused = routine.events.iter().fold(0, |a, e| a | e.continues);
        let tests: Vec<(Span, u64)> = cfg
            .nodes()
            .filter(|(n, node)| {
                routine.events[n.index()].tested != 0 && node.kind == NodeKind::Stmt
            })
            .filter_map(|(n, node)| match self.statements.shape(node.stmt?) {
                Some(Shape::If { whole, .. }) => Some((whole, routine.events[n.index()].tested)),
                _ => None,
            })
            .collect();
        for (span, tested) in tests {
            let inside = |at: Span| span.start <= at.start && at.end <= span.end;
            for (n, node) in cfg.nodes() {
                if inside(node.span) {
                    let event = &routine.events[n.index()];
                    reused |= tested & (event.positions | event.drops);
                }
            }
            for call in routine.calls.iter().filter(|c| inside(c.at)) {
                reused |= tested & self.methods[call.method].touches;
            }
        }
        reused
    }
}

/// The class default buffers of database tables that only the statements of the
/// methods move.
fn followed(ctx: &AnalysisContext, scopes: &FileScopes, tokens: &[Token]) -> Followed {
    let elsewhere = named_elsewhere(ctx.source, tokens);
    let mut queried = vec![false; scopes.buffers().len()];
    for read in scopes.reads() {
        if let Some(buffer) = read.buffer
            && (matches!(read.kind, ReadKind::OpenQuery | ReadKind::Get)
                || matches!(
                    scopes.unit(read.unit).kind,
                    UnitKind::Trigger | UnitKind::PropertyGet | UnitKind::PropertySet
                ))
        {
            queried[buffer.index()] = true;
        }
    }
    Followed::new(scopes, |id| {
        let buffer = scopes.buffer(id);
        buffer.kind == BufferKind::Default
            && matches!(buffer.table, Table::Database(_))
            && !buffer.unread
            && !queried[id.index()]
            && !elsewhere
                .iter()
                .any(|n| n.eq_ignore_ascii_case(&buffer.name))
    })
}

/// The names that a `DEFINE QUERY`, a `DEFINE DATA-SOURCE` or a `BUFFER b:`
/// handle gives to code that can move the buffer at any time.
fn named_elsewhere<'a>(source: &'a str, tokens: &[Token]) -> Vec<&'a str> {
    let tokens: Vec<&Token> = tokens.iter().filter(|t| t.kind != Kind::Comment).collect();
    let text = |t: &Token| &source[t.start as usize..t.end as usize];
    let ends = |t: &Token| {
        t.kind == Kind::Eof
            || t.kind == Kind::Period
                && source[t.end as usize..]
                    .chars()
                    .next()
                    .is_none_or(char::is_whitespace)
    };
    let mut names = Vec::new();
    let mut defining = false;
    let mut listing = false;
    for (i, t) in tokens.iter().enumerate() {
        match t.kind {
            _ if ends(t) => (defining, listing) = (false, false),
            Kind::Define => defining = true,
            Kind::Query | Kind::DataSource if defining => listing = true,
            Kind::Buffer
                if tokens
                    .get(i + 2)
                    .is_some_and(|colon| colon.kind == Kind::Colon) =>
            {
                names.push(text(tokens[i + 1]));
            }
            _ if listing => names.push(text(t)),
            _ => {}
        }
    }
    names
}

/// Give each call of a method of the class to the node that makes it, and mark
/// the nodes that can call back into the object in a way no name shows.
fn place_calls(
    ctx: &AnalysisContext,
    scopes: &FileScopes,
    calls: &FileCalls,
    tokens: &[Token],
    flow: &oxabl_flow::FileFlow,
    by_name: &FxHashMap<String, usize>,
    routines: &mut [Routine],
) {
    // Routines in source order, with the nodes of each by where they start.
    let mut order: Vec<(Span, usize)> = routines
        .iter()
        .enumerate()
        .map(|(i, r)| (scopes.unit(r.unit).span, i))
        .collect();
    order.sort_by_key(|(span, _)| span.start);
    let nodes: Vec<Vec<(Span, NodeIx)>> = routines
        .iter()
        .map(|r| {
            let mut nodes: Vec<(Span, NodeIx)> = flow
                .unit(r.unit)
                .nodes()
                .filter(|(_, n)| matches!(n.kind, NodeKind::Stmt | NodeKind::Head))
                .map(|(ix, n)| (n.span, ix))
                .collect();
            nodes.sort_by_key(|(span, _)| span.start);
            nodes
        })
        .collect();
    // Every node that holds `at`: a `FINALLY` block has a node for each way
    // out.
    let find = |at: u32| {
        let i = order
            .partition_point(|(span, _)| span.start <= at)
            .checked_sub(1)?;
        let (span, routine) = order[i];
        if at >= span.end {
            return None;
        }
        let list = &nodes[routine];
        let end = list.partition_point(|(span, _)| span.start <= at);
        let start = list[..end].iter().rev().find(|(s, _)| at < s.end)?.0.start;
        let held: Vec<NodeIx> = list[..end]
            .iter()
            .rev()
            .take_while(|(s, _)| s.start >= start)
            .filter(|(s, _)| at < s.end)
            .map(|&(_, n)| n)
            .collect();
        Some((routine, held))
    };
    for site in &calls.sites {
        let CallTarget::Method(name) = &site.target else {
            continue;
        };
        let Some(&method) = by_name.get(&name.to_ascii_lowercase()) else {
            continue;
        };
        if let Some((routine, held)) = find(site.at.start) {
            for node in held {
                routines[routine].calls.push(Call {
                    node,
                    method,
                    at: site.at,
                });
            }
        }
    }
    for routine in routines.iter_mut() {
        routine.calls.sort_by_key(|c| (c.at.start, c.node));
    }
    let mut previous = None;
    let mut words = tokens.iter().filter(|t| t.kind != Kind::Comment).peekable();
    while let Some(t) = words.next() {
        let calls_back = match t.kind {
            Kind::DynamicInvoke | Kind::DynamicFunction | Kind::WaitFor | Kind::Publish => true,
            // `THIS-OBJECT` passed on, not `THIS-OBJECT:member`.
            Kind::ThisObject => words.peek().is_none_or(|n| n.kind != Kind::Colon),
            Kind::Apply => previous != Some(Kind::Colon),
            Kind::Process => words
                .peek()
                .is_some_and(|n| n.slice(ctx.source).eq_ignore_ascii_case("events")),
            _ => false,
        };
        previous = Some(t.kind);
        if calls_back && let Some((routine, held)) = find(t.start) {
            for node in held {
                routines[routine].events[node.index()].escapes = u64::MAX;
            }
        }
    }
}

/// Whether the header of the routine at `span` has the keyword `kind`.
fn header_has(source: &str, span: Span, kind: Kind) -> bool {
    let Some(text) = source.get(span.start as usize..span.end as usize) else {
        return false;
    };
    Lexer::new(text)
        .take_while(|t| !matches!(t.kind, Kind::LeftParen | Kind::Eof))
        .any(|t| t.kind == kind)
}

fn bits(mut mask: u64) -> impl Iterator<Item = u8> {
    std::iter::from_fn(move || {
        (mask != 0).then(|| {
            let bit = mask.trailing_zeros() as u8;
            mask &= mask - 1;
            bit
        })
    })
}

/// The buffers that may still hold the record a routine was entered with.
struct Holding<'a> {
    events: &'a [Event],
}

impl Analysis for Holding<'_> {
    type Fact = u64;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _: &Cfg) -> u64 {
        0
    }

    fn boundary(&self, _: &Cfg) -> u64 {
        u64::MAX
    }

    fn join(&self, acc: &mut u64, other: &u64) {
        *acc |= other;
    }

    fn transfer(&self, _: &Cfg, _: NodeIx, _: &mut u64) {}

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut u64) {
        *fact &= !emptied_on(cfg, node, &self.events[node.index()], edge.kind);
    }
}

/// The buffers that some path of the routine has positioned.
struct Positioned<'a> {
    events: &'a [Event],
    calls: &'a [Call],
    methods: &'a [Method],
}

impl Analysis for Positioned<'_> {
    type Fact = u64;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _: &Cfg) -> u64 {
        0
    }

    fn boundary(&self, _: &Cfg) -> u64 {
        0
    }

    fn join(&self, acc: &mut u64, other: &u64) {
        *acc |= other;
    }

    fn transfer(&self, _: &Cfg, node: NodeIx, fact: &mut u64) {
        let event = &self.events[node.index()];
        *fact |= event.positions | event.drops | event.escapes;
        for call in self.calls.iter().filter(|c| c.node == node) {
            *fact |= self.methods[call.method].touches;
        }
    }
}

/// One buffer in one routine: bit 0 is "holds a record the routine positioned",
/// bit `i + 1` "call `i` moved that record".
struct State<'a> {
    events: &'a [Event],
    calls: &'a [Call],
    mask: u64,
}

impl State<'_> {
    /// The state after the calls the node makes.
    fn after_calls(&self, node: NodeIx, mut state: u64) -> u64 {
        if self.events[node.index()].tested & self.mask != 0 && state != 0 {
            state = 1;
        }
        for (i, call) in self.calls.iter().enumerate() {
            if call.node == node && state & 1 != 0 {
                state = (state & !1) | (1 << (i + 1));
            }
        }
        state
    }
}

impl Analysis for State<'_> {
    type Fact = u64;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _: &Cfg) -> u64 {
        0
    }

    fn boundary(&self, _: &Cfg) -> u64 {
        0
    }

    fn join(&self, acc: &mut u64, other: &u64) {
        *acc |= other;
    }

    fn transfer(&self, _: &Cfg, node: NodeIx, fact: &mut u64) {
        *fact = self.after_calls(node, *fact);
        let event = &self.events[node.index()];
        if event.positions & self.mask != 0 {
            *fact = 1;
        }
        if (event.drops | event.escapes) & self.mask != 0 {
            *fact = 0;
        }
    }

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut u64) {
        self.transfer(cfg, node, fact);
        if emptied_on(cfg, node, &self.events[node.index()], edge.kind) & self.mask != 0 {
            *fact = 0;
        }
    }
}
