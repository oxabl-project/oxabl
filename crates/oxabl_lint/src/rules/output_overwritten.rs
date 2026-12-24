//! `output-overwritten` lint (CL015), group `strict.calls`.
//!
//! Fires on an `OUTPUT` argument whose variable is assigned again on every path
//! before anything reads it: the answer of the call reaches nobody.
//!
//! # Why
//!
//! The code reads as if the answer counts. A method that sets its own output
//! parameter after the call reports success whatever the call answered, and the
//! error branch of its caller cannot run.
//!
//! ```abl
//! CLASS Prices:
//!     METHOD PUBLIC VOID reprice(INPUT piOrder AS INTEGER, OUTPUT plSuccess AS LOGICAL):
//!         RUN priceOrder.p (INPUT piOrder, OUTPUT plSuccess).
//!         plSuccess = TRUE.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! Fixed: the answer of the call is the answer of the method.
//!
//! ```abl
//! CLASS Prices:
//!     METHOD PUBLIC VOID reprice(INPUT piOrder AS INTEGER, OUTPUT plSuccess AS LOGICAL):
//!         RUN priceOrder.p (INPUT piOrder, OUTPUT plSuccess).
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! The variable is a local variable or a parameter of the routine that calls.
//! It is overwritten by an assignment, or by another `OUTPUT` argument. A path
//! that reads it, or ends the routine normally first, gives no finding.
//!
//! A path that leaves the routine by an error that no statement shows does not
//! count. An explicit `UNDO, THROW` does count for an output parameter of the
//! routine, because the caller receives the value. An assignment of a literal
//! cannot fail; any other one may leave the value for an error handler.
//!
//! Not reported:
//!
//! - a variable that another routine of the file names, a shared variable, a
//!   class member, a property or a field;
//! - a local variable that nothing reads: it takes answers that are thrown away
//!   on purpose;
//! - a variable that the next statement resets to `""`, `?`, `0`, `NO` or
//!   `FALSE`: a deliberate discard cannot be told from a mistake;
//! - `INPUT-OUTPUT` arguments, `PUBLISH` and `ASYNCHRONOUS` calls;
//! - a callee of the same file that never names one of its output parameters;
//! - an assignment with `NO-ERROR` or `WHEN`, which can leave the value;
//! - an output argument in a statement with `AND`, `OR` or an `IF` expression
//!   does not overwrite, because the call may not run;
//! - a statement that names the variable twice reads it;
//! - a variable without `NO-UNDO` in a routine that has an `UNDO` or a `CATCH`
//!   and a block with its own undo, which can restore the value;
//! - a routine with a construct the control-flow graph cannot follow, and a
//!   file with a recovered parse or an unexpanded include.

use oxabl_ast::{ExprId, ExpressionKind, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_flow::{
    Cfg, Edge, EdgeKind, ExitKind, NodeIx, NodeKind, UnitId, UnitKind,
    dataflow::{Analysis, Direction, default_budget, solve_within},
};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{AnalysisContext, Semantic, SymbolFlags, SymbolKind};
use rustc_hash::FxHashMap;

use super::CL015;
use super::handle_support::warning;
use super::syntactic::{Visitor, file_span, walk_block};

/// Kebab-case rule name.
pub const NAME: &str = "output-overwritten";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "An OUTPUT argument that is overwritten on every path before anything reads it";

/// Variables past this many in one routine are not followed.
const MAX_VARIABLES: usize = 64;
/// `NO-UNDO` is looked for this far past a declared name.
const MAX_DECLARATION: usize = 32;
/// How far past the ends of blocks the statement after a call is looked for.
const MAX_HOPS: usize = 8;

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check_shared(program, sem, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
pub fn check_shared(
    program: StmtList,
    sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    if ctx.parse_recovered || !ctx.elided_includes.is_empty() {
        return Vec::new();
    }
    let tokens = shared.tokens(ctx);
    if !(0..tokens.len()).any(|i| is_output_argument(tokens, i)) {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let mut targets = Targets {
        ctx,
        found: FxHashMap::default(),
    };
    walk_block(&mut targets, ctx.pools, program);
    let file = File {
        ctx,
        tokens,
        owners: owners(flow.units(), tokens),
        targets: targets.found,
        units: flow.units(),
    };
    let locals = locals(sem);
    let mut out = Vec::new();
    for cfg in file.units {
        if !cfg.is_opaque() {
            file.routine(cfg, &locals, &mut out);
        }
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// The bit for a name of `len` bytes; the longest names share the last one.
fn length_bit(len: usize) -> u64 {
    1 << len.min(63)
}

/// Whether token `i` is a variable that a call receives as `OUTPUT`.
fn is_output_argument(tokens: &[Token], i: usize) -> bool {
    i > 0
        && tokens[i - 1].kind == Kind::Output
        && tokens
            .get(i + 1)
            .is_some_and(|t| matches!(t.kind, Kind::Comma | Kind::RightParen))
}

/// What an assignment to a name alone writes.
#[derive(Clone, Copy)]
struct Target {
    /// The value is `""`, `?`, `0`, `NO` or `FALSE`.
    blank: bool,
    /// Every value of the statement is a literal, so it cannot fail.
    sure: bool,
}

/// The assignment targets that are a name alone, by where they start.
struct Targets<'a> {
    ctx: &'a AnalysisContext<'a>,
    found: FxHashMap<u32, Target>,
}

impl Targets<'_> {
    fn literal(&self, value: ExprId) -> bool {
        matches!(self.ctx.pools.expr(value).kind, ExpressionKind::Literal(_))
    }

    fn add(&mut self, target: ExprId, value: ExprId, sure: bool) {
        let target = self.ctx.pools.expr(target);
        if !matches!(target.kind, ExpressionKind::Identifier(_)) {
            return;
        }
        let value = self.ctx.pools.expr(value).span;
        let text = self
            .ctx
            .source
            .get(value.start as usize..value.end as usize)
            .unwrap_or_default()
            .trim()
            .to_ascii_lowercase();
        let text = text.strip_suffix(":u").unwrap_or(&text);
        let blank = matches!(text, "\"\"" | "''" | "?" | "0" | "no" | "false");
        self.found.insert(target.span.start, Target { blank, sure });
    }
}

impl Visitor for Targets<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Assignment { target, value } => {
                self.add(*target, *value, self.literal(*value));
            }
            StatementKind::Assign { assignments } => {
                let pairs = self.ctx.pools.assigns(*assignments);
                let sure = pairs.iter().all(|pair| self.literal(pair.value));
                for pair in pairs {
                    self.add(pair.target, pair.value, sure);
                }
            }
            _ => {}
        }
        true
    }
}

/// A variable or parameter of one routine.
#[derive(Clone, Copy)]
struct Local {
    declared: u32,
    /// The caller of the routine receives it.
    returned: bool,
    /// The symbol says that no `UNDO` restores it.
    no_undo: bool,
}

/// The variables and parameters by the statement that owns their scope, then by
/// case-folded name. Shared variables are left out.
fn locals(sem: &Semantic) -> FxHashMap<(oxabl_ast::NodeId, String), Local> {
    let shared = SymbolFlags::SHARED | SymbolFlags::NEW_SHARED | SymbolFlags::NEW_GLOBAL_SHARED;
    sem.symbols
        .file_symbols()
        .filter(|(_, s)| {
            matches!(s.kind, SymbolKind::Variable | SymbolKind::Parameter)
                && !s.flags.intersects(shared)
        })
        .map(|(_, s)| {
            let owner = sem.scope_tree.get(s.declared_in).owner_node();
            let returned = s
                .flags
                .intersects(SymbolFlags::PARAM_OUTPUT | SymbolFlags::PARAM_INPUT_OUT);
            let local = Local {
                declared: s.name_span.start,
                returned,
                no_undo: s.flags.contains(SymbolFlags::NO_UNDO),
            };
            ((owner, s.name.as_str().to_ascii_lowercase()), local)
        })
        .collect()
}

/// The innermost unit that holds each token.
fn owners(units: &[Cfg], tokens: &[Token]) -> Vec<usize> {
    let mut order: Vec<usize> = (0..units.len()).collect();
    order.sort_by_key(|&u| {
        let span = units[u].unit().span;
        std::cmp::Reverse(span.end - span.start)
    });
    let mut owners = vec![0; tokens.len()];
    for u in order {
        let span = units[u].unit().span;
        let from = tokens.partition_point(|t| t.start < span.start);
        let to = tokens.partition_point(|t| t.start < span.end);
        owners[from..to].fill(units[u].id().index());
    }
    owners
}

struct File<'a> {
    ctx: &'a AnalysisContext<'a>,
    tokens: &'a [Token],
    owners: Vec<usize>,
    targets: FxHashMap<u32, Target>,
    units: &'a [Cfg],
}

/// What one node does to the followed variables, one bit for each.
#[derive(Clone, Default)]
struct Event {
    reads: u64,
    writes: u64,
    /// Writes of a blank value.
    blanks: u64,
    /// Writes that happen also when the statement raises an error.
    sure: u64,
    /// `OUTPUT` arguments: the variable and the token.
    offers: Vec<(usize, usize)>,
}

impl File<'_> {
    fn routine(
        &self,
        cfg: &Cfg,
        locals: &FxHashMap<(oxabl_ast::NodeId, String), Local>,
        out: &mut Vec<Diagnostic>,
    ) {
        let (names, variables) = self.variables(cfg, locals);
        if variables.is_empty() {
            return;
        }
        let (mentions, elsewhere) = self.mentions(cfg, &names, &variables);
        let events = self.events(cfg, &mentions, &variables);
        let returned = variables
            .iter()
            .enumerate()
            .filter(|(_, l)| l.returned)
            .fold(0_u64, |mask, (v, _)| mask | 1 << v);
        let read = events.iter().fold(returned, |mask, e| mask | e.reads);
        let followed = read & !elsewhere & !self.restored(cfg, &variables);
        if followed == 0 {
            return;
        }
        for (token, (v, node)) in dead_offers(cfg, &events, followed) {
            let bit = 1_u64 << v;
            if discarded(cfg, &events, node, bit) || self.never_set(cfg, node, token) {
                continue;
            }
            let Some(overwrite) = first_write(cfg, &events, node, bit) else {
                continue;
            };
            let span = cfg.node(overwrite).span;
            let Some(&(written, _)) = mentions.iter().find(|&&(i, of)| {
                of == v && span.start <= self.tokens[i].start && self.tokens[i].start < span.end
            }) else {
                continue;
            };
            out.push(self.finding(cfg.node(node).span, token, written));
        }
    }

    /// The tokens of the unit of `cfg`, nested units included.
    fn range(&self, cfg: &Cfg) -> std::ops::Range<usize> {
        let span = cfg.unit().span;
        let from = self.tokens.partition_point(|t| t.start < span.start);
        from..self.tokens.partition_point(|t| t.start < span.end)
    }

    /// The variables that a call of this routine receives as `OUTPUT`, and
    /// their bits by case-folded name.
    fn variables(
        &self,
        cfg: &Cfg,
        locals: &FxHashMap<(oxabl_ast::NodeId, String), Local>,
    ) -> (FxHashMap<String, usize>, Vec<Local>) {
        let mut names: FxHashMap<String, usize> = FxHashMap::default();
        let mut variables: Vec<Local> = Vec::new();
        for i in self.range(cfg) {
            if self.owners[i] != cfg.id().index() || !is_output_argument(self.tokens, i) {
                continue;
            }
            let name = self.tokens[i].slice(self.ctx.source).to_ascii_lowercase();
            if names.contains_key(&name) || variables.len() == MAX_VARIABLES {
                continue;
            }
            if let Some(&local) = locals.get(&(cfg.unit().stmt, name.clone())) {
                names.insert(name, variables.len());
                variables.push(local);
            }
        }
        (names, variables)
    }

    /// Where the routine names the variables, and the variables that another
    /// routine names too, which may be read there.
    fn mentions(
        &self,
        cfg: &Cfg,
        names: &FxHashMap<String, usize>,
        variables: &[Local],
    ) -> (Vec<(usize, usize)>, u64) {
        let mut mentions = Vec::new();
        let mut elsewhere = 0_u64;
        let scanned = if cfg.unit().kind == UnitKind::Main {
            0..self.tokens.len()
        } else {
            self.range(cfg)
        };
        let lengths = names
            .keys()
            .fold(0_u64, |mask, name| mask | length_bit(name.len()));
        let mut name = String::new();
        for i in scanned {
            let written = self.tokens[i].slice(self.ctx.source);
            // Most tokens have the length of no variable: they need no copy.
            if lengths & length_bit(written.len()) == 0 {
                continue;
            }
            oxabl_common::test_tally::count("output_overwritten.name_copied");
            name.clear();
            name.push_str(written);
            name.make_ascii_lowercase();
            let Some(&v) = names.get(name.as_str()) else {
                continue;
            };
            if self.owners[i] != cfg.id().index() {
                elsewhere |= 1 << v;
            } else if self.tokens[i].start != variables[v].declared {
                mentions.push((i, v));
            }
        }
        (mentions, elsewhere)
    }

    /// The variables that an `UNDO` or a `CATCH` can give an earlier value.
    fn restored(&self, cfg: &Cfg, variables: &[Local]) -> u64 {
        let range = self.range(cfg);
        if !self.can_undo(range.start, range.end) {
            return 0;
        }
        variables
            .iter()
            .enumerate()
            .filter(|(_, l)| !l.no_undo && !self.says_no_undo(l.declared))
            .fold(0, |mask, (v, _)| mask | 1 << v)
    }

    /// What every node does.
    fn events(&self, cfg: &Cfg, mentions: &[(usize, usize)], variables: &[Local]) -> Vec<Event> {
        let mut events = vec![Event::default(); cfg.node_count()];
        for (n, node) in cfg.nodes() {
            if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) {
                continue;
            }
            let first = mentions.partition_point(|&(i, _)| self.tokens[i].start < node.span.start);
            let end = mentions.partition_point(|&(i, _)| self.tokens[i].start < node.span.end);
            let words = self.words(node.span);
            let event = &mut events[n.index()];
            // `UNDO, THROW` hands the output parameters to the caller.
            if words.first().is_some_and(|t| t.kind == Kind::Undo)
                && words.iter().any(|t| t.kind == Kind::Throw)
            {
                for (v, local) in variables.iter().enumerate() {
                    event.reads |= u64::from(local.returned) << v;
                }
            }
            let held = &mentions[first..end];
            for &(i, v) in held {
                let bit = 1_u64 << v;
                if held.iter().filter(|m| m.1 == v).count() > 1 {
                    event.reads |= bit;
                    continue;
                }
                let target = self.targets.get(&self.tokens[i].start);
                let assigned = target.filter(|_| {
                    self.tokens
                        .get(i + 1)
                        .is_some_and(|t| t.kind == Kind::Equals)
                });
                let can_fail = words.iter().any(|t| t.kind == Kind::NoError);
                if let Some(&value) = assigned {
                    if !can_fail && !words.iter().any(|t| t.kind == Kind::When) {
                        event.writes |= bit;
                        event.blanks |= u64::from(value.blank) << v;
                        event.sure |= u64::from(value.sure) << v;
                    }
                } else if is_output_argument(self.tokens, i)
                    && !words
                        .iter()
                        .any(|t| matches!(t.kind, Kind::Publish | Kind::Asynchronous))
                {
                    event.offers.push((v, i));
                    if !can_fail && !self.may_skip(words) {
                        event.writes |= bit;
                    }
                } else {
                    event.reads |= bit;
                }
            }
        }
        events
    }

    /// Whether an `UNDO` or a `CATCH` can give an undoable variable an earlier
    /// value: the routine also holds a block that is undone on its own.
    fn can_undo(&self, from: usize, to: usize) -> bool {
        let routine = &self.tokens[from..to];
        let undone = routine
            .iter()
            .any(|t| matches!(t.kind, Kind::Undo | Kind::Catch));
        let block = routine.iter().enumerate().any(|(i, t)| {
            matches!(t.kind, Kind::Repeat | Kind::KwFor | Kind::Transaction)
                || (t.kind == Kind::On
                    && routine.get(i + 1).is_some_and(|next| {
                        let word = next.slice(self.ctx.source);
                        ["error", "endkey", "stop", "quit"]
                            .iter()
                            .any(|w| word.eq_ignore_ascii_case(w))
                    }))
        });
        undone && block
    }

    /// Whether the declaration of the name at `declared` says `NO-UNDO`.
    fn says_no_undo(&self, declared: u32) -> bool {
        let at = self.tokens.partition_point(|t| t.start < declared);
        self.tokens[at..]
            .iter()
            .take(MAX_DECLARATION)
            .take_while(|t| {
                !matches!(
                    t.kind,
                    Kind::Period | Kind::Colon | Kind::Comma | Kind::RightParen
                )
            })
            .any(|t| t.kind == Kind::NoUndo)
    }

    /// Whether an argument of the statement may not be evaluated.
    fn may_skip(&self, words: &[Token]) -> bool {
        words.iter().enumerate().any(|(i, t)| {
            matches!(t.kind, Kind::And | Kind::Or)
                || (i > 0 && t.slice(self.ctx.source).eq_ignore_ascii_case("if"))
        })
    }

    fn words(&self, span: Span) -> &[Token] {
        let from = self.tokens.partition_point(|t| t.start < span.start);
        let to = self.tokens.partition_point(|t| t.start < span.end);
        &self.tokens[from..to]
    }

    /// The token that names what the statement at `span` runs, for the call
    /// that takes the argument at `token`.
    fn callee(&self, span: Span, token: usize) -> Option<usize> {
        let first = self.tokens.partition_point(|t| t.start < span.start);
        let mut open = 0_usize;
        for i in (first..token).rev() {
            match self.tokens[i].kind {
                Kind::RightParen => open += 1,
                Kind::LeftParen if open > 0 => open -= 1,
                Kind::LeftParen => return i.checked_sub(1).filter(|&c| c >= first),
                _ => {}
            }
        }
        None
    }

    /// The name of the callee as written.
    fn callee_name(&self, span: Span, token: usize) -> Option<&str> {
        let source = self.ctx.source;
        let words = self.words(span);
        if let Some(run) = words.first().filter(|t| t.kind == Kind::Run) {
            let rest = source
                .get(run.end as usize..span.end as usize)?
                .trim_start();
            let name = rest
                .split(|c: char| c.is_whitespace() || c == '(')
                .next()?
                .trim_end_matches('.');
            let value = name
                .get(..5)
                .is_some_and(|v| v.eq_ignore_ascii_case("value"));
            return (!name.is_empty() && !value).then_some(name);
        }
        let at = self.callee(span, token)?;
        let t = self.tokens[at];
        (!matches!(
            t.kind,
            Kind::DynamicFunction | Kind::DynamicInvoke | Kind::DynamicNew
        ))
        .then(|| t.slice(source))
    }

    /// Whether the callee is a routine of this file that never names one of its
    /// output parameters, so it is known not to set it.
    fn never_set(&self, cfg: &Cfg, node: NodeIx, token: usize) -> bool {
        let span = cfg.node(node).span;
        let Some(name) = self.callee_name(span, token) else {
            return false;
        };
        let words = self.words(span);
        let run = words.first().is_some_and(|t| t.kind == Kind::Run);
        // Another object or another procedure handle.
        let other = if run {
            words.windows(2).any(|w| {
                w[0].slice(self.ctx.source).eq_ignore_ascii_case("in")
                    && w[1].kind != Kind::ThisProcedure
            })
        } else {
            self.callee(span, token).is_some_and(|at| {
                // `object:member`, not the colon that ends a block header.
                at >= 2
                    && self.tokens[at - 1].kind == Kind::Colon
                    && self.tokens[at - 1].end == self.tokens[at].start
                    && self.tokens[at - 2].kind != Kind::ThisObject
            })
        };
        if other {
            return false;
        }
        self.units
            .iter()
            .filter(|c| {
                let unit = c.unit();
                unit.kind != UnitKind::Main
                    && (unit.kind == UnitKind::Procedure) == run
                    && unit
                        .name
                        .as_deref()
                        .is_some_and(|n| n.eq_ignore_ascii_case(name))
            })
            .any(|c| self.leaves_an_output(c.id(), c.unit().span))
    }

    /// Whether the routine declares an output parameter and never names it
    /// again.
    fn leaves_an_output(&self, id: UnitId, span: Span) -> bool {
        let words = self.words(span);
        let base = self.tokens.partition_point(|t| t.start < span.start);
        let own = |i: usize| self.owners[base + i] == id.index();
        (1..words.len()).any(|i| {
            let declares = words[i - 1].kind == Kind::Output
                || (i >= 2
                    && words[i - 1].kind == Kind::Parameter
                    && words[i - 2].kind == Kind::Output);
            if !declares || !own(i) || words[i].kind == Kind::Parameter {
                return false;
            }
            let name = words[i].slice(self.ctx.source);
            words
                .iter()
                .filter(|t| t.slice(self.ctx.source).eq_ignore_ascii_case(name))
                .count()
                == 1
        })
    }

    fn finding(&self, call: Span, token: usize, written: usize) -> Diagnostic {
        let at = |i: usize| Span {
            start: self.tokens[i].start,
            end: self.tokens[i].end,
        };
        let variable = self.tokens[token].slice(self.ctx.source);
        let callee = self
            .callee_name(call, token)
            .map_or_else(|| "the call".to_string(), |n| format!("`{n}`"));
        let mut d = warning(
            self.ctx,
            CL015,
            format!(
                "the value {callee} returns in `{variable}` is overwritten on every path \
                 before it is read"
            ),
            "Use the value before it is overwritten, or remove the later assignment. When \
             the call runs for its side effect only, pass a variable that nothing else \
             uses."
                .to_string(),
            at(token),
        )
        .unless_skipped_text_holds(variable.to_string());
        d.labels.push(Label {
            span: file_span(self.ctx, at(written)),
            message: "overwritten here".to_string(),
        });
        d
    }
}

fn raises(edge: &Edge) -> bool {
    matches!(edge.kind, EdgeKind::Raise(_))
}

/// The `OUTPUT` arguments that no path reads, each with its variable and a
/// node of its call, by token.
fn dead_offers(cfg: &Cfg, events: &[Event], followed: u64) -> Vec<(usize, (usize, NodeIx))> {
    let analysis = Liveness {
        events,
        every: followed,
    };
    let Ok(solution) = solve_within(cfg, &analysis, default_budget(cfg)) else {
        return Vec::new();
    };
    let reachable = cfg.reachable();
    // One verdict for each argument: every copy of its statement agrees.
    let mut verdicts: FxHashMap<usize, (bool, usize, NodeIx)> = FxHashMap::default();
    for (n, _) in cfg.nodes() {
        if !reachable.contains(n.index()) {
            continue;
        }
        for &(v, token) in &events[n.index()].offers {
            let bit = 1_u64 << v;
            if followed & bit == 0 {
                continue;
            }
            let mut after = Live::default();
            for edge in cfg.successors(n).filter(|e| !raises(e)) {
                let entering = analysis.entering(cfg, edge, solution.before(edge.to));
                analysis.join(&mut after, &entering);
            }
            let verdict = verdicts.entry(token).or_insert((true, v, n));
            verdict.0 &= (after.read | after.exit) & bit == 0;
        }
    }
    verdicts
        .into_iter()
        .filter(|(_, verdict)| verdict.0)
        .map(|(token, (_, v, n))| (token, (v, n)))
        .collect()
}

/// Whether the statement after the call resets the variable to a blank value.
fn discarded(cfg: &Cfg, events: &[Event], call: NodeIx, bit: u64) -> bool {
    let mut next = call;
    for _ in 0..MAX_HOPS {
        let mut ways = cfg.successors(next).filter(|e| !raises(e));
        let (Some(way), None) = (ways.next(), ways.next()) else {
            return false;
        };
        next = way.to;
        match cfg.node(next).kind {
            NodeKind::Stmt => return events[next.index()].blanks & bit != 0,
            NodeKind::End | NodeKind::After(_) => {}
            _ => return false,
        }
    }
    false
}

/// The overwrite after the call that comes first in the source.
fn first_write(cfg: &Cfg, events: &[Event], call: NodeIx, bit: u64) -> Option<NodeIx> {
    let mut seen = vec![false; cfg.node_count()];
    let mut stack = vec![call];
    let mut found: Option<NodeIx> = None;
    while let Some(node) = stack.pop() {
        for edge in cfg.successors(node).filter(|e| !raises(e)) {
            if std::mem::replace(&mut seen[edge.to.index()], true) {
                continue;
            }
            if events[edge.to.index()].writes & bit == 0 {
                stack.push(edge.to);
            } else if found.is_none_or(|f| cfg.node(edge.to).span.start < cfg.node(f).span.start) {
                found = Some(edge.to);
            }
        }
    }
    found
}

/// How each variable can be observed from a point on, before it is overwritten.
#[derive(Clone, Copy, Default, PartialEq)]
struct Live {
    /// Some path reads it.
    read: u64,
    /// Some path ends the routine normally.
    exit: u64,
}

struct Liveness<'a> {
    events: &'a [Event],
    every: u64,
}

impl Liveness<'_> {
    /// The facts that `edge` brings from its target.
    fn entering(&self, cfg: &Cfg, edge: &Edge, target: &Live) -> Live {
        let mut live = *target;
        if cfg.node(edge.to).kind == NodeKind::Exit(ExitKind::Return) {
            live.exit = self.every;
        }
        // A path that an implicit error takes does not end the routine normally.
        if raises(edge) {
            live.exit = 0;
        }
        live
    }
}

impl Analysis for Liveness<'_> {
    type Fact = Live;

    fn direction(&self) -> Direction {
        Direction::Backward
    }

    fn initial(&self, _: &Cfg) -> Live {
        Live::default()
    }

    fn boundary(&self, _: &Cfg) -> Live {
        Live::default()
    }

    fn join(&self, acc: &mut Live, other: &Live) {
        acc.read |= other.read;
        acc.exit |= other.exit;
    }

    fn transfer(&self, _: &Cfg, node: NodeIx, fact: &mut Live) {
        let event = &self.events[node.index()];
        fact.read = event.reads | (fact.read & !event.writes);
        fact.exit &= !event.writes;
    }

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut Live) {
        *fact = self.entering(cfg, edge, fact);
        // A statement that raises an error may not have written.
        if raises(edge) {
            let event = &self.events[node.index()];
            fact.read = event.reads | (fact.read & !event.sure);
        } else {
            self.transfer(cfg, node, fact);
        }
    }
}
