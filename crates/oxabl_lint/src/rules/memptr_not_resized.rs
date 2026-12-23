//! `memptr-not-resized` lint (HD006), group `strict.handles`.
//!
//! Fires on `SET-SIZE(m) = n` that every path reaches with the MEMPTR `m`
//! already sized and not set to 0.
//!
//! # Why
//!
//! `SET-SIZE` on a MEMPTR that already has a size does nothing. On OpenEdge
//! 12.8.9 `SET-SIZE(m) = 10. SET-SIZE(m) = 20.` leaves `GET-SIZE(m)` at 10;
//! with `SET-SIZE(m) = 0` between them it is 20. Code that grows a buffer this
//! way keeps writing into the small block.
//!
//! ```abl
//! DEFINE VARIABLE mBuffer AS MEMPTR NO-UNDO.
//! SET-SIZE(mBuffer) = 10.
//! SET-SIZE(mBuffer) = 20.
//! SET-SIZE(mBuffer) = 0.
//! ```
//!
//! Fixed: the block is freed before the new size.
//!
//! ```abl
//! DEFINE VARIABLE mBuffer AS MEMPTR NO-UNDO.
//! SET-SIZE(mBuffer) = 10.
//! SET-SIZE(mBuffer) = 0.
//! SET-SIZE(mBuffer) = 20.
//! SET-SIZE(mBuffer) = 0.
//! ```
//!
//! # What is and is not reported
//!
//! The finding is on the second `SET-SIZE`, with a label on the one before it.
//! The MEMPTR is a variable of the routine, declared in it and named in no other
//! routine.
//!
//! Not reported:
//!
//! - a path that reaches the statement with the MEMPTR unsized or set to 0, or
//!   a join of a sized and an unsized path: in a loop, the statement that meets
//!   itself on the back edge is judged by the paths that reach it from the
//!   start as well;
//! - a size that is the same constant as the one before (`SET-SIZE(m) = 10`
//!   twice): the second does what the author expects;
//! - a MEMPTR that a call, a `COPY-LOB`, an assignment or an `OUTPUT` argument
//!   touches between the two statements, that is any use of the name other than
//!   `GET-...` and `PUT-...` functions and the `SET-SIZE` statements;
//! - a parameter, a property, a shared variable, a class member, and a name
//!   that another routine also uses;
//! - a file the parser had to recover from, or one with an include that did
//!   not arrive.

use oxabl_ast::{
    DataType, Expression, ExpressionKind, Literal, NodeId, Span, Statement, StatementKind,
    StmtList, TypeSource,
};
use oxabl_common::{Diagnostic, Severity};
use oxabl_flow::{
    Cfg, Edge, EdgeKind, NodeIx, UnitId,
    dataflow::{Analysis, Direction, default_budget, solve_within},
};
use oxabl_semantic::AnalysisContext;
use rustc_hash::{FxHashMap, FxHashSet};

use super::HD006;
use super::syntactic::{Visitor, file_span, source_of, walk_block};

/// Kebab-case rule name.
pub const NAME: &str = "memptr-not-resized";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.handles";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "SET-SIZE(m) = n on a MEMPTR that every path reaches already sized, which does nothing";

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check_shared(program, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
///
/// A file that does not write `SET-SIZE` costs a scan of the text. One that does
/// costs one walk, and no more when no MEMPTR variable is sized twice: the flow
/// of the file, the uses of the names and the dataflow wait for a variable that
/// two statements size, one of them to a size other than 0.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    if (ctx.parse_recovered && !ctx.source_context.is_include_fragment())
        || !ctx.elided_includes.is_empty()
        || !ctx.elided.is_empty()
        || !holds_set_size(ctx.source)
    {
        return Vec::new();
    }
    let mut declared = Declared {
        ctx,
        candidates: Vec::new(),
        sites: Vec::new(),
    };
    walk_block(&mut declared, ctx.pools, program);
    let Declared {
        candidates, sites, ..
    } = declared;
    // The names that two statements size, one to a size other than 0.
    let resized: Vec<String> = candidates
        .iter()
        .filter(|c| {
            let mine = || sites.iter().filter(|s| s.name == c.name);
            mine().count() >= 2 && mine().any(|s| s.size != Size::Zero)
        })
        .map(|c| c.name.clone())
        .collect();
    if resized.is_empty() {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    // Which unit holds each statement.
    let mut unit_of: FxHashMap<NodeId, UnitId> = FxHashMap::default();
    for cfg in flow.units() {
        for (_, node) in cfg.nodes() {
            if let Some(stmt) = node.stmt {
                unit_of.entry(stmt).or_insert(cfg.id());
            }
        }
    }
    let mut used = Used {
        ctx,
        names: &resized,
        unit_of: &unit_of,
        mentions: Vec::new(),
        neutral: FxHashSet::default(),
        current: None,
    };
    walk_block(&mut used, ctx.pools, program);
    let mentions = used.mentions;
    // A candidate is a MEMPTR variable of one routine that no other routine
    // names.
    let tracked: Vec<(&Candidate, UnitId)> = candidates
        .iter()
        .filter(|c| resized.contains(&c.name))
        .filter_map(|c| Some((c, *unit_of.get(&c.declaration)?)))
        .filter(|&(c, unit)| {
            !mentions
                .iter()
                .any(|m| m.name == c.name && m.unit != Some(unit))
                && !sites
                    .iter()
                    .any(|s| s.name == c.name && unit_of.get(&s.stmt) != Some(&unit))
        })
        .collect();
    let mut out = Vec::new();
    for cfg in flow.units() {
        let vars: Vec<&Candidate> = tracked
            .iter()
            .filter(|(_, unit)| *unit == cfg.id())
            .map(|&(c, _)| c)
            .collect();
        if !vars.is_empty() {
            judge(ctx, cfg, &vars, &sites, &mentions, &mut out);
        }
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// A local `MEMPTR` variable.
struct Candidate {
    /// Folded name.
    name: String,
    /// The statement that declares it.
    declaration: NodeId,
}

/// What a statement does to a variable.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Size {
    Zero,
    Constant(i64),
    Other,
}

/// A `SET-SIZE(m) = n` statement.
struct Site {
    stmt: NodeId,
    name: String,
    size: Size,
    span: Span,
}

/// A use of a name that may change the size of what it names, in a statement.
struct Mention {
    stmt: Option<NodeId>,
    unit: Option<UnitId>,
    name: String,
}

/// The `MEMPTR` variables and the `SET-SIZE` statements of the file.
struct Declared<'a> {
    ctx: &'a AnalysisContext<'a>,
    candidates: Vec<Candidate>,
    sites: Vec<Site>,
}

/// The variable of `SET-SIZE(m)` when `target` is that call, with the argument.
fn set_size_target(
    pools: &oxabl_ast::AstPools,
    target: oxabl_ast::ExprId,
) -> Option<(oxabl_ast::NodeId, oxabl_ast::Identifier)> {
    let ExpressionKind::FunctionCall { name, arguments } = pools.expr(target).kind else {
        return None;
    };
    if !pools.ident(name).eq_ignore_ascii_case("SET-SIZE") {
        return None;
    }
    let &first = pools.exprs(arguments).first()?;
    let ExpressionKind::Identifier(var) = pools.expr(first).kind else {
        return None;
    };
    Some((pools.expr(first).id, var))
}

impl Visitor for Declared<'_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.ctx.pools;
        match &stmt.kind {
            StatementKind::VariableDeclaration {
                name,
                type_source: TypeSource::Explicit(DataType::Memptr),
                extent: None,
                access: None,
                is_shared: false,
                is_new_shared: false,
                is_new_global_shared: false,
                ..
            } => self.candidates.push(Candidate {
                name: pools.ident(*name).to_ascii_lowercase(),
                declaration: stmt.id,
            }),
            StatementKind::Assignment { target, value } => {
                if let Some((_, var)) = set_size_target(pools, *target) {
                    let size = match pools.expr(*value).kind {
                        ExpressionKind::Literal(Literal::Integer(n)) if n.value == 0 => Size::Zero,
                        ExpressionKind::Literal(Literal::Integer(n)) => Size::Constant(n.value),
                        _ => Size::Other,
                    };
                    self.sites.push(Site {
                        stmt: stmt.id,
                        name: pools.ident(var).to_ascii_lowercase(),
                        size,
                        span: stmt.span,
                    });
                }
            }
            _ => {}
        }
        true
    }
}

/// The uses of the names in `names`.
struct Used<'a> {
    ctx: &'a AnalysisContext<'a>,
    names: &'a [String],
    unit_of: &'a FxHashMap<NodeId, UnitId>,
    mentions: Vec<Mention>,
    /// Arguments that only read or write the memory of a MEMPTR.
    neutral: FxHashSet<oxabl_ast::NodeId>,
    current: Option<NodeId>,
}

impl Used<'_> {
    fn mention(&mut self, name: &str) {
        let unit = self.current.and_then(|s| self.unit_of.get(&s).copied());
        self.mentions.push(Mention {
            stmt: self.current,
            unit,
            name: name.to_string(),
        });
    }
}

impl Visitor for Used<'_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.ctx.pools;
        self.current = Some(stmt.id);
        if let StatementKind::Assignment { target, .. } = &stmt.kind
            && let Some((argument, _)) = set_size_target(pools, *target)
        {
            self.neutral.insert(argument);
        }
        // A statement the parser keeps in no node can name the variable.
        if (matches!(stmt.kind, StatementKind::Skipped { .. }) || stmt.skipped_tail.is_some())
            && let Some(text) = source_of(self.ctx.source, stmt.span)
        {
            for name in self.names {
                if holds_word(text, name) {
                    self.mention(name);
                }
            }
        }
        true
    }

    fn expression(&mut self, expr: &Expression) {
        let pools = self.ctx.pools;
        match expr.kind {
            ExpressionKind::FunctionCall { name, arguments } => {
                let fname = pools.ident(name);
                let reads_memory = fname.get(..4).is_some_and(|prefix| {
                    prefix.eq_ignore_ascii_case("GET-") || prefix.eq_ignore_ascii_case("PUT-")
                });
                if reads_memory && let Some(&first) = pools.exprs(arguments).first() {
                    self.neutral.insert(pools.expr(first).id);
                }
            }
            ExpressionKind::Identifier(name) if !self.neutral.contains(&expr.id) => {
                let written = pools.ident(name);
                if let Some(known) = self.names.iter().find(|n| n.eq_ignore_ascii_case(written)) {
                    self.mention(known);
                }
            }
            _ => {}
        }
    }
}

/// The state of one MEMPTR.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum State {
    /// No path reaches here: the identity of the join.
    Unreached,
    Unsized,
    /// Sized, to this constant when every path agrees on one.
    Sized(Option<i64>),
    /// Touched, or sized on some paths only.
    Unknown,
}

fn join(a: State, b: State) -> State {
    match (a, b) {
        (State::Unreached, x) | (x, State::Unreached) => x,
        (State::Sized(x), State::Sized(y)) if x == y => State::Sized(x),
        (State::Sized(_), State::Sized(_)) => State::Sized(None),
        (x, y) if x == y => x,
        _ => State::Unknown,
    }
}

/// What a node does to the variables of its routine.
struct Effects {
    /// Per node, the variables touched, then the sizes set.
    touched: FxHashMap<NodeId, Vec<usize>>,
    sized: FxHashMap<NodeId, Vec<(usize, Size)>>,
}

struct Memptrs<'a> {
    vars: usize,
    effects: &'a Effects,
}

impl Memptrs<'_> {
    fn apply(&self, stmt: Option<NodeId>, fact: &mut [State], with_sizes: bool) {
        let Some(stmt) = stmt else { return };
        for &var in self.effects.touched.get(&stmt).into_iter().flatten() {
            fact[var] = State::Unknown;
        }
        if with_sizes {
            for &(var, size) in self.effects.sized.get(&stmt).into_iter().flatten() {
                fact[var] = match size {
                    Size::Zero => State::Unsized,
                    Size::Constant(n) => State::Sized(Some(n)),
                    Size::Other => State::Sized(None),
                };
            }
        }
    }
}

impl Analysis for Memptrs<'_> {
    type Fact = Vec<State>;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _cfg: &Cfg) -> Vec<State> {
        vec![State::Unreached; self.vars]
    }

    fn boundary(&self, _cfg: &Cfg) -> Vec<State> {
        vec![State::Unsized; self.vars]
    }

    fn join(&self, acc: &mut Vec<State>, other: &Vec<State>) {
        for (a, &b) in acc.iter_mut().zip(other) {
            *a = join(*a, b);
        }
    }

    fn transfer(&self, cfg: &Cfg, node: NodeIx, fact: &mut Vec<State>) {
        self.apply(cfg.node(node).stmt, fact, true);
    }

    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut Vec<State>) {
        // A statement that raises did not set the size.
        let raised = matches!(edge.kind, EdgeKind::Raise(_));
        self.apply(cfg.node(node).stmt, fact, !raised);
    }
}

/// The findings of one routine.
fn judge(
    ctx: &AnalysisContext,
    cfg: &Cfg,
    vars: &[&Candidate],
    sites: &[Site],
    mentions: &[Mention],
    out: &mut Vec<Diagnostic>,
) {
    let index = |name: &str| vars.iter().position(|v| v.name == name);
    let mut effects = Effects {
        touched: FxHashMap::default(),
        sized: FxHashMap::default(),
    };
    for m in mentions {
        if let (Some(stmt), Some(var)) = (m.stmt, index(&m.name)) {
            effects.touched.entry(stmt).or_default().push(var);
        }
    }
    let mut own: Vec<&Site> = Vec::new();
    for site in sites {
        if let Some(var) = index(&site.name)
            && !cfg.nodes_of(site.stmt).is_empty()
        {
            effects
                .sized
                .entry(site.stmt)
                .or_default()
                .push((var, site.size));
            own.push(site);
        }
    }
    if own.iter().all(|s| s.size == Size::Zero) {
        return;
    }
    let analysis = Memptrs {
        vars: vars.len(),
        effects: &effects,
    };
    let Ok(solution) = solve_within(cfg, &analysis, default_budget(cfg)) else {
        return;
    };
    let reachable = cfg.reachable();
    // A statement judged at every node that holds it, with the state before it.
    let mut verdict: FxHashMap<NodeId, bool> = FxHashMap::default();
    for site in &own {
        if site.size == Size::Zero {
            continue;
        }
        let var = index(&site.name).unwrap_or(0);
        let mut all = true;
        let mut any = false;
        for &n in cfg.nodes_of(site.stmt) {
            if !reachable.contains(n.index()) {
                continue;
            }
            any = true;
            let mut before = solution.before(n).clone();
            // The statement's own touches come first: `SET-SIZE(m) = f(m)`.
            analysis.apply(Some(site.stmt), &mut before, false);
            let no_effect = match (before[var], site.size) {
                (State::Sized(Some(old)), Size::Constant(new)) => old != new,
                (State::Sized(_), _) => true,
                _ => false,
            };
            all &= no_effect;
        }
        verdict.insert(site.stmt, any && all);
    }
    for site in &own {
        if !verdict.get(&site.stmt).copied().unwrap_or(false) {
            continue;
        }
        let earlier = own
            .iter()
            .filter(|s| {
                s.name == site.name && s.size != Size::Zero && s.span.start < site.span.start
            })
            .max_by_key(|s| s.span.start);
        let mut shown = site.span;
        if ctx.source.as_bytes().get(shown.end as usize - 1) == Some(&b'.') {
            shown.end -= 1;
        }
        let mut d = Diagnostic::warning(
            HD006,
            format!(
                "`{}` already has a size, so this SET-SIZE does nothing",
                original_name(ctx.source, site.span, &site.name)
            ),
            file_span(ctx, shown),
        )
        .with_help("Set the size to 0 first to free the block, then set the new size.".to_string());
        if let Some(earlier) = earlier {
            let mut at = earlier.span;
            if ctx.source.as_bytes().get(at.end as usize - 1) == Some(&b'.') {
                at.end -= 1;
            }
            d = d.with_label(file_span(ctx, at), "sized here".to_string());
        }
        out.push(d);
    }
}

/// The name as the statement at `span` writes it, for a message.
fn original_name(source: &str, span: Span, folded: &str) -> String {
    let Some(text) = source_of(source, span) else {
        return folded.to_string();
    };
    // The argument follows the parenthesis: `SET-SIZE` can hold the same letters.
    let argument = text.split_once('(').map_or("", |(_, rest)| rest);
    let lower = argument.to_ascii_lowercase();
    match lower.find(folded) {
        Some(at) => argument[at..at + folded.len()].to_string(),
        None => folded.to_string(),
    }
}

/// Whether `source` writes `SET-SIZE`, in any letter case.
fn holds_set_size(source: &str) -> bool {
    source
        .as_bytes()
        .windows(8)
        .any(|w| w.eq_ignore_ascii_case(b"set-size"))
}

/// Whether `text` holds `word` as a whole word, in any letter case. `word` is
/// folded to lower case.
fn holds_word(text: &str, word: &str) -> bool {
    let bytes = text.as_bytes();
    let is_word = |b: u8| b.is_ascii_alphanumeric() || b == b'-' || b == b'_';
    bytes.windows(word.len()).enumerate().any(|(at, w)| {
        w.eq_ignore_ascii_case(word.as_bytes())
            && (at == 0 || !is_word(bytes[at - 1]))
            && !bytes.get(at + word.len()).copied().is_some_and(is_word)
    })
}
