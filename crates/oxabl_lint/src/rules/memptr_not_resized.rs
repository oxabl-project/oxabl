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
//!   twice) or the same identifier (`SET-SIZE(m) = n` twice): the second does
//!   what the author expects, and the rule cannot know that the values differ;
//! - a MEMPTR that a call, a `COPY-LOB`, an assignment or an `OUTPUT` argument
//!   touches between the two statements, that is any use of the name other than
//!   `GET-...` and `PUT-...` functions and the `SET-SIZE` statements;
//! - a parameter, a property, a shared variable, a class member, and a name
//!   that another routine also uses;
//! - a file the parser had to recover from, or one with an include that did
//!   not arrive.

use std::ops::Range;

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
use super::pitfall_support::{holds_word, without_period};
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
        sizes: FxHashMap::default(),
    };
    walk_block(&mut declared, ctx.pools, program);
    let Declared {
        candidates, sites, ..
    } = declared;
    let by_name = sites_by_name(&sites);
    let resized = resized_names(&candidates, &by_name);
    if resized.is_empty() {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let unit_of = units_of(flow);
    let mut used = Used {
        ctx,
        names: &resized,
        unit_of: &unit_of,
        folded: String::new(),
        mentions: Vec::new(),
        neutral: FxHashSet::default(),
        current: None,
    };
    walk_block(&mut used, ctx.pools, program);
    let mentions = used.mentions;
    // A candidate is a MEMPTR variable of one routine that no other routine
    // names.
    let mut mentioned_in: FxHashMap<&str, Vec<Option<UnitId>>> = FxHashMap::default();
    for m in &mentions {
        let units = mentioned_in.entry(m.name.as_str()).or_default();
        if !units.contains(&m.unit) {
            units.push(m.unit);
        }
    }
    let mut vars_of: FxHashMap<UnitId, Vec<&Candidate>> = FxHashMap::default();
    for c in candidates.iter().filter(|c| resized.contains(&c.name)) {
        let Some(&unit) = unit_of.get(&c.declaration) else {
            continue;
        };
        let elsewhere = mentioned_in
            .get(c.name.as_str())
            .is_some_and(|units| units.iter().any(|u| *u != Some(unit)))
            || by_name
                .get(c.name.as_str())
                .is_some_and(|mine| mine.iter().any(|s| unit_of.get(&s.stmt) != Some(&unit)));
        if !elsewhere {
            vars_of.entry(unit).or_default().push(c);
        }
    }
    let facts = Facts {
        sites: &sites,
        mentions: &mentions,
    };
    let mut out = Vec::new();
    for cfg in flow.units() {
        if let Some(vars) = vars_of.get(&cfg.id()) {
            judge(ctx, cfg, vars, &facts, &mut out);
        }
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// The names that two statements size, one to a size other than 0.
fn resized_names(candidates: &[Candidate], by_name: &SitesByName) -> FxHashSet<String> {
    candidates
        .iter()
        .filter(|c| {
            by_name
                .get(c.name.as_str())
                .is_some_and(|mine| mine.len() >= 2 && mine.iter().any(|s| s.size != Size::Zero))
        })
        .map(|c| c.name.clone())
        .collect()
}

/// The `SET-SIZE` statements of the file, by the folded name of the variable.
type SitesByName<'a> = FxHashMap<&'a str, Vec<&'a Site>>;

fn sites_by_name(sites: &[Site]) -> SitesByName<'_> {
    let mut by_name: SitesByName = FxHashMap::default();
    for site in sites {
        by_name.entry(site.name.as_str()).or_default().push(site);
    }
    by_name
}

/// Which unit holds each statement.
fn units_of(flow: &oxabl_flow::FileFlow) -> FxHashMap<NodeId, UnitId> {
    let mut unit_of: FxHashMap<NodeId, UnitId> = FxHashMap::default();
    for cfg in flow.units() {
        for (_, node) in cfg.nodes() {
            if let Some(stmt) = node.stmt {
                unit_of.entry(stmt).or_insert(cfg.id());
            }
        }
    }
    unit_of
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
    /// A plain identifier, by its place among the names of the file.
    Named(u32),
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
    /// The identifiers that a size is, folded, with their places.
    sizes: FxHashMap<String, u32>,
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
    const EXPRESSIONS: bool = false;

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
                        ExpressionKind::Identifier(id) => {
                            let next = u32::try_from(self.sizes.len()).unwrap_or(u32::MAX);
                            let at = *self
                                .sizes
                                .entry(pools.ident(id).to_ascii_lowercase())
                                .or_insert(next);
                            Size::Named(at)
                        }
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
    names: &'a FxHashSet<String>,
    unit_of: &'a FxHashMap<NodeId, UnitId>,
    /// The name being looked up, folded: one buffer for every identifier.
    folded: String,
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
            let names = self.names;
            for name in names {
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
                self.folded.clear();
                self.folded.push_str(pools.ident(name));
                self.folded.make_ascii_lowercase();
                let names = self.names;
                if let Some(known) = names.get(&self.folded) {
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
    /// Sized, to this constant or name when every path agrees on one.
    Sized(Option<Size>),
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

/// How many variables one dataflow run follows. A fact holds one state for each
/// of them at every node, so a routine with thousands of variables would hold
/// all of them at once; runs of this many keep the facts small.
const CHUNK: usize = 256;

/// The dataflow over the variables `range` of a routine.
struct Memptrs<'a> {
    range: Range<usize>,
    effects: &'a Effects,
}

impl Memptrs<'_> {
    /// The place of variable `var` in a fact, when the run follows it.
    fn slot(&self, var: usize) -> Option<usize> {
        self.range.contains(&var).then(|| var - self.range.start)
    }

    fn apply(&self, stmt: Option<NodeId>, fact: &mut [State], with_sizes: bool) {
        let Some(stmt) = stmt else { return };
        for &var in self.effects.touched.get(&stmt).into_iter().flatten() {
            if let Some(at) = self.slot(var) {
                fact[at] = State::Unknown;
            }
        }
        if with_sizes {
            for &(var, size) in self.effects.sized.get(&stmt).into_iter().flatten() {
                let Some(at) = self.slot(var) else { continue };
                fact[at] = match size {
                    Size::Zero => State::Unsized,
                    Size::Constant(_) | Size::Named(_) => State::Sized(Some(size)),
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
        vec![State::Unreached; self.range.len()]
    }

    fn boundary(&self, _cfg: &Cfg) -> Vec<State> {
        vec![State::Unsized; self.range.len()]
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

/// What the file says about the names that two statements size.
struct Facts<'a> {
    sites: &'a [Site],
    mentions: &'a [Mention],
}

/// The findings of one routine.
fn judge(
    ctx: &AnalysisContext,
    cfg: &Cfg,
    vars: &[&Candidate],
    facts: &Facts,
    out: &mut Vec<Diagnostic>,
) {
    let places = places(vars);
    let (effects, own) = routine_effects(cfg, &places, facts);
    if own.iter().all(|s| s.size == Size::Zero) {
        return;
    }
    let Some(verdict) = verdicts(cfg, &effects, &own, &places, vars.len()) else {
        return;
    };
    for site in &own {
        if verdict.get(&site.stmt).copied().unwrap_or(false) {
            out.push(finding(ctx, site, &own));
        }
    }
}

/// Whether each `SET-SIZE` statement of `own` that sizes to something other than
/// 0 does nothing on every path that reaches it. `None` when a run of the
/// dataflow goes over its budget.
fn verdicts(
    cfg: &Cfg,
    effects: &Effects,
    own: &[&Site],
    places: &FxHashMap<&str, usize>,
    variables: usize,
) -> Option<FxHashMap<NodeId, bool>> {
    let reachable = cfg.reachable();
    // A statement judged at every node that holds it, with the state before it.
    let mut verdict: FxHashMap<NodeId, bool> = FxHashMap::default();
    for start in (0..variables).step_by(CHUNK) {
        let range = start..(start + CHUNK).min(variables);
        let analysis = Memptrs {
            range: range.clone(),
            effects,
        };
        let mut solved = None;
        for site in own.iter().filter(|s| s.size != Size::Zero) {
            let var = places.get(site.name.as_str()).copied().unwrap_or(0);
            let Some(at) = analysis.slot(var) else {
                continue;
            };
            let solution = match &solved {
                Some(solution) => solution,
                None => solved.insert(solve_within(cfg, &analysis, default_budget(cfg)).ok()?),
            };
            let (mut all, mut any) = (true, false);
            for &n in cfg.nodes_of(site.stmt) {
                if !reachable.contains(n.index()) {
                    continue;
                }
                any = true;
                let mut before = solution.before(n).clone();
                // The statement's own touches come first: `SET-SIZE(m) = f(m)`.
                analysis.apply(Some(site.stmt), &mut before, false);
                all &= no_effect(before[at], site.size);
            }
            verdict.insert(site.stmt, any && all);
        }
    }
    Some(verdict)
}

/// Whether a `SET-SIZE` to `size` does nothing in the state `before`.
fn no_effect(before: State, size: Size) -> bool {
    match (before, size) {
        // The same constant, or the same identifier, twice: the second does
        // what the author expects.
        (State::Sized(Some(Size::Constant(old))), Size::Constant(new)) => old != new,
        (State::Sized(Some(Size::Named(old))), Size::Named(new)) => old != new,
        (State::Sized(_), _) => true,
        _ => false,
    }
}

/// The place of each variable among `vars`, by name.
fn places<'a>(vars: &[&'a Candidate]) -> FxHashMap<&'a str, usize> {
    let mut places = FxHashMap::default();
    for (at, var) in vars.iter().enumerate() {
        places.entry(var.name.as_str()).or_insert(at);
    }
    places
}

/// What the statements of one routine do to its variables, and the `SET-SIZE`
/// statements of those variables that the routine holds.
fn routine_effects<'a>(
    cfg: &Cfg,
    places: &FxHashMap<&str, usize>,
    facts: &Facts<'a>,
) -> (Effects, Vec<&'a Site>) {
    let mut effects = Effects {
        touched: FxHashMap::default(),
        sized: FxHashMap::default(),
    };
    for m in facts.mentions {
        if let (Some(stmt), Some(&var)) = (m.stmt, places.get(m.name.as_str())) {
            effects.touched.entry(stmt).or_default().push(var);
        }
    }
    let mut own: Vec<&Site> = Vec::new();
    for site in facts.sites {
        if let Some(&var) = places.get(site.name.as_str())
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
    (effects, own)
}

/// The finding for `site`, a `SET-SIZE` that does nothing, with a label on the
/// statement that sized the variable before it.
fn finding(ctx: &AnalysisContext, site: &Site, own: &[&Site]) -> Diagnostic {
    let earlier = own
        .iter()
        .filter(|s| s.name == site.name && s.size != Size::Zero && s.span.start < site.span.start)
        .max_by_key(|s| s.span.start);
    let mut d = Diagnostic::warning(
        HD006,
        format!(
            "`{}` already has a size, so this SET-SIZE does nothing",
            original_name(ctx.source, site.span, &site.name)
        ),
        file_span(ctx, without_period(ctx, site.span)),
    )
    .with_help("Set the size to 0 first to free the block, then set the new size.".to_string());
    if let Some(earlier) = earlier {
        let at = without_period(ctx, earlier.span);
        d = d.with_label(file_span(ctx, at), "sized here".to_string());
    }
    d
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
