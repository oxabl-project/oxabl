//! Transitive effect summaries over the call graph (section 8.6).
//!
//! Each routine is a node of an [`oxabl_index::calls::CallGraph`]. Its
//! summary is its own database effects plus those of every routine it calls,
//! with the call's record-loop depth added to the callee's shapes. The
//! components of the graph are solved callees first; a component with a cycle
//! is iterated to a fixed point, which the depth bound ([`MAX_DEPTH`]) makes
//! finite. A summary is **partial** when an effect may be missing: a call
//! whose target is not known, a unit whose own effects are not all known, or
//! a bound reached. It names every reason.

use oxabl_index::calls::{CallGraph, Callee, UnknownCall};
use oxabl_scope::{Lock, LockMode, Table};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::FileEffects;
use crate::model::{EffectUnknown, Op, UnitEffects};

/// Record-loop depths past this are counted as this.
pub const MAX_DEPTH: u8 = 4;
/// Effects past this many in one summary are dropped, and the summary is
/// partial ([`Partial::Bound`]).
pub const MAX_EFFECTS: usize = 512;
/// Rounds of the fixed point over one component before it stops, partial.
pub const MAX_ROUNDS: usize = 64;

/// The lock of a read in a summary.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum SummaryLock {
    /// A write.
    None,
    Mode(LockMode),
    /// The default `SHARE-LOCK`.
    Default,
    Unknown,
}

/// One database effect in a summary.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SummaryEffect {
    /// The table name, as defined; a table the schema does not have (or any
    /// table with no schema loaded) starts with `?`.
    pub table: String,
    pub op: Op,
    pub lock: SummaryLock,
    /// The record-loop depth, up to [`MAX_DEPTH`]: 0 once, 1 per row, 2 or
    /// more nested.
    pub depth: u8,
    /// `None` for a direct effect; else the routine called first on the way.
    pub via: Option<u32>,
}

/// Why a summary may miss effects.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Partial {
    /// The unit's own effects are not all known.
    Unit(EffectUnknown),
    /// A call's target is not known.
    Call(UnknownCall),
    /// A bound was reached (effects, rounds, or graph edges).
    Bound,
}

impl Partial {
    /// Kebab-case name used in reports.
    pub fn as_str(self) -> String {
        match self {
            Partial::Unit(u) => format!("unit:{}", u.as_str()),
            Partial::Call(c) => format!("call:{}", c.as_str()),
            Partial::Bound => "bound".to_string(),
        }
    }
}

/// The input for one node: its direct effects and calls.
#[derive(Debug, Clone, Default)]
pub struct Node {
    pub effects: Vec<SummaryEffect>,
    /// Each call with the record-loop depth of its site.
    pub calls: Vec<(Callee, u8)>,
    pub unknown: Vec<EffectUnknown>,
}

impl Node {
    /// The direct facts of one unit. `resolve` maps each call to a node or an
    /// Unknown; a call it maps to `None` is left out (a call that runs in
    /// another session, for one).
    pub fn of_unit(
        file: &FileEffects,
        unit: &UnitEffects,
        mut resolve: impl FnMut(&crate::UnitCall) -> Option<Callee>,
    ) -> Node {
        let mut effects: Vec<SummaryEffect> = file
            .unit_effects(unit.unit)
            .filter_map(|e| {
                let table = match &e.table {
                    Table::Database { .. } => e.table.qualified_name()?.into_owned(),
                    Table::Unknown(n)
                    | Table::Ambiguous { name: n, .. }
                    | Table::NotKnown { name: n, .. } => format!("?{n}"),
                    Table::TempTable { .. } => return None,
                };
                let lock = match e.lock {
                    None => SummaryLock::None,
                    Some(Lock::Explicit(m)) => SummaryLock::Mode(m),
                    Some(Lock::Default) => SummaryLock::Default,
                    Some(Lock::TempTable) => return None,
                    Some(Lock::Unknown(_)) => SummaryLock::Unknown,
                };
                Some(SummaryEffect {
                    table,
                    op: e.op,
                    lock,
                    depth: e.shape.depth().min(MAX_DEPTH),
                    via: None,
                })
            })
            .collect();
        effects.sort();
        effects.dedup();
        let calls = unit
            .calls
            .iter()
            .filter_map(|c| resolve(c).map(|t| (t, c.shape.depth().min(MAX_DEPTH))))
            .collect();
        Node {
            effects,
            calls,
            // A field named at run time leaves the table of a read known: a
            // summary is by table, so the reason belongs to the field
            // facts of the unit and not to its summary.
            unknown: unit
                .unknown
                .iter()
                .map(|(r, _)| *r)
                .filter(|r| *r != EffectUnknown::DynamicField)
                .collect(),
        }
    }
}

/// The transitive summary of one node.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Summary {
    /// Sorted, one per table, operation, lock and depth (the first `via`
    /// kept).
    pub effects: Vec<SummaryEffect>,
    /// Sorted reasons the summary may miss effects; empty when complete.
    pub partial: Vec<Partial>,
    /// The node is on a cycle of calls.
    pub recursive: bool,
}

impl Summary {
    /// Whether the summary is known to hold no database write: complete, and
    /// no create, update or delete.
    pub fn known_no_writes(&self) -> bool {
        self.partial.is_empty() && !self.effects.iter().any(|e| e.op.writes())
    }

    /// Whether any effect writes the database.
    pub fn writes(&self) -> bool {
        self.effects.iter().any(|e| e.op.writes())
    }
}

/// One effect while the summaries are solved. The table is its place in the
/// sorted table names, so a comparison reads no text and a copy allocates
/// nothing. The field order is the order of a summary: a direct effect
/// (`via` is `None`) before an inherited one, then the lowest `via`.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Row {
    table: u32,
    op: Op,
    lock: SummaryLock,
    depth: u8,
    via: Option<u32>,
}

/// A [`Summary`] in rows.
#[derive(Clone, Default, PartialEq, Eq)]
struct Solved {
    rows: Vec<Row>,
    partial: Vec<Partial>,
    recursive: bool,
}

/// Solve every node's summary. `nodes` and `graph` are indexed alike; the
/// graph's edges are the nodes' calls (see [`graph_of`]).
pub fn summarize(nodes: &[Node], graph: &CallGraph) -> Vec<Summary> {
    let (names, own) = rows_of(nodes);
    let mut out: Vec<Solved> = vec![Solved::default(); nodes.len()];
    for comp in graph.components() {
        let recursive = comp.len() > 1
            || nodes[comp[0] as usize]
                .calls
                .iter()
                .any(|(c, _)| *c == Callee::Node(comp[0]));
        for &n in &comp {
            out[n as usize] = base(&nodes[n as usize], &own[n as usize]);
            out[n as usize].recursive = recursive;
        }
        let mut rounds = 0;
        loop {
            let mut changed = false;
            for &n in &comp {
                let next = step(n, &nodes[n as usize], &own[n as usize], &out, recursive);
                if next != out[n as usize] {
                    out[n as usize] = next;
                    changed = true;
                }
            }
            rounds += 1;
            if !changed || !recursive {
                break;
            }
            if rounds >= MAX_ROUNDS {
                for &n in &comp {
                    add_partial(&mut out[n as usize].partial, Partial::Bound);
                }
                break;
            }
        }
    }
    if graph.truncated() {
        for s in &mut out {
            add_partial(&mut s.partial, Partial::Bound);
        }
    }
    out.into_iter()
        .map(|s| Summary {
            effects: s.rows.iter().map(|&row| effect_of(row, &names)).collect(),
            partial: s.partial,
            recursive: s.recursive,
        })
        .collect()
}

/// The table names of the nodes' effects, sorted, and each node's effects as
/// rows of them.
fn rows_of(nodes: &[Node]) -> (Vec<&str>, Vec<Vec<Row>>) {
    let effects = || nodes.iter().flat_map(|n| &n.effects);
    let distinct: FxHashSet<&str> = effects().map(|e| e.table.as_str()).collect();
    let mut names: Vec<&str> = distinct.into_iter().collect();
    names.sort_unstable();
    assert!(
        u32::try_from(names.len()).is_ok(),
        "a row names its table by a u32"
    );
    let places: FxHashMap<&str, u32> = names.iter().copied().zip(0..).collect();
    let row = |e: &SummaryEffect| Row {
        table: places[e.table.as_str()],
        op: e.op,
        lock: e.lock,
        depth: e.depth,
        via: e.via,
    };
    let own = nodes
        .iter()
        .map(|n| n.effects.iter().map(row).collect())
        .collect();
    (names, own)
}

/// The one place where a summary takes a table name.
fn effect_of(row: Row, names: &[&str]) -> SummaryEffect {
    oxabl_common::test_tally::count("effects.summary_name");
    SummaryEffect {
        table: names[row.table as usize].to_string(),
        op: row.op,
        lock: row.lock,
        depth: row.depth,
        via: row.via,
    }
}

/// The graph of the nodes' calls.
pub fn graph_of(nodes: &[Node]) -> CallGraph {
    let mut g = CallGraph::new(nodes.len());
    for (i, n) in nodes.iter().enumerate() {
        for (c, _) in &n.calls {
            g.add(i as u32, *c);
        }
    }
    g
}

fn add_partial(partial: &mut Vec<Partial>, p: Partial) {
    if let Err(i) = partial.binary_search(&p) {
        partial.insert(i, p);
    }
}

fn base(node: &Node, own: &[Row]) -> Solved {
    let mut s = Solved {
        rows: own.to_vec(),
        ..Solved::default()
    };
    for u in &node.unknown {
        add_partial(&mut s.partial, Partial::Unit(*u));
    }
    s
}

fn step(n: u32, node: &Node, own: &[Row], solved: &[Solved], recursive: bool) -> Solved {
    let mut s = base(node, own);
    s.recursive = recursive;
    for &(callee, depth) in &node.calls {
        match callee {
            Callee::Unknown(r) => add_partial(&mut s.partial, Partial::Call(r)),
            Callee::Node(m) => {
                debug_assert!((m as usize) < solved.len(), "node {n} calls a node");
                let c = &solved[m as usize];
                for p in &c.partial {
                    add_partial(&mut s.partial, *p);
                }
                s.rows.extend(c.rows.iter().map(|row| Row {
                    depth: (row.depth + depth).min(MAX_DEPTH),
                    via: Some(m),
                    ..*row
                }));
            }
        }
    }
    // One per table, operation, lock and depth: a direct effect before an
    // inherited one, then the lowest via.
    s.rows.sort();
    s.rows.dedup_by(|b, a| {
        a.table == b.table && a.op == b.op && a.lock == b.lock && a.depth == b.depth
    });
    if s.rows.len() > MAX_EFFECTS {
        s.rows.truncate(MAX_EFFECTS);
        add_partial(&mut s.partial, Partial::Bound);
    }
    s
}
