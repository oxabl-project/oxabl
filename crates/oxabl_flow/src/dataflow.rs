//! A worklist dataflow solver over a [`Cfg`].
//!
//! Implement [`Analysis`] and call [`solve`]. The fact type is any lattice
//! value; [`BitSet`] covers the usual "set of variables" or "set of handles".
//!
//! * A **may** analysis ("some path") joins with union and starts every node at
//!   the empty set.
//! * A **must** analysis ("every path", e.g. definite assignment) joins with
//!   intersection and starts every node at the full set, so a node's fact only
//!   shrinks as paths reach it. A node no path reaches keeps the full set.
//!
//! Raise edges leave a statement that did not complete. Override
//! [`Analysis::transfer_edge`] to treat them differently from the normal edges
//! (for example, a variable assigned by `x = f().` is not assigned on its
//! [`EdgeKind::Raise`](crate::EdgeKind::Raise) edge).
//!
//! # Termination
//!
//! At the target of every edge that goes back in the visiting order (a loop
//! head) the solver joins the node's previous fact into the new one. With
//! monotone transfers this changes nothing; with a transfer that is not, the
//! facts at the loop heads still only grow, so a lattice of finite height
//! reaches a fixed point. [`solve_within`] also bounds the work and reports
//! when the bound is hit.

use std::collections::VecDeque;

use crate::model::{Cfg, Edge, NodeIx, NodeKind};

/// Which way facts flow.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Direction {
    /// From the entry along edges: facts about the past (assignment, values).
    Forward,
    /// From the exits against edges: facts about the future (liveness).
    Backward,
}

/// A dataflow problem.
pub trait Analysis {
    type Fact: Clone + PartialEq;

    fn direction(&self) -> Direction;

    /// The start value of every node: the identity of [`join`](Self::join).
    fn initial(&self, cfg: &Cfg) -> Self::Fact;

    /// The fact at the entry (forward) or at every exit (backward).
    fn boundary(&self, cfg: &Cfg) -> Self::Fact;

    /// Merge `other` into `acc`: union for a may analysis, intersection for a
    /// must analysis.
    fn join(&self, acc: &mut Self::Fact, other: &Self::Fact);

    /// The effect of executing `node`.
    fn transfer(&self, cfg: &Cfg, node: NodeIx, fact: &mut Self::Fact);

    /// The effect of executing `node` when control leaves it by `edge`.
    /// Defaults to [`transfer`](Self::transfer).
    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut Self::Fact) {
        let _ = edge;
        self.transfer(cfg, node, fact);
    }

    /// Whether [`transfer_edge`](Self::transfer_edge) over `edge` discards
    /// `fact`: it gives one result for every such edge and fact, whatever
    /// node the edge leaves. A forward solve then takes one such edge in a
    /// visit of its target, however many lead there. Defaults to no.
    fn discards(&self, edge: &Edge, fact: &Self::Fact) -> bool {
        let _ = (edge, fact);
        false
    }

    /// Whether [`transfer_edge`](Self::transfer_edge) over `edge` turns `fact`
    /// into a fact that [`join`](Self::join) ignores, as for the fact of a
    /// node that no path has reached. A forward solve then skips the edge and
    /// copies nothing. Defaults to no.
    fn unreached(&self, cfg: &Cfg, edge: &Edge, fact: &Self::Fact) -> bool {
        let _ = (cfg, edge, fact);
        false
    }

    /// The work of one visit of a node whose joined fact is `fact`, charged
    /// against [`Limits::work`]. A visit clones, joins and compares facts, so a
    /// fact that grows with the unit should return its size here. Defaults to
    /// 1.
    fn fact_cost(&self, fact: &Self::Fact) -> usize {
        let _ = fact;
        1
    }
}

/// The solved facts of every node.
#[derive(Debug, Clone)]
pub struct Solution<F> {
    before: Vec<F>,
    after: Vec<F>,
}

impl<F> Solution<F> {
    /// The fact at the point just before `n` executes.
    pub fn before(&self, n: NodeIx) -> &F {
        &self.before[n.index()]
    }

    /// The fact at the point just after `n` executes. For a forward analysis
    /// this is [`Analysis::transfer`] of [`before`](Self::before); for a
    /// backward one it is the join over the successors.
    pub fn after(&self, n: NodeIx) -> &F {
        &self.after[n.index()]
    }
}

/// The facts of a forward solve just before each node.
#[derive(Debug, Clone)]
pub struct Entries<F>(Vec<F>);

impl<F> Entries<F> {
    /// The fact at the point just before `n` executes.
    pub fn before(&self, n: NodeIx) -> &F {
        &self.0[n.index()]
    }
}

/// Solve `analysis` over `cfg` to a fixed point.
pub fn solve<A: Analysis>(cfg: &Cfg, analysis: &A) -> Solution<A::Fact> {
    match solve_within(cfg, analysis, usize::MAX) {
        Ok(solution) => solution,
        Err(Exhausted) => unreachable!("an unbounded budget is never spent"),
    }
}

/// The work [`solve_within`] did not finish within its budget.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Exhausted;

/// A budget for [`solve_within`]: 64 visits per node.
pub fn default_budget(cfg: &Cfg) -> usize {
    cfg.node_count().saturating_mul(64)
}

/// The bounds of [`solve_bounded`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Limits {
    /// The most node visits.
    pub visits: usize,
    /// The most work: the sum of [`Analysis::fact_cost`] over the visits.
    pub work: usize,
}

/// Solve `analysis` over `cfg` to a fixed point, visiting at most `budget`
/// nodes. A caller that gets [`Exhausted`] has no answer for the unit.
pub fn solve_within<A: Analysis>(
    cfg: &Cfg,
    analysis: &A,
    budget: usize,
) -> Result<Solution<A::Fact>, Exhausted> {
    solve_bounded(
        cfg,
        analysis,
        Limits {
            visits: budget,
            work: usize::MAX,
        },
    )
}

/// Solve `analysis` over `cfg` to a fixed point within `limits`. A caller
/// that gets [`Exhausted`] has no answer for the unit.
pub fn solve_bounded<A: Analysis>(
    cfg: &Cfg,
    analysis: &A,
    limits: Limits,
) -> Result<Solution<A::Fact>, Exhausted> {
    match analysis.direction() {
        Direction::Forward => solve_forward(cfg, analysis, limits),
        Direction::Backward => solve_backward(cfg, analysis, limits),
    }
}

/// Nodes in reverse post-order from the entry, then the unreachable rest.
fn order(cfg: &Cfg) -> Vec<NodeIx> {
    let n = cfg.node_count();
    let mut seen = BitSet::new_empty(n);
    let mut post = Vec::with_capacity(n);
    // Each node keeps its place among its successors, so each edge is read once.
    let mut stack = vec![(cfg.entry(), cfg.successors(cfg.entry()))];
    seen.insert(cfg.entry().index());
    while let Some((node, successors)) = stack.last_mut() {
        let node = *node;
        match successors.next().map(|e| e.to) {
            Some(s) if seen.insert(s.index()) => stack.push((s, cfg.successors(s))),
            Some(_) => {}
            None => {
                post.push(node);
                stack.pop();
            }
        }
    }
    post.reverse();
    post.extend(
        (0..n)
            .filter(|&i| !seen.contains(i))
            .map(|i| NodeIx(i as u32)),
    );
    post
}

/// The place of each node in `order`, by its index.
fn positions(order: &[NodeIx]) -> Vec<u32> {
    let mut position = vec![0; order.len()];
    for (at, n) in (0..).zip(order) {
        position[n.index()] = at;
    }
    position
}

/// The nodes a forward solve has still to visit, taken in sweeps over the
/// reverse post-order. An edge that goes back waits for the next sweep, so a
/// node with many predecessors is visited after them, not once for each one.
struct Sweeps {
    order: Vec<NodeIx>,
    position: Vec<u32>,
    /// The positions left in this sweep. None of them comes before `at`.
    now: BitSet,
    /// The positions that wait for the next sweep.
    next: BitSet,
    /// The position of the last node taken.
    at: usize,
}

impl Sweeps {
    /// Every node of `order`, in the first sweep.
    fn new(order: Vec<NodeIx>) -> Self {
        let n = order.len();
        Self {
            position: positions(&order),
            now: BitSet::new_full(n),
            next: BitSet::new_empty(n),
            at: 0,
            order,
        }
    }

    fn pop(&mut self) -> Option<NodeIx> {
        let at = match self.now.first_from(self.at) {
            Some(at) => at,
            None => {
                std::mem::swap(&mut self.now, &mut self.next);
                self.now.first_from(0)?
            }
        };
        self.now.remove(at);
        self.at = at;
        Some(self.order[at])
    }

    fn push(&mut self, node: NodeIx) {
        let to = self.position[node.index()] as usize;
        if to > self.at {
            self.now.insert(to);
        } else {
            self.next.insert(to);
        }
    }
}

/// The targets of the edges that go back in `order`: every cycle has one.
fn heads(cfg: &Cfg, order: &[NodeIx], forward: bool) -> BitSet {
    let position = positions(order);
    let mut out = BitSet::new_empty(cfg.node_count());
    for &n in order {
        for e in cfg.successors(n) {
            let (from, to) = if forward {
                (e.from, e.to)
            } else {
                (e.to, e.from)
            };
            if position[from.index()] >= position[to.index()] {
                out.insert(to.index());
            }
        }
    }
    out
}

fn solve_forward<A: Analysis>(
    cfg: &Cfg,
    a: &A,
    limits: Limits,
) -> Result<Solution<A::Fact>, Exhausted> {
    let Entries(before) = solve_before(cfg, a, limits)?;
    let after = before
        .iter()
        .enumerate()
        .map(|(i, fact)| {
            let mut fact = fact.clone();
            a.transfer(cfg, NodeIx(i as u32), &mut fact);
            fact
        })
        .collect();
    Ok(Solution { before, after })
}

/// [`solve_bounded`] for a forward analysis whose caller reads only the facts
/// before each node. It computes no fact after a node, which costs a copy and
/// a transfer for each one.
pub fn solve_before<A: Analysis>(
    cfg: &Cfg,
    a: &A,
    limits: Limits,
) -> Result<Entries<A::Fact>, Exhausted> {
    assert!(
        a.direction() == Direction::Forward,
        "a backward solve reads the facts after"
    );
    let Limits {
        visits: mut budget,
        work: mut work_left,
    } = limits;
    let n = cfg.node_count();
    let initial = a.initial(cfg);
    let boundary = a.boundary(cfg);
    let start = |node: NodeIx| {
        if node == cfg.entry() {
            boundary.clone()
        } else {
            initial.clone()
        }
    };
    let mut before: Vec<A::Fact> = (0..n).map(|i| start(NodeIx(i as u32))).collect();
    let order = order(cfg);
    let heads = heads(cfg, &order, true);
    let mut work = Sweeps::new(order);
    // Scratch facts, so a fact that owns buffers reuses them through `clone_from`.
    let mut fact = initial.clone();
    let mut incoming = initial.clone();
    while let Some(node) = work.pop() {
        budget = budget.checked_sub(1).ok_or(Exhausted)?;
        // Whether `fact` holds the boundary or an edge yet.
        let mut filled = node == cfg.entry();
        if filled {
            fact.clone_from(&boundary);
        }
        // A join is idempotent: the edges that give one fact count once.
        let mut discarded = false;
        for e in cfg.predecessors(node) {
            let source = &before[e.from.index()];
            if a.unreached(cfg, e, source) {
                continue;
            }
            if a.discards(e, source) {
                if discarded {
                    continue;
                }
                discarded = true;
            }
            if filled {
                incoming.clone_from(source);
                a.transfer_edge(cfg, e.from, e, &mut incoming);
                a.join(&mut fact, &incoming);
            } else {
                // The initial value is the identity of the join.
                filled = true;
                fact.clone_from(source);
                a.transfer_edge(cfg, e.from, e, &mut fact);
            }
        }
        if !filled {
            fact.clone_from(&initial);
        }
        if heads.contains(node.index()) {
            a.join(&mut fact, &before[node.index()]);
        }
        work_left = work_left.checked_sub(a.fact_cost(&fact)).ok_or(Exhausted)?;
        if fact != before[node.index()] {
            std::mem::swap(&mut before[node.index()], &mut fact);
            for e in cfg.successors(node) {
                work.push(e.to);
            }
        }
    }
    Ok(Entries(before))
}

fn solve_backward<A: Analysis>(
    cfg: &Cfg,
    a: &A,
    limits: Limits,
) -> Result<Solution<A::Fact>, Exhausted> {
    let Limits {
        visits: mut budget,
        work: mut work_left,
    } = limits;
    let n = cfg.node_count();
    let initial = a.initial(cfg);
    let boundary = a.boundary(cfg);
    let is_exit = |node: NodeIx| matches!(cfg.node(node).kind, NodeKind::Exit(_));
    let start = |node: NodeIx| {
        if is_exit(node) {
            boundary.clone()
        } else {
            initial.clone()
        }
    };
    let mut before: Vec<A::Fact> = (0..n).map(|i| start(NodeIx(i as u32))).collect();
    let mut queued = BitSet::new_full(n);
    let order: Vec<NodeIx> = order(cfg).into_iter().rev().collect();
    let heads = heads(cfg, &order, false);
    let mut work: VecDeque<NodeIx> = order.into();
    let mut fact = initial.clone();
    let mut outgoing = initial.clone();
    while let Some(node) = work.pop_front() {
        budget = budget.checked_sub(1).ok_or(Exhausted)?;
        queued.remove(node.index());
        fact.clone_from(if is_exit(node) { &boundary } else { &initial });
        for e in cfg.successors(node) {
            outgoing.clone_from(&before[e.to.index()]);
            a.transfer_edge(cfg, node, e, &mut outgoing);
            a.join(&mut fact, &outgoing);
        }
        if heads.contains(node.index()) {
            a.join(&mut fact, &before[node.index()]);
        }
        work_left = work_left.checked_sub(a.fact_cost(&fact)).ok_or(Exhausted)?;
        if fact != before[node.index()] {
            std::mem::swap(&mut before[node.index()], &mut fact);
            for e in cfg.predecessors(node) {
                if queued.insert(e.from.index()) {
                    work.push_back(e.from);
                }
            }
        }
    }
    let after = (0..n)
        .map(|i| {
            let node = NodeIx(i as u32);
            let mut f = start(node);
            for e in cfg.successors(node) {
                a.join(&mut f, &before[e.to.index()]);
            }
            f
        })
        .collect();
    Ok(Solution { before, after })
}

/// A fixed-size set of small integers.
#[derive(Debug, PartialEq, Eq, Hash)]
pub struct BitSet {
    words: Vec<u64>,
    len: usize,
}

impl Clone for BitSet {
    fn clone(&self) -> Self {
        BitSet {
            words: self.words.clone(),
            len: self.len,
        }
    }

    /// Reuses the words: a solve copies a fact for each edge it takes.
    fn clone_from(&mut self, source: &Self) {
        self.words.clone_from(&source.words);
        self.len = source.len;
    }
}

impl BitSet {
    /// An empty set over `0..len`.
    pub fn new_empty(len: usize) -> Self {
        BitSet {
            words: vec![0; len.div_ceil(64)],
            len,
        }
    }

    /// The full set `0..len`.
    pub fn new_full(len: usize) -> Self {
        let mut s = BitSet {
            words: vec![u64::MAX; len.div_ceil(64)],
            len,
        };
        if !len.is_multiple_of(64)
            && let Some(last) = s.words.last_mut()
        {
            *last = (1u64 << (len % 64)) - 1;
        }
        s
    }

    /// The size of the universe.
    pub fn universe(&self) -> usize {
        self.len
    }

    pub fn contains(&self, i: usize) -> bool {
        i < self.len && self.words[i / 64] & (1 << (i % 64)) != 0
    }

    /// Add `i`; `true` if it was not there.
    pub fn insert(&mut self, i: usize) -> bool {
        let (w, bit) = (i / 64, 1u64 << (i % 64));
        let was = self.words[w] & bit != 0;
        self.words[w] |= bit;
        !was
    }

    /// Remove `i`; `true` if it was there.
    pub fn remove(&mut self, i: usize) -> bool {
        let (w, bit) = (i / 64, 1u64 << (i % 64));
        let was = self.words[w] & bit != 0;
        self.words[w] &= !bit;
        was
    }

    /// Union in place; `true` if `self` changed.
    pub fn union_with(&mut self, other: &BitSet) -> bool {
        let mut changed = false;
        for (a, b) in self.words.iter_mut().zip(&other.words) {
            let new = *a | b;
            changed |= new != *a;
            *a = new;
        }
        changed
    }

    /// Remove every member of `other`.
    pub fn subtract(&mut self, other: &BitSet) {
        for (a, b) in self.words.iter_mut().zip(&other.words) {
            *a &= !b;
        }
    }

    /// Intersection in place; `true` if `self` changed.
    pub fn intersect_with(&mut self, other: &BitSet) -> bool {
        let mut changed = false;
        for (a, b) in self.words.iter_mut().zip(&other.words) {
            let new = *a & b;
            changed |= new != *a;
            *a = new;
        }
        changed
    }

    /// The smallest member that is `from` or more.
    fn first_from(&self, from: usize) -> Option<usize> {
        let mut mask = u64::MAX << (from % 64);
        for (w, &word) in self.words.iter().enumerate().skip(from / 64) {
            if word & mask != 0 {
                return Some(w * 64 + (word & mask).trailing_zeros() as usize);
            }
            mask = u64::MAX;
        }
        None
    }

    pub fn is_empty(&self) -> bool {
        self.words.iter().all(|&w| w == 0)
    }

    pub fn count(&self) -> usize {
        self.words.iter().map(|w| w.count_ones() as usize).sum()
    }

    /// Members in increasing order.
    pub fn iter(&self) -> impl Iterator<Item = usize> + '_ {
        self.words.iter().enumerate().flat_map(|(w, &word)| {
            let mut bits = word;
            std::iter::from_fn(move || {
                (bits != 0).then(|| {
                    let b = bits.trailing_zeros() as usize;
                    bits &= bits - 1;
                    w * 64 + b
                })
            })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::BitSet;

    #[test]
    fn a_copy_into_a_set_keeps_its_buffer() {
        let source = BitSet::new_full(200);
        let mut set = BitSet::new_empty(200);
        let buffer = set.words.as_ptr();
        set.clone_from(&source);
        assert_eq!(set.words.as_ptr(), buffer);
        assert_eq!(set, source);
    }

    #[test]
    fn the_first_member_from_a_place_is_never_one_before_it() {
        let mut set = BitSet::new_empty(200);
        for member in [3, 70, 130] {
            set.insert(member);
        }
        for (from, first) in [
            (0, Some(3)),
            (3, Some(3)),
            (4, Some(70)),
            (70, Some(70)),
            (71, Some(130)),
            (131, None),
        ] {
            assert_eq!(set.first_from(from), first, "from {from}");
        }
    }
}
