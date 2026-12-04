//! The flattened surface of each type: its own members and every member of its supertypes, with
//! the hidden members removed. `docs/design/builtin-data-layout.md`, "Surfaces".

use std::collections::HashSet;

use oxabl_semantic::builtin::format::{Group, MAX_SURFACE_ENTRIES};

use super::graph::Graph;
use super::intern::Pools;
use super::rows::Rows;
use super::{WriteError, too_many};

/// The surface of each type: pairs of a name id and a member row, sorted by name id.
pub(super) struct Surfaces {
    pub entries: Vec<Vec<(u32, u32)>>,
    pub total: usize,
}

/// Two members of a type and its supertypes with this key are the same member: the nearer one
/// hides the farther one. An enum value, a property, a variable and an event hide only their own
/// kind, and a method hides a method with the same parameter types and directions.
type HideKey = (u32, u32, Vec<(u32, u32)>);

impl Surfaces {
    /// `shared` is the type whose rows are the shared tail: no surface holds them.
    pub fn build(
        graph: &Graph,
        rows: &Rows,
        pools: &Pools,
        shared: Option<u32>,
    ) -> Result<Surfaces, WriteError> {
        let mut entries = Vec::with_capacity(graph.parent.len());
        let mut total = 0usize;
        for id in 0..graph.parent.len() {
            let surface = one_surface(id, graph, rows, pools, shared);
            total += surface.len();
            if total > MAX_SURFACE_ENTRIES as usize {
                return Err(too_many(Group::Surface, total));
            }
            entries.push(surface);
        }
        Ok(Surfaces { entries, total })
    }
}

/// The types of one surface in layers of the same distance from the type, nearest first. A
/// layer lists the parent before the interfaces.
fn layers(id: usize, graph: &Graph) -> Vec<Vec<usize>> {
    let mut seen: HashSet<usize> = HashSet::from([id]);
    let mut layers = vec![vec![id]];
    // The graph has no cycle, so a layer is new at most once for each type.
    for _ in 0..graph.parent.len() {
        let mut next = Vec::new();
        for &ty in &layers[layers.len() - 1] {
            for &sup in graph.parent[ty].iter().chain(&graph.ifaces[ty]) {
                if seen.insert(sup as usize) {
                    next.push(sup as usize);
                }
            }
        }
        if next.is_empty() {
            return layers;
        }
        layers.push(next);
    }
    layers
}

fn hide_key(row: usize, rows: &Rows, pools: &Pools) -> HideKey {
    let row = &rows.rows[row];
    let signature = pools.lists[row.list as usize]
        .iter()
        .map(|param| (param.ty, param.mode & 0b11))
        .collect();
    (row.name, row.kind.bits(), signature)
}

/// Add the rows of the shared object tail that the surface gives a name for, and that no row of
/// the surface overrides. A reader takes the tail only for a name that the surface lacks, so a
/// type with a member of the name of an `Object` member (a static `Equals`, a `ToString` with
/// other parameters) would hide the `Object` row, and the call `ToString()` on it would have no
/// candidate. The rows come after every layer, so the nearer rows stay first. Only the names
/// that the surface holds get a row: the other surfaces stay small, and the tail serves them.
fn append_object_rows(
    entries: &mut Vec<(u32, u32)>,
    hidden: &HashSet<HideKey>,
    rows: &Rows,
    pools: &Pools,
    object: usize,
) {
    let held: HashSet<u32> = entries.iter().map(|&(name, _)| name).collect();
    for row in rows.per_type[object].surface_rows() {
        let key = hide_key(row as usize, rows, pools);
        if held.contains(&key.0) && !hidden.contains(&key) {
            entries.push((key.0, row));
        }
    }
}

fn one_surface(
    id: usize,
    graph: &Graph,
    rows: &Rows,
    pools: &Pools,
    shared: Option<u32>,
) -> Vec<(u32, u32)> {
    let mut entries: Vec<(u32, u32)> = Vec::new();
    let mut hidden: HashSet<HideKey> = HashSet::new();
    for layer in layers(id, graph) {
        let mut this_layer: Vec<HideKey> = Vec::new();
        for ty in layer {
            if shared.is_some_and(|object| object as usize == ty) {
                continue;
            }
            for row in rows.per_type[ty].surface_rows() {
                let key = hide_key(row as usize, rows, pools);
                if hidden.contains(&key) {
                    continue;
                }
                entries.push((key.0, row));
                this_layer.push(key);
            }
        }
        hidden.extend(this_layer);
    }
    // The tail owner has an empty surface.
    if let Some(object) = shared
        .map(|object| object as usize)
        .filter(|&object| object != id)
    {
        append_object_rows(&mut entries, &hidden, rows, pools, object);
    }
    entries.sort_by_key(|&(name, _)| name);
    entries
}
