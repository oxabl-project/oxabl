//! The supertypes of each type: the parent, the interfaces, the transitive set and the direct
//! subtypes.

use oxabl_semantic::builtin::format::{Group, MAX_PARENT_CHAIN};

use super::index::TypeIndex;
use super::model::CatalogModel;
use super::{Limits, WriteError, too_many};

pub(super) struct Graph {
    pub parent: Vec<Option<u32>>,
    pub ifaces: Vec<Vec<u32>>,
    /// Every supertype, transitive, sorted by id.
    pub ancestors: Vec<Vec<u32>>,
    /// The direct subtypes, sorted by id.
    pub subtypes: Vec<Vec<u32>>,
}

impl Graph {
    pub fn build(
        model: &CatalogModel,
        types: &TypeIndex,
        limits: Limits,
    ) -> Result<Graph, WriteError> {
        let count = types.len();
        let mut parent = Vec::with_capacity(count);
        let mut ifaces = Vec::with_capacity(count);
        for &position in &types.order {
            let ty = &model.types[position];
            let context = format!("{}: a supertype", ty.name);
            parent.push(match &ty.parent {
                Some(name) => Some(types.id(name, &context)?),
                None => None,
            });
            let mut direct = Vec::with_capacity(ty.interfaces.len());
            for name in &ty.interfaces {
                direct.push(types.id(name, &context)?);
            }
            ifaces.push(direct);
            if ty.type_params.len() > limits.type_params as usize {
                return Err(WriteError::TooMany {
                    what: "type parameters of one type",
                    count: ty.type_params.len(),
                    max: limits.type_params,
                });
            }
        }
        let mut graph = Graph {
            parent,
            ifaces,
            ancestors: Vec::new(),
            subtypes: vec![Vec::new(); count],
        };
        for id in 0..count {
            let name = &model.types[types.order[id]].name;
            graph.check_direct(id, name)?;
            let ancestors = graph.close(id, name, limits.ancestors)?;
            graph.ancestors.push(ancestors);
        }
        for id in 0..count {
            let sub = u32::try_from(id).map_err(|_| too_many(Group::Types, id))?;
            let supers: Vec<u32> = graph.parent[id]
                .iter()
                .chain(&graph.ifaces[id])
                .copied()
                .collect();
            for sup in supers {
                graph.subtypes[sup as usize].push(sub);
            }
        }
        Ok(graph)
    }

    /// The direct supertypes are distinct, and the parent chain is short.
    fn check_direct(&self, id: usize, name: &str) -> Result<(), WriteError> {
        let invalid = |why: &str| Err(WriteError::Invalid(format!("{name}: {why}")));
        let mut direct: Vec<u32> = self.parent[id]
            .iter()
            .chain(&self.ifaces[id])
            .copied()
            .collect();
        direct.sort_unstable();
        if direct.windows(2).any(|pair| pair[0] == pair[1]) {
            return invalid("a supertype is named twice");
        }
        let mut current = self.parent[id];
        for _ in 0..MAX_PARENT_CHAIN {
            let Some(next) = current else { return Ok(()) };
            current = self.parent[next as usize];
        }
        match current {
            None => Ok(()),
            Some(_) => invalid("the chain of parents is over 32 types"),
        }
    }

    /// The transitive supertypes of a type: a work list that stops at `MAX_ANCESTORS`.
    fn close(&self, id: usize, name: &str, max: u32) -> Result<Vec<u32>, WriteError> {
        let mut found: Vec<u32> = Vec::new();
        let mut pending: Vec<usize> = vec![id];
        while let Some(next) = pending.pop() {
            for &sup in self.parent[next].iter().chain(&self.ifaces[next]) {
                if sup as usize == id {
                    return Err(WriteError::Invalid(format!("{name}: a supertype cycle")));
                }
                if !found.contains(&sup) {
                    found.push(sup);
                    pending.push(sup as usize);
                }
            }
            if found.len() > max as usize {
                return Err(WriteError::TooMany {
                    what: "supertypes of one type",
                    count: found.len(),
                    max,
                });
            }
        }
        found.sort_unstable();
        Ok(found)
    }
}
