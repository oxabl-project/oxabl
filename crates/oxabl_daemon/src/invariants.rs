//! Protocol-aware internal invariant checks for a daemon [`Session`].
//!
//! These checks inspect internal state that black-box queries cannot observe
//! directly: the kept-path table and its compaction invariant, dependency-graph
//! edges against recorded file reads, open/closed buffer tables, completion
//! base ownership, the built-in uses that each kept file keeps (sorted, in range, and the index
//! that a search builds from them), and subtype index consistency.

use std::collections::HashSet;
use std::path::PathBuf;

use oxabl_index::EdgeKind;
use oxabl_pipeline::{ReverseGraph, Subject};

use crate::completion::Bases;
use crate::pass::KeptPass;
use crate::session::Session;
use crate::subtypes::IndexSlot;

/// The built-in types and member rows that the analysis of one kept file used, as ids of the
/// shipped catalog, each list sorted. A file that used none has no fact.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuiltinFact {
    pub file: PathBuf,
    pub types: Vec<u32>,
    pub members: Vec<u32>,
}

/// Summary of internal daemon state after all invariants pass.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvariantReport {
    /// Files kept in the latest completed workspace pass (0 if none ran).
    pub kept_file_count: usize,
    /// Distinct input paths kept in the latest pass's compacted path table.
    pub kept_path_count: usize,
    /// The built-in facts of the kept files, in the order of the pass.
    pub builtin_facts: Vec<BuiltinFact>,
    /// Open buffers held by the session.
    pub open_buffer_count: usize,
    /// Document slots currently retained by completion bases.
    pub completion_slot_count: usize,
    /// Whether a workspace pass currently holds the progress slot.
    pub workspace_pass_in_progress: bool,
    /// Whether a background subtype index build is currently running.
    pub subtype_building: bool,
    /// Whether the cached subtype index matches the current workspace graph.
    pub subtype_matches_pass: Option<bool>,
    /// Current `(buffer_generation, config_generation, schema_revision)`.
    pub generations: (u64, u64, u32),
}

/// Summary of subtype index slot state checked by [`IndexSlot::check_invariants`].
pub(crate) struct SubtypeReport {
    pub building: bool,
    pub matches_pass: Option<bool>,
}

/// Verify every internal invariant of `session`.
pub fn check_session(session: &Session) -> Result<InvariantReport, String> {
    session.check_buffer_tables()?;
    let (kept_file_count, kept_path_count, stored_graph, builtin_facts) = match session.workspace()
    {
        Some(snapshot) => {
            let (files, paths) = snapshot.kept.check_invariants(Some(&snapshot.graph))?;
            let facts = snapshot
                .kept
                .builtin_facts()
                .into_iter()
                .map(|(file, types, members)| BuiltinFact {
                    file,
                    types,
                    members,
                })
                .collect();
            (files, paths, Some(snapshot.graph), facts)
        }
        None => (0, 0, None, Vec::new()),
    };
    let open_keys: HashSet<String> = session.buffer_keys().into_iter().collect();
    let completion_slot_count = check_completion(&session.completion_bases(), &open_keys)?;
    let subtype = check_subtypes(&session.subtype_slot(), stored_graph.as_ref())?;
    let gens = session.generations();
    Ok(InvariantReport {
        kept_file_count,
        kept_path_count,
        builtin_facts,
        open_buffer_count: open_keys.len(),
        completion_slot_count,
        workspace_pass_in_progress: session.workspace_progress().is_some(),
        subtype_building: subtype.building,
        subtype_matches_pass: subtype.matches_pass,
        generations: (gens.buffers, gens.config, gens.schema),
    })
}

fn check_completion(bases: &Bases, open_keys: &HashSet<String>) -> Result<usize, String> {
    bases.check_invariants(open_keys)
}

fn check_subtypes(
    slot: &IndexSlot,
    stored_graph: Option<&std::sync::Arc<ReverseGraph>>,
) -> Result<SubtypeReport, String> {
    slot.check_invariants(stored_graph)
}

/// Verify that every file-backed reverse-graph edge matches a recorded input read
/// (or a full `SHARED` producer scan for `SharedProducer` edges).
pub(crate) fn check_graph_edges_match_reads(
    kept: &KeptPass,
    graph: &ReverseGraph,
) -> Result<(), String> {
    for file in kept.files().iter() {
        if graph.file_id(file).is_none() {
            return Err(format!(
                "kept file `{}` is missing from its ReverseGraph",
                file.display()
            ));
        }
    }
    let mut targets: Vec<PathBuf> = kept.table_paths().to_vec();
    for file in kept.files().iter() {
        targets.push(file.clone());
    }
    targets.sort();
    targets.dedup();
    for target in &targets {
        for edge in graph.file_edges(&Subject::file(target)) {
            let dependent = graph.file_path(edge.file);
            if !kept.has_entry(dependent) {
                return Err(format!(
                    "graph edge ({:?}) from `{}` to `{}` names a dependent not in kept entries",
                    edge.kind,
                    dependent.display(),
                    target.display()
                ));
            }
            check_edge_input(kept, dependent, target, edge.kind)?;
        }
    }
    Ok(())
}

fn check_edge_input(
    kept: &KeptPass,
    dependent: &std::path::Path,
    target: &std::path::Path,
    kind: EdgeKind,
) -> Result<(), String> {
    match kind {
        EdgeKind::DirectInclude
        | EdgeKind::TransitiveInclude
        | EdgeKind::ClassReference
        | EdgeKind::ProgramReference => {
            if !kept.entry_reads_path(dependent, target) {
                return Err(format!(
                    "graph edge ({kind:?}) from `{}` to `{}` has no matching recorded input read",
                    dependent.display(),
                    target.display()
                ));
            }
        }
        EdgeKind::SharedProducer => {
            if !kept.is_scanned() {
                return Err(format!(
                    "SharedProducer edge from `{}` to `{}` exists while kept.scanned is false",
                    dependent.display(),
                    target.display()
                ));
            }
        }
        EdgeKind::SchemaTable | EdgeKind::SchemaSequence | EdgeKind::SchemaLookup => {}
    }
    Ok(())
}
