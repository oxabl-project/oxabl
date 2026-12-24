//! Find references and the call hierarchy across a workspace.
//!
//! The unit that asks is analysed first, on its own snapshot, and gives the
//! referent and the answer within that unit. When other files can name the
//! referent ([`Referent::is_local`]), the workspace dependency graph
//! ([`reference_graph`]) names the units to search, and each is analysed on a
//! worker thread with a fresh snapshot. No snapshot is held while the
//! workspace pass runs, so an edit is never kept waiting for it.
//!
//! Every reason the answer can be short goes into [`ReferenceAnswer::gaps`]:
//! a workspace with no include path, an index that is out of date, files that
//! could not be analysed, references that did not resolve, calls through a
//! handle or an object oxabl cannot follow, and a search that stopped at
//! [`MAX_UNITS`].

use std::collections::HashMap;
use std::collections::hash_map::Entry;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Condvar, Mutex};
use std::time::Duration;

use oxabl_index::calls::MAX_SITES;
use oxabl_pipeline::schema_document::{
    GapSummary, SchemaObject, object_places, object_table, request_objects, use_index_name,
    written_in,
};
use oxabl_pipeline::{
    CallItem, Gap, IncomingCall, ItemKey, Occurrence, OutgoingCall, Reach, ReferenceMemo, Referent,
    RenameSubject, ReverseGraph, Search, SearchOutlines, Target, UnitIncoming, UnitReferences,
    dedupe_spans, fold_gaps, includers_of,
};

use crate::db::{NavigationUnit, SearchedRoot, with_shared_navigation};
use crate::methods::{ReferenceGraph, reference_graph};
use crate::{SessionHost, canonical_path};

/// The most other units one request analyses.
pub const MAX_UNITS: usize = 2_000;

/// How often a unit is analysed again after an edit cancelled its analysis.
const ATTEMPTS: usize = 3;

/// What a references or call hierarchy request asks.
#[derive(Debug, Clone)]
pub enum ReferenceQuery {
    /// The places that name what the name at byte `offset` of `file` refers
    /// to. `file` is the root or an include its expansion reads.
    References {
        file: PathBuf,
        offset: u32,
        include_declaration: bool,
    },
    /// The places that run the program of the unit that asks (a root file
    /// that is neither a class nor an include). A program has no declaration.
    Program,
    /// The call hierarchy items at byte `offset` of `file`.
    Prepare { file: PathBuf, offset: u32 },
    /// What a rename of the name at byte `offset` of `file` to `new_name` edits:
    /// the references, with the declarations, and the reasons the rename is
    /// not safe (`docs/design/rename.md`). With no new name, the name is
    /// checked as it is: the question of `prepareRename`.
    Rename {
        file: PathBuf,
        offset: u32,
        new_name: Option<String>,
    },
    /// The places that name a table, a field or an index of the schema, asked
    /// from a `.df` document: the uses in code, and the places of the
    /// configured `.df` files that name it. No unit asks, so `root` of
    /// [`answer_references`] is only the file the request is about.
    Schema {
        object: SchemaObject,
        include_declaration: bool,
        /// The path and the text of the `.df` document the cursor is in. The
        /// editor holds the text, and the disk may hold another.
        document: Option<(PathBuf, Arc<str>)>,
    },
    /// What a rename of a database table or field to `new_name` edits in code:
    /// the places of the uses of the object, and the reasons the new name is
    /// unsafe in the units that read its table. No unit asks, so `root` of
    /// [`answer_references`] is only the file the request is about. The edit of
    /// the `.df` files is made by [`crate::rename`].
    RenameSchema {
        /// The object of each database that the rename changes.
        objects: Vec<SchemaObject>,
        new_name: String,
    },
    /// The callers of an item.
    Incoming(CallItem),
    /// The callees of an item.
    Outgoing(CallItem),
}

/// The answer to a [`ReferenceQuery`], with the text of every file it places a
/// span in.
#[derive(Debug, Clone, Default)]
pub struct ReferenceAnswer {
    pub locations: Vec<Target>,
    pub items: Vec<CallItem>,
    pub incoming: Vec<IncomingCall>,
    pub outgoing: Vec<OutgoingCall>,
    /// Why the answer can miss something. Empty for a complete answer.
    pub gaps: Vec<Gap>,
    /// The calls of the workspace that no search follows and that can reach the
    /// referent, as the short text a count shows ([`Search::counts`]).
    pub count_reasons: Vec<String>,
    pub texts: HashMap<PathBuf, Arc<str>>,
    /// Whether the name or item asked about refers to something. An empty
    /// `locations` of an answer that is not `resolved` is not a count of zero.
    pub resolved: bool,
    /// Whether a later request can give another answer with no edit between:
    /// the workspace pass was not ready, failed or was dated. A caller keeps
    /// no such answer.
    pub volatile: bool,
    /// Whether the referent is a member of a class: a supertype's callers can
    /// reach it through an override or an implementation.
    pub member: bool,
    /// Whether a class file declares the referent as a member, not through an
    /// include.
    pub data_member: bool,
    /// The workspace pass the search read, for [`Pass::is_current`]. `None`
    /// when the answer read no pass.
    pub pass: Option<Pass>,
    /// For a rename: why the name at the cursor cannot be renamed, from its
    /// kind alone.
    pub refusal: Option<String>,
    /// For a rename: what can reach the referent and that no search follows.
    pub hidden: Vec<String>,
    /// The name of the referent, as declared.
    pub name: String,
    /// For a rename: the kind of the declaration, and each declaration of the
    /// referent at its name.
    pub rename_kind: Option<oxabl_pipeline::OutlineKind>,
    pub declarations: Vec<Target>,
    /// For the rename of a class or an interface: what it is.
    pub class: Option<oxabl_pipeline::ClassSubject>,
    /// The file of the program that a rename is of.
    pub(crate) program: Option<PathBuf>,
    /// For a rename: the units that the search analysed.
    pub searched: Vec<PathBuf>,
    /// For a rename: places that spell the name and that a unit binds to
    /// another declaration.
    pub elsewhere: Vec<oxabl_pipeline::OtherBinding>,
    /// For a rename: the places that each unit binds to the referent.
    pub bound_here: Vec<oxabl_pipeline::OtherBinding>,
    /// Workspace files that can hide a dependency edge of this search, in full,
    /// formatted as `<path>: <reason>` for logging.
    pub blocking_files: Vec<String>,
    /// Workspace files that oxabl knows it cannot read and that can hide a
    /// dependency edge of this search, in full, formatted as `<path>:
    /// <reason>`. A rename skips them and names them.
    pub skipped_files: Vec<String>,
    /// For a rename: the database table or field that the name at the cursor
    /// is. The rename of it is made by [`crate::rename::rename_schema_object`];
    /// the answer holds nothing else.
    pub schema: Option<SchemaObject>,
    /// For a rename: the places of the units that can name its subject at run
    /// time, which the rename does not change. A class or program rename and
    /// the strings of the whole workspace add theirs.
    pub dynamic: Vec<oxabl_pipeline::DynamicUse>,
}

/// The identity of a workspace pass: it holds no part of the pass, and tells
/// whether the pass is still the one a later request reads.
#[derive(Debug, Clone)]
pub struct Pass(std::sync::Weak<oxabl_pipeline::ReverseGraph>);

impl Pass {
    /// Whether the workspace pass that a request now reads is this one and is
    /// current. Blocks as long as a request does for a pass that is not, so
    /// callers keep it off the LSP thread. `false` when `cancel` is set, or
    /// when the workspace cannot say.
    pub fn is_current(&self, host: &SessionHost, session_root: &Path, cancel: &AtomicBool) -> bool {
        Pass::current(host, session_root, &|| cancel.load(Ordering::Relaxed))
            .is_some_and(|current| current.same(self))
    }

    /// The workspace pass that a request now reads, when it is current. Blocks
    /// as [`is_current`](Self::is_current) does. `None` when `stop` says so,
    /// or when the workspace cannot say.
    pub fn current(
        host: &SessionHost,
        session_root: &Path,
        stop: &dyn Fn() -> bool,
    ) -> Option<Pass> {
        match graph_or_stop(host, session_root, stop, &|| {}) {
            Ok(Ok(Ok(graph))) if graph.gaps.is_empty() => Some(Pass(Arc::downgrade(&graph.graph))),
            _ => None,
        }
    }

    /// Whether this is the pass of `graph`.
    pub(crate) fn is_of(&self, graph: &Arc<ReverseGraph>) -> bool {
        self.same(&Pass(Arc::downgrade(graph)))
    }

    /// Whether both are one pass.
    pub fn same(&self, other: &Pass) -> bool {
        std::sync::Weak::ptr_eq(&self.0, &other.0)
    }
}

/// Why a request has no answer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReferenceError {
    /// Edits cancelled the analysis of the unit that asked.
    Modified,
    /// The unit that asked gives no answer.
    Failed(String),
    /// The client cancelled the request.
    Cancelled,
    /// A rename that is not safe, and why: it makes no edit.
    Refused(String),
}

/// What the unit that asked gives.
enum Local {
    /// The whole answer.
    Done(ReferenceAnswer),
    /// The referent, and what this unit holds of it, with the texts it read.
    Search(Referent, Part, HashMap<PathBuf, Arc<str>>, Option<Rename>),
}

/// The new name of a rename, with what a unit needs to check it.
#[derive(Clone)]
struct Rename {
    subject: RenameSubject,
    new_name: String,
}

/// Answer `query` for the unit `root` of the workspace at `session_root`.
///
/// Blocks until a workspace pass is current when other files can name the
/// referent, so callers keep it off the LSP thread. Stops with
/// [`ReferenceError::Cancelled`] once `cancel` is set.
pub fn answer_references(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    query: &ReferenceQuery,
    cancel: &AtomicBool,
) -> Result<ReferenceAnswer, ReferenceError> {
    let stop = || cancel.load(Ordering::Relaxed);
    answer_batch(host, session_root, root, std::slice::from_ref(query), &stop)
        .answers
        .pop()
        .unwrap_or(Err(ReferenceError::Cancelled))
}

/// The answers to several queries of one unit, from one search: the unit
/// that asks is analysed once, and so is each other file that one of the
/// referents can be named in. Each answer is the one [`answer_references`]
/// gives for its query alone.
#[derive(Debug, Default)]
pub struct BatchAnswer {
    /// One for each query, in their order.
    pub answers: Vec<Result<ReferenceAnswer, ReferenceError>>,
    /// The other files the search analysed, once for each analysis.
    pub analysed: Vec<PathBuf>,
}

/// Answer each of `queries` for the unit `root`, in one search. Stops, and
/// every answer is [`ReferenceError::Cancelled`], once `stop` says so; `stop`
/// is asked often while the search waits.
pub fn answer_batch(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    queries: &[ReferenceQuery],
    stop: &dyn Fn() -> bool,
) -> BatchAnswer {
    let every = |error: ReferenceError| BatchAnswer {
        answers: queries.iter().map(|_| Err(error.clone())).collect(),
        analysed: Vec::new(),
    };
    // A query from a `.df` document has no unit to analyse.
    let from_unit = queries.iter().any(|query| {
        !matches!(
            query,
            ReferenceQuery::Schema { .. } | ReferenceQuery::RenameSchema { .. }
        )
    });
    let mut locals = if from_unit {
        match analyse(host, session_root, root, |unit| {
            let (mut read, mut memo) = (HashMap::new(), ReferenceMemo::default());
            let label = || format!("references {}", root.display());
            let locals = oxabl_common::test_tally::within(label, || {
                queries
                    .iter()
                    .map(|query| local_answer(unit, query, &mut read, &mut memo))
                    .collect::<Vec<_>>()
            });
            report_tally(&label());
            locals
        }) {
            None => return every(ReferenceError::Modified),
            Some(Err(reason)) => return every(ReferenceError::Failed(reason)),
            Some(Ok(locals)) => locals,
        }
    } else {
        queries
            .iter()
            .map(|_| Local::Done(ReferenceAnswer::default()))
            .collect()
    };
    let mut extras: HashMap<usize, Vec<Target>> = HashMap::new();
    // The queries whose answer a later request can change with no edit between.
    let mut unsettled: std::collections::HashSet<usize> = std::collections::HashSet::new();
    for (at, query) in queries.iter().enumerate() {
        if let ReferenceQuery::RenameSchema { objects, new_name } = query {
            match schema_rename_local(host, session_root, objects, new_name) {
                Ok(local) => locals[at] = local,
                Err(error) => return every(error),
            }
            continue;
        }
        if let ReferenceQuery::Schema {
            object,
            include_declaration,
            document,
        } = query
        {
            match schema_local(
                host,
                session_root,
                (object, *include_declaration, document.as_ref()),
                stop,
            ) {
                Ok((local, extra, volatile)) => {
                    locals[at] = local;
                    extras.insert(at, extra);
                    if volatile {
                        unsettled.insert(at);
                    }
                }
                Err(error) => return every(error),
            }
        }
    }
    let mut answers: Vec<Option<Result<ReferenceAnswer, ReferenceError>>> =
        (0..queries.len()).map(|_| None).collect();
    let mut searches: Vec<Pending> = Vec::new();
    for (at, local) in locals.into_iter().enumerate() {
        match local {
            Local::Done(answer) => answers[at] = Some(Ok(answer)),
            Local::Search(mut referent, part, texts, rename) => {
                if rename.is_some() {
                    reach_includers(&mut referent, &part);
                }
                searches.push(Pending {
                    at,
                    incoming: matches!(part, Part::Incoming(..)),
                    include_declaration: matches!(
                        queries[at],
                        ReferenceQuery::References {
                            include_declaration: true,
                            ..
                        } | ReferenceQuery::Rename { .. }
                    ),
                    rename,
                    hidden: Vec::new(),
                    gaps: referent.gaps.clone(),
                    referent,
                    local: Some(part),
                    texts,
                    units: Vec::new(),
                    volatile: unsettled.contains(&at),
                    pass: None,
                    count_reasons: Vec::new(),
                    blocking_files: Vec::new(),
                    skipped_files: Vec::new(),
                    extra: extras.remove(&at).unwrap_or_default(),
                });
            }
        }
    }
    if searches.is_empty() {
        return BatchAnswer {
            answers: answers
                .into_iter()
                .map(|answer| answer.unwrap_or(Err(ReferenceError::Cancelled)))
                .collect(),
            analysed: Vec::new(),
        };
    }
    let cancelled = || every(ReferenceError::Cancelled);
    let mut pass_graph: Option<Arc<ReverseGraph>> = None;
    if searches.iter().any(|search| !search.referent.is_local()) {
        if stop() {
            return cancelled();
        }
        // These leave out or date the whole search, so they are gaps of each
        // answer, not standing ones.
        let graph = match graph_or_stop(host, session_root, stop, &|| {}) {
            Ok(graph) => graph,
            Err(_) => return cancelled(),
        };
        for search in searches
            .iter_mut()
            .filter(|search| !search.referent.is_local())
        {
            match &graph {
                Ok(Ok(graph)) => {
                    search.volatile |= !graph.gaps.is_empty();
                    search.pass = Some(Pass(Arc::downgrade(&graph.graph)));
                    pass_graph = Some(Arc::clone(&graph.graph));
                    search
                        .gaps
                        .extend(graph.gaps.iter().cloned().map(Gap::of_referent));
                    let found = if search.referent.is_builtin() {
                        match builtin_search(host, session_root, root, graph, &search.referent) {
                            Ok(found) => found,
                            Err(reason) => {
                                search.volatile = true;
                                search.gaps.push(Gap::of_referent(format!(
                                    "other files are not searched: {reason}"
                                )));
                                continue;
                            }
                        }
                    } else {
                        search
                            .referent
                            .search_in(&graph.graph, root, Some(session_root), MAX_UNITS)
                    };
                    search.gaps.extend(found.gaps);
                    search.count_reasons = found.counts;
                    search.hidden = found.hidden;
                    search.blocking_files = found.blocking_files;
                    search.skipped_files = found.skipped;
                    search.units = found.units;
                }
                Ok(Err(reason)) => {
                    search.volatile = true;
                    search.gaps.push(Gap::of_referent(format!(
                        "other files are not searched: {reason}"
                    )));
                }
                Err(error) => {
                    search.volatile = true;
                    search.gaps.push(Gap::of_referent(format!(
                        "other files are not searched: {error}"
                    )));
                }
            }
        }
        if stop() {
            return cancelled();
        }
    }

    // Each file once, with the referents that can be named in it.
    let mut units: Vec<PathBuf> = Vec::new();
    let mut wanted: Vec<Vec<usize>> = Vec::new();
    let mut at_unit: HashMap<&Path, usize> = HashMap::new();
    let mut unit_of: Vec<Vec<usize>> = Vec::with_capacity(searches.len());
    for (s, search) in searches.iter().enumerate() {
        let mut mine = Vec::with_capacity(search.units.len());
        for unit in &search.units {
            let u = *at_unit.entry(unit.as_path()).or_insert_with(|| {
                units.push(unit.clone());
                wanted.push(Vec::new());
                units.len() - 1
            });
            wanted[u].push(s);
            mine.push(u);
        }
        unit_of.push(mine);
    }
    drop(at_unit);
    let referents: Arc<Vec<(Referent, bool, Option<Rename>)>> = Arc::new(
        searches
            .iter()
            .map(|search| {
                (
                    search.referent.clone(),
                    search.incoming,
                    search.rename.clone(),
                )
            })
            .collect(),
    );
    let units = Arc::new(units);
    let remote = search_units(host, session_root, &units, stop, move |unit, at| {
        let (mut read, mut memo) = (HashMap::new(), ReferenceMemo::default());
        wanted[at]
            .iter()
            .map(|&s| {
                let (referent, incoming, rename) = &referents[s];
                // A panic costs this referent in this unit, not the others.
                let part = oxabl_common::catch_panic(|| {
                    if oxabl_common::INJECTION_ENABLED {
                        oxabl_common::panic_if_injected(
                            &format!(
                                "{}:{}",
                                oxabl_common::panic_sites::REFERENCE_PART,
                                referent.name
                            ),
                            &unit.source,
                        );
                    }
                    unit_part(
                        unit,
                        (referent, rename.as_ref()),
                        *incoming,
                        &mut read,
                        &mut memo,
                    )
                })
                .map_err(|panic| {
                    // What the panic left behind is not trusted.
                    (read, memo) = (HashMap::new(), ReferenceMemo::default());
                    format!("its analysis failed: {panic}")
                });
                (s, part)
            })
            .collect::<Vec<_>>()
    });
    if stop() {
        return BatchAnswer {
            analysed: remote.analysed,
            ..cancelled()
        };
    }
    let analysed = remote.analysed;
    // The parts of each unit, by search.
    let mut parts: Vec<Option<Result<Vec<Option<PartOutcome>>, String>>> =
        (0..units.len()).map(|_| None).collect();
    for (u, outcome) in remote.outcomes {
        parts[u] = Some(outcome.map(|found| {
            let mut by_search: Vec<Option<PartOutcome>> =
                (0..searches.len()).map(|_| None).collect();
            for (s, part) in found {
                by_search[s] = Some(part);
            }
            by_search
        }));
    }
    for (s, search) in searches.into_iter().enumerate() {
        let mut remote = Vec::with_capacity(unit_of[s].len());
        let mut failed: Vec<(PathBuf, String)> = Vec::new();
        for &u in &unit_of[s] {
            match &mut parts[u] {
                Some(Ok(by_search)) => match by_search[s].take() {
                    Some(Ok(part)) => remote.push(part),
                    Some(Err(reason)) => failed.push((units[u].clone(), reason)),
                    None => failed.push((units[u].clone(), "it was not searched".to_string())),
                },
                Some(Err(reason)) => failed.push((units[u].clone(), reason.clone())),
                None => failed.push((units[u].clone(), "no thread could analyse it".to_string())),
            }
        }
        let at = search.at;
        let mut search = search;
        if let (Some(rename), Some(graph)) = (&search.rename, &pass_graph) {
            let analysed: Vec<&Path> = std::iter::once(root)
                .chain(search.units.iter().map(PathBuf::as_path))
                .collect();
            let local = search.local.iter();
            let parts: Vec<&Part> = local.chain(remote.iter().map(|(part, _)| part)).collect();
            let reasons = unreached_includers(graph, &analysed, &parts, &rename.subject);
            search.hidden.extend(reasons);
        }
        let searched = search.rename.as_ref().map(|_| {
            let units = search.units.iter().cloned();
            std::iter::once(root.to_path_buf()).chain(units).collect()
        });
        let mut answer = search.finish(remote, failed);
        answer.searched = searched.unwrap_or_default();
        answers[at] = Some(Ok(answer));
    }
    BatchAnswer {
        answers: answers
            .into_iter()
            .map(|answer| answer.unwrap_or(Err(ReferenceError::Cancelled)))
            .collect(),
        analysed,
    }
}

/// The other files that use the built-in type or member `referent`, from the built-in uses that
/// the workspace pass kept for each file. The files under the sources of the OpenEdge
/// installation are left out: they are not read. `Err` says why no search is possible.
fn builtin_search(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    graph: &ReferenceGraph,
    referent: &Referent,
) -> Result<Search, String> {
    let held = host.with(|sessions| sessions.get(session_root)?.workspace());
    // The pass that the graph came from keeps the uses: a later pass is another search.
    let workspace = held
        .filter(|workspace| Arc::ptr_eq(&workspace.graph, &graph.graph))
        .ok_or_else(|| "the workspace pass changed while the search started".to_string())?;
    let mut holders = workspace
        .kept
        .builtin_holders(referent.builtin_type(), referent.builtin_members());
    let sources = installation_sources(&workspace);
    holders.retain(|file| !sources.iter().any(|folder| file.starts_with(folder)));
    Ok(referent.search_builtin(
        &graph.graph,
        (root, Some(session_root)),
        &holders,
        MAX_UNITS,
    ))
}

/// The folders that hold the sources of the OpenEdge installation: `[workspace.sources].dlc`
/// (or `OXABL_DLC_SOURCES`), and the include paths that came from a `$DLC` entry. No search
/// of a built-in name reads a file in them.
pub(crate) fn installation_sources(workspace: &crate::session::WorkspaceSnapshot) -> Vec<PathBuf> {
    workspace
        .config
        .dlc_sources
        .iter()
        .chain(&workspace.config.dlc_include_paths)
        .map(|folder| oxabl_index::search::normalize_lexically(folder))
        .collect()
}

/// The places that name each of the sequences `sequences`, and what can hide
/// more of them, for a lens: the answer of a references search, the same one,
/// made for all in one search. One entry for each name, in order; `None` when
/// the answer is not known yet (the search was stopped, a pass that an edit
/// dated, an error). It waits for a workspace pass and for the analysis of each
/// unit, so a thread that serves a request never calls it.
pub fn sequences_uses(
    host: &SessionHost,
    session_root: &Path,
    sequences: &[String],
    stop: &dyn Fn() -> bool,
) -> Vec<Option<SequenceUses>> {
    let queries: Vec<ReferenceQuery> = sequences
        .iter()
        .map(|sequence| ReferenceQuery::Schema {
            object: SchemaObject::Sequence {
                sequence: sequence.clone(),
            },
            include_declaration: false,
            document: None,
        })
        .collect();
    answer_batch(host, session_root, session_root, &queries, stop)
        .answers
        .into_iter()
        .map(|answer| {
            let answer = answer.ok()?;
            if !answer.resolved || answer.volatile {
                return None;
            }
            let places = answer
                .locations
                .iter()
                .filter_map(|target| {
                    let span = target.span?;
                    Some(oxabl_pipeline::usage::PlaceUsage {
                        path: target.path.clone(),
                        start: span.start,
                        end: span.end,
                        include: oxabl_workspace::is_include_fragment(&target.path),
                    })
                })
                .collect();
            let incomplete = answer.gaps.iter().map(|gap| gap.reason.clone()).collect();
            Some(SequenceUses { places, incomplete })
        })
        .collect()
}

/// What [`sequences_uses`] found for one sequence.
#[derive(Debug, Clone, Default)]
pub struct SequenceUses {
    pub places: Vec<oxabl_pipeline::usage::PlaceUsage>,
    /// Why the places can be short; empty when nothing can hide a use.
    pub incomplete: Vec<String>,
}

/// A rename edits a place in an include for each unit that expands it, so
/// each unit that includes a file that holds a place of the referent can
/// bind that place to another declaration. Make those units part of the
/// search.
fn reach_includers(referent: &mut Referent, part: &Part) {
    let Part::References(found) = part else {
        return;
    };
    for occurrence in &found.occurrences {
        let path = &occurrence.place.path;
        let reach = Reach::Included {
            include: path.clone(),
            kind: oxabl_pipeline::OutlineKind::Variable,
        };
        if oxabl_workspace::is_include_fragment(path) && !referent.reach.contains(&reach) {
            referent.reach.push(reach);
        }
    }
}

/// A place of the name in an include that a unit includes and that no search
/// of the rename analysed: that unit can bind the place to another
/// declaration, and the edit would break it. `parts` are the units the search
/// analysed.
fn unreached_includers(
    graph: &ReverseGraph,
    analysed: &[&Path],
    parts: &[&Part],
    subject: &RenameSubject,
) -> Vec<String> {
    let mut includes: Vec<&Path> = Vec::new();
    for part in parts {
        if let Part::References(found) = part {
            for occurrence in &found.occurrences {
                let path = occurrence.place.path.as_path();
                if oxabl_workspace::is_include_fragment(path) && !includes.contains(&path) {
                    includes.push(path);
                }
            }
        }
    }
    let mut reasons = Vec::new();
    for include in includes {
        let missed: Vec<PathBuf> = includers_of(graph, include)
            .into_iter()
            .filter(|includer| !analysed.contains(&includer.as_path()))
            .collect();
        if let Some(first) = missed.first() {
            reasons.push(format!(
                "`{}` is written in the include {}, which {} unit(s) also include and no search \
                 of this rename read, such as {}: one of them can bind it to another declaration",
                subject.referent.name,
                include.file_name().unwrap_or_default().to_string_lossy(),
                missed.len(),
                first.file_name().unwrap_or_default().to_string_lossy()
            ));
        }
    }
    reasons
}

/// A query whose referent other files can name, while its search runs.
struct Pending {
    /// The index of the query.
    at: usize,
    referent: Referent,
    incoming: bool,
    include_declaration: bool,
    /// What the unit that asked holds of the referent.
    local: Option<Part>,
    rename: Option<Rename>,
    hidden: Vec<String>,
    texts: HashMap<PathBuf, Arc<str>>,
    gaps: Vec<Gap>,
    /// The other files to search, in their order.
    units: Vec<PathBuf>,
    volatile: bool,
    pass: Option<Pass>,
    count_reasons: Vec<String>,
    blocking_files: Vec<String>,
    skipped_files: Vec<String>,
    /// Places that no unit gives: the names in the `.df` files.
    extra: Vec<Target>,
}

impl Pending {
    /// The answer from the parts of the other files, in the order of
    /// [`units`](Self::units), and the files that gave none.
    fn finish(
        mut self,
        remote: Vec<TextedPart>,
        failed: Vec<(PathBuf, String)>,
    ) -> ReferenceAnswer {
        let referent = &self.referent;
        let include_declaration = self.include_declaration;
        let incoming = self.incoming;
        let mut texts = std::mem::take(&mut self.texts);
        let mut gaps = std::mem::take(&mut self.gaps);
        let mut answer = ReferenceAnswer::default();
        let mut unresolved = 0;
        let mut grouped: HashMap<ItemKey, usize> = HashMap::new();
        let parts = self
            .local
            .take()
            .map(|local| (local, HashMap::new()))
            .into_iter()
            .chain(remote);
        for (part, part_texts) in parts {
            // The first text of a file is the one its spans were measured on: a
            // later analysis can have read an edit.
            for (path, text) in part_texts {
                texts.entry(path).or_insert(text);
            }
            match part {
                Part::References(found) => {
                    unresolved += found.unresolved_calls;
                    gaps.extend(found.gaps);
                    answer.elsewhere.extend(found.elsewhere);
                    answer.bound_here.extend(found.bound_here);
                    answer.dynamic.extend(found.dynamic);
                    answer
                        .locations
                        .extend(kept_locations(found.occurrences, include_declaration));
                }
                Part::Incoming(found) => {
                    unresolved += found.unresolved_calls;
                    gaps.extend(found.gaps);
                    merge_incoming(&mut answer.incoming, &mut grouped, found.calls);
                }
            }
        }
        answer.locations.append(&mut self.extra);
        if include_declaration && !incoming {
            answer.locations.extend(
                referent
                    .declarations()
                    .into_iter()
                    .filter(|target| texts.contains_key(&target.path)),
            );
        }
        if !failed.is_empty() {
            let (path, reason) = &failed[0];
            gaps.push(Gap::of_referent(format!(
                "{} file(s) that can name `{}` could not be analysed, such as {}: {reason}",
                failed.len(),
                referent.name,
                path.display()
            )));
        }
        if unresolved > 0 {
            gaps.push(Gap::of_referent(format!(
                "{unresolved} call(s) of a routine named `{}` go through a handle, a super \
                 procedure or an object whose class oxabl does not know, and can call it",
                referent.name
            )));
        }
        let mut gaps = fold_gaps(gaps);
        let mut seen = Vec::new();
        gaps.retain(|gap| {
            let new = !seen.contains(gap);
            if new {
                seen.push(gap.clone());
            }
            new
        });
        answer.locations.sort_by(|a, b| {
            (&a.path, a.span.map(|s| s.start)).cmp(&(&b.path, b.span.map(|s| s.start)))
        });
        answer.locations.dedup();
        finish_incoming(&mut answer.incoming);
        answer.gaps = gaps;
        answer.count_reasons = self.count_reasons;
        answer.texts = texts;
        answer.resolved = true;
        answer.volatile = self.volatile;
        answer.member = referent.is_member();
        answer.data_member = referent.is_class_member();
        answer.pass = self.pass;
        answer.hidden = std::mem::take(&mut self.hidden);
        answer.name = referent.name.clone();
        answer.rename_kind = self.rename.as_ref().map(|rename| rename.subject.kind);
        answer.class = self
            .rename
            .as_ref()
            .and_then(|rename| rename.subject.class.clone());
        answer.program = self
            .rename
            .as_ref()
            .and_then(|rename| rename.subject.program.clone());
        answer.declarations = referent.declarations();
        answer.blocking_files = std::mem::take(&mut self.blocking_files);
        answer.skipped_files = std::mem::take(&mut self.skipped_files);
        answer
    }
}

/// Test builds only: write what the work of `label` counted, in the lines that
/// `oxabl` prints for `OXABL_TEST_TALLY`.
pub fn report_tally(label: &str) {
    if oxabl_common::INJECTION_ENABLED
        && std::env::var_os("OXABL_TEST_TALLY").is_some()
        && let Some(counts) = oxabl_common::test_tally::counts()
    {
        use std::io::Write;
        for (named, event, count) in counts {
            if named == label {
                let _ = writeln!(
                    std::io::stderr(),
                    "oxabl-test: tally {event} {count} {label}"
                );
            }
        }
    }
}

/// Test builds only: write the reads of each path counted so far, in the lines
/// of [`report_tally`].
pub fn report_file_reads() {
    use oxabl_common::test_tally::{FILE_READ, counts};
    if oxabl_common::INJECTION_ENABLED
        && std::env::var_os("OXABL_TEST_FS_TALLY").is_some()
        && let Some(counts) = counts()
    {
        for (path, event, count) in counts {
            if event == FILE_READ {
                crate::stderr::log(&format!("oxabl-test: tally {event} {count} {path}"));
            }
        }
    }
}

/// What one unit holds of `referent`, with the texts of the files it names.
/// `read` and `memo` keep what the unit has read and resolved, for the other
/// referents.
fn unit_part(
    unit: &NavigationUnit<'_, '_, '_>,
    (referent, rename): (&Referent, Option<&Rename>),
    incoming: bool,
    read: &mut HashMap<PathBuf, Option<Arc<str>>>,
    memo: &mut ReferenceMemo,
) -> TextedPart {
    let mut texts = HashMap::new();
    let part = if incoming {
        let found = unit.navigation.incoming_calls(referent);
        for call in &found.calls {
            read_into(unit, read, &mut texts, &call.from.path);
        }
        Part::Incoming(found)
    } else {
        let found = match rename {
            Some(rename) if rename.subject.schema.is_some() => {
                let navigation = unit.navigation;
                let mut found =
                    navigation.schema_rename_references(&rename.subject, &rename.new_name, memo);
                let old = &rename.subject.referent.name;
                found.gaps.extend(
                    navigation.rename_definition_gaps(old, &unit.source, &|path| unit.read(path)),
                );
                found.gaps.extend(navigation.rename_inactive_gaps(
                    &[old, &rename.new_name],
                    &unit.source,
                    &|path| unit.read(path),
                ));
                found
            }
            Some(rename) => {
                let navigation = unit.navigation;
                let mut found =
                    navigation.rename_references(&rename.subject, &rename.new_name, memo);
                found.gaps.extend(navigation.rename_definition_gaps(
                    &rename.subject.referent.name,
                    &unit.source,
                    &|path| unit.read(path),
                ));
                found.gaps.extend(navigation.rename_inactive_gaps(
                    &[&rename.subject.referent.name, &rename.new_name],
                    &unit.source,
                    &|path| unit.read(path),
                ));
                found.gaps.extend(navigation.rename_label_gaps(
                    &rename.subject,
                    &found.occurrences,
                    &unit.source,
                    &|path| unit.read(path),
                ));
                found
            }
            None => unit.navigation.references_with(referent, memo),
        };
        for occurrence in &found.occurrences {
            read_into(unit, read, &mut texts, &occurrence.place.path);
        }
        for dynamic in &found.dynamic {
            read_into(unit, read, &mut texts, &dynamic.place.path);
        }
        for declaration in referent.declarations() {
            read_into(unit, read, &mut texts, &declaration.path);
        }
        Part::References(found)
    };
    (part, texts)
}

/// The answer within the unit that asked.
fn local_answer(
    unit: &NavigationUnit<'_, '_, '_>,
    query: &ReferenceQuery,
    read: &mut HashMap<PathBuf, Option<Arc<str>>>,
    memo: &mut ReferenceMemo,
) -> Local {
    let navigation = unit.navigation;
    let mut answer = ReferenceAnswer::default();
    match query {
        ReferenceQuery::Prepare { file, offset } => {
            answer.items = navigation.prepare_call_hierarchy(&unit.spelled(file), *offset);
            for item in &answer.items {
                read_into(unit, read, &mut answer.texts, &item.path);
            }
            Local::Done(answer)
        }
        ReferenceQuery::Outgoing(item) => {
            match navigation.outgoing_calls(item) {
                Ok(outgoing) => {
                    if outgoing.truncated {
                        answer.gaps.push(Gap::of_referent(format!(
                            "the unit has more than {MAX_SITES} calls: the rest are not listed"
                        )));
                    }
                    answer.gaps.extend(outgoing.gaps);
                    answer.outgoing = outgoing.calls;
                }
                Err(reason) => answer.gaps.push(Gap::of_referent(reason)),
            }
            read_into(unit, read, &mut answer.texts, &item.path);
            for call in &answer.outgoing {
                read_into(unit, read, &mut answer.texts, &call.to.path);
            }
            Local::Done(answer)
        }
        ReferenceQuery::References { file, offset, .. } => {
            let file = unit.spelled(file);
            let referent = navigation
                .builtin_referent_at(&file, *offset)
                .or_else(|| navigation.referent_at(&file, *offset));
            match referent {
                Some(referent) => {
                    let (part, texts) = unit_part(unit, (&referent, None), false, read, memo);
                    Local::Search(referent, part, texts, None)
                }
                None => Local::Done(answer),
            }
        }
        ReferenceQuery::Schema { .. } | ReferenceQuery::RenameSchema { .. } => Local::Done(answer),
        ReferenceQuery::Rename {
            file,
            offset,
            new_name,
        } => rename_answer(unit, (file, *offset, new_name.as_deref()), read, memo),
        ReferenceQuery::Program => match navigation.program_referent() {
            Some(referent) => {
                let (part, texts) = unit_part(unit, (&referent, None), false, read, memo);
                Local::Search(referent, part, texts, None)
            }
            None => Local::Done(answer),
        },
        ReferenceQuery::Incoming(item) => match navigation.referent_of(item) {
            Some(referent) => {
                let (part, texts) = unit_part(unit, (&referent, None), true, read, memo);
                Local::Search(referent, part, texts, None)
            }
            None => Local::Done(answer),
        },
    }
}

/// The text a search reads of a `.df` file: the document when it is that file.
fn df_text(
    fs: &dyn oxabl_workspace::FileSystem,
    file: &Path,
    document: Option<&(PathBuf, Arc<str>)>,
) -> Option<Arc<str>> {
    match document {
        Some((path, text)) if *path == canonical_path(file) => Some(Arc::clone(text)),
        _ => fs.read(file).ok(),
    }
}

/// The places of `objects` in the schema files, and the text of each file that
/// writes one of them.
fn df_places(
    (pipeline, fs): (
        &oxabl_pipeline::PipelineConfig,
        &dyn oxabl_workspace::FileSystem,
    ),
    objects: &[SchemaObject],
    (include_declaration, document): (bool, Option<&(PathBuf, Arc<str>)>),
) -> (Vec<Target>, HashMap<PathBuf, Arc<str>>) {
    let mut texts: HashMap<PathBuf, Arc<str>> = HashMap::new();
    let mut places = Vec::new();
    for file in &pipeline.schema_files {
        let Some(written) = written_in(pipeline, file, objects) else {
            continue;
        };
        let Some(text) = df_text(fs, file, document) else {
            continue;
        };
        let tree = oxabl_pipeline::schema_document::parse(&text);
        for place in object_places(&tree, &written) {
            if place.declares && !include_declaration {
                continue;
            }
            places.push(Target {
                path: file.clone(),
                span: Some(place.span),
            });
        }
        texts.insert(file.clone(), text);
    }
    (places, texts)
}

/// What a search from a `.df` document starts from, in place of the unit that
/// asks: the referent of a table or a field, searched over the files that read
/// the table, and the places of the configured `.df` files that name the
/// object. An index has no key in code, so its places are the `USE-INDEX` names
/// of the searches that the last workspace pass chose it for.
fn schema_local(
    host: &SessionHost,
    session_root: &Path,
    (object, include_declaration, document): (&SchemaObject, bool, Option<&(PathBuf, Arc<str>)>),
    stop: &dyn Fn() -> bool,
) -> Result<(Local, Vec<Target>, bool), ReferenceError> {
    let taken = host.with(|sessions| {
        let session = sessions.get(session_root)?;
        let config = session.database().config();
        Some((
            Arc::clone(&config.pipeline),
            Arc::clone(&config.fs),
            session.buffer_overlay(),
        ))
    });
    let Some((pipeline, fs, overlay)) = taken else {
        return Err(ReferenceError::Failed("no session".to_string()));
    };
    let asked = document.map(|(path, _)| path.as_path());
    let objects = request_objects(&pipeline, asked, object);
    let (places, texts) = df_places(
        (&pipeline, fs.as_ref()),
        &objects,
        (include_declaration, document),
    );
    let schema = &pipeline.schema;
    if matches!(object, SchemaObject::Index { .. }) {
        // The index of each database that holds the table.
        let found: Vec<(&str, String)> = objects
            .iter()
            .filter_map(|object| {
                let SchemaObject::Index { table, index } = object else {
                    return None;
                };
                let def = schema.get_by_id(object_table(schema, table)?)?;
                let found = def.get_index(&oxabl_schema::fold_atom(index))?;
                Some((table.as_str(), found.display_name.clone()))
            })
            .collect();
        if found.is_empty() {
            return Ok((Local::Done(ReferenceAnswer::default()), Vec::new(), false));
        }
        let overlaid = crate::db::OverlayFs {
            overlay,
            inner: Arc::clone(&fs),
        };
        let mut answer = ReferenceAnswer::default();
        for (table, index) in found {
            let one = index_answer(host, session_root, (table, &index), &overlaid, stop)?;
            answer.resolved = one.resolved;
            answer.name = one.name;
            answer.volatile |= one.volatile;
            answer.locations.extend(one.locations);
            answer.gaps.extend(one.gaps);
            answer.texts.extend(one.texts);
        }
        answer.locations.extend(places);
        for (path, text) in texts {
            answer.texts.entry(path).or_insert(text);
        }
        answer.locations.sort_by(|a, b| {
            (&a.path, a.span.map(|s| s.start)).cmp(&(&b.path, b.span.map(|s| s.start)))
        });
        answer.locations.dedup();
        return Ok((Local::Done(answer), Vec::new(), false));
    }
    let Some(mut referent) = Referent::of_schema_objects(schema, &objects) else {
        return Ok((Local::Done(ReferenceAnswer::default()), Vec::new(), false));
    };
    let volatile = add_usage_gaps(host, session_root, object, &mut referent, stop)?;
    let part = Part::References(UnitReferences::default());
    Ok((Local::Search(referent, part, texts, None), places, volatile))
}

/// A dynamic query, a field named at run time and the other gaps of the usage
/// rows can name any table and any field, and the dependency graph does not see
/// them. They are the same for every request of the workspace. A sequence has no
/// usage rows: its own gap is the computed name of `DYNAMIC-NEXT-VALUE`, which
/// the search of its referent reports. Gives `true` when the rows are not
/// available: a later request can then answer otherwise with no edit between.
fn add_usage_gaps(
    host: &SessionHost,
    session_root: &Path,
    object: &SchemaObject,
    referent: &mut Referent,
    stop: &dyn Fn() -> bool,
) -> Result<bool, ReferenceError> {
    if matches!(object, SchemaObject::Sequence { .. }) {
        return Ok(false);
    }
    match crate::usage::prepare_until(host, session_root, stop) {
        Err(error) => Err(ReferenceError::Failed(format!("{error:?}"))),
        Ok(crate::usage::Prepared::Stopped) => Err(ReferenceError::Cancelled),
        Ok(crate::usage::Prepared::Unavailable(reason)) => {
            // Not used needs no unknown that can reach the object: with no
            // rows, a dynamic use can be there.
            referent.gaps.push(usage_unknown(&reason));
            Ok(true)
        }
        Ok(crate::usage::Prepared::Ready(ready)) => {
            let found = GapSummary::of(&ready.index).code_reasons();
            referent.gaps.extend(found.into_iter().map(Gap::standing));
            Ok(false)
        }
    }
}

/// The gap of an answer that could not read the usage rows of the workspace.
fn usage_unknown(reason: &str) -> Gap {
    Gap::of_referent(format!(
        "the uses that the usage rows hold (a dynamic query, a field named at run time) are not \
         known: {reason}"
    ))
}

/// What the rename of a database table or field starts from, in place of the
/// unit that asks: the referent of the object, searched over the files that
/// read its table, with the new name that each unit checks. The places in the
/// `.df` files and the gaps of the usage rows are judged by
/// [`crate::rename::rename_schema_object`].
fn schema_rename_local(
    host: &SessionHost,
    session_root: &Path,
    objects: &[SchemaObject],
    new_name: &str,
) -> Result<Local, ReferenceError> {
    let schema = host.with(|sessions| {
        let session = sessions.get(session_root)?;
        Some(Arc::clone(&session.database().config().pipeline))
    });
    let Some(pipeline) = schema else {
        return Err(ReferenceError::Failed("no session".to_string()));
    };
    let found = Referent::of_schema_objects(&pipeline.schema, objects);
    let (Some(referent), Some(object)) = (found, objects.first()) else {
        return Ok(Local::Done(ReferenceAnswer::default()));
    };
    let kind = match object {
        SchemaObject::Table { .. } => oxabl_pipeline::OutlineKind::TempTable,
        _ => oxabl_pipeline::OutlineKind::Field,
    };
    let rename = Rename {
        subject: RenameSubject {
            referent: referent.clone(),
            kind,
            schema: Some(object.clone()),
            class: None,
            program: None,
        },
        new_name: new_name.to_string(),
    };
    let part = Part::References(UnitReferences::default());
    Ok(Local::Search(referent, part, HashMap::new(), Some(rename)))
}

/// The place of the `USE-INDEX` name of each of `searches` that chose `index`
/// by it, with the text of its file, and how many such searches had no place.
fn use_index_places(
    searches: &[oxabl_pipeline::usage::SearchUsage],
    index: &str,
    fs: &dyn oxabl_workspace::FileSystem,
) -> (Vec<(Target, Arc<str>)>, usize) {
    let mut places = Vec::new();
    let mut unplaced = 0usize;
    for search in searches {
        let access = &search.access;
        let names_it = access.kind == "index"
            && access.reason == Some("use-index")
            && access
                .index
                .as_deref()
                .is_some_and(|chosen| chosen.eq_ignore_ascii_case(index));
        if !names_it {
            continue;
        }
        let path = &search.place.path;
        let placed = fs.read(path).ok().and_then(|text| {
            let span = use_index_name(&text, search.place.start, index)?;
            Some((span, text))
        });
        match placed {
            Some((span, text)) => {
                let target = Target {
                    path: path.clone(),
                    span: Some(span),
                };
                places.push((target, text));
            }
            None => unplaced += 1,
        }
    }
    (places, unplaced)
}

/// The places of an index: the `USE-INDEX` names of the searches that the last
/// workspace pass says chose it that way, and the gaps that can hide more.
/// [`oxabl_pipeline::usage::MAX_SEARCHES`] bounds the searches that are read,
/// and the phrase of each is read for at most a window of text.
fn index_answer(
    host: &SessionHost,
    session_root: &Path,
    (table, index): (&str, &str),
    fs: &dyn oxabl_workspace::FileSystem,
    stop: &dyn Fn() -> bool,
) -> Result<ReferenceAnswer, ReferenceError> {
    let mut answer = ReferenceAnswer {
        resolved: true,
        name: index.to_string(),
        ..ReferenceAnswer::default()
    };
    let prepared = crate::usage::prepare_until(host, session_root, stop);
    let ready = match prepared {
        Err(error) => return Err(ReferenceError::Failed(format!("{error:?}"))),
        Ok(crate::usage::Prepared::Stopped) => return Err(ReferenceError::Cancelled),
        Ok(crate::usage::Prepared::Unavailable(reason)) => {
            answer.volatile = true;
            answer.gaps.push(Gap::of_referent(format!(
                "the uses of `{index}` are not known: {reason}"
            )));
            return Ok(answer);
        }
        Ok(crate::usage::Prepared::Ready(ready)) => ready,
    };
    let schema = &ready.workspace.config.schema;
    let id = object_table(schema, table);
    let Some((id, usage)) = id.and_then(|id| Some((id, ready.index.index_usage(schema, id)?)))
    else {
        answer.gaps.push(Gap::of_referent(format!(
            "the last workspace pass read a schema without `{table}`: the uses of `{index}` \
             are not known"
        )));
        return Ok(answer);
    };
    let (places, unplaced) = use_index_places(&usage.searches, index, fs);
    for (target, text) in places {
        answer.texts.entry(target.path.clone()).or_insert(text);
        answer.locations.push(target);
    }
    if unplaced > 0 {
        answer.gaps.push(Gap::of_referent(format!(
            "{unplaced} search(es) choose `{index}` by `USE-INDEX`, and oxabl cannot place the \
             name in the text"
        )));
    }
    if usage.truncated {
        answer.gaps.push(Gap::of_referent(format!(
            "the list of the searches of `{table}` stops at {}",
            oxabl_pipeline::usage::MAX_SEARCHES
        )));
    }
    let undecided = ready
        .index
        .index_choice(schema, id, index)
        .is_none_or(|choice| choice.undecided);
    if undecided {
        answer.gaps.push(Gap::of_referent(format!(
            "a search of `{table}` whose index oxabl cannot name, or code it cannot analyse, can \
             name `{index}` with `USE-INDEX`"
        )));
    }
    Ok(answer)
}

/// The answer within the unit for a rename: the references of the name with
/// the checks of the new name, or the reason the name cannot be renamed.
fn rename_answer(
    unit: &NavigationUnit<'_, '_, '_>,
    (file, offset, new_name): (&Path, u32, Option<&str>),
    read: &mut HashMap<PathBuf, Option<Arc<str>>>,
    memo: &mut ReferenceMemo,
) -> Local {
    if let Some(builtin) = unit
        .navigation
        .builtin_referent_at(&unit.spelled(file), offset)
    {
        return Local::Done(ReferenceAnswer {
            refusal: Some(format!(
                "`{}` is built in: Progress declares it, so no file of the workspace can rename it",
                builtin.name
            )),
            ..ReferenceAnswer::default()
        });
    }
    match unit.navigation.rename_subject(&unit.spelled(file), offset) {
        Ok(subject) if subject.schema.is_some() => {
            let mut answer = ReferenceAnswer {
                schema: subject.schema.clone(),
                ..ReferenceAnswer::default()
            };
            if new_name.is_none() {
                // `prepareRename` asks for the name at the cursor only: the
                // place in this unit, with no other file and no workspace pass.
                let rename = Rename {
                    new_name: subject.referent.name.clone(),
                    subject,
                };
                let referent = rename.subject.referent.clone();
                let (part, texts) = unit_part(unit, (&referent, Some(&rename)), false, read, memo);
                if let Part::References(found) = part {
                    answer.locations = found
                        .occurrences
                        .into_iter()
                        .map(|occurrence| occurrence.place)
                        .filter(|place| {
                            place.path == file
                                && place
                                    .span
                                    .is_some_and(|span| span.start <= offset && offset <= span.end)
                        })
                        .collect();
                    answer.texts = texts;
                }
            }
            Local::Done(answer)
        }
        Ok(subject) => {
            let rename = Rename {
                new_name: new_name.map_or_else(|| subject.referent.name.clone(), str::to_string),
                subject,
            };
            let referent = rename.subject.referent.clone();
            let (part, texts) = unit_part(unit, (&referent, Some(&rename)), false, read, memo);
            Local::Search(referent, part, texts, Some(rename))
        }
        Err(reason) => Local::Done(ReferenceAnswer {
            refusal: Some(reason),
            ..ReferenceAnswer::default()
        }),
    }
}

/// Put the text of `path` into `texts`, read once for the unit through `read`.
fn read_into(
    unit: &NavigationUnit<'_, '_, '_>,
    read: &mut HashMap<PathBuf, Option<Arc<str>>>,
    texts: &mut HashMap<PathBuf, Arc<str>>,
    path: &Path,
) {
    if texts.contains_key(path) {
        return;
    }
    let text = match read.get(path) {
        Some(text) => text.clone(),
        None => {
            let text = unit.read(path);
            read.insert(path.to_path_buf(), text.clone());
            text
        }
    };
    if let Some(text) = text {
        texts.insert(path.to_path_buf(), text);
    }
}

fn kept_locations(found: Vec<Occurrence>, include_declaration: bool) -> Vec<Target> {
    found
        .into_iter()
        .filter(|occurrence| include_declaration || !occurrence.declaration)
        .map(|occurrence| occurrence.place)
        .collect()
}

/// Add each unit's callers to `into`, one entry per caller. The spans of an
/// entry are sorted and without repeats at the end ([`finish_incoming`]).
fn merge_incoming(
    into: &mut Vec<IncomingCall>,
    grouped: &mut HashMap<ItemKey, usize>,
    calls: Vec<IncomingCall>,
) {
    for call in calls {
        match grouped.entry(call.from.key()) {
            Entry::Occupied(at) => into[*at.get()].spans.extend(call.spans),
            Entry::Vacant(at) => {
                at.insert(into.len());
                into.push(call);
            }
        }
    }
}

fn finish_incoming(calls: &mut [IncomingCall]) {
    for call in calls {
        dedupe_spans(&mut call.spans);
    }
}

pub(crate) type GraphAnswer = Result<Result<ReferenceGraph, String>, crate::MethodError>;

/// The workspace graph, from a thread of its own, so a cancel stops the wait
/// for a workspace pass. The pass goes on and is kept for later requests.
/// `waiting` is called about every 50 ms while the pass runs.
pub(crate) fn graph_or_cancel_waiting(
    host: &SessionHost,
    session_root: &Path,
    cancel: &AtomicBool,
    waiting: &dyn Fn(),
) -> Result<GraphAnswer, ReferenceError> {
    graph_or_stop(
        host,
        session_root,
        &|| cancel.load(Ordering::Relaxed),
        waiting,
    )
}

/// The files that the running workspace pass of `session_root` has indexed and
/// the files it found, or `None` when no pass runs.
pub(crate) fn pass_counts(host: &SessionHost, session_root: &Path) -> Option<(u32, u32)> {
    host.with(|sessions| {
        sessions
            .get(session_root)?
            .workspace_progress()
            .map(|running| running.values())
    })
}

/// [`graph_or_cancel_waiting`], stopped when `stop` says so. `waiting` is
/// called after each look at `stop`.
fn graph_or_stop(
    host: &SessionHost,
    session_root: &Path,
    stop: &dyn Fn() -> bool,
    waiting: &dyn Fn(),
) -> Result<GraphAnswer, ReferenceError> {
    pass_or_stop(host, session_root, stop, waiting, reference_graph)
}

/// [`graph_or_stop`] for another way to ask for the pass.
pub(crate) fn pass_or_stop(
    host: &SessionHost,
    session_root: &Path,
    stop: &dyn Fn() -> bool,
    waiting: &dyn Fn(),
    ask: fn(&SessionHost, &Path) -> GraphAnswer,
) -> Result<GraphAnswer, ReferenceError> {
    let (sender, receiver) = std::sync::mpsc::channel();
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-reference-graph".to_string())
        .spawn({
            let host = host.clone();
            let session_root = session_root.to_path_buf();
            move || {
                let answer = oxabl_common::catch_panic(|| ask(&host, &session_root))
                    .unwrap_or_else(|panic| Ok(Err(format!("the workspace pass failed: {panic}"))));
                let _ = sender.send(answer);
            }
        });
    if let Err(error) = spawned {
        return Ok(Ok(Err(format!("cannot start the workspace pass: {error}"))));
    }
    loop {
        if stop() {
            return Err(ReferenceError::Cancelled);
        }
        waiting();
        match receiver.recv_timeout(Duration::from_millis(50)) {
            Ok(answer) => return Ok(answer),
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {}
            Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => {
                return Ok(Ok(Err("the workspace pass stopped".to_string())));
            }
        }
    }
}

/// What one unit gives of a referent, with the texts of the files it names.
type TextedPart = (Part, HashMap<PathBuf, Arc<str>>);

/// What one unit gives of a referent, or why it gives nothing.
type PartOutcome = Result<TextedPart, String>;

/// What one unit gives.
enum Part {
    References(UnitReferences),
    Incoming(UnitIncoming),
}

pub(crate) struct Searched<T> {
    /// What each unit gave, by its index, or why it gave nothing. A unit with
    /// no entry was not analysed.
    pub(crate) outcomes: Vec<(usize, Result<T, String>)>,
    /// Each unit analysed, once for each analysis.
    pub(crate) analysed: Vec<PathBuf>,
}

/// Analyse each of `units` with `answer`, which also gets the unit's index,
/// on the threads of the [`Pool`]. Stops between two units when `stop` says
/// so; the units not analysed then have no outcome.
pub(crate) fn search_units<T: Send + 'static>(
    host: &SessionHost,
    session_root: &Path,
    units: &Arc<Vec<PathBuf>>,
    stop: &dyn Fn() -> bool,
    answer: impl Fn(&NavigationUnit<'_, '_, '_>, usize) -> T + Send + Sync + 'static,
) -> Searched<T> {
    let mut searched = Searched {
        outcomes: Vec::with_capacity(units.len()),
        analysed: Vec::with_capacity(units.len()),
    };
    if units.is_empty() {
        return searched;
    }
    let (sender, results) = std::sync::mpsc::channel();
    let task = Arc::new(SearchTask {
        host: host.clone(),
        session_root: session_root.to_path_buf(),
        units: Arc::clone(units),
        next: AtomicUsize::new(0),
        stop: AtomicBool::new(false),
        answer: Box::new(answer),
        outlines: SearchOutlines::default(),
        results: sender,
    });
    if !Pool::shared().submit(Arc::clone(&task) as Arc<dyn PoolTask>) {
        return searched;
    }
    while searched.outcomes.len() < units.len() {
        if stop() {
            break;
        }
        match results.recv_timeout(Duration::from_millis(50)) {
            Ok((at, outcome)) => {
                searched.analysed.push(units[at].clone());
                searched.outcomes.push((at, outcome));
            }
            Err(std::sync::mpsc::RecvTimeoutError::Timeout) => {}
            Err(std::sync::mpsc::RecvTimeoutError::Disconnected) => break,
        }
    }
    // The pool leaves the units that are left.
    task.stop.store(true, Ordering::Relaxed);
    searched.outcomes.sort_by_key(|(at, _)| *at);
    searched
}

/// The threads that analyse the other files of every search of the process,
/// [`available_parallelism`](std::thread::available_parallelism) of them. The
/// searches share them by turns, one unit at a time, so the work in progress
/// is bounded whatever the number of searches, and a short search is not stuck
/// behind a long one. A thread with no work for [`Pool::IDLE`] ends.
struct Pool {
    state: Mutex<PoolState>,
    work: Condvar,
}

#[derive(Default)]
struct PoolState {
    /// The searches with units left, in turn.
    tasks: std::collections::VecDeque<Arc<dyn PoolTask>>,
    threads: usize,
}

/// A search that the [`Pool`] works.
trait PoolTask: Send + Sync {
    /// Analyse the next unit. `false` when none is left.
    fn step(&self) -> bool;
}

impl Pool {
    /// Short, because the allocator keeps the memory that a thread freed until
    /// the thread ends: after a large search that is most of the memory of
    /// the process, and none of it is in use.
    const IDLE: Duration = Duration::from_secs(5);

    fn shared() -> &'static Pool {
        static POOL: std::sync::LazyLock<Pool> = std::sync::LazyLock::new(|| Pool {
            state: Mutex::new(PoolState::default()),
            work: Condvar::new(),
        });
        &POOL
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, PoolState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Queue `task`, and start the threads that are missing. `false` when no
    /// thread runs and none can start.
    fn submit(&'static self, task: Arc<dyn PoolTask>) -> bool {
        let size = std::thread::available_parallelism().map_or(1, usize::from);
        let mut state = self.lock();
        state.tasks.push_back(Arc::clone(&task));
        while state.threads < size {
            let spawned = oxabl_common::stack::builder()
                .name("oxabl-references".to_string())
                .spawn(move || self.work());
            if spawned.is_err() {
                break;
            }
            state.threads += 1;
        }
        if state.threads == 0 {
            state.tasks.retain(|held| !Arc::ptr_eq(held, &task));
            return false;
        }
        self.work.notify_all();
        true
    }

    fn work(&self) {
        loop {
            let task = {
                let mut state = self.lock();
                loop {
                    if let Some(task) = state.tasks.pop_front() {
                        state.tasks.push_back(Arc::clone(&task));
                        break task;
                    }
                    let (held, waited) = self
                        .work
                        .wait_timeout(state, Pool::IDLE)
                        .unwrap_or_else(|poisoned| poisoned.into_inner());
                    state = held;
                    if waited.timed_out() && state.tasks.is_empty() {
                        state.threads -= 1;
                        return;
                    }
                }
            };
            // A step contains the panics of its unit; a panic past that costs
            // the unit ([`Unsent`]), not the thread or the search.
            let more = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| task.step()))
                .unwrap_or(true);
            if !more {
                self.lock().tasks.retain(|held| !Arc::ptr_eq(held, &task));
            }
        }
    }
}

/// One search, as the [`Pool`] works it.
struct SearchTask<T> {
    host: SessionHost,
    session_root: PathBuf,
    units: Arc<Vec<PathBuf>>,
    next: AtomicUsize,
    stop: AtomicBool,
    answer: Box<UnitAnswer<T>>,
    /// What the units outline of the files they name.
    outlines: SearchOutlines,
    results: std::sync::mpsc::Sender<(usize, Result<T, String>)>,
}

/// What a search asks of each unit, with the index of the unit.
type UnitAnswer<T> = dyn Fn(&NavigationUnit<'_, '_, '_>, usize) -> T + Send + Sync;

/// Sends a failure for a unit whose analysis ended with no outcome, so that
/// the search does not wait for it.
struct Unsent<'a, T> {
    at: usize,
    results: &'a std::sync::mpsc::Sender<(usize, Result<T, String>)>,
    sent: bool,
}

impl<T> Drop for Unsent<'_, T> {
    fn drop(&mut self) {
        if !self.sent {
            let _ = self
                .results
                .send((self.at, Err("its analysis failed".to_string())));
        }
    }
}

impl<T: Send> PoolTask for SearchTask<T> {
    fn step(&self) -> bool {
        if self.stop.load(Ordering::Relaxed) {
            return false;
        }
        let at = self.next.fetch_add(1, Ordering::Relaxed);
        let Some(unit) = self.units.get(at) else {
            return false;
        };
        let mut unsent = Unsent {
            at,
            results: &self.results,
            sent: false,
        };
        let search = (&self.host, self.session_root.as_path(), &self.outlines);
        let outcome = analyse_unit(search, unit, at, &*self.answer);
        unsent.sent = true;
        // The search may have stopped and gone.
        let _ = self.results.send((at, outcome));
        true
    }
}

/// What `answer` gives for `unit`, analysed again when an edit cancelled its
/// analysis. A panic in one file costs that file, not the request.
fn analyse_unit<T>(
    (host, session_root, outlines): (&SessionHost, &Path, &SearchOutlines),
    unit: &Path,
    at: usize,
    answer: &dyn Fn(&NavigationUnit<'_, '_, '_>, usize) -> T,
) -> Result<T, String> {
    let label = || format!("references {}", unit.display());
    let outcome = oxabl_common::catch_panic(|| {
        oxabl_common::test_tally::within(label, || {
            (0..ATTEMPTS)
                .find_map(|_| {
                    analyse_sharing(host, session_root, unit, outlines, |unit| {
                        oxabl_common::test_tally::count("daemon.reference-unit");
                        oxabl_common::hold_if_injected_with(
                            oxabl_common::panic_sites::REFERENCE_UNIT,
                            &unit.source,
                            || crate::stderr::log("oxabl-test: reference unit held"),
                        );
                        answer(unit, at)
                    })
                })
                .unwrap_or_else(|| Err("edits kept cancelling its analysis".to_string()))
        })
    })
    .unwrap_or_else(|panic| Err(format!("its analysis failed: {panic}")));
    if oxabl_common::INJECTION_ENABLED {
        report_tally(&label());
    }
    outcome
}

/// Analyse `root` on a fresh snapshot of the session at `session_root`.
/// `None` when an edit cancelled the analysis.
pub(crate) fn analyse<T>(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    answer: impl FnOnce(&NavigationUnit<'_, '_, '_>) -> T,
) -> Option<Result<T, String>> {
    analyse_sharing(host, session_root, root, &SearchOutlines::default(), answer)
}

fn analyse_sharing<T>(
    host: &SessionHost,
    session_root: &Path,
    root: &Path,
    outlines: &SearchOutlines,
    answer: impl FnOnce(&NavigationUnit<'_, '_, '_>) -> T,
) -> Option<Result<T, String>> {
    let taken = host.with(|sessions| {
        let session = sessions.get(session_root)?;
        Some((
            session.database().clone(),
            session.schema_handle(),
            session.buffer_overlay(),
        ))
    });
    let Some((snapshot, schema, overlay)) = taken else {
        return Some(Err("no session".to_string()));
    };
    let unit = SearchedRoot { root, outlines };
    with_shared_navigation(&snapshot, schema, overlay, unit, answer)
}
