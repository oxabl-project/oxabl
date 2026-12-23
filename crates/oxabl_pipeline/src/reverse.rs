//! The workspace dependency graph, inverted: who depends on this, and what has
//! to rebuild when it changes.
//!
//! # Why here
//!
//! [`build_edge_set`] answers for one file, and it needs three things at once —
//! the semantic model, the real schema, and the expansion's include sets. This
//! layer is the only one where all three exist: `oxabl_index` sits beneath the
//! preprocessor and the analysis crate, and the language server's cache sits above
//! and must not own a workspace walk. Memoization is deliberately *not* here
//! either. This crate must never depend on salsa (KTD6/KTD11), so the graph is
//! built once per pass and a client that wants it kept warm holds it.
//!
//! # Parallel passes own one index per worker
//!
//! [`ReverseGraph::build`] analyses one file at a time over the caller's run
//! handle. [`ReverseGraph::build_with`] spreads the files over worker threads,
//! each with its own run handle and so its own index: `WorkspaceIndex` carries no
//! `Sync` bound, and one shared index would serialise the workers on its lock.
//! An edge set does not depend on which files its index saw before, and an index
//! file id is turned into a path on the worker whose index minted it, so the
//! merged graph is the serial one.
//!
//! # Failure is per file
//!
//! A file that panics the analysis, fails to read, or fails preprocessing
//! contributes no edges and is recorded in [`ReverseGraph::unanalysed`]. It does
//! not abort the pass and it is never silently counted as "depends on nothing" —
//! that distinction is the difference between an honest impact answer and one that
//! under-reports.
//!
//! A file that was analysed over a recovered parse, or past an include it could
//! not resolve or read, keeps its edges and is recorded in
//! [`ReverseGraph::degraded`]: what it names is right, and what it fails to name
//! proves nothing.
//!
//! The same rule covers a narrower third failure. An edge can resolve and still be
//! unnameable here, when its target is an index file id this pass cannot map back
//! to a path — the id belongs to an index it does not own. Those are recorded in
//! [`ReverseGraph::unnameable`] and counted in the ratios, rather than dropped.
//! They are a different fact from an unresolved reference and are never merged
//! with one.

use oxabl_common::cmp_paths;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

use rustc_hash::{FxHashMap, FxHashSet};

use oxabl_analyze::{
    DependencyEdgeRow, DependencySection, LookupSpanRow, UnresolvedEdgeRow, unresolved_reason_str,
};
use oxabl_ast::Span;
use oxabl_index::calls::DynamicCalls;
use oxabl_index::{
    DegradedReason, DependencyEdges, EdgeKind, EdgeTarget, UnresolvedReference, lookup_target,
    search::normalize_lexically,
};
use oxabl_schema::{KeyScope, LookupSpace, Schema};
use oxabl_semantic::UnresolvedReason;

use crate::LintPipeline;

/// Convert one file's edge set into the envelope's `dependencies` section.
///
/// The conversion lives here because this is the only crate that depends on both
/// sides: `oxabl_analyze` owns the document and must not depend on `oxabl_index`,
/// and `oxabl_index` sits beneath the analysis crate. So the derivation stays in
/// one place and the document's producer only serialises what it is handed.
pub fn dependency_section(edges: &DependencyEdges, index_revision: u32) -> DependencySection {
    DependencySection {
        index_revision,
        edges: edges
            .edges()
            .iter()
            // A lookup key is how a schema change finds the file, not a
            // dependency of it.
            .filter(|edge| edge.kind != EdgeKind::SchemaLookup)
            .map(|edge| DependencyEdgeRow {
                via: edge.kind.as_str().to_string(),
                target: edge.target.key().to_string(),
                file: match &edge.target {
                    EdgeTarget::IndexedFile { file, .. } => Some(file.raw()),
                    // An include mints no index id, and a table has no file.
                    EdgeTarget::IncludePath(_)
                    | EdgeTarget::SchemaTable(_)
                    | EdgeTarget::SchemaSequence(_)
                    | EdgeTarget::SchemaLookup(_) => None,
                },
                span: edge.span.map(span_row),
                include_site: edge.include_site.map(span_row),
            })
            .collect(),
        unresolved: edges
            .unresolved()
            .iter()
            .map(|row| UnresolvedEdgeRow {
                via: row.kind.as_str().to_string(),
                name: row.name.clone(),
                reason: unresolved_reason_str(row.reason).to_string(),
                span: row.span.map(span_row),
                include_site: row.include_site.map(span_row),
            })
            .collect(),
    }
}

fn span_row(span: Span) -> LookupSpanRow {
    LookupSpanRow {
        start: span.start,
        end: span.end,
    }
}

/// What an impact query is asked about.
///
/// A schema table is a first-class subject rather than a file, because a table is
/// exactly the kind of change whose blast radius nobody can see today, and it has
/// no file in the workspace to stand in for it.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Subject {
    /// A workspace file, by path. Normalised on construction, so two spellings of
    /// one file are one subject.
    File(PathBuf),
    /// A schema table, by folded name (KTD14).
    Table(String),
    /// A schema sequence, by folded name.
    Sequence(String),
    /// A lookup key of a schema of two or more databases, or a qualifier edge,
    /// as [`EdgeTarget::SchemaLookup`] writes it.
    Lookup(String),
}

impl Subject {
    /// A file subject, path normalised.
    pub fn file(path: impl AsRef<Path>) -> Self {
        Subject::File(normalize_lexically(path.as_ref()))
    }

    /// A table subject, name folded.
    pub fn table(name: &str) -> Self {
        Subject::Table(name.to_ascii_lowercase())
    }

    /// A sequence subject, name folded.
    pub fn sequence(name: &str) -> Self {
        Subject::Sequence(name.to_ascii_lowercase())
    }

    /// The subject of a name whose candidate tables were cut: any table.
    pub fn any_table() -> Self {
        Subject::Table(EdgeTarget::any_table().key().to_string())
    }

    /// The subject of the dynamic sequence calls: files that can read any
    /// sequence, whichever name they compute.
    pub fn any_sequence() -> Self {
        Subject::Sequence(EdgeTarget::ANY_SEQUENCE.to_string())
    }
}

/// A file of one [`ReverseGraph`], by its place in the graph's table of
/// paths.
///
/// The table is sorted in the order of [`cmp_paths`] and has no repeats, so
/// the order of two ids is the order of their paths and two ids are equal
/// exactly when their paths are. A graph sorts, compares and hashes ids and
/// turns one into a path only when it answers a caller. An id means something
/// only to the graph that gave it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct GraphFileId(u32);

impl GraphFileId {
    fn index(self) -> usize {
        usize::try_from(self.0).unwrap_or(usize::MAX)
    }
}

/// One edge of the graph: a file that depends on a subject, the kind of the
/// edge, and where the file writes it. The row of [`Dependent`] with the file
/// as an id.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FileEdge {
    pub file: GraphFileId,
    pub kind: EdgeKind,
    pub span: Option<Span>,
}

/// A reference no file of the workspace supplied, as the graph keeps it.
#[derive(Debug, Clone, PartialEq, Eq)]
struct UnresolvedEntry {
    file: GraphFileId,
    reference: UnresolvedReference,
}

/// One file whose compilation can change when the subject changes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Dependent {
    /// The dependent file.
    pub file: PathBuf,
    /// Why it depends on the subject.
    pub kind: EdgeKind,
    /// Where in `file` the dependency is written, when the file writes it in its
    /// own bytes. `None` for a transitive include and for a reference spliced in
    /// from another file — see [`oxabl_index::DependencyEdge::span`].
    pub span: Option<Span>,
}

/// A reference a file could not resolve, and the file that wrote it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnresolvedRow {
    /// The file that wrote the reference.
    pub file: PathBuf,
    pub reference: UnresolvedReference,
}

/// An edge whose target this pass could not name.
///
/// Distinct from an unresolved reference, and never folded into one. An
/// unresolved reference is a name the *workspace* failed to supply. An unnameable
/// edge resolved perfectly well — the workspace supplied it — and this pass simply
/// cannot map the index's own file id back to a path, because the id was minted by
/// an index it cannot ask. Reporting one as the other would claim a workspace gap
/// that does not exist.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct UnnameableEdge {
    /// The file that writes the edge.
    pub file: PathBuf,
    pub kind: EdgeKind,
    /// The target's key, which is all the pass could recover of its identity.
    pub target: String,
}

/// A file the pass could not analyse, and why.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Unanalysed {
    pub file: PathBuf,
    /// A short reason, for reporting. Match it only through
    /// [`cannot_be_read`](Self::cannot_be_read).
    pub reason: String,
}

/// The reason of an unanalysed file whose bytes are encrypted source.
const ENCRYPTED_REASON: &str = "encrypted";
/// The start of the reason of an unanalysed file that the file system could
/// not read.
const UNREADABLE_REASON: &str = "unreadable: ";

impl Unanalysed {
    /// Whether oxabl could not read the file at all: it is encrypted source,
    /// or the file system refused it. Any other reason is a failure of the
    /// analysis of text that oxabl read.
    pub fn cannot_be_read(&self) -> bool {
        self.reason == ENCRYPTED_REASON || self.reason.starts_with(UNREADABLE_REASON)
    }
}

/// A file whose edge set is known to be incomplete, and why.
///
/// Unlike [`Unanalysed`], the file contributed edges and rows, and they are all
/// correct. What is missing is anything the analysis could not see, so a
/// consumer should widen or always rebuild it rather than trust that it does not
/// depend on a given file.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Degraded {
    pub file: PathBuf,
    /// Sorted, with no repeats, and never empty.
    pub reasons: Vec<DegradedReason>,
}

/// A workspace file whose analysis gap can hide a dependency edge, with a
/// plain-words reason for reporting to a person.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct BlockingFile {
    pub file: PathBuf,
    pub reason: String,
    /// Whether oxabl knows that it cannot read the file or a part of it: the
    /// file is encrypted or unreadable, or it includes a file that is
    /// encrypted, unreadable, or written as a plain name that no include path
    /// holds. Such a file is no doubt about the text that oxabl reads, and a
    /// rename skips it and names it (`docs/design/rename.md`).
    pub unreadable: bool,
}

/// How many blocking files a concise summary names before saying "and N more".
pub const MAX_SHOWN_BLOCKERS: usize = 3;

/// Format `blockers` into a concise summary naming at most
/// [`MAX_SHOWN_BLOCKERS`] files and a full per-file list for logging.
pub fn format_blocking_files(
    header: &str,
    blockers: &[BlockingFile],
    root: Option<&Path>,
) -> (String, Vec<String>) {
    assert!(!header.is_empty(), "blocker header must not be empty");
    assert!(!blockers.is_empty(), "blocking file list must not be empty");
    let normalized_root = root.map(normalize_lexically);
    let full: Vec<String> = blockers
        .iter()
        .map(|entry| {
            format!(
                "{}: {}",
                display_blocker_path(&entry.file, normalized_root.as_deref()),
                entry.reason
            )
        })
        .collect();
    let shown = full
        .iter()
        .take(MAX_SHOWN_BLOCKERS)
        .map(String::as_str)
        .collect::<Vec<_>>()
        .join(", ");
    let summary = if full.len() > MAX_SHOWN_BLOCKERS {
        let more = full.len() - MAX_SHOWN_BLOCKERS;
        format!("{header}: {shown}, and {more} more")
    } else {
        format!("{header}: {shown}")
    };
    (summary, full)
}

/// Display `file` relative to `root` when it sits under `root`, else as stored.
fn display_blocker_path(file: &Path, root: Option<&Path>) -> String {
    if let Some(root) = root
        && let Ok(relative) = file.strip_prefix(root)
    {
        return relative.display().to_string();
    }
    file.display().to_string()
}

/// The answer to "who depends on this".
///
/// The two collections are separate for the reason the edge set keeps them
/// separate: an unresolved reference must never be counted as a dependent.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Dependents {
    dependents: Vec<Dependent>,
    unresolved: Vec<UnresolvedRow>,
}

impl Dependents {
    /// Every dependent, ordered by file then by kind. Each file appears once per
    /// kind that links it, so a file reachable two ways is visible as both.
    pub fn all(&self) -> &[Dependent] {
        &self.dependents
    }

    /// The dependents linked by one kind — the grouping an impact answer renders.
    pub fn of_kind(&self, kind: EdgeKind) -> impl Iterator<Item = &Dependent> {
        self.dependents.iter().filter(move |d| d.kind == kind)
    }

    /// Every edge kind present, in enum order, so a consumer can render one group
    /// per cause without knowing the vocabulary in advance.
    pub fn kinds(&self) -> Vec<EdgeKind> {
        let mut kinds: Vec<EdgeKind> = self.dependents.iter().map(|d| d.kind).collect();
        kinds.sort_unstable();
        kinds.dedup();
        kinds
    }

    /// Distinct dependent files, each once however many kinds link it.
    pub fn files(&self) -> Vec<&Path> {
        let mut files: Vec<&Path> = self.dependents.iter().map(|d| d.file.as_path()).collect();
        files.sort_unstable_by(|a, b| cmp_paths(a, b));
        files.dedup();
        files
    }

    /// References that named this subject and did not resolve, so a consumer can
    /// say the dependent set may be short rather than presenting it as complete.
    pub fn unresolved(&self) -> &[UnresolvedRow] {
        &self.unresolved
    }

    /// Whether nothing depends on the subject. A real answer, not an error.
    pub fn is_empty(&self) -> bool {
        self.dependents.is_empty() && self.unresolved.is_empty()
    }
}

/// Which unresolved references one candidate spelling of a subject can match.
///
/// An unresolved reference has no target, so the only tie back to a subject is the
/// name it wrote. Name equality alone is too weak: a file name and a bare stem
/// differ only by an extension, and the two are written by different kinds of
/// reference. Pairing each candidate with the shape that produced it keeps a class
/// reference from claiming an include, and the reverse.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum NameShape {
    /// A file name carrying its extension — how the preprocessor spells an
    /// include, and how nothing else spells anything.
    Include,
    /// A bare stem or a dotted path — how a class or a `RUN` target is written.
    Reference,
    /// A folded table name, which no other vocabulary collides with.
    Table,
}

impl NameShape {
    /// Whether a reference of `kind` could have written this spelling.
    fn admits(self, kind: EdgeKind) -> bool {
        match self {
            NameShape::Include => kind.is_include(),
            NameShape::Reference => !kind.is_include(),
            NameShape::Table => true,
        }
    }
}

/// One file's contribution to the graph, every edge target already named.
///
/// Named where the file was analysed, because an index file id means something
/// only to the index that minted it. A client that keeps the parts of a pass
/// can analyse only the files that changed and join the rest again
/// ([`ReverseGraph::analyse_parts`], [`ReverseGraph::from_parts`]).
#[derive(Debug, Clone)]
pub struct FilePart {
    file: PathBuf,
    outcome: Result<NamedEdges, String>,
}

/// The analysed part of a file as plain data, for a client that keeps the parts
/// of a pass on disk. [`FilePart::view`] gives it and [`FilePart::from_data`]
/// takes it back.
#[derive(Debug)]
pub struct FilePartView<'p> {
    pub file: &'p Path,
    /// One row for each subject and kind: a subject, the kind and the span.
    pub rows: &'p [(Arc<Subject>, EdgeKind, Option<Span>)],
    /// How many edges named a subject, before the rows were merged.
    pub named: usize,
    /// The edges whose target cannot be named: kind and target key.
    pub unnameable: &'p [(EdgeKind, String)],
    pub unresolved: &'p [UnresolvedReference],
    /// The reasons the edge set is incomplete; `None` when it is complete.
    pub degraded: Option<&'p [DegradedReason]>,
    /// The calls of the file that no static search follows.
    pub dynamic: &'p DynamicCalls,
}

/// An owned [`FilePartView`].
#[derive(Debug)]
pub struct FilePartData {
    pub file: PathBuf,
    pub rows: Vec<(Arc<Subject>, EdgeKind, Option<Span>)>,
    pub named: usize,
    pub unnameable: Vec<(EdgeKind, String)>,
    pub unresolved: Vec<UnresolvedReference>,
    pub degraded: Option<Vec<DegradedReason>>,
    pub dynamic: DynamicCalls,
}

impl FilePart {
    /// The part as plain data, or `None` for a file whose analysis failed.
    pub fn view(&self) -> Option<FilePartView<'_>> {
        let named = self.outcome.as_ref().ok()?;
        Some(FilePartView {
            file: &self.file,
            rows: &named.rows,
            named: named.named,
            unnameable: &named.unnameable,
            unresolved: &named.unresolved,
            degraded: named.degraded.as_deref(),
            dynamic: &named.dynamic,
        })
    }

    /// The part that `data` holds. The caller gives the data of a view: one row
    /// for each subject and kind, and a normalised file path.
    pub fn from_data(data: FilePartData) -> Self {
        let FilePartData {
            file,
            rows,
            named,
            unnameable,
            unresolved,
            degraded,
            dynamic,
        } = data;
        FilePart {
            file,
            outcome: Ok(NamedEdges {
                rows,
                named,
                unnameable,
                unresolved,
                degraded,
                dynamic,
            }),
        }
    }

    /// The rows of the part: a subject, the kind and the span.
    fn edge_rows(&self) -> &[EdgeRow] {
        match &self.outcome {
            Ok(named) => &named.rows,
            Err(_) => &[],
        }
    }

    /// The references of the part that did not resolve.
    fn unresolved_refs(&self) -> &[UnresolvedReference] {
        match &self.outcome {
            Ok(named) => &named.unresolved,
            Err(_) => &[],
        }
    }

    /// The analysed file, normalised.
    pub fn file(&self) -> &Path {
        &self.file
    }

    /// Estimated heap bytes owned by this part. A subject that several
    /// parts share is counted in none of them.
    pub fn estimated_heap_bytes(&self) -> usize {
        self.file.as_os_str().len()
            + match &self.outcome {
                Err(reason) => reason.capacity(),
                Ok(named) => {
                    named.rows.capacity() * std::mem::size_of::<EdgeRow>()
                        + named
                            .unnameable
                            .iter()
                            .map(|(_, key)| {
                                std::mem::size_of::<(EdgeKind, String)>() + key.capacity()
                            })
                            .sum::<usize>()
                        + named
                            .unresolved
                            .iter()
                            .map(|row| std::mem::size_of_val(row) + row.name.capacity())
                            .sum::<usize>()
                        + named.degraded.as_ref().map_or(0, |reasons| {
                            reasons.capacity() * std::mem::size_of::<DegradedReason>()
                        })
                }
            }
    }
}

/// What [`ReverseGraph::analyse_parts`] gives for one file: its part, what the
/// inspection returned, and what the analysis observed through a file system
/// that observes (`None` through any other).
pub struct AnalysedPart<T> {
    pub part: FilePart,
    pub inspected: Option<T>,
    pub observations: Option<std::sync::Arc<oxabl_workspace::Observations>>,
}

/// One row of a part: a subject, the kind of edge, and the span the graph
/// keeps for the pair.
type EdgeRow = (Arc<Subject>, EdgeKind, Option<Span>);

/// A file's edge set in the form the graph keeps of it.
#[derive(Debug, Clone)]
struct NamedEdges {
    /// One row for each subject and kind: of the edges of the pair, the one
    /// the graph keeps (the first with the lowest span start, as
    /// [`ReverseGraph::sort`] keeps it).
    rows: Vec<EdgeRow>,
    /// How many edges named a subject, before the rows were merged.
    named: usize,
    /// The edges whose target cannot be named: kind and target key.
    unnameable: Vec<(EdgeKind, String)>,
    unresolved: Vec<UnresolvedReference>,
    /// The reasons the edge set is incomplete; `None` when it is complete.
    degraded: Option<Vec<DegradedReason>>,
    /// The calls of the file that no static search follows.
    dynamic: DynamicCalls,
}

impl NamedEdges {
    fn new(
        edges: DependencyEdges,
        dynamic: DynamicCalls,
        subject_of: impl Fn(&EdgeTarget) -> Option<Arc<Subject>>,
    ) -> Self {
        let mut rows: Vec<EdgeRow> = Vec::new();
        let mut at: FxHashMap<(*const Subject, EdgeKind), usize> = FxHashMap::default();
        let mut named = 0;
        let mut unnameable = Vec::new();
        for edge in edges.edges() {
            let Some(subject) = subject_of(&edge.target) else {
                unnameable.push((edge.kind, edge.target.key().to_string()));
                continue;
            };
            named += 1;
            let start = |span: Option<Span>| span.map(|s| s.start);
            match at.entry((Arc::as_ptr(&subject), edge.kind)) {
                std::collections::hash_map::Entry::Occupied(row) => {
                    let kept = &mut rows[*row.get()];
                    if start(edge.span) < start(kept.2) {
                        kept.2 = edge.span;
                    }
                }
                std::collections::hash_map::Entry::Vacant(row) => {
                    row.insert(rows.len());
                    rows.push((subject, edge.kind, edge.span));
                }
            }
        }
        rows.shrink_to_fit();
        let degraded =
            (!edges.completeness().is_complete()).then(|| edges.completeness().reasons().to_vec());
        NamedEdges {
            rows,
            named,
            unnameable,
            unresolved: edges.unresolved().to_vec(),
            degraded,
            dynamic,
        }
    }
}

/// One copy of each subject for the parts that one thread analyses.
#[derive(Default)]
struct Subjects(FxHashMap<Subject, Arc<Subject>>);

impl Subjects {
    fn intern(&mut self, subject: Subject) -> Arc<Subject> {
        Arc::clone(
            self.0
                .entry(subject)
                .or_insert_with_key(|subject| Arc::new(subject.clone())),
        )
    }
}

/// Order the rows of one subject, and keep one row for each file and kind: the
/// first, which has the lowest span start.
fn sort_dependents(rows: &mut Vec<FileEdge>) {
    rows.sort_by(|a, b| {
        a.file
            .cmp(&b.file)
            .then(a.kind.cmp(&b.kind))
            .then(a.span.map(|s| s.start).cmp(&b.span.map(|s| s.start)))
    });
    rows.dedup_by(|a, b| a.file == b.file && a.kind == b.kind);
}

/// Order the unresolved references of one name, and drop the repeats.
fn sort_unresolved(rows: &mut Vec<UnresolvedEntry>) {
    rows.sort_by(|a, b| {
        a.file
            .cmp(&b.file)
            .then_with(|| a.reference.name.cmp(&b.reference.name))
    });
    rows.dedup();
}

/// The id that each file of the table `old` has in the table `new`, `None`
/// for a file that `new` lacks. Both tables are sorted by [`cmp_paths`].
fn remap_ids(old: &[PathBuf], new: &[PathBuf]) -> Vec<Option<GraphFileId>> {
    let mut at = 0usize;
    old.iter()
        .map(|path| {
            while at < new.len() && cmp_paths(&new[at], path).is_lt() {
                at += 1;
            }
            let same = new
                .get(at)
                .is_some_and(|kept| kept.as_os_str() == path.as_os_str());
            same.then(|| GraphFileId(u32::try_from(at).unwrap_or(u32::MAX)))
        })
        .collect()
}

/// The whole workspace's edges, inverted.
#[derive(Debug, PartialEq)]
pub struct ReverseGraph {
    /// Subject → the files that depend on it. The rows of a subject are shared
    /// with the graph that [`updated`](Self::updated) starts from.
    dependents: FxHashMap<Subject, Arc<Vec<FileEdge>>>,
    /// Every unresolved reference in the workspace, keyed by folded name, so a
    /// query can find the references that *should* have reached its subject.
    unresolved_by_name: FxHashMap<String, Arc<Vec<UnresolvedEntry>>>,
    /// Files the pass could not analyse at all.
    unanalysed: Vec<Unanalysed>,
    /// Files analysed whose edge set reports itself incomplete.
    degraded: Vec<Degraded>,
    /// Edges whose target this pass could not name. Empty for a pass over its own
    /// batch index, which is every pass today.
    unnameable: Vec<UnnameableEdge>,
    /// Normalised paths of every file the pass covered, in the order of
    /// [`cmp_paths`] and with no repeats: the table of [`GraphFileId`].
    files: Vec<PathBuf>,
    /// Whether the files of the pass had distinct normalised paths, so that
    /// each part is the only one for its path.
    distinct_files: bool,
    /// Total resolved edges, for the ratio below.
    edge_count: usize,
    /// Total unresolved references.
    unresolved_count: usize,
    /// The run's configured include roots, for deriving the dotted name a class or
    /// `RUN` target would have spelled a file under.
    ///
    /// Normalised here even though the configuration deliberately does not
    /// normalise them. Include *resolution* joins a root to a name and asks the
    /// filesystem, so it must keep the literal spelling — collapsing `..` across a
    /// symlink would name a different directory. [`Self::candidate_names`] does the
    /// opposite: pure prefix arithmetic against subjects that are already
    /// normalised, where an unnormalised root simply never matches.
    include_roots: Vec<PathBuf>,
    /// The calls that no static search follows, of every file the pass
    /// analysed.
    dynamic: DynamicCalls,
    /// The table names of a schema of two or more databases, folded, each both
    /// as `table` and as `db.table`. `None` with one database.
    exact_tables: Option<Arc<FxHashSet<String>>>,
}

impl ReverseGraph {
    /// Estimated heap bytes owned by this graph.
    ///
    /// This includes collection capacities and owned path and string bytes.
    /// Allocator metadata is not observable and is therefore excluded.
    pub fn estimated_heap_bytes(&self) -> usize {
        let subject_bytes = |subject: &Subject| match subject {
            Subject::File(path) => path.to_string_lossy().len(),
            Subject::Table(name) | Subject::Sequence(name) | Subject::Lookup(name) => {
                name.capacity()
            }
        };
        let unresolved_bytes = |row: &UnresolvedEntry| row.reference.name.capacity();

        std::mem::size_of::<Self>()
            + self.dependents.capacity()
                * (std::mem::size_of::<Subject>() + std::mem::size_of::<Vec<FileEdge>>())
            + self
                .dependents
                .iter()
                .map(|(subject, rows)| {
                    subject_bytes(subject) + rows.capacity() * std::mem::size_of::<FileEdge>()
                })
                .sum::<usize>()
            + self.unresolved_by_name.capacity()
                * (std::mem::size_of::<String>() + std::mem::size_of::<Vec<UnresolvedEntry>>())
            + self
                .unresolved_by_name
                .iter()
                .map(|(name, rows)| {
                    name.capacity()
                        + rows.capacity() * std::mem::size_of::<UnresolvedEntry>()
                        + rows.iter().map(unresolved_bytes).sum::<usize>()
                })
                .sum::<usize>()
            + self.unanalysed.capacity() * std::mem::size_of::<Unanalysed>()
            + self
                .unanalysed
                .iter()
                .map(|row| row.file.to_string_lossy().len() + row.reason.capacity())
                .sum::<usize>()
            + self.degraded.capacity() * std::mem::size_of::<Degraded>()
            + self
                .degraded
                .iter()
                .map(|row| {
                    row.file.to_string_lossy().len()
                        + row.reasons.capacity() * std::mem::size_of::<DegradedReason>()
                })
                .sum::<usize>()
            + self.files.capacity() * std::mem::size_of::<PathBuf>()
            + self
                .files
                .iter()
                .map(|path| path.to_string_lossy().len())
                .sum::<usize>()
            + self.include_roots.capacity() * std::mem::size_of::<PathBuf>()
            + self
                .include_roots
                .iter()
                .map(|path| path.to_string_lossy().len())
                .sum::<usize>()
    }

    /// Build the graph by analysing every file in `files` through `pipeline`.
    ///
    /// `pipeline` must be the **run** handle: a per-file handle is derived inside,
    /// so the whole pass shares one index and one memo. That sharing is what makes
    /// a base include read once instead of once per dependent.
    ///
    /// The caller supplies the file list. Discovery already exists in
    /// `oxabl_workspace`, and a graph that walked the filesystem itself could not
    /// be asked about a subset.
    pub fn build(pipeline: &LintPipeline<'_>, files: &[PathBuf]) -> Self {
        let mut graph = Self::empty(pipeline, files, &[]);
        let mut subjects = Subjects::default();
        for path in files {
            let (part, _) = Self::analyse(pipeline, path, &|_, _, _| (), &mut subjects);
            graph.absorb(&part);
        }
        graph.sort();
        graph
    }

    /// Build the graph on `jobs` threads and inspect each successful file
    /// analysis once.
    ///
    /// `run` makes one **run** handle per worker, configured as the caller would
    /// configure the one handle [`build`](Self::build) takes. Each worker reuses
    /// its handle, and so its index, for every file it analyses. With `jobs` at 1
    /// the pass runs on the calling thread. The graph is the same for any `jobs`.
    ///
    /// `inspect` is for workspace products derived from the same pass, such as the
    /// daemon's symbol-search rows. It avoids a second parse and semantic run per
    /// file while keeping graph ownership in this layer. Its results come back in
    /// `files` order, one per file analysed; a file that failed has none. It runs
    /// on the workers, in no particular order.
    pub fn build_with<'a, T: Send>(
        files: &[PathBuf],
        jobs: usize,
        run: impl Fn() -> LintPipeline<'a> + Sync,
        inspect: impl Fn(&Path, &crate::Expansion, &crate::LintResult) -> T + Sync,
    ) -> (Self, Vec<T>) {
        let analysed = Self::analyse_parts(files, jobs, &run, inspect);
        let mut graph = Self::empty(&run(), files, &[]);
        let mut inspected = Vec::new();
        for analysed in analysed {
            graph.absorb(&analysed.part);
            inspected.extend(analysed.inspected);
        }
        graph.sort();
        (graph, inspected)
    }

    /// Analyse each of `files` on `jobs` threads, as
    /// [`build_with`](Self::build_with) does, and give each file's part
    /// without joining them. The parts come back in `files` order.
    ///
    /// Each analysis runs under [`FileSystem::observe`](oxabl_workspace::FileSystem::observe)
    /// of the run's file system, so a client that reads through an
    /// [`ObservingFileSystem`](oxabl_workspace::ObservingFileSystem) learns which
    /// files each part depends on: the file itself, its include files, and the
    /// class and program files whose facts it took from the index.
    pub fn analyse_parts<'a, T: Send>(
        files: &[PathBuf],
        jobs: usize,
        run: impl Fn() -> LintPipeline<'a> + Sync,
        inspect: impl Fn(&Path, &crate::Expansion, &crate::LintResult) -> T + Sync,
    ) -> Vec<AnalysedPart<T>> {
        let jobs = jobs.clamp(1, files.len().max(1));
        let observed = |pipeline: &LintPipeline<'_>, path: &Path, subjects: &mut Subjects| {
            let mut analysed = None;
            let observations = pipeline.file_system().observe(&mut || {
                analysed = Some(Self::analyse(pipeline, path, &inspect, subjects))
            });
            let (part, inspected) = analysed.expect("observe runs the analysis exactly once");
            AnalysedPart {
                part,
                inspected,
                observations,
            }
        };
        if jobs == 1 {
            let pipeline = run();
            let mut subjects = Subjects::default();
            return files
                .iter()
                .map(|path| observed(&pipeline, path, &mut subjects))
                .collect();
        }

        let next = AtomicUsize::new(0);
        let mut parts: Vec<(usize, AnalysedPart<T>)> = std::thread::scope(|scope| {
            let workers: Vec<_> = (0..jobs)
                .map(|_| {
                    let (next, run, observed) = (&next, &run, &observed);
                    oxabl_common::stack::builder()
                        .spawn_scoped(scope, move || {
                            let pipeline = run();
                            let mut subjects = Subjects::default();
                            let mut mine = Vec::new();
                            loop {
                                let i = next.fetch_add(1, Ordering::Relaxed);
                                let Some(path) = files.get(i) else { break };
                                mine.push((i, observed(&pipeline, path, &mut subjects)));
                            }
                            mine
                        })
                        .expect("failed to spawn an analysis thread")
                })
                .collect();
            workers
                .into_iter()
                .flat_map(|worker| match worker.join() {
                    Ok(mine) => mine,
                    Err(panic) => std::panic::resume_unwind(panic),
                })
                .collect()
        });
        // In `files` order, as the serial pass absorbs them.
        parts.sort_unstable_by_key(|(i, _)| *i);
        parts.into_iter().map(|(_, part)| part).collect()
    }

    /// Join the parts of a pass over `files` into a graph. The graph is the one
    /// [`build_with`](Self::build_with) gives when `parts` are the parts of
    /// `files`, in `files` order. `pipeline` gives the include roots.
    pub fn from_parts<'p>(
        pipeline: &LintPipeline<'_>,
        files: &[PathBuf],
        parts: impl IntoIterator<Item = &'p FilePart>,
    ) -> Self {
        let parts: Vec<&FilePart> = parts.into_iter().collect();
        let mut graph = Self::empty(pipeline, files, &parts);
        for part in parts {
            graph.absorb(part);
        }
        graph.sort();
        graph
    }

    /// The graph [`from_parts`](Self::from_parts) gives for `parts`, from the
    /// graph `previous` that an earlier join of other parts gave, at a cost
    /// that grows with the parts that changed and not with all of them.
    ///
    /// `removed` are the parts of `previous` that `parts` does not hold as
    /// they were: the parts of a file that was analysed again and of a file
    /// that is gone. `added` are the parts of `parts` that `previous` did not
    /// hold as they are. The rows of every other file are the rows of
    /// `previous`, and a list of rows that no change reaches is shared with it.
    ///
    /// When two files have one normalised path, a row cannot be told from the
    /// row of the other file, and the join is the whole join.
    pub fn updated(
        previous: &ReverseGraph,
        pipeline: &LintPipeline<'_>,
        files: &[PathBuf],
        parts: &[&FilePart],
        removed: &[&FilePart],
        added: &[&FilePart],
    ) -> Self {
        let mut graph = Self::empty(pipeline, files, parts);
        if !graph.distinct_files || !previous.distinct_files {
            for part in parts {
                graph.absorb(part);
            }
            graph.sort();
            return graph;
        }
        graph.carry_over(previous);
        for part in parts {
            graph.absorb_totals(part);
        }
        let changed: FxHashSet<GraphFileId> = removed
            .iter()
            .chain(added)
            .filter_map(|part| graph.file_id(&part.file))
            .collect();
        graph.replace_dependents(&changed, removed, added);
        graph.replace_unresolved(&changed, removed, added);
        graph.sort_totals();
        graph
    }

    /// Take the rows of `previous` as the rows of this graph. They are shared
    /// when both graphs have one table of files. Otherwise each id is turned
    /// into the id of the same path here, and a row of a file that this graph
    /// lacks is dropped; the map keeps the order of the rows.
    fn carry_over(&mut self, previous: &ReverseGraph) {
        let same = previous.files.len() == self.files.len()
            && previous
                .files
                .iter()
                .zip(&self.files)
                .all(|(old, new)| old.as_os_str() == new.as_os_str());
        if same {
            self.dependents = previous.dependents.clone();
            self.unresolved_by_name = previous.unresolved_by_name.clone();
            return;
        }
        let ids = remap_ids(&previous.files, &self.files);
        let new_id = |old: GraphFileId| ids[old.index()];
        for (subject, rows) in &previous.dependents {
            let rows: Vec<FileEdge> = rows
                .iter()
                .filter_map(|row| {
                    new_id(row.file).map(|file| FileEdge {
                        file,
                        kind: row.kind,
                        span: row.span,
                    })
                })
                .collect();
            if !rows.is_empty() {
                self.dependents.insert(subject.clone(), Arc::new(rows));
            }
        }
        for (name, rows) in &previous.unresolved_by_name {
            let rows: Vec<UnresolvedEntry> = rows
                .iter()
                .filter_map(|row| {
                    new_id(row.file).map(|file| UnresolvedEntry {
                        file,
                        reference: row.reference.clone(),
                    })
                })
                .collect();
            if !rows.is_empty() {
                self.unresolved_by_name.insert(name.clone(), Arc::new(rows));
            }
        }
    }

    /// Replace the rows of the files in `changed` in `dependents`.
    fn replace_dependents(
        &mut self,
        changed: &FxHashSet<GraphFileId>,
        removed: &[&FilePart],
        added: &[&FilePart],
    ) {
        let mut fresh: FxHashMap<&Subject, Vec<FileEdge>> = FxHashMap::default();
        for part in added {
            let Some(file) = self.file_id(&part.file) else {
                continue;
            };
            for (subject, kind, span) in part.edge_rows() {
                fresh.entry(subject).or_default().push(FileEdge {
                    file,
                    kind: *kind,
                    span: *span,
                });
            }
        }
        let mut touched: FxHashSet<&Subject> = fresh.keys().copied().collect();
        touched.extend(
            removed
                .iter()
                .flat_map(|part| part.edge_rows())
                .map(|row| &*row.0),
        );
        for subject in touched {
            let mut rows: Vec<FileEdge> = self
                .dependents
                .get(subject)
                .map(|kept| {
                    kept.iter()
                        .filter(|row| !changed.contains(&row.file))
                        .copied()
                        .collect()
                })
                .unwrap_or_default();
            rows.extend(fresh.remove(subject).unwrap_or_default());
            sort_dependents(&mut rows);
            if rows.is_empty() {
                self.dependents.remove(subject);
            } else {
                self.dependents.insert(subject.clone(), Arc::new(rows));
            }
        }
    }

    /// Replace the rows of the files in `changed` in `unresolved_by_name`.
    fn replace_unresolved(
        &mut self,
        changed: &FxHashSet<GraphFileId>,
        removed: &[&FilePart],
        added: &[&FilePart],
    ) {
        let mut fresh: FxHashMap<String, Vec<UnresolvedEntry>> = FxHashMap::default();
        for part in added {
            let Some(file) = self.file_id(&part.file) else {
                continue;
            };
            for reference in part.unresolved_refs() {
                fresh
                    .entry(reference.name.to_ascii_lowercase())
                    .or_default()
                    .push(UnresolvedEntry {
                        file,
                        reference: reference.clone(),
                    });
            }
        }
        let mut touched: FxHashSet<String> = fresh.keys().cloned().collect();
        touched.extend(
            removed
                .iter()
                .flat_map(|part| part.unresolved_refs())
                .map(|reference| reference.name.to_ascii_lowercase()),
        );
        for name in touched {
            let mut rows: Vec<UnresolvedEntry> = self
                .unresolved_by_name
                .get(&name)
                .map(|kept| {
                    kept.iter()
                        .filter(|row| !changed.contains(&row.file))
                        .cloned()
                        .collect()
                })
                .unwrap_or_default();
            rows.extend(fresh.remove(&name).unwrap_or_default());
            sort_unresolved(&mut rows);
            if rows.is_empty() {
                self.unresolved_by_name.remove(&name);
            } else {
                self.unresolved_by_name.insert(name, Arc::new(rows));
            }
        }
    }

    /// A graph over `files` with nothing absorbed yet.
    ///
    /// The table also holds the files of `parts`, which are the files of the
    /// pass in every join but one that a caller got wrong.
    fn empty(pipeline: &LintPipeline<'_>, files: &[PathBuf], parts: &[&FilePart]) -> Self {
        let mut files: Vec<PathBuf> = files.iter().map(|p| normalize_lexically(p)).collect();
        let distinct_files = files.windows(2).all(|pair| pair[0] < pair[1]);
        files.extend(parts.iter().map(|part| part.file.clone()));
        files.sort_unstable_by(|a, b| cmp_paths(a, b));
        files.dedup_by(|a, b| a.as_os_str() == b.as_os_str());
        assert!(
            u32::try_from(files.len()).is_ok(),
            "a graph holds fewer than 2^32 files"
        );
        debug_assert!(
            files
                .windows(2)
                .all(|pair| cmp_paths(&pair[0], &pair[1]).is_lt())
        );
        ReverseGraph {
            dependents: FxHashMap::default(),
            unresolved_by_name: FxHashMap::default(),
            unanalysed: Vec::new(),
            degraded: Vec::new(),
            unnameable: Vec::new(),
            distinct_files,
            files,
            edge_count: 0,
            unresolved_count: 0,
            include_roots: pipeline
                .config()
                .include_paths
                .iter()
                .map(|root| normalize_lexically(root))
                .collect(),
            dynamic: DynamicCalls::default(),
            exact_tables: exact_tables(&pipeline.config().schema),
        }
    }

    /// Analyse one file through `pipeline` and name its edge targets.
    fn analyse<T>(
        pipeline: &LintPipeline<'_>,
        path: &Path,
        inspect: &impl Fn(&Path, &crate::Expansion, &crate::LintResult) -> T,
        subjects: &mut Subjects,
    ) -> (FilePart, Option<T>) {
        let file = normalize_lexically(path);
        let source = match pipeline.file_system().read(path) {
            Ok(source) => source,
            Err(error) => {
                let reason = if oxabl_workspace::is_encrypted(&error) {
                    ENCRYPTED_REASON.to_string()
                } else {
                    format!("{UNREADABLE_REASON}{error}")
                };
                return (
                    FilePart {
                        file,
                        outcome: Err(reason),
                    },
                    None,
                );
            }
        };

        let mut inspected = None;
        let file_pipeline = pipeline.with_file(path);
        let outcome = file_pipeline
            .edge_set_with_calls(&source, |expansion, result| {
                inspected = Some(inspect(&file, expansion, result));
            })
            .map(|(edges, dynamic)| {
                let subjects = std::cell::RefCell::new(subjects);
                NamedEdges::new(edges, dynamic, |target| {
                    Self::subject_of(target, pipeline)
                        .map(|subject| subjects.borrow_mut().intern(subject))
                })
            });
        (FilePart { file, outcome }, inspected)
    }

    /// Invert one file's named edge set into the graph.
    fn absorb(&mut self, part: &FilePart) {
        self.absorb_totals(part);
        let Ok(named) = &part.outcome else { return };
        // `absorb_totals` has recorded a part whose file the table lacks.
        let Some(file) = self.file_id(&part.file) else {
            return;
        };
        for (subject, kind, span) in &named.rows {
            let row = FileEdge {
                file,
                kind: *kind,
                span: *span,
            };
            match self.dependents.get_mut(&**subject) {
                Some(rows) => Arc::make_mut(rows).push(row),
                None => {
                    self.dependents
                        .insert(Subject::clone(subject), Arc::new(vec![row]));
                }
            }
        }
        for reference in &named.unresolved {
            let row = UnresolvedEntry {
                file,
                reference: reference.clone(),
            };
            let name = reference.name.to_ascii_lowercase();
            match self.unresolved_by_name.get_mut(&name) {
                Some(rows) => Arc::make_mut(rows).push(row),
                None => {
                    self.unresolved_by_name.insert(name, Arc::new(vec![row]));
                }
            }
        }
    }

    /// What a part adds to the graph apart from its rows of dependents and of
    /// unresolved references: its counts, its calls, and the files that need a
    /// remark.
    fn absorb_totals(&mut self, part: &FilePart) {
        let FilePart { file, outcome } = part;
        // The table holds the file of every part that a join takes, so this
        // is a join that took a part it did not list: never a graph that
        // answers as if the file were clean.
        if self.file_id(file).is_none() {
            self.unanalysed.push(Unanalysed {
                file: file.clone(),
                reason: "the file is not in the table of the graph".to_string(),
            });
            return;
        }
        let named = match outcome {
            Ok(named) => named,
            Err(reason) => {
                self.unanalysed.push(Unanalysed {
                    file: file.clone(),
                    reason: reason.clone(),
                });
                return;
            }
        };
        self.dynamic.absorb(&named.dynamic);
        if let Some(reasons) = &named.degraded {
            self.degraded.push(Degraded {
                file: file.clone(),
                reasons: reasons.clone(),
            });
        }
        // An edge whose target cannot be named is recorded, not dropped. The
        // pass promises never to present a failure as "depends on nothing",
        // and an edge that vanished here would do exactly that while moving no
        // number a reader could see.
        for (kind, target) in &named.unnameable {
            self.unnameable.push(UnnameableEdge {
                file: file.clone(),
                kind: *kind,
                target: target.clone(),
            });
        }
        self.edge_count += named.named;
        self.unresolved_count += named.unresolved.len();
    }

    /// The subject an edge target names, or `None` when the target cannot be tied
    /// to one.
    ///
    /// An `IndexedFileId` is meaningful only inside the index that minted it, so a
    /// run answering from a foreign index (the language server's cache) yields no
    /// path here. `None` drops the edge rather than guessing at a file, which is
    /// why a whole-workspace pass owns its own batch index.
    fn subject_of(target: &EdgeTarget, pipeline: &LintPipeline<'_>) -> Option<Subject> {
        match target {
            EdgeTarget::IncludePath(path) => Some(Subject::file(path)),
            EdgeTarget::IndexedFile { file, .. } => pipeline.indexed_path(*file).map(Subject::file),
            EdgeTarget::SchemaTable(name) => Some(Subject::table(name.as_str())),
            EdgeTarget::SchemaSequence(name) => Some(Subject::sequence(name.as_str())),
            EdgeTarget::SchemaLookup(key) => Some(Subject::Lookup(key.as_str().to_string())),
        }
    }

    /// Order every bucket, so two builds over one unchanged workspace answer
    /// identically and a rendered answer does not reshuffle between queries.
    fn sort(&mut self) {
        for rows in self.dependents.values_mut() {
            sort_dependents(Arc::make_mut(rows));
        }
        for rows in self.unresolved_by_name.values_mut() {
            sort_unresolved(Arc::make_mut(rows));
        }
        self.sort_totals();
    }

    /// Put the lists that [`absorb_totals`](Self::absorb_totals) fills in order.
    fn sort_totals(&mut self) {
        self.unanalysed.sort();
        self.unanalysed.dedup();
        self.degraded.sort();
        self.degraded.dedup();
        self.unnameable.sort();
        self.unnameable.dedup();
    }

    /// Every file whose compilation can change when `subject` changes (R1).
    ///
    /// An empty answer means nothing depends on it. That is a fact, not a failure —
    /// so this returns a [`Dependents`] rather than an `Option` or a `Result`.
    pub fn dependents(&self, subject: &Subject) -> Dependents {
        Dependents {
            dependents: self
                .reached_edges(&self.reached(subject))
                .iter()
                .map(|edge| Dependent {
                    file: self.file_path(edge.file).to_path_buf(),
                    kind: edge.kind,
                    span: edge.span,
                })
                .collect(),
            unresolved: self
                .unresolved_naming(subject)
                .into_iter()
                .map(|row| self.unresolved_row(row))
                .collect(),
        }
    }

    /// Every file whose compilation can change when the sequence `name`
    /// changes: the files that read it by name, and the files that call
    /// `DYNAMIC-NEXT-VALUE` or `DYNAMIC-CURRENT-VALUE`, which can read any
    /// sequence ([`Subject::any_sequence`]). A file in both lists has one row.
    pub fn sequence_dependents(&self, name: &str) -> Dependents {
        let mut subjects = self.reached(&Subject::sequence(name));
        subjects.push(Subject::any_sequence());
        let rows = self.reached_edges(&subjects);
        Dependents {
            dependents: rows
                .iter()
                .map(|edge| Dependent {
                    file: self.file_path(edge.file).to_path_buf(),
                    kind: edge.kind,
                    span: edge.span,
                })
                .collect(),
            unresolved: Vec::new(),
        }
    }

    /// The subjects whose files depend on `subject`: itself and, with two or
    /// more databases, for a `db.name`, the name whose candidates were cut and
    /// the lookup keys that a change of the name can reach.
    ///
    /// The probe reads each prefix of a table name, but for a strict prefix that
    /// is the name of a table of the scope: an exact name wins over every
    /// abbreviation, so no change of a longer name moves it. A sequence takes no
    /// abbreviation, and a run-time literal takes exact names only.
    fn reached(&self, subject: &Subject) -> Vec<Subject> {
        let mut subjects = vec![subject.clone()];
        let Some(exact) = &self.exact_tables else {
            return subjects;
        };
        let lookup = |space, scope: &KeyScope, written: &str| {
            Subject::Lookup(lookup_target(space, scope, written))
        };
        match subject {
            Subject::Table(qualified) => {
                let Some((database, name)) = qualified.split_once('.') else {
                    return subjects;
                };
                subjects.push(Subject::any_table());
                let in_database = KeyScope::In(database.into());
                for end in (1..=name.len()).filter(|&end| name.is_char_boundary(end)) {
                    let written = &name[..end];
                    let full = end == name.len();
                    if full || !exact.contains(written) {
                        subjects.push(lookup(LookupSpace::Table, &KeyScope::Any, written));
                    }
                    if full || !exact.contains(&format!("{database}.{written}")) {
                        subjects.push(lookup(LookupSpace::Table, &in_database, written));
                    }
                }
                subjects.push(lookup(LookupSpace::Table, &KeyScope::Runtime, name));
            }
            Subject::Sequence(qualified) => {
                let Some((database, name)) = qualified.split_once('.') else {
                    return subjects;
                };
                let in_database = KeyScope::In(database.into());
                subjects.push(lookup(LookupSpace::Sequence, &KeyScope::Any, name));
                subjects.push(lookup(LookupSpace::Sequence, &in_database, name));
            }
            Subject::File(_) | Subject::Lookup(_) => {}
        }
        subjects
    }

    /// The edges of `subjects` together, one for each file and kind. A file
    /// that only a lookup key finds has the kind of the name the key is for, so
    /// no caller sees [`EdgeKind::SchemaLookup`] from a table or a sequence.
    fn reached_edges(&self, subjects: &[Subject]) -> Vec<FileEdge> {
        let found_as = match subjects.first() {
            Some(Subject::Table(_)) => Some(EdgeKind::SchemaTable),
            Some(Subject::Sequence(_)) => Some(EdgeKind::SchemaSequence),
            _ => None,
        };
        let mut rows: Vec<FileEdge> = Vec::new();
        for subject in subjects {
            let probed = matches!(subject, Subject::Lookup(_));
            rows.extend(self.file_edges(subject).iter().map(|edge| FileEdge {
                kind: found_as.filter(|_| probed).unwrap_or(edge.kind),
                ..*edge
            }));
        }
        // Stable, so an edge of the object itself stays ahead of a probed one.
        rows.sort_by(|a, b| a.file.cmp(&b.file).then(a.kind.cmp(&b.kind)));
        rows.dedup_by(|a, b| a.file == b.file && a.kind == b.kind);
        rows
    }

    /// The edges of the files that depend on `subject`, ordered by file and
    /// then by kind, with one for each file and kind. The rows of
    /// [`dependents`](Self::dependents), borrowed and with the file as an id.
    pub fn file_edges(&self, subject: &Subject) -> &[FileEdge] {
        self.dependents
            .get(subject)
            .map_or(&[], |rows| rows.as_slice())
    }

    /// The id of a file of the pass, from its path. The path must be
    /// normalised. `None` for a path that no file of the pass has.
    pub fn file_id(&self, path: &Path) -> Option<GraphFileId> {
        let at = self
            .files
            .binary_search_by(|kept| cmp_paths(kept, path))
            .ok()?;
        Some(GraphFileId(u32::try_from(at).ok()?))
    }

    /// The path of a file of this graph.
    pub fn file_path(&self, id: GraphFileId) -> &Path {
        &self.files[id.index()]
    }

    fn unresolved_row(&self, row: &UnresolvedEntry) -> UnresolvedRow {
        UnresolvedRow {
            file: self.file_path(row.file).to_path_buf(),
            reference: row.reference.clone(),
        }
    }

    /// How many unresolved references that [`dependents`](Self::dependents)
    /// lists for `subject` have a kind in `kinds`.
    pub fn unresolved_naming_count(&self, subject: &Subject, kinds: &[EdgeKind]) -> usize {
        self.unresolved_naming_files(subject, kinds).count()
    }

    /// The file of each reference that [`unresolved_naming_count`](Self::unresolved_naming_count)
    /// counts.
    pub(crate) fn unresolved_naming_files<'s>(
        &'s self,
        subject: &Subject,
        kinds: &'s [EdgeKind],
    ) -> impl Iterator<Item = GraphFileId> + 's {
        self.unresolved_naming(subject)
            .into_iter()
            .filter(|row| kinds.contains(&row.reference.kind))
            .map(|row| row.file)
    }

    /// The unresolved references that named this subject.
    ///
    /// A reference that failed to resolve has no target, so the only way to tie one
    /// to a subject is by the name it wrote. For a file that means the name it is
    /// reachable under: its file name, its stem, and the dotted form a class or
    /// `RUN` target would spell.
    fn unresolved_naming(&self, subject: &Subject) -> Vec<&UnresolvedEntry> {
        let mut rows = Vec::new();
        for (candidate, shape) in self.candidate_names(subject) {
            let Some(found) = self.unresolved_by_name.get(&candidate) else {
                continue;
            };
            // A spelling only counts against the kind of reference that could have
            // written it. An include is spelled with its extension by the
            // preprocessor; a class or `RUN` target never is. Matching on the
            // string alone lets `thing.cls` claim an unresolved include and
            // `thing` claim one that never named this file at all.
            rows.extend(found.iter().filter(|row| shape.admits(row.reference.kind)));
        }
        rows.sort_by(|a, b| {
            a.file
                .cmp(&b.file)
                .then_with(|| a.reference.name.cmp(&b.reference.name))
        });
        rows.dedup();
        rows
    }

    /// Every folded name a subject could have been referenced by, each paired with
    /// the kind of reference that spelling could have come from.
    fn candidate_names(&self, subject: &Subject) -> Vec<(String, NameShape)> {
        match subject {
            Subject::Table(name) => vec![(name.clone(), NameShape::Table)],
            // An unresolved use of a sequence is not a row: the resolve pass
            // records no unresolved reference for a name the schema lacks.
            Subject::Sequence(_) | Subject::Lookup(_) => Vec::new(),
            Subject::File(path) => {
                let mut names = Vec::new();
                if let Some(name) = path.file_name().and_then(|n| n.to_str()) {
                    names.push((name.to_ascii_lowercase(), NameShape::Include));
                }
                if let Some(stem) = path.file_stem().and_then(|n| n.to_str()) {
                    // Kept when two files share it: the row is an unresolved
                    // reference that genuinely may name either, and a row
                    // attributed to both costs a rebuild where a dropped one
                    // costs a missed dependent.
                    names.push((stem.to_ascii_lowercase(), NameShape::Reference));
                }
                // The dotted spelling a qualified class or `RUN` target uses, for
                // each configured root this file sits under.
                for root in &self.include_roots {
                    if let Ok(relative) = path.strip_prefix(root) {
                        let dotted: Vec<String> = relative
                            .components()
                            .map(|c| c.as_os_str().to_string_lossy().to_ascii_lowercase())
                            .collect();
                        if let Some((last, head)) = dotted.split_last() {
                            let stem = last.rsplit_once('.').map_or(last.as_str(), |(s, _)| s);
                            let mut joined = head.to_vec();
                            joined.push(stem.to_string());
                            names.push((joined.join("."), NameShape::Reference));
                        }
                    }
                }
                names.sort();
                names.dedup();
                names
            }
        }
    }

    /// Everything that must rebuild when `subject` changes: the transitive closure
    /// of dependents (R4).
    ///
    /// Reported separately from [`dependents`](Self::dependents), because "files
    /// that mention this" and "files a compiler has to touch again" are different
    /// numbers and conflating them is how an impact answer becomes untrustworthy.
    ///
    /// A file subject is in its own rebuild set: changing a file rebuilds it. A
    /// table subject is not, having no file. Cycles terminate and each file appears
    /// once.
    ///
    /// The walk starts from the files whose unresolved rows name `subject`, as
    /// well as its resolved dependents: a file that is created or renamed into
    /// place must rebuild the files that could not find it before.
    pub fn rebuild_set(&self, subject: &Subject) -> Vec<PathBuf> {
        self.rebuild_set_of(std::slice::from_ref(subject))
    }

    /// The rebuild set of several subjects together: one walk, each file once,
    /// so the cost does not grow with the number of subjects times the files.
    pub fn rebuild_set_of(&self, subjects: &[Subject]) -> Vec<PathBuf> {
        let mut seen: FxHashSet<GraphFileId> = FxHashSet::default();
        // The subject files, when the pass did not cover them (an include that
        // no root lists): they have no id.
        let mut outside: Vec<&Path> = Vec::new();
        let mut queue: VecDeque<GraphFileId> = VecDeque::new();

        for subject in subjects {
            if let Subject::File(path) = subject {
                match self.file_id(path) {
                    Some(id) => {
                        seen.insert(id);
                    }
                    None => outside.push(path),
                }
            }
        }
        // Each file is walked once, when it is first reached.
        for subject in subjects {
            for row in self.unresolved_naming(subject) {
                if seen.insert(row.file) {
                    queue.push_back(row.file);
                }
            }
        }
        let mut walk = |rows: &[FileEdge], queue: &mut VecDeque<GraphFileId>| {
            for row in rows {
                if seen.insert(row.file) {
                    queue.push_back(row.file);
                }
            }
        };
        for subject in subjects {
            for reached in self.reached(subject) {
                walk(self.file_edges(&reached), &mut queue);
            }
        }
        while let Some(current) = queue.pop_front() {
            let owner = Subject::File(self.file_path(current).to_path_buf());
            walk(self.file_edges(&owner), &mut queue);
        }

        let mut ids: Vec<GraphFileId> = seen.into_iter().collect();
        ids.sort_unstable();
        let mut out: Vec<PathBuf> = ids
            .into_iter()
            .map(|id| self.file_path(id).to_path_buf())
            .collect();
        for path in outside {
            let at = out.partition_point(|kept| cmp_paths(kept, path).is_lt());
            out.insert(at, path.to_path_buf());
        }
        out.dedup();
        out
    }

    /// The calls that no static search follows, of every file the pass
    /// analysed.
    /// The include directories of the run, normalised.
    pub fn include_roots(&self) -> &[PathBuf] {
        &self.include_roots
    }

    pub fn dynamic_calls(&self) -> &DynamicCalls {
        &self.dynamic
    }

    /// Whether the pass can have missed a dynamic call: a file it could not
    /// analyse, or one with an include that did not resolve or could not be
    /// read, a parse error, or text that the preprocessor dropped without the
    /// facts to decide, can hold any of them.
    pub fn dynamic_calls_unknown(&self) -> bool {
        !self.unanalysed.is_empty() || self.degraded.iter().any(hides_calls)
    }

    /// The files that make [`dynamic_calls_unknown`](Self::dynamic_calls_unknown)
    /// true, in path order.
    pub fn files_that_can_hide_calls(&self) -> Vec<&Path> {
        let unanalysed = self.unanalysed.iter().map(|entry| entry.file.as_path());
        let degraded = self.degraded.iter().filter(|entry| hides_calls(entry));
        let mut files: Vec<&Path> = unanalysed
            .chain(degraded.map(|entry| entry.file.as_path()))
            .collect();
        files.sort_by(|a, b| cmp_paths(a, b));
        files.dedup();
        files
    }

    /// [`dynamic_calls_unknown`](Self::dynamic_calls_unknown) with only the
    /// files that oxabl read and could not follow: a file that oxabl knows it
    /// cannot read ([`BlockingFile::unreadable`]) is left out, because a
    /// rename names it as skipped.
    pub fn dynamic_calls_unsure(&self) -> bool {
        self.unanalysed.iter().any(|file| !file.cannot_be_read()) || {
            let include_rows = self.include_unresolved_by_file();
            self.degraded.iter().any(|file| {
                let rows = self
                    .file_id(&file.file)
                    .and_then(|id| include_rows.get(&id))
                    .map_or(&[][..], Vec::as_slice);
                hides_calls(file) && !degraded_unreadable(file, rows)
            })
        }
    }

    /// Whether the graph is of a schema of two or more databases, whose tables
    /// and sequences a [`Subject`] names `database.name`.
    pub(crate) fn is_multi(&self) -> bool {
        self.exact_tables.is_some()
    }

    /// The folded names of the tables that at least one file depends on, in no
    /// order.
    pub fn table_names(&self) -> impl Iterator<Item = &str> {
        self.dependents.keys().filter_map(|subject| match subject {
            Subject::Table(name) => Some(name.as_str()),
            _ => None,
        })
    }

    /// The files with a qualifier edge `q:x` (a field-position `x.y` whose `x`
    /// was a record and no database), each with how many it has.
    pub fn qualifier_files(&self) -> BTreeMap<PathBuf, usize> {
        let mut out = BTreeMap::new();
        for (subject, edges) in &self.dependents {
            let Subject::Lookup(key) = subject else {
                continue;
            };
            if !key.starts_with("q:") {
                continue;
            }
            let files: BTreeSet<GraphFileId> = edges.iter().map(|edge| edge.file).collect();
            for file in files {
                *out.entry(self.file_path(file).to_path_buf()).or_default() += 1;
            }
        }
        out
    }

    /// Every table, sequence and lookup key that a file depends on, in no order.
    pub fn schema_subjects(&self) -> impl Iterator<Item = &Subject> {
        self.dependents
            .keys()
            .filter(|subject| !matches!(subject, Subject::File(_)))
    }

    /// Files the pass could not analyse. Never folded into "depends on nothing".
    pub fn unanalysed(&self) -> &[Unanalysed] {
        &self.unanalysed
    }

    /// Files that were analysed but whose edge set is incomplete: the parse
    /// recovered an error, or an include could not be resolved or read. Their
    /// edges stand, but their absence of an edge does not.
    ///
    /// Reported beside [`unanalysed`](Self::unanalysed) rather than inside it,
    /// because these files do appear in [`dependents`](Self::dependents).
    pub fn degraded(&self) -> &[Degraded] {
        &self.degraded
    }

    /// Workspace files that can hide an include edge to an include file.
    ///
    /// Only gaps that can hide a missing include edge count: unanalysed files,
    /// unreadable includes, preprocessor loss, and every unresolved include.
    /// An unresolved include names a file that oxabl cannot see, and that file
    /// can include any edited include, so its name never narrows the answer and
    /// the set does not depend on which include files the question is about.
    /// `ParseRecovered` and `UnmodelledStatement` run after the preprocessor
    /// finishes and cannot hide an include edge.
    pub fn include_blockers(&self) -> Vec<BlockingFile> {
        let include_rows = self.include_unresolved_by_file();
        let mut blockers = self.unanalysed_blockers();
        for entry in &self.degraded {
            let rows = self
                .file_id(&entry.file)
                .and_then(|id| include_rows.get(&id))
                .map_or(&[][..], Vec::as_slice);
            if let Some(reason) = degraded_reason(entry, rows, DegradedScope::IncludeEdges) {
                blockers.push(BlockingFile {
                    file: entry.file.clone(),
                    reason,
                    unreadable: degraded_unreadable(entry, rows),
                });
            }
        }
        sort_blockers(&mut blockers);
        blockers
    }

    /// Every unanalysed file of the workspace as a [`BlockingFile`].
    pub fn unanalysed_blockers(&self) -> Vec<BlockingFile> {
        let mut blockers: Vec<BlockingFile> = self
            .unanalysed
            .iter()
            .map(|entry| BlockingFile {
                file: entry.file.clone(),
                reason: format!("could not be analysed ({})", entry.reason),
                unreadable: entry.cannot_be_read(),
            })
            .collect();
        sort_blockers(&mut blockers);
        blockers
    }

    /// Every degraded file of the workspace as a [`BlockingFile`], for queries
    /// where any incomplete dependency set can hide an edge.
    pub fn degraded_blockers(&self) -> Vec<BlockingFile> {
        let include_rows = self.include_unresolved_by_file();
        let mut blockers: Vec<BlockingFile> = self
            .degraded
            .iter()
            .map(|entry| {
                let rows = self
                    .file_id(&entry.file)
                    .and_then(|id| include_rows.get(&id))
                    .map_or(&[][..], Vec::as_slice);
                BlockingFile {
                    file: entry.file.clone(),
                    reason: degraded_reason(entry, rows, DegradedScope::Any)
                        .unwrap_or_else(|| "incomplete dependency set".to_string()),
                    unreadable: degraded_unreadable(entry, rows),
                }
            })
            .collect();
        sort_blockers(&mut blockers);
        blockers
    }

    /// Unresolved include rows grouped by the file that wrote them, sorted by
    /// name for deterministic reporting.
    fn include_unresolved_by_file(&self) -> FxHashMap<GraphFileId, Vec<&UnresolvedReference>> {
        let mut by_file: FxHashMap<GraphFileId, Vec<&UnresolvedReference>> = FxHashMap::default();
        for entries in self.unresolved_by_name.values() {
            for entry in entries.iter() {
                if entry.reference.kind.is_include() {
                    by_file
                        .entry(entry.file)
                        .or_default()
                        .push(&entry.reference);
                }
            }
        }
        for rows in by_file.values_mut() {
            rows.sort_by(|a, b| a.name.cmp(&b.name));
        }
        by_file
    }

    /// Edges whose target the pass could not name, so a consumer can say the
    /// dependent set is short rather than presenting it as complete.
    ///
    /// Never folded into [`all_unresolved`](Self::all_unresolved): see
    /// [`UnnameableEdge`] for why the two are different facts.
    pub fn unnameable(&self) -> &[UnnameableEdge] {
        &self.unnameable
    }

    /// Every unresolved reference in the workspace, whatever it named.
    pub fn all_unresolved(&self) -> Vec<UnresolvedRow> {
        let mut rows: Vec<&UnresolvedEntry> = self
            .unresolved_by_name
            .values()
            .flat_map(|rows| rows.iter())
            .collect();
        rows.sort_by(|a, b| {
            a.file
                .cmp(&b.file)
                .then_with(|| a.reference.name.cmp(&b.reference.name))
        });
        rows.into_iter()
            .map(|row| self.unresolved_row(row))
            .collect()
    }

    /// How many files the pass covered.
    pub fn file_count(&self) -> usize {
        self.files.len()
    }

    /// Every file whose disk contents the graph records or depends on.
    ///
    /// This includes compilation roots and file subjects such as include files.
    /// A freshness check that watched roots only would miss the most important
    /// change in this product: editing a shared `.i` file.
    pub fn tracked_files(&self) -> Vec<PathBuf> {
        let capacity = self.files.len() + self.dependents.len();
        let mut seen: FxHashSet<&Path> =
            FxHashSet::with_capacity_and_hasher(capacity, Default::default());
        let mut files = Vec::with_capacity(capacity);
        for path in &self.files {
            if seen.insert(path.as_path()) {
                files.push(path.clone());
            }
        }
        for subject in self.dependents.keys() {
            if let Subject::File(path) = subject
                && seen.insert(path.as_path())
            {
                files.push(path.clone());
            }
        }
        files.sort_unstable_by(|a, b| cmp_paths(a, b));
        files
    }

    /// The [`tracked_files`](Self::tracked_files) that `keep` accepts, sorted.
    /// Only those are cloned and sorted, so a caller that wants a few kinds of
    /// file does not pay for every path of the workspace.
    pub fn tracked_files_where(&self, keep: impl Fn(&Path) -> bool) -> Vec<PathBuf> {
        let mut files: Vec<PathBuf> = self
            .files
            .iter()
            .chain(self.dependents.keys().filter_map(|subject| match subject {
                Subject::File(path) => Some(path),
                Subject::Table(_) | Subject::Sequence(_) | Subject::Lookup(_) => None,
            }))
            .filter(|path| keep(path))
            .cloned()
            .collect();
        files.sort_unstable_by(|a, b| cmp_paths(a, b));
        files.dedup();
        files
    }

    /// Each file that another file depends on, under the name it is reached by.
    pub fn depended_files(&self) -> impl Iterator<Item = &Path> {
        self.dependents.keys().filter_map(|subject| match subject {
            Subject::File(path) => Some(path.as_path()),
            Subject::Table(_) | Subject::Sequence(_) | Subject::Lookup(_) => None,
        })
    }

    /// Resolved edges across the whole workspace.
    pub fn edge_count(&self) -> usize {
        self.edge_count
    }

    /// Unresolved references across the whole workspace.
    pub fn unresolved_count(&self) -> usize {
        self.unresolved_count
    }

    /// Unresolved references as a share of every reference the pass attempted.
    ///
    /// The number that makes an impact answer's trustworthiness legible instead of
    /// assumed. `0.0` when the pass attempted nothing at all.
    ///
    /// The denominator is everything attempted, which includes the unnameable
    /// edges below. Excluding them would shrink the denominator and flatter the
    /// ratio for a pass that in fact knew less.
    pub fn unresolved_ratio(&self) -> f64 {
        self.share(self.unresolved_count)
    }

    /// Unnameable edges as a share of every reference the pass attempted.
    ///
    /// Separate from [`unresolved_ratio`](Self::unresolved_ratio) over the same
    /// denominator, because the two describe different gaps and one number cannot
    /// say which is which.
    pub fn unnameable_ratio(&self) -> f64 {
        self.share(self.unnameable.len())
    }

    /// `part` as a share of everything the pass tried to turn into an edge.
    /// `0.0` when it attempted nothing at all.
    fn share(&self, part: usize) -> f64 {
        let total = self.edge_count + self.unresolved_count + self.unnameable.len();
        if total == 0 {
            return 0.0;
        }
        part as f64 / total as f64
    }
}

/// Sort `blockers` by normalized path then reason, and remove duplicates.
/// A file is one part of the graph, so it is one blocker.
fn sort_blockers(blockers: &mut Vec<BlockingFile>) {
    blockers.sort_by(|a, b| cmp_paths(&a.file, &b.file).then_with(|| a.reason.cmp(&b.reason)));
    blockers.dedup();
}

impl Degraded {
    /// Whether the file can hide a use of a table or a sequence: an include that
    /// did not resolve or could not be read, a parse error, or text that the
    /// preprocessor dropped. A statement that the parser does not model hides no
    /// such use.
    pub fn can_hide_uses(&self) -> bool {
        hides_calls(self) || self.reasons.contains(&DegradedReason::TooManyOperands)
    }
}

/// Whether a degraded file can hide a dynamic call: an include that did not
/// resolve or could not be read, a parse error, or text that the preprocessor
/// dropped without the facts to decide.
fn hides_calls(file: &Degraded) -> bool {
    file.reasons.iter().any(|reason| {
        matches!(
            reason,
            DegradedReason::UnresolvedInclude
                | DegradedReason::UnreadableInclude
                | DegradedReason::PreprocessorLoss
                | DegradedReason::ParseRecovered
        )
    })
}

/// Whether oxabl knows that it cannot read a part of a degraded file
/// ([`BlockingFile::unreadable`]): an include that it found and could not
/// read, or an include written as a plain name that no include path holds,
/// which the compiler cannot find either. A name that a preprocessor value
/// computes or that never closes is a doubt, not a known gap, and so is a
/// file that is degraded for another reason only. `include_rows` are the
/// file's unresolved include rows.
fn degraded_unreadable(entry: &Degraded, include_rows: &[&UnresolvedReference]) -> bool {
    if entry.reasons.contains(&DegradedReason::UnreadableInclude) {
        return true;
    }
    entry.reasons.contains(&DegradedReason::UnresolvedInclude)
        && !include_rows.is_empty()
        && include_rows
            .iter()
            .all(|row| row.reason != UnresolvedReason::Unknowable)
}

/// Which degradations of a file a question counts.
#[derive(Clone, Copy, PartialEq, Eq)]
enum DegradedScope {
    /// Only what can hide an include edge.
    IncludeEdges,
    /// Every degradation.
    Any,
}

/// The set of [`ReverseGraph::reached`]: the table names of `schema`, with and
/// without their database. `None` with one database.
fn exact_tables(schema: &Schema) -> Option<Arc<FxHashSet<String>>> {
    schema.is_multi().then(|| {
        let names = schema.tables().flat_map(|(id, table)| {
            let qualified = schema.qualified_key(id).to_string();
            [qualified, table.name.to_string()]
        });
        Arc::new(names.collect())
    })
}

/// Plain-words reason for a degraded file, or `None` when the scope counts
/// none of its degradations.
fn degraded_reason(
    entry: &Degraded,
    include_rows: &[&UnresolvedReference],
    scope: DegradedScope,
) -> Option<String> {
    assert!(!entry.reasons.is_empty());
    let mut parts: Vec<String> = Vec::new();
    for reason in &entry.reasons {
        match reason {
            DegradedReason::ParseRecovered => {
                if scope == DegradedScope::Any {
                    parts.push("parse error".to_string());
                }
            }
            DegradedReason::TooManyOperands => {
                if scope == DegradedScope::Any {
                    let words = "a statement has more table operands than oxabl reads";
                    parts.push(words.to_string());
                }
            }
            DegradedReason::UnmodelledStatement => {
                if scope == DegradedScope::Any {
                    parts.push("unmodelled statement".to_string());
                }
            }
            DegradedReason::UnreadableInclude => {
                parts.push(format_unreadable_include_reason(include_rows));
            }
            DegradedReason::PreprocessorLoss => {
                parts.push("preprocessing was incomplete".to_string());
            }
            DegradedReason::UnresolvedInclude => {
                let hit = include_rows
                    .iter()
                    .copied()
                    .find(|row| row.reason != UnresolvedReason::PresentButUnusable);
                match hit {
                    Some(row) => parts.push(format_unresolved_include_reason(row)),
                    None => parts.push("an include did not resolve".to_string()),
                }
            }
            _ => parts.push("incomplete dependency set".to_string()),
        }
    }
    (!parts.is_empty()).then(|| parts.join(" and "))
}

fn format_unresolved_include_reason(row: &UnresolvedReference) -> String {
    assert!(row.kind.is_include());
    if row.name.is_empty() {
        "an include with an empty name did not resolve".to_string()
    } else {
        format!("include `{}` did not resolve", row.name)
    }
}

fn format_unreadable_include_reason(include_rows: &[&UnresolvedReference]) -> String {
    match include_rows
        .iter()
        .copied()
        .find(|row| row.reason == UnresolvedReason::PresentButUnusable)
    {
        Some(row) if !row.name.is_empty() => format!("include `{}` could not be read", row.name),
        _ => "an include could not be read".to_string(),
    }
}
