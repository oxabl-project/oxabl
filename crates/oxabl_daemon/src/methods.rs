//! The public `oxabl/*` query surface (R7, R8, R19, R20, R22, R23).
//!
//! ## Why a cross-file question is refused rather than answered emptily
//!
//! An include reference is resolved against the include paths a configuration
//! names. With none, every include in the workspace fails to resolve, the reverse
//! graph has no edges to hold, and an impact query answers "nothing depends on
//! this" — populated, unflagged, and `Ready`. That answer is not merely
//! incomplete. It is the same shape as the true answer for a file nothing
//! references, so a caller cannot tell the two apart, and the one thing this
//! product must never do is under-report a blast radius while looking confident.
//! There is also nowhere to look for the missing files, so the daemon cannot
//! narrow the gap: the answer is fabricated rather than partial. So the
//! graph-dependent methods refuse, and the refusal names the remedy (R22, KTD13).
//!
//! ## Why only the graph-dependent methods
//!
//! The refusal covers `oxabl/impact`, `oxabl/freshness`, and `oxabl/reindex` —
//! every method whose answer is a report on the dependency graph. `oxabl/reindex`
//! belongs with the other two even though it builds rather than reads: its whole
//! response is the graph's freshness and size, so an unconfigured workspace makes
//! it report `Ready` over a file count that no include contributed to. A client
//! that reindexed and then asked for freshness would be told the workspace is
//! current and then told the question cannot be answered, which is worse than
//! either answer alone.
//!
//! `oxabl/symbolSearch` funnels through the same workspace pass, but its rows come
//! from each file's own semantic model and from the schema, both of which are
//! populated without a single include path; single-file analysis is likewise
//! unaffected (R23). Refusing those would remove an answer that still works, which
//! R22 does not ask for.

use std::collections::BinaryHeap;
use std::collections::HashMap;
use std::ffi::OsString;
use std::io;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use oxabl_analyze::unresolved_reason_str;
use oxabl_ast::NodeId;
use oxabl_daemon_protocol::{
    AffectedFile, AffectedGroup, ByteSpan, Cause, Freshness, FreshnessRequest, FreshnessResponse,
    ImpactRequest, ImpactResponse, IndexState, Provenance, ReindexRequest, ReindexResponse,
    SchemaIdentity, Sourced, StalenessCause, Subject, SymbolKind, SymbolRow, SymbolSearchRequest,
    SymbolSearchResponse, method,
};
use oxabl_pipeline::{ConfigOverrides, EdgeKind, Expansion, LintResult, ReverseGraph};
use oxabl_schema::{DatabaseScope, Lookup, Schema, fold_atom};
use oxabl_semantic::{SymbolFlags, SymbolKind as SemanticSymbolKind};
use oxabl_workspace::{
    FileSystem, discover_path_in_detailed_excluding, discover_path_in_excluding,
};

use crate::dispatch::{ClientContext, Dispatch, MethodError};
use crate::pass::{self, OverlayFileSystem};
use crate::session::{
    AddedFileWalk, FileStamp, SessionGenerations, SessionHost, SupersededPass, WorkspaceProgress,
    WorkspaceSnapshot,
};
use crate::watched::Heard;

/// Register every non-LSP method. No handler checks the client kind: the daemon
/// exposes the same capability to the editor and desktop clients (KTD5).
pub fn register_methods(dispatch: &mut Dispatch) {
    dispatch.register(method::IMPACT, impact);
    dispatch.register(method::SYMBOL_SEARCH, symbol_search);
    dispatch.register(method::FRESHNESS, freshness);
    dispatch.register(method::REINDEX, reindex);
}

/// Read the params of a method that takes no arguments (R20).
///
/// JSON-RPC lets a caller omit `params` entirely, and the transport reads an
/// omitted member as null. A struct deserializer rejects null, so a well-formed
/// request would be answered with `invalid params` for saying nothing where there
/// was nothing to say. Substituting an empty object first accepts all three
/// spellings — omitted, null, and `{}`.
///
/// Done here rather than by making the request types unit structs:
/// `deserialize_unit_struct` accepts only null and *rejects* `{}`, which is the
/// shape every existing caller sends. That would move the defect rather than fix
/// it.
fn no_argument_params<T: serde::de::DeserializeOwned>(
    params: serde_json::Value,
) -> Result<T, MethodError> {
    let params = match params {
        serde_json::Value::Null => serde_json::Value::Object(serde_json::Map::new()),
        given => given,
    };
    serde_json::from_value(params).map_err(MethodError::invalid_params)
}

fn impact(
    host: &SessionHost,
    context: &mut ClientContext,
    params: serde_json::Value,
) -> Result<serde_json::Value, MethodError> {
    let started = Instant::now();
    let request: ImpactRequest =
        serde_json::from_value(params).map_err(MethodError::invalid_params)?;
    let root = context.workspace_root()?.to_path_buf();
    // Checked before the pass, not after it: a pass run here would resolve no
    // include and be discarded, so the refusal would cost a full tree scan to
    // reach.
    let unavailable = |reason: String| {
        serde_json::to_value(Sourced::<ImpactResponse>::unavailable(reason))
            .map_err(MethodError::internal)
    };
    if let Some(reason) = cross_file_refusal(host, &root) {
        return unavailable(reason);
    }
    let workspace = ensure_workspace(host, &root, Refresh::IfMoved)?;
    let subject = match impact_subject(&workspace.config.schema, &request.subject) {
        Ok(subject) => subject,
        Err(reason) => return unavailable(reason),
    };
    let dependents = match &subject {
        oxabl_pipeline::Subject::Sequence(name) => workspace.graph.sequence_dependents(name),
        _ => workspace.graph.dependents(&subject),
    };

    let groups = affected_groups(&dependents);
    let unresolved = unresolved_references(&dependents);
    let mut rebuild_paths = workspace.graph.rebuild_set(&subject);
    if matches!(subject, oxabl_pipeline::Subject::Sequence(_)) {
        // A dynamic call can read this sequence too.
        rebuild_paths.extend(
            workspace
                .graph
                .rebuild_set(&oxabl_pipeline::Subject::any_sequence()),
        );
        rebuild_paths.sort();
        rebuild_paths.dedup();
    }
    let rebuild_set = rebuild_paths
        .into_iter()
        .map(|path| path.to_string_lossy().into_owned())
        .collect();
    let (provenance, freshness) = session_stamps(host, &root, &workspace);
    let response = ImpactResponse {
        subject: request.subject,
        groups,
        unresolved,
        direct_reference_count: dependents.files().len() as u32,
        rebuild_set,
        provenance,
        schema: schema_identity(&workspace),
        freshness,
        estimated_build_seconds: Sourced::unavailable("no build daemon supplies this value"),
        query_millis: started.elapsed().as_millis() as u64,
    };
    serde_json::to_value(Sourced::Available { value: response }).map_err(MethodError::internal)
}

fn affected_groups(dependents: &oxabl_pipeline::Dependents) -> Vec<AffectedGroup> {
    dependents
        .kinds()
        .into_iter()
        .filter_map(|kind| {
            let files = dependents
                .of_kind(kind)
                .map(|row| AffectedFile {
                    path: row.file.to_string_lossy().into_owned(),
                    span: row.span.map(span),
                })
                .collect();
            Some(AffectedGroup {
                cause: cause(kind)?,
                files,
            })
        })
        .collect()
}

fn unresolved_references(
    dependents: &oxabl_pipeline::Dependents,
) -> Vec<oxabl_daemon_protocol::UnresolvedReference> {
    dependents
        .unresolved()
        .iter()
        .filter_map(|row| {
            Some(oxabl_daemon_protocol::UnresolvedReference {
                file: row.file.to_string_lossy().into_owned(),
                cause: cause(row.reference.kind)?,
                name: row.reference.name.clone(),
                reason: unresolved_reason_str(row.reference.reason).to_string(),
                span: row.reference.span.map(span),
            })
        })
        .collect()
}

/// Why this workspace cannot answer a cross-file question, if it cannot (R22).
///
/// ## Why this reads the configuration itself rather than a completed pass
///
/// Both callers refuse *before* running a pass. A pass over an unconfigured
/// workspace scans the whole tree to build a graph with no edges in it, and the
/// answer is thrown away — so reading the configuration first is what keeps a
/// refusal cheap on a path an editor polls.
///
/// [`PipelineConfig::resolve_style_only`] rather than
/// [`PipelineConfig::resolve`](oxabl_pipeline::PipelineConfig::resolve) for the
/// same reason, and only because the question here is exclusively about include
/// paths: both resolvers derive `include_paths` identically, and skipping the
/// schema step means this check opens no `.df` file. Nothing downstream of this
/// function reads `schema` or `schema_loaded`, which is the misuse that
/// resolver's documentation warns about.
fn cross_file_refusal(host: &SessionHost, root: &Path) -> Option<String> {
    let (config, _warnings) =
        oxabl_pipeline::PipelineConfig::resolve_style_only(root, &host.config_overrides());
    (!config.searches_any_path()).then(|| NO_INCLUDE_CONFIGURATION.to_string())
}

/// What a refused cross-file question says: what was refused, why, and the remedy.
///
/// One constant, so `oxabl/impact`, `oxabl/freshness`, and `oxabl/reindex` refuse
/// in identical words — a client that renders the reason shows the same remedy
/// whichever method it asked.
const NO_INCLUDE_CONFIGURATION: &str = "no include path resolved for this workspace, so a \
     cross-file answer would come from a dependency graph nothing could populate; name include \
     paths under [workspace.sources] in an oxabl.toml at the workspace root";

fn symbol_search(
    host: &SessionHost,
    context: &mut ClientContext,
    params: serde_json::Value,
) -> Result<serde_json::Value, MethodError> {
    let request: SymbolSearchRequest =
        serde_json::from_value(params).map_err(MethodError::invalid_params)?;
    let workspace = ensure_workspace(host, context.workspace_root()?, Refresh::IfMoved)?;

    let (symbols, total_matches) =
        select_symbols(&workspace.symbols, &request.query, request.limit as usize);

    serde_json::to_value(SymbolSearchResponse {
        symbols,
        total_matches,
    })
    .map_err(MethodError::internal)
}

/// What the language server's `workspace/symbol` needs from a search: each
/// selected row, the text its span counts bytes in, and the count before `limit`.
pub struct LocatedSymbols {
    /// A row without a declaring file (a schema table) has no text.
    pub symbols: Vec<(SymbolRow, Option<Arc<str>>)>,
    pub total_matches: u32,
}

/// Search the workspace symbols of `root` for the language server.
///
/// The same index and ranking as `oxabl/symbolSearch`. Each declaring file is read
/// once, through the configured encoding with the open buffers over it, which is
/// what the pass read when it measured the spans. Blocks until a workspace pass is
/// current, so callers keep it off the LSP thread.
pub fn search_symbols_located(
    host: &SessionHost,
    root: &Path,
    query: &str,
    limit: usize,
) -> Result<LocatedSymbols, MethodError> {
    search_located(host, root, (query, false), limit, Refresh::IfMoved)
}

/// [`search_symbols_located`] for a client that sends no file events: the pass
/// analyses again the files that changed on disk.
pub(crate) fn search_symbols_current(
    host: &SessionHost,
    root: &Path,
    query: &str,
    limit: usize,
    exact: bool,
) -> Result<LocatedSymbols, MethodError> {
    search_located(host, root, (query, exact), limit, Refresh::Again)
}

/// `query` is the text to look for, and whether a name must be equal to it
/// (ignoring case) and not only contain it.
fn search_located(
    host: &SessionHost,
    root: &Path,
    (query, exact): (&str, bool),
    limit: usize,
    refresh: Refresh,
) -> Result<LocatedSymbols, MethodError> {
    let workspace = ensure_workspace(host, root, refresh)?;
    let (rows, total_matches) = if exact {
        // The bound applies to the rows of this name, never to the rows that
        // merely contain it.
        let named: Vec<Arc<SymbolRow>> = workspace
            .symbols
            .iter()
            .filter(|row| row.name.eq_ignore_ascii_case(query))
            .cloned()
            .collect();
        select_symbols(&named, query, limit)
    } else {
        select_symbols(&workspace.symbols, query, limit)
    };
    let fs = OverlayFileSystem {
        overlay: host.with(|sessions| sessions.for_root(root).buffer_overlay()),
        disk: workspace.config.file_system(),
    };
    let mut texts: HashMap<String, Option<Arc<str>>> = HashMap::new();
    let symbols = rows
        .into_iter()
        .map(|row| {
            let text = row.file.as_ref().and_then(|file| {
                texts
                    .entry(file.clone())
                    .or_insert_with(|| fs.read(Path::new(file)).ok())
                    .clone()
            });
            (row, text)
        })
        .collect();
    Ok(LocatedSymbols {
        symbols,
        total_matches,
    })
}

/// The root files that expand one include, for choosing the compilation context
/// of an open include.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncluderContexts {
    /// Sorted by path, each once. `direct` when the root writes `{...}` for the
    /// include itself.
    pub roots: Vec<(PathBuf, bool)>,
    /// Why the list can miss a root, when it can. Empty for a complete list.
    pub gaps: Vec<String>,
}

/// The roots of `root`'s workspace that expand `include`, directly or through
/// other includes.
///
/// `Ok(Err(reason))` when the workspace cannot know: with no include path
/// configured, no include resolves and the list would be empty for every file.
/// Blocks until a workspace pass is current, so callers keep it off the LSP
/// thread.
pub fn includer_contexts(
    host: &SessionHost,
    root: &Path,
    include: &Path,
) -> Result<Result<IncluderContexts, String>, MethodError> {
    if let Some(reason) = cross_file_refusal(host, root) {
        return Ok(Err(reason));
    }
    let workspace = ensure_workspace(host, root, Refresh::IfMoved)?;
    let include = crate::session::canonical_path(include);
    let dependents = workspace
        .graph
        .dependents(&oxabl_pipeline::Subject::file(&include));
    let mut roots: Vec<(PathBuf, bool)> = Vec::new();
    for row in dependents.all() {
        let direct = match row.kind {
            EdgeKind::DirectInclude => true,
            EdgeKind::TransitiveInclude => false,
            _ => continue,
        };
        match roots.iter_mut().find(|(path, _)| *path == row.file) {
            Some((_, seen)) => *seen |= direct,
            None => roots.push((row.file.clone(), direct)),
        }
    }
    roots.sort();
    let blockers = workspace.graph.include_blockers();
    let mut gaps = Vec::new();
    if !blockers.is_empty() {
        let header = format!(
            "{} file(s) of the workspace can hide an includer",
            blockers.len()
        );
        let (summary, _) = oxabl_pipeline::format_blocking_files(&header, &blockers, Some(root));
        gaps.push(summary);
    }
    Ok(Ok(IncluderContexts { roots, gaps }))
}

/// Whether the newest workspace pass of `root`'s session shows an include edge
/// to `file`: another unit expands it, directly or through other includes.
///
/// `None` when there is no pass yet, or the workspace cannot know. It never
/// waits for a pass and never starts one, so a request that must answer at a
/// cursor can ask. An edge that is newer than the pass is not seen.
pub fn included_by_another_unit(host: &SessionHost, root: &Path, file: &Path) -> Option<bool> {
    if cross_file_refusal(host, root).is_some() {
        return None;
    }
    let workspace = host.with(|sessions| sessions.get(root)?.workspace())?;
    let file = crate::session::canonical_path(file);
    let dependents = workspace
        .graph
        .dependents(&oxabl_pipeline::Subject::file(&file));
    Some(dependents.all().iter().any(|row| {
        matches!(
            row.kind,
            EdgeKind::DirectInclude | EdgeKind::TransitiveInclude
        ) && row.file != file
    }))
}

/// The workspace dependency graph for a references search, and why it can be
/// short.
pub struct ReferenceGraph {
    pub graph: Arc<ReverseGraph>,
    /// The pass the graph came from, when it came from a pass of this session.
    pub(crate) workspace: Option<WorkspaceSnapshot>,
    /// Why the graph may not describe the workspace as it is now. Empty when
    /// the pass is current.
    pub gaps: Vec<String>,
}

/// The dependency graph of `root`'s workspace, for finding the files that can
/// name a program, a routine, a class or a member.
///
/// `Ok(Err(reason))` when the workspace cannot know, as for
/// [`includer_contexts`]. A pass whose files changed after it ran is run again
/// once. Blocks until a workspace pass is current, so callers keep it off the
/// LSP thread.
pub fn reference_graph(
    host: &SessionHost,
    root: &Path,
) -> Result<Result<ReferenceGraph, String>, MethodError> {
    if let Some(reason) = cross_file_refusal(host, root) {
        return Ok(Err(reason));
    }
    workspace_graph(host, root)
}

/// [`reference_graph`] for a client that needs no include path: the usage of
/// the schema reads the rows of each file, not the edges between files.
pub(crate) fn usage_graph(
    host: &SessionHost,
    root: &Path,
) -> Result<Result<ReferenceGraph, String>, MethodError> {
    workspace_graph(host, root)
}

fn workspace_graph(
    host: &SessionHost,
    root: &Path,
) -> Result<Result<ReferenceGraph, String>, MethodError> {
    // A walk for added files is reused for a shorter time than a poll's, so
    // a file added a moment ago is seen without a walk per request.
    let mut workspace = ensure_workspace(host, root, Refresh::IfMoved)?;
    let interval = reference_walk_interval(root);
    let mut freshness = workspace_freshness_within(&workspace, interval);
    if matches!(freshness.state, IndexState::Stale { .. }) {
        // One forced pass at a time for a root. A request that waited for
        // another's checks again: that pass can have made the index current.
        let gate = forced_pass_gate(root);
        let _forcing = gate.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        workspace = ensure_workspace(host, root, Refresh::IfMoved)?;
        freshness = workspace_freshness_within(&workspace, interval);
        if matches!(freshness.state, IndexState::Stale { .. }) {
            workspace = ensure_workspace(host, root, Refresh::Again)?;
            freshness = workspace_freshness_within(&workspace, interval);
        }
    }
    let gaps = state_gaps(freshness.state);
    Ok(Ok(ReferenceGraph {
        graph: Arc::clone(&workspace.graph),
        workspace: Some(workspace),
        gaps,
    }))
}

/// Why a graph in `state` may not describe the workspace as it is now.
fn state_gaps(state: IndexState) -> Vec<String> {
    match state {
        IndexState::Ready => Vec::new(),
        IndexState::Indexing { indexed, total } => vec![format!(
            "the workspace index is not ready: {indexed} of {total} files are indexed"
        )],
        IndexState::Stale { changed_files } => vec![format!(
            "the workspace index is out of date: {changed_files} file(s) changed after it was built"
        )],
        IndexState::Superseded { attempts, .. } => vec![format!(
            "the workspace index is out of date: edits replaced each of {attempts} passes"
        )],
    }
}

/// The lock that one forced pass of a workspace root holds.
fn forced_pass_gate(root: &Path) -> Arc<Mutex<()>> {
    static GATES: std::sync::LazyLock<Mutex<HashMap<PathBuf, Arc<Mutex<()>>>>> =
        std::sync::LazyLock::new(|| Mutex::new(HashMap::new()));
    let mut gates = GATES
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    Arc::clone(gates.entry(root.to_path_buf()).or_default())
}

/// How long a references search reuses a walk for added files.
const REFERENCE_WALK_INTERVAL: Duration = Duration::from_secs(1);

/// [`REFERENCE_WALK_INTERVAL`]. A test build takes another one from the path of
/// the root, so a test of what ends a walk early does not have to be fast.
fn reference_walk_interval(root: &Path) -> Duration {
    if oxabl_common::INJECTION_ENABLED
        && let Some(interval) =
            oxabl_common::injected_limit_at("daemon.reference-walk", &root.to_string_lossy())
    {
        return interval;
    }
    REFERENCE_WALK_INTERVAL
}

/// The best `limit` matches for `query`, and how many matched in total (R19).
///
/// Bounded in the work it does, not only in what it returns. A type-ahead query sends
/// a character at a time, so the previous shape — lowercase every name into a fresh
/// `String`, clone every matching row, sort the whole matched set, then throw all but
/// the first few away — charged the caller for the entire symbol table on every
/// keystroke to render fifty rows. Three things changed and none of them is the sort
/// algorithm: the fold stopped allocating, the selection keeps `limit` candidates
/// instead of all of them, and the clone happens after the selection rather than
/// before it.
///
/// **Truncation is reported, never implied.** The returned count is over every match,
/// counted before any bound applies, so a client can say "showing 50 of 900" rather
/// than showing 50 and implying that is all there is. It would have been cheaper to
/// count only what was kept, and it would have made a truncated answer indistinguishable
/// from a complete one — the same failure as an empty result that reads as all-clear.
///
/// Ranking is unchanged: prefix matches order ahead of substring matches, then by
/// folded name, then by id.
fn select_symbols<R: std::borrow::Borrow<SymbolRow>>(
    symbols: &[R],
    query: &str,
    limit: usize,
) -> (Vec<SymbolRow>, u32) {
    // Folded once, for the whole request. Every comparison below reads these bytes
    // and folds the candidate a byte at a time, so no row allocates.
    let needle = query.to_ascii_lowercase();
    let needle = needle.as_bytes();

    // The worst-ranked candidate sits at the top, so the heap sheds the row that
    // would not have survived the truncation anyway.
    let mut best: BinaryHeap<Ranked<'_>> = BinaryHeap::with_capacity(limit.min(1024) + 1);
    let mut total_matches: u32 = 0;

    for row in symbols {
        let row: &SymbolRow = row.borrow();
        if !contains_folded(&row.name, needle) {
            continue;
        }
        total_matches = total_matches.saturating_add(1);
        if limit == 0 {
            continue;
        }
        best.push(Ranked {
            not_prefix: !starts_with_folded(&row.name, needle),
            row,
        });
        if best.len() > limit {
            best.pop();
        }
    }

    // Ascending, so the best-ranked row is first. Only the rows that survived
    // selection are cloned; the rest were compared in place.
    let selected = best
        .into_sorted_vec()
        .into_iter()
        .map(|ranked| ranked.row.clone())
        .collect();
    (selected, total_matches)
}

/// A matching row and its rank, ordered worst-first so a heap can shed the worst.
///
/// Holds a borrow rather than a clone: the whole point of selecting before cloning is
/// that a single-character query over a large symbol table must not copy every row it
/// happens to match on its way to returning fifty.
struct Ranked<'a> {
    /// `false` for a prefix match, so prefix matches order ahead of substring ones —
    /// the same key the previous implementation built, kept so ranking is unchanged.
    not_prefix: bool,
    row: &'a SymbolRow,
}

impl Ord for Ranked<'_> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.not_prefix
            .cmp(&other.not_prefix)
            .then_with(|| folded_cmp(&self.row.name, &other.row.name))
            .then_with(|| self.row.id.as_str().cmp(other.row.id.as_str()))
    }
}

impl PartialOrd for Ranked<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl PartialEq for Ranked<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}

impl Eq for Ranked<'_> {}

/// Whether `haystack` contains `needle`, which is already ASCII-lowercase.
///
/// Folds a byte at a time rather than lowercasing the haystack into a `String`. The
/// allocation this replaces was per row per request, and it happened three more times
/// per comparison inside the sort — so a type-ahead query over a large symbol table
/// spent most of its time in the allocator rather than in the match.
///
/// ASCII folding, deliberately: it is exactly what `to_ascii_lowercase` did, so no
/// match changes. Progress is an ASCII-cased language and this crate's guidance is
/// that case-insensitive matching folds bytes rather than allocating.
fn contains_folded(haystack: &str, needle: &[u8]) -> bool {
    if needle.is_empty() {
        return true;
    }
    let haystack = haystack.as_bytes();
    if needle.len() > haystack.len() {
        return false;
    }
    haystack
        .windows(needle.len())
        .any(|window| folded_eq(window, needle))
}

/// Whether `haystack` starts with `needle`, which is already ASCII-lowercase.
fn starts_with_folded(haystack: &str, needle: &[u8]) -> bool {
    let haystack = haystack.as_bytes();
    haystack.len() >= needle.len() && folded_eq(&haystack[..needle.len()], needle)
}

fn folded_eq(left: &[u8], right: &[u8]) -> bool {
    left.eq_ignore_ascii_case(right)
}

/// Order two names as their ASCII-lowercase forms would order.
///
/// Byte-for-byte equivalent to comparing `to_ascii_lowercase()` of each, because
/// lowercasing maps each ASCII byte independently and leaves every other byte alone.
fn folded_cmp(left: &str, right: &str) -> std::cmp::Ordering {
    let (left, right) = (left.as_bytes(), right.as_bytes());
    for (left, right) in left.iter().zip(right.iter()) {
        match left.to_ascii_lowercase().cmp(&right.to_ascii_lowercase()) {
            std::cmp::Ordering::Equal => {}
            other => return other,
        }
    }
    left.len().cmp(&right.len())
}

fn freshness(
    host: &SessionHost,
    context: &mut ClientContext,
    params: serde_json::Value,
) -> Result<serde_json::Value, MethodError> {
    let _: FreshnessRequest = no_argument_params(params)?;
    let root = context.workspace_root()?;
    // Refused before the pass is claimed, so an unconfigured workspace does not
    // rescan its tree once per poll to report on a graph it cannot populate.
    if let Some(reason) = cross_file_refusal(host, root) {
        return serde_json::to_value(Sourced::<FreshnessResponse>::unavailable(reason))
            .map_err(MethodError::internal);
    }
    // Reading the state and claiming the pass are one step. Split in two, a second
    // call that arrives before the first spawned thread claims anything reads
    // `None` as well and spawns again — and the loser then exists only to wait for
    // a result it discards.
    let (state, claimed) = host.with(|sessions| {
        let session = sessions.for_root(root);
        let state = session
            .workspace()
            .map(|workspace| {
                let provenance = provenance(session);
                let freshness = workspace_freshness(&workspace);
                (workspace, provenance, freshness)
            })
            .map(|ready| EitherFreshness::Ready(Box::new(ready)))
            .or_else(|| session.workspace_progress().map(EitherFreshness::Indexing));
        let claimed = if state.is_none() {
            session.claim_workspace_pass()
        } else {
            None
        };
        (state, claimed)
    });

    // Starting the pass on first query is the feature; racing to start it is not.
    // This call already answers immediately either way — the `None` arm below
    // reports `Indexing` rather than blocking.
    if let Some(progress) = claimed {
        let host = host.clone();
        let root = root.to_path_buf();
        // Taken before the spawn, so the daemon cannot go idle between the answer to
        // this request and the start of the pass.
        let busy = host.activity().work();
        oxabl_common::stack::builder()
            .name("oxabl-workspace-pass".to_string())
            .spawn(move || {
                let _busy = busy;
                if let Err(error) = run_claimed_workspace_pass(&host, &root, progress) {
                    use std::io::Write as _;
                    let _ = writeln!(
                        std::io::stderr(),
                        "oxabl daemon: workspace pass failed: {error}"
                    );
                }
            })
            .map_err(MethodError::internal)?;
    }

    let response = match state {
        Some(EitherFreshness::Ready(ready)) => {
            let (workspace, provenance, freshness) = *ready;
            FreshnessResponse {
                freshness,
                schema: schema_identity(&workspace),
                provenance,
            }
        }
        Some(EitherFreshness::Indexing(progress)) => {
            let (indexed, total) = progress.values();
            FreshnessResponse {
                freshness: Freshness {
                    state: IndexState::Indexing { indexed, total },
                    indexed_files: indexed,
                    unanalysed_files: 0,
                    unresolved_ratio: 0.0,
                    unnameable_edges: 0,
                    last_pass_millis: Sourced::unavailable("no workspace pass has completed"),
                },
                schema: SchemaIdentity {
                    revision: 0,
                    table_count: 0,
                    loaded: false,
                },
                provenance: Provenance::Disk,
            }
        }
        None => FreshnessResponse {
            freshness: Freshness {
                state: IndexState::Indexing {
                    indexed: 0,
                    total: 0,
                },
                indexed_files: 0,
                unanalysed_files: 0,
                unresolved_ratio: 0.0,
                unnameable_edges: 0,
                last_pass_millis: Sourced::unavailable("no workspace pass has completed"),
            },
            schema: SchemaIdentity {
                revision: 0,
                table_count: 0,
                loaded: false,
            },
            provenance: Provenance::Disk,
        },
    };
    serde_json::to_value(Sourced::Available { value: response }).map_err(MethodError::internal)
}

/// The snapshot is boxed: it is many times the size of the progress, and the
/// difference passes the lint bound on some targets.
enum EitherFreshness {
    Ready(Box<(WorkspaceSnapshot, Provenance, Freshness)>),
    Indexing(WorkspaceProgress),
}

fn reindex(
    host: &SessionHost,
    context: &mut ClientContext,
    params: serde_json::Value,
) -> Result<serde_json::Value, MethodError> {
    let _: ReindexRequest = no_argument_params(params)?;
    let root = context.workspace_root()?.to_path_buf();
    // Refused before the pass, like its two siblings. A reindex over a workspace
    // that resolves no include path would scan the whole tree to build a graph with
    // no edges, then report that graph as `Ready` over a populated file count — the
    // confident-but-fabricated answer R22 exists to remove.
    if let Some(reason) = cross_file_refusal(host, &root) {
        return serde_json::to_value(Sourced::<ReindexResponse>::unavailable(reason))
            .map_err(MethodError::internal);
    }
    let workspace = ensure_workspace(host, &root, Refresh::Full)?;
    serde_json::to_value(Sourced::Available {
        value: ReindexResponse {
            freshness: workspace_freshness(&workspace),
            pass_millis: workspace.pass_millis,
            graph_bytes: workspace.graph.estimated_heap_bytes() as u64,
        },
    })
    .map_err(MethodError::internal)
}

/// Return a graph at the current buffer generation. Disk changes never cause an
/// automatic rebuild; they only make the result stale until `oxabl/reindex`.
///
/// # Why this terminates
///
/// A pass the session moved under installs nothing and the loop runs another —
/// see [`superseding_cause`] for what counts as moving. Typing bumps the buffer
/// generation on every keystroke, so an unbounded loop rescans the whole tree for
/// as long as the user types and the request never returns (R4).
///
/// Two budgets bound it, both of [`MAX_WORKSPACE_PASS_ATTEMPTS`]. Passes this
/// request ran: on the last one [`run_claimed_pass`] cannot answer `Ok(None)` at
/// all — the only arm that returns it is guarded by `!attempt.is_final` — so the
/// final attempt either installs a snapshot and returns it or fails. That is
/// structural, and it is the whole guarantee; the `debug_assert!` at the tail of
/// the loop is a debug-build backstop that catches a later branch breaking the
/// shape, not the thing that stops the loop, because it compiles out in release.
/// The installed snapshot carries the cause that superseded it, so the caller gets
/// a populated answer that says out loud it is behind (R6).
///
/// Times this request parked on somebody else's pass. A park spends no attempt,
/// which is right when the pass being waited on will install — but a pass started
/// by a freshness poll never spends a final attempt, so it discards every
/// superseded result and frees the slot immediately. A client polling in a loop
/// can therefore keep winning the claim race while this request parks, and the
/// attempt budget is never touched. So parks are counted too, and a request that
/// has spent them stops waiting and claims the next pass itself, which puts it
/// back on the bounded path above.
fn ensure_workspace(
    host: &SessionHost,
    root: &Path,
    refresh: Refresh,
) -> Result<WorkspaceSnapshot, MethodError> {
    let mut attempts: u32 = 0;
    let mut parks: u32 = 0;
    loop {
        let attempts_before = attempts;
        let mut parked = false;
        let may_park = parks < MAX_WORKSPACE_PASS_ATTEMPTS;
        let prepared = host.with(|sessions| {
            let session = sessions.for_root(root);
            if refresh == Refresh::IfMoved
                && let Some(workspace) = session.workspace()
            {
                let current = session.generations();
                // A client said that files came or went since the pass walked:
                // the pass is not current, whatever the buffers did.
                let files_current = workspace.files_epoch == session.files_epoch();
                if files_current && workspace.generations == current {
                    // The snapshot travels out of the critical section that checked
                    // it. Re-reading it afterwards was a second lock acquisition
                    // guarded by an `expect` on a condition the first one had
                    // already left behind.
                    return WorkspacePreparation::Ready(workspace);
                }
                // Only the buffers moved, and no file the pass read reads
                // differently in them (an open of a file with its disk text, an
                // edit of a file no analysis read, an edit undone): the pass is
                // current.
                if files_current
                    && workspace.generations.config == current.config
                    && workspace.generations.schema == current.schema
                    && workspace.generations.usage == current.usage
                {
                    let overlay = session.buffer_overlay();
                    if workspace.reads_same(&overlay) {
                        let carried = workspace.carried_to(current, &overlay);
                        session.install_workspace(carried.clone(), &WorkspaceProgress::default());
                        return WorkspacePreparation::Ready(carried);
                    }
                }
            }
            if may_park && let Some(running) = session.workspace_progress() {
                return WorkspacePreparation::Wait(running);
            }
            // Out of parks: claim the slot from under the running pass rather than
            // wait for a result this request has already watched not arrive. The
            // displaced pass still finishes, still signals its own waiters, and
            // installs or discards as it would have; what it no longer does is keep
            // this request waiting on a slot a poller can re-win forever.
            let progress = session.begin_workspace_pass();
            let previous = session.workspace().filter(|_| refresh != Refresh::Full);
            // Only a pass that follows a move of the buffers keeps the list of
            // files, and only while a client says when files come or go. A pass
            // that the references requests asked for (`Refresh::Again`) walks,
            // because their freshness check may have seen a file come or go.
            let list = FileList {
                keep: refresh == Refresh::IfMoved
                    && session.files_watched()
                    && previous
                        .as_ref()
                        .is_some_and(|previous| previous.files_epoch == session.files_epoch()),
                epoch: session.files_epoch(),
            };
            let heard = session.heard(
                previous
                    .as_ref()
                    .filter(|_| list.keep)
                    .map(|previous| previous.changed_mark),
            );
            WorkspacePreparation::Build(
                session.root().to_path_buf(),
                session.buffer_overlay(),
                session.generations(),
                progress,
                previous,
                list,
                heard,
            )
        });

        match prepared {
            WorkspacePreparation::Ready(workspace) => return Ok(workspace),
            WorkspacePreparation::Wait(running) => {
                // Parked on the running pass rather than polling for it. The loop
                // still re-checks on wake: a spurious wake, and a pass that
                // installed nothing because the buffers moved under it, both need
                // one.
                running.wait_until_finished(WORKSPACE_WAIT_TIMEOUT);
                parked = true;
                parks += 1;
            }
            WorkspacePreparation::Build(
                root,
                overlay,
                generations,
                progress,
                previous,
                list,
                heard,
            ) => {
                attempts += 1;
                let attempt = PassAttempt {
                    number: attempts,
                    is_final: attempts >= MAX_WORKSPACE_PASS_ATTEMPTS,
                };
                if let Some(workspace) = run_claimed_pass(
                    host,
                    &root,
                    overlay,
                    generations,
                    progress,
                    attempt,
                    PassStart {
                        previous: previous.as_ref(),
                        every_file: refresh == Refresh::Full,
                        list,
                        heard: &heard,
                        overrides: &host.config_overrides(),
                    },
                )? {
                    return Ok(workspace);
                }
            }
        }

        // Forward progress, asserted rather than read off the loop's shape. Every
        // iteration must either return, spend an attempt, or park on a pass
        // somebody else owns; one that did none of those spins. The captured
        // learning from the parser's sync-token loop is that this assertion belongs
        // at the tail of any loop claiming to advance, because the shape is exactly
        // what stops being true when a branch is added later.
        debug_assert!(
            attempts > attempts_before || parked,
            "a workspace-pass iteration neither ran a pass nor waited on one"
        );
        debug_assert!(
            attempts <= MAX_WORKSPACE_PASS_ATTEMPTS,
            "the retry ran {attempts} passes against a cap of {MAX_WORKSPACE_PASS_ATTEMPTS}"
        );
        debug_assert!(
            parks <= MAX_WORKSPACE_PASS_ATTEMPTS,
            "the retry parked {parks} times against a cap of {MAX_WORKSPACE_PASS_ATTEMPTS}"
        );
    }
}

/// When [`ensure_workspace`] runs a pass.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Refresh {
    /// When the session moved since the stored pass, and only the files that
    /// changed are analysed again.
    IfMoved,
    /// Always, and only the files that changed are analysed again: for files
    /// that changed on disk.
    Again,
    /// Always, and every file is analysed (`oxabl/reindex`).
    Full,
}

/// How many passes one request may run before it answers with the pass it has.
///
/// A constant rather than a deadline, so the bound is the same on a loaded CI
/// runner as on a developer's machine and a test can assert it. Four, because a
/// request that has already rebuilt the workspace three times has lost the race
/// against a typist and a fourth will not win it either — while a caller that
/// merely collided with one stray keystroke still gets a current answer. It also
/// bounds the worst case at four passes of latency, which is the real cost this
/// number buys.
const MAX_WORKSPACE_PASS_ATTEMPTS: u32 = 4;

/// Where one pass sits in its caller's bounded sequence.
#[derive(Clone, Copy)]
struct PassAttempt {
    number: u32,
    /// The caller has no attempt left after this one, so a superseded result is
    /// installed and labelled rather than thrown away (R4, R6).
    is_final: bool,
}

/// Run one pass against a progress slot this caller already claimed, and signal
/// every waiter when it ends.
///
/// Whoever claims the slot owns finishing it. Both claim sites route through here
/// so there is one signal point rather than one per caller, and `Ok(None)` means
/// the pass completed but was superseded before it landed, so nothing was
/// installed and the caller has an attempt left to spend.
///
/// Owning the slot is not the same as still holding it. Every exit here hands its
/// own `progress` to the session so the retire is identity-checked: this pass may
/// have been displaced while it ran, and clearing then would null the slot of the
/// pass that displaced it, leaving a later caller to read "no pass running" and
/// start a third scan of the same tree. `progress.finish()` needs no such check —
/// it signals through this pass's own `Arc`, so it reaches this pass's waiters and
/// nobody else's.
fn run_claimed_pass(
    host: &SessionHost,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    generations: SessionGenerations,
    progress: WorkspaceProgress,
    attempt: PassAttempt,
    start: PassStart<'_>,
) -> Result<Option<WorkspaceSnapshot>, MethodError> {
    let outcome = match build_workspace_from(root, overlay, generations, &progress, start) {
        Ok(mut workspace) => {
            progress.complete();
            host.with(|sessions| {
                let session = sessions.for_root(root);
                let mut cause = superseding_cause(session, generations);
                // Buffers that moved while the pass ran supersede it only when
                // the pass read a file differently from them.
                if matches!(cause, Some(StalenessCause::BuffersMoved)) {
                    let overlay = session.buffer_overlay();
                    if workspace.reads_same(&overlay) {
                        workspace = workspace.carried_to(session.generations(), &overlay);
                        cause = None;
                    }
                }
                match cause {
                    // Superseded with attempts still to spend: install nothing and
                    // let the caller's loop run another pass.
                    Some(_) if !attempt.is_final => {
                        session.clear_workspace_progress(&progress);
                        return Ok(None);
                    }
                    // Superseded on the last attempt. This installs and answers
                    // rather than looping again or failing: an error and an empty
                    // answer both lose the graph the pass did build, and an empty
                    // answer additionally reads as all-clear. The label is what
                    // makes it honest. It frees the progress slot too — but only if
                    // this pass still holds it, since a pass displaced while it ran
                    // would otherwise free the slot of the pass that displaced it.
                    Some(cause) => {
                        workspace.superseded = Some(SupersededPass {
                            cause,
                            attempts: attempt.number,
                        });
                    }
                    None => {}
                }
                // The configuration this pass resolved stays local to the pass. It
                // already reached the pipeline that built the snapshot, so nothing
                // here reads it, and installing it would let one client's query
                // replace the configuration another client resolved — silently,
                // because the memoized diagnostics stay valid across the write and
                // the next recompute is the first to use the wrong rules.
                session.install_workspace(workspace.clone(), &progress);
                // The subtype index reads the class files of the workspace.
                // Its build is the background work that follows a pass, so the
                // first request that needs it finds it ready.
                if session
                    .workspace()
                    .is_some_and(|stored| Arc::ptr_eq(&stored.graph, &workspace.graph))
                {
                    crate::subtypes::after_pass(host, session, &workspace.graph);
                    crate::usage::after_pass(host, session.root(), &workspace);
                    pass::store::write_behind(
                        session.root().to_path_buf(),
                        Arc::clone(&workspace.config),
                        Arc::clone(&workspace.kept),
                        workspace.analysed,
                    );
                }
                Ok(Some(workspace))
            })
        }
        Err(error) => {
            host.with(|sessions| {
                if let Some(session) = sessions.get_mut(root) {
                    session.clear_workspace_progress(&progress);
                }
            });
            Err(error)
        }
    };

    // One signal, covering all three outcomes. A waiter not woken on the failure
    // path would hang, which is worse than the polling this replaced — so there is
    // exactly one place it can be forgotten.
    progress.finish();
    outcome
}

/// Why a completed pass is already out of date, if it is.
///
/// One place, so every reason a pass may be superseded is compared together and
/// named the same way, rather than a second discard-and-loop growing beside the
/// first. The session state read here is state the daemon itself changed while
/// the pass ran, which is why none of it can be recovered from the file stamps:
/// the stamps cover the files this pass tracked, and neither the schema source
/// nor the configuration file need be among them — a schema loaded from a `.df`
/// outside the workspace leaves every stamp clean while changing what the pass
/// would have resolved (R3).
///
/// The order is the order of remedies, not of likelihood. When several moved
/// together the caller is told about the one it cannot wait out: a buffer settles
/// when the user stops typing, while a replaced schema or configuration stays
/// replaced until the workspace is indexed under it.
fn superseding_cause(
    session: &crate::Session,
    claimed: SessionGenerations,
) -> Option<StalenessCause> {
    let current = session.generations();
    if current.schema != claimed.schema {
        return Some(StalenessCause::SchemaChanged);
    }
    // A pass that kept no usage rows is behind a session that has since been
    // asked for them. Carrying it to the new generations would stamp it as a
    // pass that keeps them, and every usage request would then read it as such.
    if current.config != claimed.config || current.usage != claimed.usage {
        return Some(StalenessCause::ConfigurationChanged);
    }
    if current.buffers != claimed.buffers {
        return Some(StalenessCause::BuffersMoved);
    }
    None
}

/// Run a pass claimed by a caller that has no overlay in hand, reading the
/// session's own state for it.
fn run_claimed_workspace_pass(
    host: &SessionHost,
    root: &Path,
    progress: WorkspaceProgress,
) -> Result<Option<WorkspaceSnapshot>, MethodError> {
    let (owned_root, overlay, generations, previous, epoch, heard) = host.with(|sessions| {
        let session = sessions.for_root(root);
        (
            session.root().to_path_buf(),
            session.buffer_overlay(),
            session.generations(),
            session.workspace(),
            session.files_epoch(),
            session.heard(None),
        )
    });
    // Never the final attempt. This pass is started by a freshness poll and
    // nobody is blocked on its result, so a superseded one is dropped rather than
    // installed: the client's next poll claims a fresh pass, and the attempt cap
    // belongs to a request that has to answer.
    run_claimed_pass(
        host,
        &owned_root,
        overlay,
        generations,
        progress,
        PassAttempt {
            number: 1,
            is_final: false,
        },
        PassStart {
            previous: previous.as_ref(),
            every_file: false,
            // A poll found the workspace stale: walk for the files.
            list: FileList::walk(epoch),
            heard: &heard,
            overrides: &host.config_overrides(),
        },
    )
}

/// How long a waiter parks before re-checking on its own.
///
/// A backstop, not the mechanism. The signal is what wakes a waiter; this only
/// bounds the damage if one is ever missed, turning a hung daemon into a slow
/// re-check.
const WORKSPACE_WAIT_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(5);

enum WorkspacePreparation {
    /// A current snapshot, carried out of the critical section that checked it.
    Ready(WorkspaceSnapshot),
    /// Another pass is already running; wait on its completion signal.
    Wait(WorkspaceProgress),
    Build(
        PathBuf,
        HashMap<PathBuf, Arc<str>>,
        SessionGenerations,
        WorkspaceProgress,
        Option<WorkspaceSnapshot>,
        FileList,
        Heard,
    ),
}

/// What a pass starts from: the pass before it, if any, and where it takes
/// its list of files from.
struct PassStart<'p> {
    previous: Option<&'p WorkspaceSnapshot>,
    /// The pass analyses every file (`oxabl/reindex`), so it takes nothing
    /// from the store.
    every_file: bool,
    list: FileList,
    heard: &'p Heard,
    overrides: &'p ConfigOverrides,
}

/// Where a pass takes its list of files from.
///
/// A walk of the workspace costs a directory listing for each directory, and a
/// pass after an edit of a buffer finds the same files as the pass before it.
/// So that pass keeps the list, while all of these hold:
///
/// - a client watches the files of the workspace
///   ([`Session::watch_files`](crate::Session::watch_files)), so that it hears
///   of a file that came or went;
/// - the extensions of the root files are all in the watch
///   ([`oxabl_workspace::ROOT_EXTENSIONS`]);
/// - no client said that files came or went since the pass before
///   ([`Session::note_files_changed`](crate::Session::note_files_changed));
/// - the configuration is the one of the pass before, and the pass is not full.
///
/// A pass that `reference_graph` forces (`Refresh::Again`) walks. Of the
/// requests, only the references, call hierarchy and lens requests check that
/// the list is fresh; the others (`workspace/symbol`, `oxabl/impact`, the
/// includer contexts) read the pass as it is.
#[derive(Debug, Clone, Copy)]
struct FileList {
    /// Take the list of the pass before, if its configuration is the same.
    keep: bool,
    /// The [`Session::files_epoch`](crate::Session) the pass is claimed at.
    epoch: u64,
}

impl FileList {
    /// A pass that walks for its files.
    fn walk(epoch: u64) -> Self {
        FileList { keep: false, epoch }
    }
}

/// Whether a client's watch of the files sends an event for each file with one
/// of `extensions` (`**/*.<ext>` for each of
/// [`oxabl_workspace::ROOT_EXTENSIONS`]).
fn watch_covers(extensions: &[String]) -> bool {
    extensions.iter().all(|ext| {
        oxabl_workspace::ROOT_EXTENSIONS
            .iter()
            .any(|watched| watched.eq_ignore_ascii_case(ext))
    })
}

/// The thread count a workspace pass is limited to; 0 means no limit.
static PASS_JOBS_LIMIT: AtomicUsize = AtomicUsize::new(0);

/// Limit every workspace pass of this process to `jobs` threads; 0 removes the
/// limit, which is the state of a daemon.
///
/// Only a benchmark calls this. CodSpeed's simulation counts the instructions of
/// the thread that runs the benchmark and none of a worker's, so a bench of the
/// pass sets 1 and the pass then runs on the calling thread, where CodSpeed
/// counts all of it. The graph is the same for any count.
#[doc(hidden)]
pub fn limit_pass_jobs(jobs: usize) {
    PASS_JOBS_LIMIT.store(jobs, Ordering::Relaxed);
}

/// The threads a workspace pass uses: the cores of the machine, or the limit.
fn pass_jobs() -> usize {
    match PASS_JOBS_LIMIT.load(Ordering::Relaxed) {
        0 => std::thread::available_parallelism().map_or(1, usize::from),
        limit => limit,
    }
}

#[cfg(test)]
fn build_workspace(
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    generations: SessionGenerations,
    progress: &WorkspaceProgress,
) -> Result<WorkspaceSnapshot, MethodError> {
    build_workspace_from(
        root,
        overlay,
        generations,
        progress,
        PassStart {
            previous: None,
            every_file: false,
            list: FileList::walk(0),
            heard: &Heard::default(),
            overrides: &ConfigOverrides::from_environment(),
        },
    )
}

type PassOutput = (
    Arc<ReverseGraph>,
    Arc<Vec<Arc<SymbolRow>>>,
    Arc<pass::KeptPass>,
    usize,
);

/// The graph, the symbol rows, the kept parts and the count of files analysed.
/// Incremental from `previous` when the `SHARED` producers allow it.
struct PassFiles<'a> {
    root: &'a Path,
    list: pass::PassList,
    list_kept: bool,
}

/// What a pass starts from.
#[derive(Clone, Copy)]
enum Earlier<'a> {
    Nothing,
    /// The pass before it in this session.
    Session(&'a WorkspaceSnapshot),
    /// The pass of an earlier process, from the store. It has no graph.
    Store(&'a pass::KeptPass),
}

impl<'a> Earlier<'a> {
    fn of(previous: Option<&'a WorkspaceSnapshot>, stored: Option<&'a pass::KeptPass>) -> Self {
        match previous {
            Some(previous) => Earlier::Session(previous),
            None => stored.map_or(Earlier::Nothing, Earlier::Store),
        }
    }

    fn kept(self) -> Option<&'a pass::KeptPass> {
        match self {
            Earlier::Nothing => None,
            Earlier::Session(previous) => Some(&previous.kept),
            Earlier::Store(kept) => Some(kept),
        }
    }
}

fn run_pass(
    context: &pass::PassContext<'_>,
    earlier: Earlier<'_>,
    pass_files: PassFiles<'_>,
    overlay: &HashMap<PathBuf, Arc<str>>,
    disk: &oxabl_workspace::EncodedFileSystem,
) -> Result<PassOutput, MethodError> {
    let PassFiles {
        root,
        list,
        list_kept,
    } = pass_files;
    let refreshed = match earlier.kept() {
        Some(kept) => pass::incremental_pass(context, kept, list.clone(), overlay, disk),
        None => pass::Refreshed::Full,
    };
    match (refreshed, earlier) {
        (pass::Refreshed::Same(kept), Earlier::Session(previous)) => Ok((
            Arc::clone(&previous.graph),
            Arc::clone(&previous.symbols),
            kept,
            0,
        )),
        (pass::Refreshed::Built(built), _) => {
            Ok((built.graph, built.symbols, built.kept, built.analysed))
        }
        _ => {
            // A full pass that started with a kept list walks fresh, so any
            // file that came or went without an event is never carried into
            // the full pass.
            let list = if list_kept {
                let found = discover_path_in_detailed_excluding(
                    root,
                    &context.config.root_extensions,
                    context.config.exclude_root(root),
                    &context.config.source_excludes,
                )
                .map_err(MethodError::internal)?;
                count_walked(found.files.len());
                pass::PassList {
                    files: Arc::new(found.files),
                    walk_met_link: found.reached_by_link,
                }
            } else {
                list
            };
            let built = pass::full_pass(context, list);
            Ok((built.graph, built.symbols, built.kept, built.analysed))
        }
    }
}

/// Test builds only: count the files that a walk listed.
fn count_walked(files: usize) {
    if oxabl_common::INJECTION_ENABLED {
        for _ in 0..files {
            oxabl_common::test_tally::count(oxabl_common::test_tally::PASS_WALKED);
        }
    }
}

/// Test builds only: write how many files a pass analysed.
fn report_pass_counts(analysed: usize, discovered: usize, kept: &pass::KeptPass, list_kept: bool) {
    if oxabl_common::INJECTION_ENABLED && std::env::var_os("OXABL_TEST_PASS_COUNTS").is_some() {
        use std::io::Write;
        let _ = writeln!(
            io::stderr(),
            "oxabl-test: workspace pass analysed {analysed} of {discovered} files, kept {} bytes, \
             file list {}",
            kept.estimated_heap_bytes(),
            if list_kept { "kept" } else { "walked" }
        );
    }
}

/// Reuse the previous snapshot's configuration and loaded schema when session
/// generations and every stamped configuration/schema file still match disk.
fn resolve_pass_config(
    root: &Path,
    overrides: &ConfigOverrides,
    generations: SessionGenerations,
    previous: Option<&WorkspaceSnapshot>,
) -> (
    Arc<oxabl_pipeline::PipelineConfig>,
    Arc<crate::session::ConfigStamps>,
    bool,
) {
    if let Some(prev) = previous
        && prev.generations.config == generations.config
        && prev.generations.schema == generations.schema
        && prev.config_stamps.is_current(root)
    {
        return (
            Arc::clone(&prev.config),
            Arc::clone(&prev.config_stamps),
            true,
        );
    }
    let (config, _warnings, inputs) =
        oxabl_pipeline::PipelineConfig::resolve_with_inputs(root, overrides);
    (
        Arc::new(config),
        Arc::new(crate::session::ConfigStamps::capture(inputs)),
        false,
    )
}

/// Run a pass. With `previous`, analyse only the files that changed since it
/// ran (see [`crate::pass`]); the pass is full when the configuration, the
/// schema or the `SHARED` producers are not the same.
/// Reuse the previous pass's file list when watching is active, the config
/// was reused, all root extensions are watched, and the earlier walk met no
/// symbolic link below the root; otherwise walk `root`.
fn resolve_pass_files(
    root: &Path,
    config: &Arc<oxabl_pipeline::PipelineConfig>,
    start: PassStart<'_>,
    reused_config: bool,
) -> Result<pass::PassList, MethodError> {
    let PassStart { previous, list, .. } = start;
    let kept_list = previous
        .filter(|previous| {
            list.keep
                && reused_config
                && Arc::ptr_eq(&previous.config, config)
                && watch_covers(&config.root_extensions)
                && !previous.kept.walk_met_link()
        })
        .map(|previous| {
            debug_assert_eq!(
                previous.config.root_extensions, config.root_extensions,
                "a kept list is the list of the same extensions"
            );
            Arc::clone(previous.kept.files())
        });
    match kept_list {
        Some(files) => Ok(pass::PassList {
            files,
            walk_met_link: false,
        }),
        None => {
            let found = discover_path_in_detailed_excluding(
                root,
                &config.root_extensions,
                config.exclude_root(root),
                &config.source_excludes,
            )
            .map_err(MethodError::internal)?;
            count_walked(found.files.len());
            Ok(pass::PassList {
                files: Arc::new(found.files),
                walk_met_link: found.reached_by_link,
            })
        }
    }
}

/// Whether a pass with `config` can take over the analyses that `previous` kept.
fn keeps_analyses(
    previous: &WorkspaceSnapshot,
    config: &Arc<oxabl_pipeline::PipelineConfig>,
    generations: SessionGenerations,
    reused_config: bool,
) -> bool {
    if reused_config && Arc::ptr_eq(&previous.config, config) {
        // The configuration is the one the pass read, so only the usage
        // rows can differ: a pass that kept none cannot start a pass that
        // does. A full comparison would hash the whole schema, which a
        // pass after each edit must not pay for. The assertion compares
        // every other field of the key.
        debug_assert!(
            previous
                .kept
                .same_config_but_schema(config, previous.kept.keeps_usage())
        );
        return previous.kept.keeps_usage() == generations.usage;
    }
    previous.generations.config == generations.config
        && previous.generations.schema == generations.schema
        && previous.kept.same_config(config, generations.usage)
}

fn build_workspace_from(
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    generations: SessionGenerations,
    progress: &WorkspaceProgress,
    start: PassStart<'_>,
) -> Result<WorkspaceSnapshot, MethodError> {
    let PassStart {
        previous,
        every_file,
        list,
        heard,
        overrides,
    } = start;
    let started = Instant::now();
    let (config, config_stamps, reused_config) =
        resolve_pass_config(root, overrides, generations, previous);
    let pass_list = resolve_pass_files(root, &config, start, reused_config)?;
    let disk = config.file_system();
    let first = previous.is_none() && !every_file;
    let stored = stored_pass(root, &config, first, generations.usage);
    let fs = pass::pass_file_system(
        overlay.clone(),
        config.file_system(),
        previous
            .map(|previous| Arc::clone(&previous.kept))
            .or_else(|| stored.clone()),
    );
    let previous =
        previous.filter(|previous| keeps_analyses(previous, &config, generations, reused_config));
    let list_kept =
        previous.is_some_and(|previous| Arc::ptr_eq(previous.kept.files(), &pass_list.files));
    // A pass that walked, or that analyses every file, stamps every file.
    let quiet = heard.changed.as_deref().filter(|_| list_kept);
    let context = pass::PassContext {
        watched_root: heard.watching.then_some(root),
        quiet,
        config: &config,
        fs: &fs,
        jobs: pass_jobs(),
        collect: &inspect,
        usage: generations.usage,
        progress,
    };
    let (graph, symbols, kept, analysed) = run_pass(
        &context,
        Earlier::of(previous, stored.as_deref()),
        PassFiles {
            root,
            list: pass_list,
            list_kept,
        },
        &overlay,
        &disk,
    )?;
    let discovered_files = kept.files().len();
    crate::references::report_file_reads();
    report_pass_counts(analysed, discovered_files, &kept, list_kept);

    let files = snapshot_stamps(&graph, &kept, quiet);
    Ok(WorkspaceSnapshot {
        graph,
        symbols,
        files,
        config,
        config_stamps,
        generations,
        pass_millis: started.elapsed().as_millis() as u64,
        root: root.to_path_buf(),
        files_epoch: list.epoch,
        changed_mark: heard.mark,
        // The count discovery produced, captured before the pipeline widened it with
        // include targets from outside the tree.
        discovered_files,
        added_files: Arc::new(Mutex::new(AddedFileWalk::starting_from(discovered_files))),
        // Set by whoever installs it, which is the only place that can know
        // whether the session moved while this ran.
        superseded: None,
        kept,
        analysed,
        overlay: Arc::new(pass::overlay_hashes(&overlay)),
        usage: Arc::new(crate::usage::UsageSlot::new()),
    })
}

/// The pass of an earlier process, for the first pass of a session. The store
/// keeps no usage rows, so a session that asks for them reads none.
fn stored_pass(
    root: &Path,
    config: &oxabl_pipeline::PipelineConfig,
    first: bool,
    usage: bool,
) -> Option<Arc<pass::KeptPass>> {
    (first && !usage)
        .then(|| pass::store::load(root, config, pass_jobs()))
        .flatten()
}

/// What a pass reads from the analysis of one file.
fn inspect(
    path: &Path,
    expansion: &Expansion,
    result: &LintResult,
    fs: &dyn FileSystem,
) -> pass::Inspected {
    pass::Inspected {
        symbols: collect_symbols(path, expansion, result, fs),
        usage: collect_usage(result),
    }
}

/// The stamps that the next freshness check compares with. A file the pass did
/// not look at keeps the stamp taken before its read, so the check still finds a
/// change that no event named.
fn snapshot_stamps(
    graph: &ReverseGraph,
    kept: &pass::KeptPass,
    quiet: Option<&[OsString]>,
) -> Arc<Vec<FileStamp>> {
    let stamps = graph.tracked_files().into_iter().map(|path| {
        quiet
            .and_then(|changed| kept.trusted_stamp(&path, changed))
            .unwrap_or_else(|| FileStamp::capture(path))
    });
    Arc::new(stamps.collect())
}

/// The usage rows of an analysis, when it made them.
fn collect_usage(result: &LintResult) -> Option<Arc<oxabl_pipeline::usage::FileUsage>> {
    result.usage().cloned()
}

fn collect_symbols(
    path: &Path,
    expansion: &Expansion,
    result: &LintResult,
    fs: &dyn FileSystem,
) -> Vec<SymbolRow> {
    let mut rows = Vec::new();
    let (Some(expanded), Some(semantic), Ok(source)) =
        (expansion.expanded(), result.semantic(), fs.read(path))
    else {
        return rows;
    };
    for (id, symbol) in semantic.symbols.iter() {
        if symbol.declaration == NodeId::DUMMY {
            continue;
        }
        let kind = match symbol.kind {
            SemanticSymbolKind::Class => SymbolKind::Class,
            SemanticSymbolKind::Interface => SymbolKind::Interface,
            SemanticSymbolKind::Procedure => SymbolKind::Procedure,
            SemanticSymbolKind::Function => SymbolKind::Function,
            SemanticSymbolKind::Variable
                if symbol.flags.intersects(
                    SymbolFlags::SHARED | SymbolFlags::NEW_SHARED | SymbolFlags::NEW_GLOBAL_SHARED,
                ) =>
            {
                SymbolKind::SharedVariable
            }
            _ => continue,
        };
        let Some(root_span) = expanded.resolve_root_span(oxabl_ast::Span {
            start: symbol.name_span.start,
            end: symbol.name_span.end,
        }) else {
            continue;
        };
        let name = source
            .get(root_span.start as usize..root_span.end as usize)
            .unwrap_or(symbol.name.as_str())
            .to_string();
        rows.push(SymbolRow {
            id: format!("{}:{}:{}", path.display(), root_span.start, id.raw()),
            name,
            kind,
            file: Some(path.to_string_lossy().into_owned()),
            span: Some(span(root_span)),
            subject: Subject::File {
                path: path.to_string_lossy().into_owned(),
            },
        });
    }
    rows
}

pub(crate) fn session_stamps(
    host: &SessionHost,
    root: &Path,
    workspace: &WorkspaceSnapshot,
) -> (Provenance, Freshness) {
    // `for_root` rather than an `expect` on `get`. The session does exist —
    // a handshake created it and nothing removes one — but that is an argument
    // from the absence of eviction code, not from a type or a lock, and it would
    // stop holding the day sessions are reclaimed. Reaching for the session the
    // ordinary way costs nothing and cannot become a contained panic in a log.
    host.with(|sessions| {
        let session = sessions.for_root(root);
        (provenance(session), workspace_freshness(workspace))
    })
}

fn provenance(session: &crate::Session) -> Provenance {
    if session.editor_clients() == 0 {
        Provenance::Disk
    } else {
        Provenance::WorkingTree {
            editor_clients: session.editor_clients(),
            unsaved_buffers: session.open_buffers(),
        }
    }
}

/// Report how current a snapshot is, preferring what the daemon knows about the
/// pass over what the files say.
///
/// The two are not alternatives with the same evidence. A superseded pass leaves
/// every stamped file untouched on disk — the buffers, the schema revision, and
/// the installed configuration all live in the session, not in the tracked files —
/// so the stamp-derived state for it is `Ready`: a populated answer, unflagged,
/// reading as all-clear while it describes source or rules the session has already
/// moved past (R3, R6). The stamps cannot see that, and no amount of file metadata
/// could: the state that moved was the daemon's own. So the carried cause wins
/// outright, and the stamp count is not folded in beside it — a superseded answer
/// that also named a file count would invite the reader to treat the file count as
/// the whole story.
fn workspace_freshness(workspace: &WorkspaceSnapshot) -> Freshness {
    workspace_freshness_within(workspace, ADDED_FILE_WALK_INTERVAL)
}

/// [`workspace_freshness`], reusing a walk for added files only when it is
/// younger than `interval`.
fn workspace_freshness_within(workspace: &WorkspaceSnapshot, interval: Duration) -> Freshness {
    Freshness {
        state: match workspace.superseded {
            Some(superseded) => IndexState::Superseded {
                cause: superseded.cause,
                attempts: superseded.attempts,
            },
            // The stamp sweep runs only here. It cannot change the answer above,
            // and it is a `stat` per tracked file on a path an editor polls.
            None => {
                let changed_files =
                    workspace.files.iter().filter(|file| file.changed()).count() as u32;
                if changed_files > 0 {
                    IndexState::Stale { changed_files }
                } else {
                    // Every stamp is clean, which is exactly when a file the pass
                    // never saw is the only thing left that could make the workspace
                    // stale — it is in no stamp, so no stamp can report it.
                    match added_since_pass(workspace, interval) {
                        AddedFiles::None => IndexState::Ready,
                        AddedFiles::Some(count) => IndexState::Stale {
                            changed_files: count,
                        },
                        // Uncountable is treated as changed, the same way a stamp
                        // whose file cannot be read reports changed: a workspace this
                        // daemon cannot enumerate is one it cannot call `Ready`.
                        AddedFiles::Uncountable => IndexState::Stale { changed_files: 1 },
                    }
                }
            }
        },
        indexed_files: workspace.graph.file_count() as u32,
        unanalysed_files: workspace.graph.unanalysed().len() as u32,
        unresolved_ratio: workspace.graph.unresolved_ratio(),
        unnameable_edges: workspace.graph.unnameable().len() as u32,
        last_pass_millis: Sourced::Available {
            value: workspace.pass_millis,
        },
    }
}

/// How long the added-file walk is allowed to be reused before it runs again.
///
/// Short enough that a file added in an editor shows up on the next poll or the one
/// after, long enough that a client polling at an interactive rate walks the tree
/// once rather than on every poll. A constant rather than a tuning knob: nothing in
/// the wire contract exposes it, and a knob would have to be explained.
const ADDED_FILE_WALK_INTERVAL: Duration = Duration::from_millis(2_000);

/// What a walk of the workspace says about files the pass never saw.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AddedFiles {
    /// The workspace holds what it held when the pass ran.
    None,
    /// It holds a different number of files. The count is the difference.
    Some(u32),
    /// The workspace could not be walked, so nothing can be concluded.
    Uncountable,
}

/// Whether the workspace has gained (or lost) files since the pass walked it (R5).
///
/// Counts rather than compares sets. The set comparison would be exact, but it would
/// hold a second copy of every path in the workspace for the lifetime of the snapshot
/// to detect a condition whose remedy — rebuild — is the same whichever file moved.
/// A count catches every addition and every removal; what it misses is a
/// simultaneous add and remove of equal size between two polls, and that case is
/// caught by the stamps, because the removed file was stamped and now reads as
/// changed.
///
/// Rate-limited, and the limit is not an optimisation. The gate above admits this
/// walk when every stamp is clean, which is the *idle* state an editor polls through
/// continuously — so without the limit the common case would be a full directory walk
/// per poll, and the gate would be admitting the walk on exactly the path it was
/// supposed to protect.
fn added_since_pass(workspace: &WorkspaceSnapshot, interval: Duration) -> AddedFiles {
    let mut walk = workspace
        .added_files
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());

    let counted = match walk.last_ran {
        Some(last) if last.elapsed() < interval => walk.last_count,
        _ => {
            // A path that the pass looked for and did not find, and that is
            // there now (an include earlier on the path, a class, a program):
            // no stamp holds it, and it can change what a file resolves to.
            walk.last_appeared = workspace.kept.appeared_paths();
            let Ok(files) = discover_path_in_excluding(
                &workspace.root,
                &workspace.config.root_extensions,
                workspace.config.exclude_root(&workspace.root),
                &workspace.config.source_excludes,
            ) else {
                // Left un-timestamped on purpose, so the next poll retries rather
                // than reusing an answer this one never got.
                return AddedFiles::Uncountable;
            };
            walk.last_ran = Some(Instant::now());
            walk.last_count = files.len();
            walk.walks += 1;
            files.len()
        }
    };

    match counted.abs_diff(workspace.discovered_files) {
        0 if walk.last_appeared == 0 => AddedFiles::None,
        0 => AddedFiles::Some(walk.last_appeared),
        difference => AddedFiles::Some(difference.min(u32::MAX as usize) as u32),
    }
}

pub(crate) fn schema_identity(workspace: &WorkspaceSnapshot) -> SchemaIdentity {
    SchemaIdentity {
        revision: workspace.config.schema.revision().raw(),
        table_count: workspace.config.schema.len() as u32,
        loaded: workspace.config.schema_loaded,
    }
}

/// The graph's subject of an impact request, or why the schema cannot tell
/// which object the request means.
fn impact_subject(schema: &Schema, subject: &Subject) -> Result<oxabl_pipeline::Subject, String> {
    match subject {
        Subject::File { path } => Ok(oxabl_pipeline::Subject::file(path)),
        Subject::Table { name, database } => {
            let holders = || {
                let ids = schema.tables_named(&fold_atom(name)).iter();
                ids.map(|&id| schema.qualified_name(id)).collect()
            };
            let key = edge_name(schema, "table", name, database.as_deref(), holders)?;
            Ok(oxabl_pipeline::Subject::table(&key))
        }
        Subject::Sequence { name, database } => {
            let holders = || {
                let found = schema.lookup_sequence(&fold_atom(name), DatabaseScope::Any);
                let ids = match found.lookup {
                    Lookup::One(id) => vec![id],
                    Lookup::Ambiguous { candidates, .. } | Lookup::NotKnown { candidates, .. } => {
                        candidates.to_vec()
                    }
                    Lookup::None => Vec::new(),
                };
                ids.into_iter()
                    .map(|id| schema.qualified_sequence_name(id))
                    .collect()
            };
            let key = edge_name(schema, "sequence", name, database.as_deref(), holders)?;
            Ok(oxabl_pipeline::Subject::sequence(&key))
        }
    }
}

/// The name that the edges of a table or sequence have: `name` with one
/// database, `database.name` with more. `name` is never split. `holders` gives
/// the qualified name of each object that `name` names exactly.
fn edge_name<'s>(
    schema: &Schema,
    kind: &str,
    name: &str,
    database: Option<&str>,
    holders: impl FnOnce() -> Vec<&'s str>,
) -> Result<String, String> {
    if let Some(database) = database {
        let id = schema
            .database_named(&fold_atom(database))
            .ok_or_else(|| format!("this workspace has no database named `{database}`"))?;
        // The edges have the logical name, also of an alias.
        let logical = schema.databases()[id.index()].name.as_ref();
        let logical = logical.map_or(database, |found| found.as_str());
        return Ok(format!("{logical}.{name}"));
    }
    if !schema.is_multi() {
        return Ok(name.to_string());
    }
    match holders().as_slice() {
        [one] => Ok((*one).to_string()),
        [] => Err(format!(
            "no database holds a {kind} named `{name}`; name the database"
        )),
        all => Err(format!(
            "`{name}` is in more than one database: {}; name the database",
            all.join(", ")
        )),
    }
}

/// The group of an edge kind. A lookup key is no cause of a dependency.
fn cause(kind: EdgeKind) -> Option<Cause> {
    Some(match kind {
        EdgeKind::SchemaLookup => return None,
        EdgeKind::DirectInclude => Cause::DirectInclude,
        EdgeKind::TransitiveInclude => Cause::TransitiveInclude,
        EdgeKind::SchemaTable => Cause::SchemaTable,
        EdgeKind::ClassReference => Cause::Class,
        EdgeKind::ProgramReference => Cause::Program,
        EdgeKind::SharedProducer => Cause::SharedProducer,
        EdgeKind::SchemaSequence => Cause::SchemaSequence,
    })
}

fn span(value: oxabl_ast::Span) -> ByteSpan {
    ByteSpan {
        start: value.start,
        end: value.end,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::Sessions;

    #[test]
    fn a_graph_that_is_not_current_says_why() {
        use oxabl_daemon_protocol::StalenessCause;

        assert!(state_gaps(IndexState::Ready).is_empty());
        assert_eq!(
            state_gaps(IndexState::Indexing {
                indexed: 3,
                total: 9
            }),
            ["the workspace index is not ready: 3 of 9 files are indexed"]
        );
        assert_eq!(
            state_gaps(IndexState::Stale { changed_files: 2 }),
            ["the workspace index is out of date: 2 file(s) changed after it was built"]
        );
        assert_eq!(
            state_gaps(IndexState::Superseded {
                cause: StalenessCause::BuffersMoved,
                attempts: 4
            }),
            ["the workspace index is out of date: edits replaced each of 4 passes"]
        );
    }

    /// A workspace with one file, enough to build a real snapshot against.
    fn workspace_root() -> tempfile::TempDir {
        let root = tempfile::tempdir().expect("a workspace");
        std::fs::write(root.path().join("only.p"), "MESSAGE \"only\".\n").expect("a source file");
        root
    }

    /// The selection the previous implementation performed, kept as the oracle.
    ///
    /// Lowercases into fresh `String`s, clones every match, sorts the whole set, then
    /// truncates — exactly what shipped. Kept so "ranking is unchanged" is proved
    /// against the code it replaced rather than against a restatement of it.
    fn select_symbols_by_sorting(
        symbols: &[SymbolRow],
        query: &str,
        limit: usize,
    ) -> (Vec<SymbolRow>, u32) {
        let needle = query.to_ascii_lowercase();
        let mut matched: Vec<SymbolRow> = symbols
            .iter()
            .filter(|row| row.name.to_ascii_lowercase().contains(&needle))
            .cloned()
            .collect();
        matched.sort_by(|left, right| {
            let left_prefix = !left.name.to_ascii_lowercase().starts_with(&needle);
            let right_prefix = !right.name.to_ascii_lowercase().starts_with(&needle);
            (
                left_prefix,
                left.name.to_ascii_lowercase(),
                left.id.as_str(),
            )
                .cmp(&(
                    right_prefix,
                    right.name.to_ascii_lowercase(),
                    right.id.as_str(),
                ))
        });
        let total = matched.len() as u32;
        matched.truncate(limit);
        (matched, total)
    }

    fn symbol(id: &str, name: &str) -> SymbolRow {
        SymbolRow {
            id: id.to_owned(),
            name: name.to_owned(),
            kind: SymbolKind::SharedVariable,
            file: None,
            span: None,
            subject: Subject::Table {
                name: name.to_owned(),
                database: None,
            },
        }
    }

    /// Names chosen to exercise every tie the ranking has to break: prefix against
    /// substring, one folded name against another, and two rows whose folded names are
    /// equal so only the id can separate them.
    fn mixed_case_symbols() -> Vec<SymbolRow> {
        [
            ("v:CustomerName", "CustomerName"),
            ("v:customername", "customername"),
            ("v:CUSTOMER", "CUSTOMER"),
            ("v:OrderCustomer", "OrderCustomer"),
            ("v:custom", "custom"),
            ("v:xCustomerY", "xCustomerY"),
            ("v:unrelated", "unrelated"),
            ("v:Cust", "Cust"),
            ("v:cUsTomerZ", "cUsTomerZ"),
            ("v:zzz", "zzz"),
        ]
        .into_iter()
        .map(|(id, name)| symbol(id, name))
        .collect()
    }

    /// The bounded selection returns exactly what sorting-then-truncating returned,
    /// across every query and every limit the fixture can produce.
    #[test]
    fn the_bounded_selection_matches_the_sort_it_replaced() {
        let symbols = mixed_case_symbols();

        for query in ["", "c", "cust", "CUSTOMER", "customerz", "Z", "nothing"] {
            for limit in [0, 1, 2, 3, 5, 10, 50] {
                assert_eq!(
                    select_symbols(&symbols, query, limit),
                    select_symbols_by_sorting(&symbols, query, limit),
                    "query {query:?} at limit {limit} must rank and bound identically"
                );
            }
        }
    }

    /// A bounded answer says how much it left out, so a short list is never mistaken
    /// for a complete one.
    ///
    /// The cheap version of this selection would count only the rows it kept, and then
    /// a truncated list and a complete list of the same length would be indistinguishable
    /// — the same failure as an empty result that reads as all-clear. The count is taken
    /// over every match, before the bound applies.
    #[test]
    fn a_truncated_answer_reports_how_many_it_left_out() {
        let symbols = mixed_case_symbols();

        let (rows, total) = select_symbols(&symbols, "cust", 2);
        assert_eq!(rows.len(), 2, "the caller asked for two");
        assert!(
            total > rows.len() as u32,
            "the total must exceed the window, or truncation is invisible: {total}"
        );
        assert_eq!(
            total,
            select_symbols(&symbols, "cust", usize::MAX).1,
            "the reported total must be the whole match set, not the window"
        );
    }

    /// A complete answer is distinguishable from a truncated one by the same field.
    #[test]
    fn an_untruncated_answer_reports_a_total_equal_to_what_it_returned() {
        let symbols = mixed_case_symbols();
        let (rows, total) = select_symbols(&symbols, "unrelated", 10);
        assert_eq!(rows.len(), 1);
        assert_eq!(total, 1);
    }

    /// An empty query matches everything, and is bounded by the limit rather than
    /// sorting the whole table — while still reporting the whole table's size.
    #[test]
    fn an_empty_query_is_bounded_by_the_limit() {
        let symbols = mixed_case_symbols();
        let (rows, total) = select_symbols(&symbols, "", 3);

        assert_eq!(rows.len(), 3);
        assert_eq!(total, symbols.len() as u32);
    }

    /// Prefix matches still order ahead of substring matches.
    #[test]
    fn prefix_matches_still_rank_ahead_of_substring_matches() {
        let symbols = mixed_case_symbols();
        let (rows, _) = select_symbols(&symbols, "customer", 3);

        assert!(
            rows.iter()
                .all(|row| row.name.to_ascii_lowercase().starts_with("customer")),
            "the top rows must be the prefix matches, got {:?}",
            rows.iter().map(|row| &row.name).collect::<Vec<_>>()
        );
    }

    /// Names differing only in case are one match, and the fold that decides so does
    /// not allocate per row.
    #[test]
    fn matching_is_case_insensitive_in_both_directions() {
        let symbols = vec![symbol("v:a", "AlphaBeta"), symbol("v:b", "alphabeta")];

        assert_eq!(select_symbols(&symbols, "ALPHABETA", 10).1, 2);
        assert_eq!(select_symbols(&symbols, "phab", 10).1, 2);
        assert_eq!(select_symbols(&symbols, "AlphaBeta", 10).1, 2);
    }

    /// The folding helpers agree with the allocating forms they replaced, including at
    /// the edges a windowed search gets wrong: an empty needle, a needle longer than
    /// the name, and a needle that is the whole name.
    #[test]
    fn the_folding_helpers_agree_with_the_allocating_forms() {
        let names = ["", "a", "Alpha", "alphabet", "ALPHABET", "xAlphaY"];
        let needles = ["", "a", "alpha", "alphabet", "alphabetical", "y"];

        for name in names {
            for needle in needles {
                let lowered = name.to_ascii_lowercase();
                assert_eq!(
                    contains_folded(name, needle.as_bytes()),
                    lowered.contains(needle),
                    "contains: {name:?} / {needle:?}"
                );
                assert_eq!(
                    starts_with_folded(name, needle.as_bytes()),
                    lowered.starts_with(needle),
                    "starts_with: {name:?} / {needle:?}"
                );
                assert_eq!(
                    folded_cmp(name, needle),
                    lowered.cmp(&needle.to_ascii_lowercase()),
                    "cmp: {name:?} / {needle:?}"
                );
            }
        }
    }

    /// A workspace whose graph tracks more files than discovery finds.
    ///
    /// The include target sits *outside* the discovered tree, which is what makes the
    /// tracked set larger than the discovered one — the exact shape the added-file
    /// count has to survive.
    fn workspace_with_an_outside_include() -> (tempfile::TempDir, tempfile::TempDir) {
        let outside = tempfile::tempdir().expect("a directory outside the workspace");
        std::fs::write(
            outside.path().join("shared.i"),
            "DEFINE VARIABLE fromShared AS INTEGER.\n",
        )
        .expect("an include target outside the tree");

        let root = tempfile::tempdir().expect("a workspace");
        std::fs::write(
            root.path().join("oxabl.toml"),
            format!(
                "[workspace]\nname = \"unit\"\n[workspace.sources]\ninclude_paths = [{:?}]\n",
                outside.path()
            ),
        )
        .expect("a configuration naming the outside directory");
        std::fs::write(
            root.path().join("only.p"),
            "{shared.i}\nMESSAGE fromShared.\n",
        )
        .expect("a source file that includes it");
        (root, outside)
    }

    /// A pass's snapshot, with the rate limit on the added-file walk expired.
    ///
    /// Expired rather than slept through: the interval is a product value measured in
    /// seconds, and a test that waited it out would trade determinism for two seconds
    /// per assertion. Clearing the timestamp is exactly what elapsing it does.
    fn expire_added_file_walk(workspace: &WorkspaceSnapshot) {
        let mut walk = workspace
            .added_files
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        walk.last_ran = None;
    }

    /// How many directory walks this snapshot has run.
    fn walks(workspace: &WorkspaceSnapshot) -> u64 {
        workspace
            .added_files
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .walks
    }

    /// A pass over `root`, claimed and completed against a quiet session.
    fn pass(root: &Path) -> WorkspaceSnapshot {
        let host = SessionHost::new();
        let generations = host.with(|sessions| sessions.for_root(root).generations());
        build_workspace(
            root,
            HashMap::new(),
            generations,
            &WorkspaceProgress::default(),
        )
        .expect("a pass over the fixture")
    }

    /// A workspace that gained a file is stale, and no stamp could ever say so (R5).
    ///
    /// Freshness was computed entirely from stamps taken over the files the *previous*
    /// pass saw. A file created since then is in no stamp, so every stamp stayed clean
    /// and a workspace that had grown reported `Ready` — populated, unflagged, and
    /// confidently wrong. This fails on every filesystem, every time, and both
    /// pre-existing staleness tests missed it because both mutate an existing file's
    /// length.
    #[test]
    fn a_file_added_after_the_pass_is_reported_stale() {
        let root = workspace_root();
        let root = root.path();
        let workspace = pass(root);

        assert_eq!(
            workspace_freshness(&workspace).state,
            IndexState::Ready,
            "the workspace starts current"
        );

        std::fs::write(root.join("newcomer.p"), "MESSAGE \"added\".\n").expect("a new file");
        expire_added_file_walk(&workspace);

        match workspace_freshness(&workspace).state {
            IndexState::Stale { changed_files } => assert_eq!(
                changed_files, 1,
                "one file was added, and the count must say so rather than be empty"
            ),
            other => panic!("a workspace that gained a file is not current, got {other:?}"),
        }
    }

    /// The walk is rate-limited, because the condition that admits it is the idle
    /// steady state rather than a rare one.
    ///
    /// Without the limit an editor polling freshness would walk the whole tree on every
    /// poll: the gate runs the walk only when every stamp is clean, and every stamp
    /// clean is precisely what an untouched workspace looks like. The gate is still the
    /// right condition — an added file only matters when nothing else already marks the
    /// workspace stale — but it bounds nothing on its own.
    #[test]
    fn repeated_freshness_polls_perform_at_most_one_directory_walk() {
        let root = workspace_root();
        let workspace = pass(root.path());

        for _ in 0..8 {
            assert_eq!(workspace_freshness(&workspace).state, IndexState::Ready);
        }

        assert_eq!(
            walks(&workspace),
            1,
            "eight polls in quick succession must walk the tree once"
        );
    }

    /// A workspace already known to be stale is not walked: the answer is settled, and
    /// a directory walk could only confirm it more expensively.
    #[test]
    fn the_directory_walk_does_not_run_when_a_stamp_is_already_dirty() {
        let root = workspace_root();
        let root = root.path();
        let workspace = pass(root);

        std::fs::write(root.join("only.p"), "MESSAGE \"changed and longer\".\n")
            .expect("a changed file");

        assert!(matches!(
            workspace_freshness(&workspace).state,
            IndexState::Stale { .. }
        ));
        assert_eq!(
            walks(&workspace),
            0,
            "a workspace already known to be stale must not pay for a directory walk"
        );
    }

    /// A workspace that uses include files is `Ready` when nothing changed.
    ///
    /// The trap in the added-file check: the graph tracks more files than discovery
    /// found, because include targets can live outside the discovered set. Compared
    /// against the *tracked* count a fresh walk would come up short on every workspace
    /// that uses includes and report `Stale` permanently — a false positive worse than
    /// the missed detection this check exists to fix.
    #[test]
    fn a_workspace_that_uses_includes_is_ready_when_nothing_changed() {
        let (root, _outside) = workspace_with_an_outside_include();
        let workspace = pass(root.path());

        assert!(
            workspace.files.len() > workspace.discovered_files,
            "the fixture must track more files than discovery found, or this proves \
             nothing"
        );
        assert_eq!(workspace_freshness(&workspace).state, IndexState::Ready);
    }

    /// A snapshot installed while superseded must not be served by every later
    /// query (R3).
    ///
    /// The pass that lands on the final attempt is labelled, which the cap tests
    /// pin — but it is also *stored*, and [`ensure_workspace`] decides on every
    /// non-forcing query whether the stored one is still current. Judged by the
    /// buffer counter alone that comparison matched forever after a schema change:
    /// no buffer moved, so the snapshot kept looking current and the workspace was
    /// never rebuilt under the schema that replaced it — the answer served
    /// indefinitely under rules the session had already dropped.
    ///
    /// Built here rather than raced through a mutator thread on purpose. A thread
    /// that keeps bumping the schema also keeps clearing the stored snapshot, so
    /// the state this defect needs — a stale snapshot stored and then left alone —
    /// is the one ordering such a test cannot pin.
    #[test]
    fn a_stored_snapshot_behind_the_schema_is_rebuilt_by_a_non_forcing_query() {
        let root = workspace_root();
        let root = root.path();
        let host = SessionHost::new();

        let generations = host.with(|sessions| sessions.for_root(root).generations());
        let mut stale = build_workspace(
            root,
            HashMap::new(),
            generations,
            &WorkspaceProgress::default(),
        )
        .expect("a first pass");
        stale.superseded = Some(SupersededPass {
            cause: StalenessCause::SchemaChanged,
            attempts: MAX_WORKSPACE_PASS_ATTEMPTS,
        });
        // The order a superseded install produces: the schema moved while the pass
        // ran, and the pass landed after it with the generations it was claimed at.
        host.with(|sessions| {
            let session = sessions.for_root(root);
            session.bump_schema();
            session.install_workspace(stale, &WorkspaceProgress::default());
        });

        let answer = ensure_workspace(&host, root, Refresh::IfMoved).expect("the query answers");
        assert!(
            answer.superseded.is_none(),
            "the stored snapshot was served again under a schema the session had replaced"
        );
        assert_eq!(
            answer.generations,
            host.with(|sessions: &mut Sessions| sessions.for_root(root).generations()),
            "the rebuilt snapshot is judged against the state the session holds now"
        );
    }

    /// A displaced pass installs its graph but must not retire the slot that
    /// replaced it (R4).
    ///
    /// A caller out of parks claims the slot from under a running pass on purpose,
    /// and the displaced pass keeps going to completion. Installing is right — the
    /// graph is real work. Freeing the slot is not: the replacement is still
    /// scanning, and the next caller would read "no pass running" and start a
    /// second recursive scan concurrent with it, which is the race the slot exists
    /// to prevent.
    #[test]
    fn a_displaced_pass_installs_without_retiring_the_replacement_slot() {
        let root = workspace_root();
        let root = root.path();
        let host = SessionHost::new();

        let (displaced, replacement, generations) = host.with(|sessions| {
            let session = sessions.for_root(root);
            let displaced = session.begin_workspace_pass();
            // The caller that ran out of parks claims the slot from under it.
            let replacement = session.begin_workspace_pass();
            (displaced, replacement, session.generations())
        });

        let workspace = build_workspace(root, HashMap::new(), generations, &displaced)
            .expect("the displaced pass still completes");
        host.with(|sessions| {
            sessions
                .for_root(root)
                .install_workspace(workspace, &displaced);
        });

        host.with(|sessions| {
            let session = sessions.for_root(root);
            assert!(
                session
                    .workspace_progress()
                    .is_some_and(|held| held.is_same_pass(&replacement)),
                "the displaced pass retired the slot the replacement holds"
            );
            assert!(
                session.workspace().is_some(),
                "the displaced pass threw away the graph it had already built"
            );
        });
    }

    /// A caller parked on somebody else's pass must return even when the progress
    /// slot is re-claimed under it forever (R4).
    ///
    /// A park spends no attempt, which is right when the pass being waited on will
    /// install. But a pass a freshness poll starts never spends a final attempt:
    /// it discards a superseded result and frees the slot at once, so a client
    /// polling in a loop keeps re-winning the claim race. The waiter's budget is
    /// never touched, and the request is bounded in passes run while unbounded in
    /// wall clock.
    ///
    /// The competitor here re-occupies the slot the moment it is free and signals
    /// each occupancy finished, which is the poller's behaviour with the timing
    /// taken out: every park wakes at once and finds the slot taken again. Before
    /// parks were counted this loop had no exit, so the assertion is that the call
    /// returns at all.
    #[test]
    fn a_parked_caller_stops_waiting_once_its_parks_are_spent() {
        use std::sync::atomic::{AtomicBool, Ordering};

        let root = workspace_root();
        let root = root.path().to_path_buf();
        let host = SessionHost::new();

        // Occupied before the call under test, so it is certain to park rather than
        // win the slot outright on its first look.
        host.with(|sessions| sessions.for_root(&root).claim_workspace_pass())
            .expect("the slot is free to begin with")
            .finish();

        let stop = Arc::new(AtomicBool::new(false));
        let competitor = {
            let (host, root, stop) = (host.clone(), root.clone(), Arc::clone(&stop));
            std::thread::spawn(move || {
                while !stop.load(Ordering::Relaxed) {
                    host.with(|sessions| {
                        if let Some(progress) = sessions.for_root(&root).claim_workspace_pass() {
                            progress.finish();
                        }
                    });
                }
            })
        };

        // Off this thread, so a request that never returns fails the test rather
        // than hanging it.
        let (sender, receiver) = std::sync::mpsc::channel();
        let parked = {
            let (host, root) = (host.clone(), root.clone());
            std::thread::spawn(move || {
                let _ = sender.send(ensure_workspace(&host, &root, Refresh::IfMoved).map(|_| ()));
            })
        };

        let answered = receiver.recv_timeout(std::time::Duration::from_secs(60));
        stop.store(true, Ordering::Relaxed);
        let _ = competitor.join();
        answered
            .expect("a caller parked behind a re-claimed slot never returned")
            .expect("the pass it finally ran succeeded");
        let _ = parked.join();
    }

    /// The files of a pass, by name.
    fn names(workspace: &WorkspaceSnapshot) -> Vec<String> {
        workspace
            .kept
            .files()
            .iter()
            .map(|path| path.file_name().unwrap().to_string_lossy().into_owned())
            .collect()
    }

    #[test]
    fn a_pass_keeps_the_file_list_until_it_is_asked_to_walk() {
        let dir = tempfile::tempdir().expect("a temporary directory");
        let root = dir.path();
        std::fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"test\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        )
        .expect("write oxabl.toml");
        std::fs::write(root.join("a.p"), "MESSAGE \"one\".\n").expect("write a.p");
        let host = SessionHost::new();
        let generations = host.with(|sessions| sessions.for_root(root).generations());
        let pass = |previous: Option<&WorkspaceSnapshot>, list: FileList, generations| {
            build_workspace_from(
                root,
                HashMap::new(),
                generations,
                &WorkspaceProgress::default(),
                PassStart {
                    previous,
                    every_file: false,
                    list,
                    heard: &Heard::default(),
                    overrides: &ConfigOverrides::from_environment(),
                },
            )
            .expect("the pass succeeds")
        };
        let first = pass(None, FileList::walk(0), generations);
        assert_eq!(names(&first), ["a.p"]);

        // A file that came, and a pass that keeps the list: the list is the
        // one of the pass before, shared and not copied.
        std::fs::write(root.join("b.p"), "MESSAGE \"two\".\n").expect("write b.p");
        let keep = FileList {
            keep: true,
            epoch: 0,
        };
        let kept = pass(Some(&first), keep, generations);
        assert!(Arc::ptr_eq(first.kept.files(), kept.kept.files()));
        assert_eq!(kept.discovered_files, 1);

        // The same pass, asked to walk: it finds the file, and it records the
        // epoch it was asked at.
        let walked = pass(Some(&kept), FileList::walk(1), generations);
        assert_eq!(names(&walked), ["a.p", "b.p"]);
        assert_eq!(walked.discovered_files, 2);
        assert_eq!(walked.files_epoch, 1);

        // A new configuration generation is not a configuration to keep a list
        // under, whatever the pass is asked.
        std::fs::write(root.join("c.p"), "MESSAGE \"three\".\n").expect("write c.p");
        let moved = SessionGenerations {
            config: generations.config + 1,
            ..generations
        };
        let reconfigured = pass(Some(&walked), keep, moved);
        assert_eq!(names(&reconfigured), ["a.p", "b.p", "c.p"]);
    }

    /// A workspace with `a.p` and a pass over it, started through
    /// `ensure_workspace`, and the means to move its buffer.
    struct Kept {
        _dir: tempfile::TempDir,
        root: PathBuf,
        host: SessionHost,
        edits: usize,
    }

    impl Kept {
        fn new(config: &str) -> Kept {
            let dir = tempfile::tempdir().expect("a temporary directory");
            let root = crate::session::canonical_root(dir.path()).expect("the root exists");
            std::fs::write(root.join("oxabl.toml"), config).expect("write oxabl.toml");
            std::fs::write(root.join("a.p"), "MESSAGE \"one\".\n").expect("write a.p");
            Kept {
                _dir: dir,
                root,
                host: SessionHost::new(),
                edits: 0,
            }
        }

        /// A pass after an edit of the open buffer.
        fn pass_after_edit(&mut self) -> WorkspaceSnapshot {
            self.edits += 1;
            let a = self.root.join("a.p");
            let key = a.to_string_lossy().into_owned();
            let text = format!("MESSAGE \"edit {}\".\n", self.edits);
            self.host.with(|sessions| {
                sessions
                    .for_root(&self.root)
                    .set_buffer(&key, text, Some(a.clone()));
            });
            self.pass()
        }

        fn pass(&self) -> WorkspaceSnapshot {
            ensure_workspace(&self.host, &self.root, Refresh::IfMoved).expect("a pass")
        }

        fn session<T>(&self, work: impl FnOnce(&mut crate::Session) -> T) -> T {
            self.host
                .with(|sessions| work(sessions.for_root(&self.root)))
        }
    }

    const SOURCES_CONFIG: &str =
        "[workspace]\nname = \"test\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

    /// `ensure_workspace` hands a pass the list of the pass before it only
    /// while a client watches the files and no client said that files came or
    /// went.
    #[test]
    fn an_event_about_files_makes_the_next_pass_walk() {
        let mut kept = Kept::new(SOURCES_CONFIG);
        kept.session(|session| session.watch_files());
        let first = kept.pass_after_edit();
        assert_eq!(names(&first), ["a.p"]);

        std::fs::write(kept.root.join("b.p"), "MESSAGE \"two\".\n").expect("write b.p");
        let second = kept.pass_after_edit();
        assert!(
            Arc::ptr_eq(first.kept.files(), second.kept.files()),
            "an edit of a buffer keeps the list of files"
        );

        kept.session(|session| session.note_files_changed());
        let third = kept.pass_after_edit();
        assert_eq!(names(&third), ["a.p", "b.p"]);

        // The list is kept again until the next event.
        let fourth = kept.pass_after_edit();
        assert!(Arc::ptr_eq(third.kept.files(), fourth.kept.files()));
    }

    /// An event is enough to make the stored pass stale: no edit has to follow.
    #[test]
    fn an_event_alone_makes_the_stored_pass_stale() {
        let mut kept = Kept::new(SOURCES_CONFIG);
        kept.session(|session| session.watch_files());
        let first = kept.pass_after_edit();
        assert!(
            Arc::ptr_eq(first.kept.files(), kept.pass().kept.files()),
            "no event, no edit: the stored pass is current"
        );

        std::fs::write(kept.root.join("b.p"), "MESSAGE \"two\".\n").expect("write b.p");
        kept.session(|session| session.note_files_changed());
        assert_eq!(names(&kept.pass()), ["a.p", "b.p"]);
    }

    /// With no client that watches the files, nothing says that a file came or
    /// went, so each pass walks.
    #[test]
    fn a_pass_walks_when_no_client_watches_the_files() {
        let mut kept = Kept::new(SOURCES_CONFIG);
        assert_eq!(names(&kept.pass_after_edit()), ["a.p"]);
        std::fs::write(kept.root.join("b.p"), "MESSAGE \"two\".\n").expect("write b.p");
        assert_eq!(names(&kept.pass_after_edit()), ["a.p", "b.p"]);

        // A watch that began after the pass moves the epoch: the first pass
        // that follows walks, and then the list is kept.
        std::fs::write(kept.root.join("c.p"), "MESSAGE \"three\".\n").expect("write c.p");
        kept.session(|session| session.watch_files());
        let walked = kept.pass_after_edit();
        assert_eq!(names(&walked), ["a.p", "b.p", "c.p"]);
        assert!(Arc::ptr_eq(
            walked.kept.files(),
            kept.pass_after_edit().kept.files()
        ));

        // The watch ends with its client.
        kept.session(|session| session.unwatch_files());
        std::fs::write(kept.root.join("d.p"), "MESSAGE \"four\".\n").expect("write d.p");
        assert_eq!(names(&kept.pass_after_edit()), ["a.p", "b.p", "c.p", "d.p"]);
    }

    /// A root extension that the watch does not name sends no event, so the
    /// list is walked.
    #[test]
    fn a_pass_walks_when_a_root_extension_is_not_watched() {
        let config = format!("{SOURCES_CONFIG}root_extensions = [\"p\", \"t\"]\n");
        let mut kept = Kept::new(&config);
        kept.session(|session| session.watch_files());
        assert_eq!(names(&kept.pass_after_edit()), ["a.p"]);
        std::fs::write(kept.root.join("b.t"), "MESSAGE \"two\".\n").expect("write b.t");
        assert_eq!(names(&kept.pass_after_edit()), ["a.p", "b.t"]);

        assert!(watch_covers(&["p".to_string(), "CLS".to_string()]));
        assert!(!watch_covers(&["p".to_string(), "t".to_string()]));
    }

    /// A file deleted without an event heals on the next pass that runs: it is
    /// dropped from the kept list, leaves no symbol row, and does not count as
    /// unanalysed.
    #[test]
    fn a_missed_delete_is_dropped_from_a_kept_list() {
        let mut kept = Kept::new(SOURCES_CONFIG);
        std::fs::write(kept.root.join("b.p"), "PROCEDURE gone:\nEND PROCEDURE.\n")
            .expect("write b.p");
        kept.session(|session| session.watch_files());
        let first = kept.pass_after_edit();
        assert_eq!(names(&first), ["a.p", "b.p"]);

        // Delete b.p on disk without notifying the session, then edit a.p.
        std::fs::remove_file(kept.root.join("b.p")).expect("remove b.p");
        let after = kept.pass_after_edit();
        assert_eq!(names(&after), ["a.p"]);
        assert_eq!(after.discovered_files, 1);
        assert!(
            after.graph.unanalysed().is_empty(),
            "a deleted file must not stay unanalysed: {:?}",
            after.graph.unanalysed()
        );
        assert!(
            after
                .symbols
                .iter()
                .all(|row| row.name != "b" && row.name != "gone"),
            "the deleted file leaves no symbol row"
        );
        // The reduced list is kept by the pass after it.
        let again = kept.pass_after_edit();
        assert!(Arc::ptr_eq(after.kept.files(), again.kept.files()));
    }

    /// A walk that followed a symbolic link below the root does not keep its
    /// list, because watchers do not report files behind a symlinked directory.
    #[cfg(unix)]
    #[test]
    fn a_pass_walks_when_the_tree_has_a_symlinked_directory() {
        let mut kept = Kept::new(SOURCES_CONFIG);
        let outside = tempfile::tempdir().expect("outside directory");
        std::fs::write(outside.path().join("ext1.p"), "MESSAGE \"one\".\n").expect("write ext1.p");
        std::os::unix::fs::symlink(outside.path(), kept.root.join("linked"))
            .expect("symlink directory");
        kept.session(|session| session.watch_files());

        let first = kept.pass_after_edit();
        assert!(first.kept.walk_met_link());
        assert_eq!(names(&first), ["a.p", "ext1.p"]);

        std::fs::write(outside.path().join("ext2.p"), "MESSAGE \"two\".\n").expect("write ext2.p");
        let second = kept.pass_after_edit();
        assert_eq!(names(&second), ["a.p", "ext1.p", "ext2.p"]);
    }

    #[test]
    fn incremental_pass_reuses_config_until_config_or_schema_changes() {
        let dir = tempfile::tempdir().expect("a temporary directory");
        let root = dir.path();
        std::fs::write(
            root.join("oxabl.toml"),
            "[workspace]\nname = \"test\"\n\
             [workspace.sources]\ninclude_paths = [\".\"]\n\
             [workspace.schema]\nfiles = [\"db.df\"]\n",
        )
        .expect("write oxabl.toml");
        std::fs::write(
            root.join("db.df"),
            "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
        )
        .expect("write db.df");
        std::fs::write(root.join("a.p"), "MESSAGE \"one\".\n").expect("write a.p");

        let host = SessionHost::new();
        let generations = host.with(|sessions| sessions.for_root(root).generations());
        let first = build_workspace_from(
            root,
            HashMap::new(),
            generations,
            &WorkspaceProgress::default(),
            PassStart {
                previous: None,
                every_file: false,
                list: FileList::walk(0),
                heard: &Heard::default(),
                overrides: &ConfigOverrides::from_environment(),
            },
        )
        .expect("first pass succeeds");
        assert!(first.config.schema.table("Customer").is_some());

        // An open-buffer edit keeps the same Arc<PipelineConfig> and loaded Schema.
        let mut overlay = HashMap::new();
        overlay.insert(root.join("a.p"), Arc::from("MESSAGE \"two\".\n"));
        let second = build_workspace_from(
            root,
            overlay,
            generations,
            &WorkspaceProgress::default(),
            PassStart {
                previous: Some(&first),
                every_file: false,
                list: FileList::walk(0),
                heard: &Heard::default(),
                overrides: &ConfigOverrides::from_environment(),
            },
        )
        .expect("second pass succeeds");
        assert!(
            Arc::ptr_eq(&first.config, &second.config),
            "incremental pass must reuse the loaded config and schema across buffer edits"
        );

        // Changing the .df file on disk invalidates ConfigStamps even without
        // bumping session generations, so the schema reloads.
        std::fs::write(
            root.join("db.df"),
            "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n\
             ADD TABLE \"Orders\"\nADD FIELD \"OrderNum\" OF \"Orders\" AS integer\n",
        )
        .expect("update db.df");
        let third = build_workspace_from(
            root,
            HashMap::new(),
            generations,
            &WorkspaceProgress::default(),
            PassStart {
                previous: Some(&second),
                every_file: false,
                list: FileList::walk(0),
                heard: &Heard::default(),
                overrides: &ConfigOverrides::from_environment(),
            },
        )
        .expect("third pass succeeds");
        assert!(
            !Arc::ptr_eq(&second.config, &third.config),
            "a modified .df file must invalidate the cached config and reload schema"
        );
        assert!(third.config.schema.table("Orders").is_some());
    }
}
