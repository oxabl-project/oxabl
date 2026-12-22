//! `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage`: where the
//! workspace reads and writes a table, a field and the indexes of a table
//! (`docs/design/schema-usage.md`).
//!
//! The rows come from the usage parts of the stored workspace pass. The first
//! request of a session asks for them ([`Session::want_usage`]): the stored
//! pass has none, so the pass runs again with usage on, and every later pass is
//! incremental. A session that never asks pays nothing. The index of the rows
//! and the relations are built once for each pass: on the thread of the first
//! request that needs them, or by the one background job of the pass that
//! follows its storage (a completion never builds either, it reads what the
//! job made). A request never waits on a thread that holds a database
//! snapshot.

use std::path::Path;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, OnceLock, TryLockError};
use std::time::Duration;

use oxabl_daemon_protocol::{
    AccessUsage, ByteSpan, EffectUsage, FieldSetUsage, FieldUsageRequest, FieldUsageResponse,
    FieldUseRow, Freshness, IndexUsageRequest, IndexUsageResponse, IndexUsageRow, Provenance,
    SchemaIdentity, SearchUsage, Sourced, TableUsageRequest, TableUsageResponse, UnitUsage,
    UsagePlace, UsageUnknown, method,
};
use oxabl_pipeline::usage as pipeline;
use oxabl_pipeline::usage::{UsageIndex, Window, resolve_table_name};
use oxabl_schema::{FieldResolution, Schema, TableId};

use crate::dispatch::{Dispatch, MethodError};
use crate::methods::{schema_identity, session_stamps, usage_graph};
use crate::references::{ReferenceError, pass_or_stop};
use crate::session::{SessionHost, WorkspaceSnapshot};

/// Units a table page holds when the request names no limit.
const DEFAULT_UNITS: u32 = 200;
/// The most units a table page holds.
const MAX_UNITS: u32 = 1000;
/// Rows a field page holds when the request names no limit.
const DEFAULT_ROWS: u32 = 500;
/// The most rows a field page holds.
const MAX_ROWS: u32 = 2000;

/// The code of a cursor that belongs to another workspace pass
/// (`ContentModified`).
const CONTENT_MODIFIED: i32 = -32801;

/// How often a thread that waits for the build of the index or of the
/// relations of a pass looks at its cancel flag.
pub(crate) const WAIT_POLL: Duration = Duration::from_millis(20);

/// The usage index of one workspace pass, made on first use. A snapshot that
/// is carried to newer buffers shares it: the same files were read.
pub struct UsageSlot {
    id: u64,
    /// `None` inside when the pass kept no usage rows: one pass has one answer.
    index: OnceLock<Option<Arc<UsageIndex>>>,
    /// Held by the thread that makes the index, so that two threads do not
    /// make it twice. A reader of `index` never takes it.
    building: Mutex<()>,
    relations: crate::relations::RelationsSlot,
    /// The state of the background job of the pass ([`Job`]).
    job: AtomicU8,
    /// How many jobs started for the pass.
    jobs_started: AtomicU64,
    /// How many times a thread collected the parts of the index.
    inputs_collected: AtomicU64,
    /// How many requests waited for the build of the index that another thread
    /// made.
    index_waits: AtomicU64,
}

/// The state of the background job that makes the index and the relations of
/// one pass.
#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
enum Job {
    /// None runs. One can start: the pass has no relations, or they are stale.
    Idle = 0,
    Running = 1,
    /// The pass was replaced, or its schema or configuration changed, or it
    /// kept no usage: it gets no other job.
    GaveUp = 2,
}

/// How a job ended.
#[derive(Clone, Copy, PartialEq, Eq)]
enum JobEnd {
    Built,
    /// An edit moved the session before a step of a job that an edit stops.
    Edited,
    /// The pass is no longer the one the session serves.
    Replaced,
}

impl UsageSlot {
    /// A slot for a new pass, with an id no other pass of the process has.
    pub fn new() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(1);
        UsageSlot {
            id: NEXT.fetch_add(1, Ordering::Relaxed),
            index: OnceLock::new(),
            building: Mutex::new(()),
            relations: crate::relations::RelationsSlot::default(),
            job: AtomicU8::new(Job::Idle as u8),
            jobs_started: AtomicU64::new(0),
            inputs_collected: AtomicU64::new(0),
            index_waits: AtomicU64::new(0),
        }
    }

    /// Take the right to run the job of the pass: false when one runs or the
    /// last one gave up.
    fn claim_job(&self) -> bool {
        let claimed = self
            .job
            .compare_exchange(
                Job::Idle as u8,
                Job::Running as u8,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .is_ok();
        if claimed {
            self.jobs_started.fetch_add(1, Ordering::Relaxed);
        }
        claimed
    }

    fn end_job(&self, end: JobEnd) {
        let next = match end {
            JobEnd::Built | JobEnd::Edited => Job::Idle,
            JobEnd::Replaced => Job::GaveUp,
        };
        self.job.store(next as u8, Ordering::Release);
    }

    /// The relations of the pass, kept with the stamp of the overrides file.
    pub(crate) fn relations(&self) -> &crate::relations::RelationsSlot {
        &self.relations
    }

    /// The index, when a request has built it.
    fn built(&self) -> Option<Arc<UsageIndex>> {
        self.index.get()?.clone()
    }

    /// The index of the usage rows of `workspace`, built on the first call.
    /// `None` when the pass kept no rows. For a thread that no request
    /// cancels: a hover and the background job.
    fn index_of(&self, workspace: &WorkspaceSnapshot) -> Option<Arc<UsageIndex>> {
        self.build_or_wait(workspace, &|| false, false).flatten()
    }

    /// [`index_of`](Self::index_of) for a request. A thread that waits for the
    /// build of another one looks at `stop` while it waits and gives `None`
    /// when it says so; `Some(None)` is a pass that kept no rows. The thread that
    /// builds does not stop: the build is bounded.
    fn index_of_unless(
        &self,
        workspace: &WorkspaceSnapshot,
        stop: &dyn Fn() -> bool,
    ) -> Option<Option<Arc<UsageIndex>>> {
        self.build_or_wait(workspace, stop, true)
    }

    /// `counted` says that a wait is a request's wait, which a test counts.
    fn build_or_wait(
        &self,
        workspace: &WorkspaceSnapshot,
        stop: &dyn Fn() -> bool,
        counted: bool,
    ) -> Option<Option<Arc<UsageIndex>>> {
        if let Some(built) = self.index.get() {
            return Some(built.clone());
        }
        let mut waited = false;
        let _building = loop {
            if stop() {
                return None;
            }
            match self.building.try_lock() {
                Ok(held) => break held,
                Err(TryLockError::Poisoned(poisoned)) => break poisoned.into_inner(),
                Err(TryLockError::WouldBlock) => {
                    if counted && !std::mem::replace(&mut waited, true) {
                        self.index_waits.fetch_add(1, Ordering::Relaxed);
                    }
                    std::thread::sleep(WAIT_POLL);
                }
            }
        };
        // The parts are collected under the lock, so two threads that ask at
        // once collect them once: the later one finds the index built.
        // A build that panics leaves the slot empty, and the next call builds.
        let built = self.index.get_or_init(|| {
            self.inputs_collected.fetch_add(1, Ordering::Relaxed);
            let (parts, missing) = workspace.kept.usage_inputs()?;
            crate::relations::hold_index_for_tests(workspace);
            Some(Arc::new(UsageIndex::build(
                parts,
                unanalysed(workspace, missing),
            )))
        });
        Some(built.clone())
    }
}

impl Default for UsageSlot {
    fn default() -> Self {
        Self::new()
    }
}

/// The files that gave no rows, each with the reason: the pass's own words
/// when it could not analyse the file, else that the analysis kept none.
fn unanalysed(
    workspace: &WorkspaceSnapshot,
    missing: Vec<(std::path::PathBuf, String)>,
) -> Vec<(std::path::PathBuf, String)> {
    let mut out: Vec<(std::path::PathBuf, String)> = workspace
        .graph
        .unanalysed()
        .iter()
        .map(|file| (file.file.clone(), file.reason.clone()))
        .collect();
    let known: std::collections::HashSet<std::path::PathBuf> =
        out.iter().map(|(path, _)| path.clone()).collect();
    out.extend(
        missing
            .into_iter()
            .filter(|(path, _)| !known.contains(path)),
    );
    out
}

/// The usage index of the stored workspace pass of a session, with the pass's
/// own configuration: the ids of the index are those of its schema.
pub struct Latest {
    index: Arc<UsageIndex>,
    workspace: WorkspaceSnapshot,
}

impl Latest {
    /// The rows of the pass, grouped by table.
    pub fn index(&self) -> &UsageIndex {
        &self.index
    }

    /// The schema the ids of the rows belong to.
    pub fn schema(&self) -> &Schema {
        &self.workspace.config.schema
    }

    /// The dependency graph of the same pass: the uses of a sequence are its
    /// edges, and the usage rows hold none.
    pub fn graph(&self) -> &oxabl_pipeline::ReverseGraph {
        &self.workspace.graph
    }

    /// The directory of the `oxabl.toml` of the pass.
    pub fn config_dir(&self) -> std::path::PathBuf {
        crate::relations::overrides_dir(&self.workspace)
    }

    /// The identity of the pass: it changes when a newer pass takes its place.
    pub fn pass_id(&self) -> u64 {
        self.workspace.usage.id
    }
}

/// Wait until the stored workspace pass of `root` is current and keeps usage
/// rows, and its index is built. The session is asked to keep usage. For a
/// thread of its own, never a request thread: a pass can run. Gives the id of
/// the pass ([`Latest::pass_id`]), or `None` when `stop` says so or the pass has
/// no usage (no schema is loaded).
pub fn wait_for_index(host: &SessionHost, root: &Path, stop: &dyn Fn() -> bool) -> Option<u64> {
    match prepare_until(host, root, stop) {
        Ok(Prepared::Ready(ready)) => Some(ready.pass),
        _ => None,
    }
}

/// The text of each of `paths` as the session reads it: the open buffers over
/// the disk. A file that cannot be read is left out.
pub fn read_texts(
    host: &SessionHost,
    root: &Path,
    paths: &[std::path::PathBuf],
) -> std::collections::HashMap<std::path::PathBuf, Arc<str>> {
    use oxabl_workspace::FileSystem;
    let taken = host.with(|sessions| {
        let session = sessions.get(root)?;
        Some(crate::db::OverlayFs {
            overlay: session.buffer_overlay(),
            inner: Arc::clone(&session.database().config().fs),
        })
    });
    let Some(fs) = taken else {
        return std::collections::HashMap::new();
    };
    paths
        .iter()
        .filter_map(|path| Some((path.clone(), fs.read(path).ok()?)))
        .collect()
}

/// The usage of the last workspace pass of the session of `root`, for a client
/// that shows it beside something else (a hover, a lint, a completion). It
/// never starts a pass and never waits for one: `None` when no pass is stored,
/// when the pass kept no usage rows (no client asked for them yet), when no
/// schema was loaded, and when the schema changed since the pass. The index is
/// built on the first call after a pass, on the calling thread.
pub fn latest(host: &SessionHost, root: &Path) -> Option<Latest> {
    latest_with(host, root, true)
}

/// [`latest`] for a thread that must not build the index, such as the loop of
/// the language server: `None` also when no request has built the index of the
/// pass yet (or another thread is building it).
pub fn latest_built(host: &SessionHost, root: &Path) -> Option<Latest> {
    latest_with(host, root, false)
}

fn latest_with(host: &SessionHost, root: &Path, build: bool) -> Option<Latest> {
    let (workspace, revision) = host.with(|sessions| {
        let session = sessions.get(root)?;
        Some((session.workspace()?, session.schema_revision()))
    })?;
    if !workspace.config.schema_loaded || workspace.generations.schema != revision {
        return None;
    }
    let index = if build {
        workspace.usage.index_of(&workspace)?
    } else {
        workspace.usage.built()?
    };
    Some(Latest { index, workspace })
}

/// The relations that the background job made for the stored workspace pass of
/// `root`, and whether the overrides file is still as they were made under. For
/// a thread that must not build them (a completion): `None` when no job made
/// them, when no pass is stored, when the pass kept no usage and when the
/// schema changed since the pass.
pub(crate) fn latest_relations(
    host: &SessionHost,
    root: &Path,
) -> Option<(Arc<oxabl_pipeline::relations::Relations>, bool)> {
    let (workspace, revision) = host.with(|sessions| {
        let session = sessions.get(root)?;
        Some((session.workspace()?, session.schema_revision()))
    })?;
    if !workspace.config.schema_loaded || workspace.generations.schema != revision {
        return None;
    }
    workspace.usage.relations().built()
}

/// Start the job of the stored pass of `root` when it has usage rows and no job
/// ran for it (or the last one made relations that the overrides file has
/// outdated). One job runs for a pass at a time, and none starts for a pass
/// whose relations are built and current. For a request that finds the
/// relations missing: an edit of a buffer does not stop this job, because the
/// request asked for what the stored pass has.
#[doc(hidden)]
pub fn start_job(host: &SessionHost, root: &Path) {
    let Some(workspace) = host.with(|sessions| sessions.get(root)?.workspace()) else {
        return;
    };
    launch(host, root, &workspace, false);
}

/// Start the job that builds the usage index and the relations of the pass
/// that was just stored, so the first request that needs them finds them. It
/// only spawns a thread: the caller may hold the lock of the sessions. An edit
/// of a buffer ends this job before its next step: a newer pass follows.
pub(crate) fn after_pass(host: &SessionHost, root: &Path, workspace: &WorkspaceSnapshot) {
    launch(host, root, workspace, true);
}

fn launch(host: &SessionHost, root: &Path, workspace: &WorkspaceSnapshot, edit_stops: bool) {
    if !workspace.kept.keeps_usage() || !workspace.config.schema_loaded {
        return;
    }
    if matches!(workspace.usage.relations().built(), Some((_, true))) {
        return;
    }
    if !workspace.usage.claim_job() {
        return;
    }
    // Taken before the spawn, so the daemon cannot go idle between the end of
    // the pass and the start of the job.
    let busy = host.activity().work();
    let (host, root, own) = (host.clone(), root.to_path_buf(), workspace.clone());
    let slot = Arc::clone(&workspace.usage);
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-usage-job".to_string())
        .spawn({
            let slot = Arc::clone(&slot);
            move || {
                let _busy = busy;
                let end = oxabl_common::catch_panic(|| run_job(&host, &root, &own, edit_stops))
                    .unwrap_or(JobEnd::Replaced);
                slot.end_job(end);
            }
        });
    if spawned.is_err() {
        slot.end_job(JobEnd::Replaced);
    }
}

/// Build the index and the relations of `workspace`. Each step starts only
/// while `workspace` is still the pass the session serves, so a newer pass ends
/// the job before it builds what that pass makes again; with `edit_stops`, an
/// edit of a buffer since the pass ends it too.
fn run_job(
    host: &SessionHost,
    root: &Path,
    workspace: &WorkspaceSnapshot,
    edit_stops: bool,
) -> JobEnd {
    crate::relations::hold_job_for_tests(workspace);
    let stop = || match standing(host, root, workspace) {
        Standing::Replaced => Some(JobEnd::Replaced),
        Standing::Edited if edit_stops => Some(JobEnd::Edited),
        Standing::Edited | Standing::Current => None,
    };
    if let Some(end) = stop() {
        return end;
    }
    let Some(index) = workspace.usage.index_of(workspace) else {
        return JobEnd::Replaced;
    };
    if let Some(end) = stop() {
        return end;
    }
    workspace
        .usage
        .relations()
        .get(workspace, &index, &AtomicBool::new(false));
    JobEnd::Built
}

/// How a pass stands to the session that stored it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Standing {
    /// The stored pass, read under the session's buffers, configuration and
    /// schema.
    Current,
    /// The stored pass, but a buffer moved since it ran.
    Edited,
    /// Not the stored pass, or its schema, configuration or usage setting is
    /// not the session's: `latest` refuses it.
    Replaced,
}

fn standing(host: &SessionHost, root: &Path, workspace: &WorkspaceSnapshot) -> Standing {
    host.with(|sessions| {
        let Some(session) = sessions.get(root) else {
            return Standing::Replaced;
        };
        let Some(stored) = session.workspace() else {
            return Standing::Replaced;
        };
        let (held, now) = (stored.generations, session.generations());
        if !Arc::ptr_eq(&stored.usage, &workspace.usage)
            || (held.config, held.schema, held.usage) != (now.config, now.schema, now.usage)
        {
            Standing::Replaced
        } else if held.buffers != now.buffers {
            Standing::Edited
        } else {
            Standing::Current
        }
    })
}

/// What the background job of the stored pass of `root` did, for a test.
#[doc(hidden)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct JobStats {
    /// Jobs that started for the stored pass.
    pub started: u64,
    /// A job runs now.
    pub running: bool,
    /// The index of the pass is built.
    pub index_built: bool,
    /// The relations of the pass are built.
    pub relations_built: bool,
    /// A thread makes the relations of the pass now.
    pub relations_building: bool,
    /// How many times a thread collected the parts of the index of the pass.
    pub inputs_collected: u64,
    /// How many requests waited for the build of the index that another thread
    /// made.
    pub index_waits: u64,
}

/// The job of the stored pass of `root`. `None` when no pass is stored.
#[doc(hidden)]
pub fn job_stats(host: &SessionHost, root: &Path) -> Option<JobStats> {
    let workspace = host.with(|sessions| sessions.get(root)?.workspace())?;
    let slot = &workspace.usage;
    Some(JobStats {
        started: slot.jobs_started.load(Ordering::Relaxed),
        running: slot.job.load(Ordering::Acquire) == Job::Running as u8,
        index_built: slot.built().is_some(),
        relations_built: slot.relations().built().is_some(),
        relations_building: slot.relations().is_building(),
        inputs_collected: slot.inputs_collected.load(Ordering::Relaxed),
        index_waits: slot.index_waits.load(Ordering::Relaxed),
    })
}

/// Whether a workspace pass of `root` is running. For a test that must act
/// while a pass runs, with no sleep.
#[doc(hidden)]
pub fn pass_running(host: &SessionHost, root: &Path) -> bool {
    host.with(|sessions| {
        sessions
            .get(root)
            .is_some_and(|session| session.workspace_progress().is_some())
    })
}

/// Whether a request asked this session for the usage rows. For a test.
#[doc(hidden)]
pub fn usage_wanted(host: &SessionHost, root: &Path) -> bool {
    host.with(|sessions| {
        sessions
            .get(root)
            .is_some_and(|session| session.generations().usage)
    })
}

/// How many usage rows the stored workspace pass of `root` keeps, or `None`
/// when no pass is stored or it kept none. For a test that a session which
/// never asked pays nothing, and one that asked keeps its rows.
#[doc(hidden)]
pub fn stored_usage_rows(host: &SessionHost, root: &Path) -> Option<usize> {
    let workspace = host.with(|sessions| sessions.get(root)?.workspace())?;
    let (parts, _) = workspace.kept.usage_inputs()?;
    Some(parts.iter().map(|part| part.row_count()).sum())
}

/// Register the three methods on `dispatch`.
pub fn register_usage(dispatch: &mut Dispatch) {
    dispatch.register(method::TABLE_USAGE, |host, context, params| {
        let request: TableUsageRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        reply(answer_table_usage(
            host,
            &root,
            &request,
            &AtomicBool::new(false),
        ))
    });
    dispatch.register(method::FIELD_USAGE, |host, context, params| {
        let request: FieldUsageRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        reply(answer_field_usage(
            host,
            &root,
            &request,
            &AtomicBool::new(false),
        ))
    });
    dispatch.register(method::INDEX_USAGE, |host, context, params| {
        let request: IndexUsageRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        reply(answer_index_usage(
            host,
            &root,
            &request,
            &AtomicBool::new(false),
        ))
    });
}

fn reply<T: serde::Serialize>(
    answer: Result<Option<Sourced<T>>, MethodError>,
) -> Result<serde_json::Value, MethodError> {
    match answer? {
        Some(answer) => serde_json::to_value(answer).map_err(MethodError::internal),
        // A socket client cannot cancel, so this does not happen.
        None => Ok(serde_json::Value::Null),
    }
}

/// What a request starts from: the index of the stored pass, and the stamps
/// that go in the answer.
pub(crate) struct Ready {
    pub(crate) index: Arc<UsageIndex>,
    pub(crate) pass: u64,
    pub(crate) workspace: WorkspaceSnapshot,
    pub(crate) schema: SchemaIdentity,
    pub(crate) freshness: Freshness,
    pub(crate) provenance: Provenance,
}

pub(crate) enum Prepared {
    /// The request was cancelled while it waited.
    Stopped,
    Unavailable(String),
    Ready(Box<Ready>),
}

/// Test builds only: a request whose text, or whose workspace path, carries
/// `OXABL-TEST-HOLD:daemon.usage@<ms>` waits here, before it asks for the
/// pass, so a test can keep the threads of a client busy.
pub(crate) fn hold_for_tests(root: &Path, request: &impl serde::Serialize) {
    if !oxabl_common::INJECTION_ENABLED {
        return;
    }
    let site = oxabl_common::panic_sites::DAEMON_USAGE;
    let text = serde_json::to_string(request).unwrap_or_default();
    oxabl_common::hold_if_injected(site, &text);
    oxabl_common::hold_if_injected(site, &root.to_string_lossy());
}

/// Ask for the usage rows, wait for the pass that has them, and build their
/// index.
pub(crate) fn prepare(
    host: &SessionHost,
    root: &Path,
    cancel: &AtomicBool,
) -> Result<Prepared, MethodError> {
    prepare_until(host, root, &|| cancel.load(Ordering::Relaxed))
}

/// [`prepare`] for a caller that stops by a function and not a flag. The wait
/// for the pass and the wait for the index that another thread builds both look
/// at `stop`.
pub(crate) fn prepare_until(
    host: &SessionHost,
    root: &Path,
    stop: &dyn Fn() -> bool,
) -> Result<Prepared, MethodError> {
    oxabl_common::test_tally::count("daemon.usage-prepare");
    host.with(|sessions| sessions.for_root(root).want_usage());
    let waiting = || {};
    let graph = match pass_or_stop(host, root, stop, &waiting, usage_graph) {
        Ok(answer) => answer,
        Err(ReferenceError::Cancelled) => return Ok(Prepared::Stopped),
        Err(other) => return Err(MethodError::internal(format!("{other:?}"))),
    };
    let reference = match graph? {
        Ok(reference) => reference,
        Err(reason) => return Ok(Prepared::Unavailable(reason)),
    };
    let Some(workspace) = reference.workspace else {
        return Ok(Prepared::Unavailable(
            "no workspace pass is stored".to_string(),
        ));
    };
    if !workspace.config.schema_loaded {
        return Ok(Prepared::Unavailable("no schema is loaded".to_string()));
    }
    let index = match workspace.usage.index_of_unless(&workspace, stop) {
        None => return Ok(Prepared::Stopped),
        Some(index) => index,
    };
    let Some(index) = index else {
        return Ok(Prepared::Unavailable(
            "the workspace pass kept no usage; ask again".to_string(),
        ));
    };
    let (provenance, freshness) = session_stamps(host, root, &workspace);
    Ok(Prepared::Ready(Box::new(Ready {
        index,
        pass: workspace.usage.id,
        schema: schema_identity(&workspace),
        workspace,
        freshness,
        provenance,
    })))
}

/// `"<pass>:<offset>"`.
fn cursor_text(pass: u64, offset: usize) -> String {
    format!("{pass}:{offset}")
}

/// The offset of a cursor made for the pass `pass`.
fn read_cursor(cursor: Option<&str>, pass: u64) -> Result<usize, MethodError> {
    let Some(text) = cursor else {
        return Ok(0);
    };
    let malformed = || MethodError::invalid_params(format!("malformed cursor `{text}`"));
    let (held, offset) = text.split_once(':').ok_or_else(malformed)?;
    let held: u64 = held.parse().map_err(|_| malformed())?;
    let offset: usize = offset.parse().map_err(|_| malformed())?;
    if held != pass {
        return Err(MethodError {
            code: CONTENT_MODIFIED,
            message: "the workspace changed; ask again without a cursor".to_string(),
        });
    }
    Ok(offset)
}

fn page_size(asked: Option<u32>, default: u32, most: u32) -> usize {
    asked.unwrap_or(default).clamp(1, most) as usize
}

/// Where each unit of `oxabl/tableUsage` writes its statements, as a client
/// reads them.
pub fn answer_table_usage(
    host: &SessionHost,
    root: &Path,
    request: &TableUsageRequest,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<TableUsageResponse>>, MethodError> {
    hold_for_tests(root, request);
    let ready = match prepare(host, root, cancel)? {
        Prepared::Stopped => return Ok(None),
        Prepared::Unavailable(reason) => return Ok(Some(Sourced::unavailable(reason))),
        Prepared::Ready(ready) => *ready,
    };
    let offset = read_cursor(request.cursor.as_deref(), ready.pass)?;
    let limit = page_size(request.limit, DEFAULT_UNITS, MAX_UNITS);
    let schema = &ready.workspace.config.schema;
    let wanted = resolve_table_name(schema, request.database.as_deref(), &request.table);
    let found = wanted.and_then(|table| {
        ready
            .index
            .table_usage(schema, table, Window { offset, limit })
    });
    let mut response = TableUsageResponse {
        schema: ready.schema.clone(),
        freshness: ready.freshness.clone(),
        provenance: ready.provenance.clone(),
        table: None,
        units: Vec::new(),
        unknowns: Vec::new(),
        total_unknowns: 0,
        next: None,
        total_units: 0,
        no_file_uses: 0,
        not_certain_uses: 0,
    };
    if let Some(usage) = found {
        let shown = offset + usage.units.rows.len();
        response.next = (shown < usage.units.total).then(|| cursor_text(ready.pass, shown));
        response.total_units = clamp_u32(usage.units.total);
        response.total_unknowns = clamp_u32(usage.gaps.total);
        response.no_file_uses = clamp_u32(usage.doubts.no_file);
        response.not_certain_uses = clamp_u32(usage.doubts.not_certain);
        response.table = Some(usage.table);
        response.units = usage.units.rows.into_iter().map(unit_usage).collect();
        response.unknowns = usage.gaps.rows.into_iter().map(unknown).collect();
    }
    Ok(Some(Sourced::Available { value: response }))
}

/// The answer to `oxabl/fieldUsage`.
pub fn answer_field_usage(
    host: &SessionHost,
    root: &Path,
    request: &FieldUsageRequest,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<FieldUsageResponse>>, MethodError> {
    hold_for_tests(root, request);
    let ready = match prepare(host, root, cancel)? {
        Prepared::Stopped => return Ok(None),
        Prepared::Unavailable(reason) => return Ok(Some(Sourced::unavailable(reason))),
        Prepared::Ready(ready) => *ready,
    };
    let offset = read_cursor(request.cursor.as_deref(), ready.pass)?;
    let limit = page_size(request.limit, DEFAULT_ROWS, MAX_ROWS);
    let schema = &ready.workspace.config.schema;
    let mut response = FieldUsageResponse {
        schema: ready.schema.clone(),
        freshness: ready.freshness.clone(),
        provenance: ready.provenance.clone(),
        table: None,
        field: None,
        rows: Vec::new(),
        gaps: Vec::new(),
        next: None,
        total_rows: 0,
        no_file_uses: 0,
        not_certain_uses: 0,
    };
    let wanted = resolve_table_name(schema, request.database.as_deref(), &request.table);
    let found = wanted.and_then(|table| {
        let position = field_position(schema, table, &request.field)?;
        ready
            .index
            .field_usage(schema, (table, position), Window { offset, limit })
    });
    if let Some(usage) = found {
        let shown = offset + usage.rows.rows.len();
        response.next = (shown < usage.rows.total).then(|| cursor_text(ready.pass, shown));
        response.total_rows = clamp_u32(usage.rows.total);
        response.no_file_uses = clamp_u32(usage.doubts.no_file);
        response.not_certain_uses = clamp_u32(usage.doubts.not_certain);
        response.table = Some(usage.table);
        response.field = Some(usage.field);
        response.rows = usage.rows.rows.into_iter().map(field_row).collect();
        response.gaps = usage.gaps;
    } else if let Some(table) = wanted {
        response.table = Some(schema.qualified_name(table).to_owned());
    }
    Ok(Some(Sourced::Available { value: response }))
}

/// The position in the table of the field a request names: the exact name, else
/// the one field it is a prefix of.
pub(crate) fn field_position(schema: &Schema, table: TableId, name: &str) -> Option<usize> {
    let def = schema.get_by_id(table)?;
    match def.resolve_field_by_name(name) {
        FieldResolution::Unique(field) => def
            .fields
            .iter()
            .position(|candidate| std::ptr::eq(candidate, field)),
        FieldResolution::Ambiguous | FieldResolution::NotFound => None,
    }
}

/// The answer to `oxabl/indexUsage`.
pub fn answer_index_usage(
    host: &SessionHost,
    root: &Path,
    request: &IndexUsageRequest,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<IndexUsageResponse>>, MethodError> {
    hold_for_tests(root, request);
    let ready = match prepare(host, root, cancel)? {
        Prepared::Stopped => return Ok(None),
        Prepared::Unavailable(reason) => return Ok(Some(Sourced::unavailable(reason))),
        Prepared::Ready(ready) => *ready,
    };
    let schema = &ready.workspace.config.schema;
    let mut response = IndexUsageResponse {
        schema: ready.schema.clone(),
        freshness: ready.freshness.clone(),
        provenance: ready.provenance.clone(),
        table: None,
        indexes: Vec::new(),
        searches: Vec::new(),
        unknown: Vec::new(),
        truncated: false,
        no_file_uses: 0,
        not_certain_uses: 0,
    };
    let found = resolve_table_name(schema, request.database.as_deref(), &request.table)
        .and_then(|table| ready.index.index_usage(schema, table));
    if let Some(usage) = found {
        response.no_file_uses = clamp_u32(usage.doubts.no_file);
        response.not_certain_uses = clamp_u32(usage.doubts.not_certain);
        response.table = Some(usage.table);
        response.indexes = usage.indexes.into_iter().map(index_row).collect();
        response.searches = usage.searches.into_iter().map(search).collect();
        let mut unknown: Vec<_> = usage
            .unknown
            .into_iter()
            .chain(usage.gaps.iter().cloned())
            .collect();
        let cut = unknown.len() > pipeline::MAX_SEARCHES;
        unknown.truncate(pipeline::MAX_SEARCHES);
        response.unknown = unknown.into_iter().map(search).collect();
        response.truncated = usage.truncated || cut;
    }
    Ok(Some(Sourced::Available { value: response }))
}

pub(crate) fn clamp_u32(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

pub(crate) fn place(place: pipeline::PlaceUsage) -> UsagePlace {
    UsagePlace {
        path: place.path,
        span: ByteSpan {
            start: place.start,
            end: place.end,
        },
        include: place.include,
    }
}

fn access(access: pipeline::AccessUsage) -> AccessUsage {
    AccessUsage {
        kind: access.kind.to_string(),
        index: access.index,
        reason: access.reason.map(str::to_string),
        tie: access.tie.map(str::to_string),
        whole: access.whole,
        unknown: access.unknown.map(str::to_string),
    }
}

fn unit_usage(unit: pipeline::UnitUsage) -> UnitUsage {
    UnitUsage {
        root: unit.root,
        unit: unit.unit,
        effects: unit
            .effects
            .into_iter()
            .map(|effect| EffectUsage {
                operation: effect.operation.to_string(),
                lock: effect.lock.map(str::to_string),
                read: effect.read.map(str::to_string),
                shape: effect.shape,
                access: effect.access.map(access),
                fields: effect.fields.map(field_set),
                place: place(effect.place),
                how: effect.how.map(str::to_string),
                abbreviated: effect.abbreviated,
                no_file: effect.no_file,
                not_certain: effect.not_certain,
            })
            .collect(),
    }
}

fn field_set(set: pipeline::FieldSetUsage) -> FieldSetUsage {
    FieldSetUsage {
        read: set.read,
        written: set.written,
        all_read: set.all_read,
        all_written: set.all_written,
        except: set.except,
    }
}

pub(crate) fn unknown(gap: pipeline::UsageGap) -> UsageUnknown {
    UsageUnknown {
        root: gap.root,
        unit: gap.unit,
        reason: gap.reason,
        place: gap.place.map(place),
    }
}

fn field_row(row: pipeline::FieldUseRow) -> FieldUseRow {
    FieldUseRow {
        root: row.root,
        unit: row.unit,
        place: place(row.place),
        write: row.write,
        abbreviated: row.abbreviated,
        written: row.written,
        whole_record: row.whole_record,
    }
}

fn index_row(row: pipeline::IndexRow) -> IndexUsageRow {
    IndexUsageRow {
        name: row.name,
        unique: row.unique,
        primary: row.primary,
        active: row.active,
        word: row.word,
        searches: row.searches,
        whole: row.whole,
        unused: row.unused,
        use_unknown: row.use_unknown,
        redundant_to: row.redundant_to,
    }
}

fn search(found: pipeline::SearchUsage) -> SearchUsage {
    SearchUsage {
        root: found.root,
        unit: found.unit,
        place: place(found.place),
        access: access(found.access),
    }
}
