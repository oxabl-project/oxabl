//! One session per workspace root, and the disciplines that keep its answers
//! honest under concurrency.
//!
//! # What a session is
//!
//! One salsa instance, the open buffers it holds, the schema revision handle, and
//! the configuration generation. Several clients share one session — an editor's
//! language client and the desktop app on the same workspace root hold one index
//! between them rather than one each, which is the resource sharing the daemon
//! exists for.
//!
//! # How one root becomes one session
//!
//! A root is resolved to one spelling by [`canonical_root`] at the handshake, and
//! the map here is keyed by what the handshake produced. Two clients that name one
//! tree differently — one through a symlink, one directly — therefore meet in one
//! session, and the sharing above is a property rather than a hope.
//!
//! The resolution is at the handshake rather than in [`Sessions::for_root`] because
//! only the handshake can refuse. The lookup returns a session, not a result, and it
//! runs under the sessions lock on every request, so a `realpath` call there would
//! have nowhere to report a root that is not on disk and would charge every lock
//! acquisition for the syscall. The handshake resolves once and carries the answer
//! into every later handler, so the lookup stays lexical and stays cheap.
//!
//! Unsaved buffer paths take the same resolution, for the same reason turned around:
//! a workspace pass discovers files under the canonical root, so an overlay keyed by
//! the client's spelling would match nothing. The pass would then read every file
//! from disk while still reporting that it measured a working tree — an answer that
//! is wrong and says it is trustworthy.
//!
//! # The four disciplines
//!
//! These are the load-bearing part of the session, not the routing around it. A
//! background computation can come back irrelevant in four different ways, and
//! three of them look identical at the receiving end:
//!
//! 1. **Buffer-version supersession.** The text moved on while the worker ran, so
//!    the answer describes bytes nobody is looking at.
//! 2. **Configuration-generation supersession.** The severities or include paths
//!    were replaced, so the answer was computed under rules the user has changed.
//!    The buffer version cannot catch this: the text did not move, only the
//!    configuration did.
//! 3. **Cancellation.** A concurrent write flagged every live snapshot, so this
//!    computation unwound. Salsa's cancellation is global — an edit in one file
//!    cancels every other file's in-flight work — so the buffer must be **re-armed**
//!    or it keeps displaying pre-edit answers until someone types in it.
//! 4. **A genuine panic.** Deterministic in the buffer's text, so it must fail
//!    exactly one request and never be retried. Retrying spins forever.
//!
//! [`Disposition`] is the one decision that separates them. Writing it as a
//! returned value rather than as control flow inside a handler is what lets it be
//! tested directly and shared by every client, which is the whole point of the
//! extraction: two copies of this reasoning would drift, and the failure mode of
//! drifting is publishing a stale answer.

use crate::watched::{ChangedFiles, Heard};
use std::borrow::Cow;
use std::cell::Cell;
use std::collections::HashMap;
use std::marker::PhantomData;
use std::path::{Path, PathBuf};
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicU32, Ordering},
};
use std::time::{Duration, Instant, SystemTime};

use oxabl_analyze::CollectedDiagnostics;
use oxabl_common::catch_panic;
use oxabl_daemon_protocol::{StalenessCause, SymbolRow};
use oxabl_index::search::normalize_lexically;
use oxabl_pipeline::{ConfigOverrides, PipelineConfig, ReverseGraph};
use salsa::Setter;

use crate::db::{
    AnalysisConfig, AnalysisDatabase, Buffer, SchemaHandle, buffer_dependencies,
    buffer_inactive_regions, compute_diagnostics, set_buffer_capacity,
};

/// How many closed buffers may keep their analysis results, beyond the open ones.
const CLOSED_BUFFERS_CACHED: usize = 4;

/// The one spelling of a workspace root every session key and every discovered
/// path uses.
///
/// Resolves symlinks, makes a relative path absolute against the working
/// directory, and removes `.` and `..` — so a root reached through a link and the
/// same root reached directly answer as one workspace. Fails when the path is not
/// on disk, which is the failure the handshake turns into a refusal: keying on a
/// root that does not exist would give a client a session whose every later answer
/// describes a tree nobody has.
pub fn canonical_root(root: impl AsRef<Path>) -> std::io::Result<PathBuf> {
    oxabl_common::canonical_path(root.as_ref())
}

/// The same resolution for a path that need not exist yet.
///
/// An editor holds unsaved text for files that were never written, so a strict
/// resolution would drop exactly the buffers the overlay exists to carry. The
/// directory is resolved instead and the file name kept, which is what makes a new
/// file under a symlinked root key the same way its saved neighbours do. A path
/// whose directory is missing too keeps its lexically normalised spelling — no
/// worse than the key it had before, and still the key a lexical caller would use.
pub fn canonical_path(path: &Path) -> PathBuf {
    oxabl_common::test_tally::count("session.canonical");
    if let Ok(resolved) = oxabl_common::canonical_path(path) {
        return resolved;
    }
    match (path.parent(), path.file_name()) {
        (Some(parent), Some(name)) if !parent.as_os_str().is_empty() => {
            match oxabl_common::canonical_path(parent) {
                Ok(parent) => parent.join(name),
                Err(_) => normalize_lexically(path),
            }
        }
        _ => normalize_lexically(path),
    }
}

/// One workspace root's analysis state: one salsa instance, its open buffers, and
/// the two generations a completed computation is judged against.
pub struct Session {
    /// The root this session answers for. The handshake resolves it with
    /// [`canonical_root`]; the lexical pass here only keeps a directly-constructed
    /// session (a test, or an in-process client) keyed the way the map keys it.
    root: PathBuf,
    /// The salsa substrate. Writes happen here on the owning thread; each
    /// computation runs on a cloned snapshot.
    db: AnalysisDatabase,
    /// The schema revision handle. Bumping it invalidates every buffer's
    /// diagnostics, which is how a `.df` change hot-reloads.
    schema: SchemaHandle,
    /// Open buffers by document key (a URI for an editor, a path for anything
    /// else).
    buffers: HashMap<String, Buffer>,
    /// The inputs of closed buffers by key, emptied, for the key to reuse when it
    /// opens again: salsa cannot remove an input, so a new one per reopen would
    /// grow without end.
    closed: HashMap<String, Buffer>,
    /// Each open buffer's workspace path, resolved once by [`canonical_path`] when
    /// the buffer was opened.
    ///
    /// Cached rather than resolved on demand because the only reader is
    /// [`buffer_overlay`](Self::buffer_overlay), which runs under the shared
    /// sessions lock on every claimed pass. Resolving there is a `realpath` call
    /// per open buffer inside the one lock every client of the daemon needs, so a
    /// caller with a dozen files open would serialise every other client behind
    /// its own filesystem I/O.
    buffer_paths: HashMap<String, PathBuf>,
    /// Bumped every time a configuration is installed. A computation carries the
    /// generation it read, so one that finished under rules the user has since
    /// replaced is not published — the buffer version cannot catch that, because
    /// the text did not move.
    config_generation: u64,
    /// Bumped when a client says that files were created, deleted or renamed
    /// on disk ([`note_files_changed`](Self::note_files_changed)). A pass that
    /// ran at an older value walks the workspace again for its file list.
    files_epoch: u64,
    /// How many attached clients have registered a watch of the files of the
    /// workspace, so that they tell the daemon about each created or deleted
    /// file ([`watch_files`](Self::watch_files)).
    file_watchers: u32,
    /// The files that changed, for a pass that stamps only those.
    changed: ChangedFiles,
    /// How many clients are attached. Two clients on one root share this session
    /// rather than holding an index each, which is the resource sharing the daemon
    /// exists for.
    clients: u32,
    /// How many attached clients contribute unsaved buffers, so an answer can state
    /// whether it measured disk or a working tree.
    editor_clients: u32,
    /// Bumped when an open buffer changes. Disk changes do not touch it: those
    /// make the stored graph stale until the user requests a reindex (KTD7).
    buffer_generation: u64,
    /// The last completed whole-workspace pass, shared by every client.
    workspace: Option<WorkspaceSnapshot>,
    /// Live counters for the whole-workspace pass that currently holds the slot.
    ///
    /// The slot is what makes "one pass at a time" true, so it has an owner: only
    /// the pass whose handle is stored here may retire it. A pass can be displaced
    /// while it runs — a caller out of parks claims the slot from under it — and a
    /// displaced pass still finishes, so an unconditional clear would null a slot
    /// that now belongs to somebody else. A later caller would then read "no pass
    /// running" and start a second concurrent one, which is a whole recursive
    /// workspace scan spent to reintroduce exactly the race the slot exists to
    /// prevent. [`WorkspaceProgress::is_same_pass`] is the check, and both
    /// [`Session::clear_workspace_progress`] and [`Session::install_workspace`]
    /// apply it.
    workspace_progress: Option<WorkspaceProgress>,
    /// The bases code completion reads, per open document.
    completion: Arc<crate::completion::Bases>,
    /// The subtype index, and the build that makes it.
    subtypes: Arc<crate::subtypes::IndexSlot>,
    /// The configuration the tools installed, when no editor installed one first.
    tool_config: Option<ToolConfig>,
    /// A client asked for the usage of the schema, so each workspace pass keeps
    /// the usage rows of its files. Never cleared: a session that asked once
    /// keeps its passes incremental with usage on.
    usage_wanted: bool,
}

/// A configuration that the tools resolved and installed, and what decides when
/// it is out of date.
#[derive(Clone)]
pub(crate) struct ToolConfig {
    /// The value of [`Session::config_generation`] right after the install. A
    /// client that installs its own configuration moves it, and the tools then
    /// leave the session alone.
    generation: u64,
    stamps: Arc<ConfigStamps>,
    /// The warnings the resolution gave, in words.
    pub warnings: Arc<Vec<String>>,
}

/// What the tools find in a session's configuration.
pub(crate) enum ToolConfigState {
    /// No client installed a configuration, or the files of the one the tools
    /// installed changed: the tools resolve and install one. `generation` is the
    /// value to install over.
    Needed { generation: u64 },
    /// A configuration is installed, and the tools leave it as it is.
    Installed { warnings: Arc<Vec<String>> },
}

/// Live counters for one whole-workspace pass, plus the signal that it ended.
///
/// The signal lives here rather than beside the session state on purpose. A waiter
/// clones this out from under the session lock, releases that lock, and blocks on
/// the condvar — so waiting costs nothing and, more importantly, does not contend
/// with the pass it is waiting for. Polling the session lock did: every wake took
/// the same lock the running pass needs to install its result.
#[derive(Clone, Default)]
pub(crate) struct WorkspaceProgress {
    indexed: Arc<AtomicU32>,
    total: Arc<AtomicU32>,
    /// Set once when the pass ends, **however** it ends. A waiter that is not woken
    /// on the failure path hangs, which is worse than the polling this replaces.
    finished: Arc<(std::sync::Mutex<bool>, std::sync::Condvar)>,
}

impl WorkspaceProgress {
    pub fn values(&self) -> (u32, u32) {
        (
            self.indexed.load(Ordering::Relaxed),
            self.total.load(Ordering::Relaxed),
        )
    }

    pub fn set_total(&self, total: usize) {
        self.total.store(total as u32, Ordering::Relaxed);
    }

    pub fn advance(&self) {
        self.indexed.fetch_add(1, Ordering::Relaxed);
    }

    pub fn complete(&self) {
        let total = self.total.load(Ordering::Relaxed);
        self.indexed.store(total, Ordering::Relaxed);
    }

    /// Mark the pass ended and wake every waiter.
    ///
    /// Idempotent, and called on success, on a discarded stale result, and on
    /// failure alike — one call site covering all three, because three would be
    /// three chances to forget one.
    pub fn finish(&self) {
        let (lock, condvar) = &*self.finished;
        let mut finished = lock.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        *finished = true;
        condvar.notify_all();
    }

    /// Whether both handles describe the same pass.
    ///
    /// Identity rather than value. Two distinct passes are both at 0 of 0 the
    /// instant they start, so a counter comparison would report a displaced pass as
    /// the owner of the slot that displaced it — and the caller of this is deciding
    /// whether it may null that slot. Every field is an `Arc` the pass clones from
    /// one original, so pointer identity is the pass's identity.
    pub fn is_same_pass(&self, other: &WorkspaceProgress) -> bool {
        Arc::ptr_eq(&self.finished, &other.finished)
    }

    /// Block until the pass ends, or until `timeout` elapses.
    ///
    /// The timeout is a backstop, not the mechanism: a missed wake becomes a slow
    /// re-check rather than a hung daemon, which is the failure mode condvar code
    /// is worth defending against.
    pub fn wait_until_finished(&self, timeout: std::time::Duration) {
        let (lock, condvar) = &*self.finished;
        let finished = lock.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
        if *finished {
            return;
        }
        let _ = condvar.wait_timeout(finished, timeout);
    }
}

/// Stamped filesystem inputs of a workspace pass's [`PipelineConfig`], so an
/// incremental pass can reuse the loaded configuration and schema while
/// `oxabl.toml`, schema directories, and `.df` files remain unchanged.
#[derive(Clone)]
pub(crate) struct ConfigStamps {
    pub config_root: Option<PathBuf>,
    pub files: Vec<FileStamp>,
}

impl ConfigStamps {
    pub(crate) fn capture(inputs: oxabl_pipeline::ConfigInputs) -> Self {
        ConfigStamps {
            config_root: inputs.config_root,
            files: inputs.paths.into_iter().map(FileStamp::capture).collect(),
        }
    }

    /// Whether every configuration and schema file stamped here still matches
    /// disk and no closer `oxabl.toml` has appeared above `root`.
    pub(crate) fn is_current(&self, root: &Path) -> bool {
        oxabl_pipeline::ConfigInputs::discover_root(root) == self.config_root
            && self.files.iter().all(|stamp| !stamp.differs())
    }
}

#[derive(Clone)]
pub(crate) struct WorkspaceSnapshot {
    pub graph: Arc<ReverseGraph>,
    pub symbols: Arc<Vec<Arc<SymbolRow>>>,
    pub files: Arc<Vec<FileStamp>>,
    pub config: Arc<PipelineConfig>,
    pub config_stamps: Arc<ConfigStamps>,
    /// The session state this pass was built against, kept whole.
    ///
    /// Whole rather than the buffer counter alone, because this is what decides
    /// whether the stored snapshot is still current. A snapshot judged by its
    /// buffer generation only would keep being served after a schema or a
    /// configuration change: those two move without any buffer moving, so the
    /// comparison would match forever and no later query would ever rebuild (R3).
    pub generations: SessionGenerations,
    pub pass_millis: u64,
    /// Why this snapshot was already behind the moment it landed, if it was.
    ///
    /// The carrier for a staleness the file stamps cannot see. A pass installed
    /// after its attempt budget ran out was built against buffers, a schema
    /// revision, or a configuration the session has since replaced, while every
    /// file it stamped is untouched on disk — so freshness computed from stamps
    /// alone would call it `Ready`. `None` is a snapshot that landed
    /// current; it is not an absent measurement, so it is an `Option` rather than
    /// a `Sourced`.
    pub superseded: Option<SupersededPass>,
    /// The root this pass walked, so freshness can walk it again.
    pub root: PathBuf,
    /// The [`Session::files_epoch`] that the file list of this pass was taken
    /// at, whether the pass walked for it or kept the list of the pass before.
    pub files_epoch: u64,
    /// The mark of [`ChangedFiles`] at which this pass was claimed: the next
    /// pass stamps what changed after it.
    pub(crate) changed_mark: u64,
    /// How many files discovery found when this pass ran.
    ///
    /// The *discovered* count, deliberately not the tracked one. The tracked set is
    /// what the graph ended up holding, and it includes include targets that live
    /// outside the discovery set — so a workspace that uses includes has more tracked
    /// files than discovered ones, permanently. Comparing a fresh walk against the
    /// tracked length would report `Stale` on every such workspace forever, which is a
    /// worse failure than the missed detection this exists to fix.
    pub discovered_files: usize,
    /// When the added-file walk last ran, and what it found.
    ///
    /// Shared across every clone of this snapshot, because the rate limit is a
    /// property of the installed snapshot rather than of one caller. A rebuild
    /// installs a fresh one, which is right: a new pass has a new count to compare
    /// against.
    pub added_files: Arc<Mutex<AddedFileWalk>>,
    /// The parts of the pass, for the next pass to start from.
    pub kept: Arc<crate::pass::KeptPass>,
    /// How many files the pass analysed.
    pub analysed: usize,
    /// The content hash of each buffer the pass read through.
    pub overlay: Arc<crate::pass::OverlayHashes>,
    /// The usage index of the pass, built on the first request that needs it.
    /// A snapshot that is carried to newer buffers shares it: the same files
    /// were read.
    pub usage: Arc<crate::usage::UsageSlot>,
}

impl WorkspaceSnapshot {
    /// Whether the pass read every file as the buffers `now` give it.
    pub(crate) fn reads_same(&self, now: &crate::pass::Overlay) -> bool {
        self.kept.reads_same(&self.overlay, now)
    }

    /// This snapshot as the snapshot of the session state `generations` with
    /// the buffers `overlay`, after [`reads_same`](Self::reads_same) said yes.
    pub(crate) fn carried_to(
        &self,
        generations: SessionGenerations,
        overlay: &crate::pass::Overlay,
    ) -> WorkspaceSnapshot {
        WorkspaceSnapshot {
            generations,
            overlay: Arc::new(crate::pass::overlay_hashes(overlay)),
            superseded: None,
            ..self.clone()
        }
    }
}

/// The rate limit on the added-file walk, and what the last walk saw.
///
/// The walk exists because a file added since the pass is in no stamp, so a workspace
/// that gained a file has entirely clean stamps and reports `Ready` — a failure that
/// happens on every filesystem, every time.
///
/// It is rate-limited because the condition that admits it — every stamp clean — is
/// the *idle steady state*, not a rare one. An editor polls freshness continuously,
/// and without a limit every one of those polls would walk the whole tree. The gate
/// is still the right condition (an added file only matters when nothing else already
/// marks the workspace stale) but it is not, by itself, a bound on cost.
#[derive(Debug)]
pub(crate) struct AddedFileWalk {
    /// When the last walk ran. `None` before the first one.
    pub last_ran: Option<Instant>,
    /// What that walk counted, or the pass's own count before the first walk.
    pub last_count: usize,
    /// How many paths that the pass looked for and did not find that walk found.
    pub last_appeared: u32,
    /// How many walks have run. Read by tests, which is the only way the rate limit
    /// is observable at all — a limit nothing can see is a limit nothing pins.
    pub walks: u64,
}

impl AddedFileWalk {
    /// The state a freshly installed snapshot starts in: nothing walked yet, and the
    /// pass's own discovered count standing in for the last walk's answer.
    pub fn starting_from(discovered: usize) -> Self {
        AddedFileWalk {
            last_ran: None,
            last_count: discovered,
            last_appeared: 0,
            walks: 0,
        }
    }
}

/// The session state a whole-workspace pass is judged against, captured when the
/// pass was claimed and compared again when it completes (R3).
///
/// Three counters rather than one, because they move for different reasons and
/// only together do they cover what can invalidate a pass: the text, the rules the
/// text is read under, and the schema the text is resolved against. Two of them
/// change without any buffer moving, so the buffer generation alone cannot see
/// them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct SessionGenerations {
    pub buffers: u64,
    pub config: u64,
    pub schema: u32,
    /// Whether a client asked for the usage rows. It only goes from false to
    /// true, and a pass without them is behind a session that wants them.
    pub usage: bool,
}

impl SessionGenerations {
    /// Whether these generations are no older than `other` in every counter.
    ///
    /// Every counter only ever goes up, so this orders two snapshots by how much of
    /// the session's history each one saw. It is what stops a displaced pass
    /// installing over a fresher one: a pass claimed before a schema change lands
    /// after the pass claimed behind it, and without this the older, superseded
    /// result would overwrite the current snapshot the newer pass had already
    /// stored.
    ///
    /// Not `PartialOrd`, because the counters move independently and two passes can
    /// each be ahead on a different one. That case is genuinely unordered, and
    /// answering `false` for it is the safe reading: the incoming pass missed
    /// something the stored one saw.
    pub(crate) fn is_at_least(&self, other: &SessionGenerations) -> bool {
        self.buffers >= other.buffers
            && self.config >= other.config
            && self.schema >= other.schema
            && self.usage >= other.usage
    }
}

/// A pass that completed but was already out of date when it was installed.
#[derive(Clone, Copy)]
pub(crate) struct SupersededPass {
    pub cause: StalenessCause,
    /// Passes the request ran before it answered with the one it had.
    pub attempts: u32,
}

/// What `stat` says about a file, without its path: what a registry that is keyed
/// by path keeps, so that it holds no second copy of each path.
#[derive(Clone, Copy)]
pub(crate) struct DiskState {
    len: u64,
    modified: Option<SystemTime>,
    /// Inode identity and the inode's own change time.
    ///
    /// Length and mtime alone miss two edits that happen constantly. A write that
    /// keeps a file's length — a typo fix, a flag flipped from `TRUE` to `true` —
    /// leaves the length identical and can land inside one mtime tick. And a restore
    /// from version control, or any tool that writes to a temporary file and renames
    /// it over the target, installs a *new inode* while deliberately preserving the
    /// timestamp, so both compared fields match a file whose every byte differs.
    ///
    /// `ctime` closes the first: it advances on any write to the inode and userland
    /// cannot set it, so no tool can preserve it the way `mtime` is routinely
    /// preserved. The device and inode numbers close the second: a rename installs a
    /// different inode, whatever timestamps were copied onto it.
    identity: FileIdentity,
}

/// A file's [`DiskState`] with the path it was taken over.
#[derive(Clone)]
pub(crate) struct FileStamp {
    path: PathBuf,
    state: DiskState,
}

/// The identity facts a stamp compares: the volume and the file id of the file,
/// and the file's own change time.
///
/// They come from `oxabl_sys::file_facts_at`: the device and inode on Unix, the
/// volume serial number and the 128-bit file id on Windows. A file that cannot be
/// read has the `Default` value, so two stamps of a missing file compare equal.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub(crate) struct FileIdentity {
    volume: u64,
    file_id_high: u64,
    file_id_low: u64,
    changed_at_seconds: i64,
    changed_at_nanoseconds: u32,
}

impl FileIdentity {
    fn of(facts: &oxabl_sys::FileFacts) -> Self {
        const NANOSECONDS_PER_SECOND: i128 = 1_000_000_000;
        FileIdentity {
            volume: facts.volume,
            file_id_high: facts.file_id_high,
            file_id_low: facts.file_id_low,
            changed_at_seconds: i64::try_from(
                facts.change_time_ns.div_euclid(NANOSECONDS_PER_SECOND),
            )
            .unwrap_or_default(),
            changed_at_nanoseconds: u32::try_from(
                facts.change_time_ns.rem_euclid(NANOSECONDS_PER_SECOND),
            )
            .unwrap_or_default(),
        }
    }
}

/// The time that `nanoseconds` from the Unix epoch names, when `SystemTime` holds it.
fn system_time(nanoseconds: i128) -> Option<SystemTime> {
    let offset = Duration::from_nanos(u64::try_from(nanoseconds.unsigned_abs()).ok()?);
    if nanoseconds >= 0 {
        SystemTime::UNIX_EPOCH.checked_add(offset)
    } else {
        SystemTime::UNIX_EPOCH.checked_sub(offset)
    }
}

impl DiskState {
    /// What `stat` says about `path` now. A file that cannot be read has no
    /// length, no time and no identity.
    pub(crate) fn capture(path: &Path) -> Self {
        oxabl_common::test_tally::count(oxabl_common::test_tally::PASS_STAMPED);
        let Ok(facts) = oxabl_sys::file_facts_at(path) else {
            return DiskState {
                len: 0,
                modified: None,
                identity: FileIdentity::default(),
            };
        };
        DiskState {
            len: facts.len,
            identity: FileIdentity::of(&facts),
            modified: system_time(facts.modified_time_ns),
        }
    }

    /// Whether the file on disk differs from the one this state was taken over.
    ///
    /// A file that cannot be read is reported as changed. That is the honest answer
    /// for a stamp: it was taken over a file that was there, and one that is not
    /// there now is a difference — a deletion, a permission change, a mount that went
    /// away. Reporting it as unchanged would let a vanished file read as `Ready`.
    ///
    /// # The residual gap, named rather than implied (R8)
    ///
    /// One edit remains undetectable: a write that preserves a file's length, lands
    /// within one tick of *both* `mtime` and `ctime`, and does not change the inode.
    /// On a local filesystem with nanosecond timestamps that window is far shorter
    /// than any write, so it is theoretical there. It is reachable on a mount with
    /// one-second timestamp granularity, and on a network mount whose attribute cache
    /// can serve a stale `stat` for seconds regardless of granularity — where even a
    /// length-changing edit can be missed, which is why adding yet more metadata to
    /// compare is the wrong direction.
    ///
    /// Content hashing would close it and is deliberately not done: freshness is an
    /// interactive poll, and hashing turns a `stat` sweep into a read sweep over the
    /// whole workspace exactly where latency is felt. A miss here mislabels a report;
    /// it does not serve a wrong edge, because a disk change never invalidates the
    /// graph by design. `oxabl/reindex` rebuilds unconditionally and is the escape
    /// hatch when a report is not believed.
    pub(crate) fn changed(&self, path: &Path) -> bool {
        oxabl_common::test_tally::count(oxabl_common::test_tally::PASS_STAMPED);
        let Ok(facts) = oxabl_sys::file_facts_at(path) else {
            return true;
        };
        facts.len != self.len
            || system_time(facts.modified_time_ns) != self.modified
            || FileIdentity::of(&facts) != self.identity
    }

    /// [`changed`](Self::changed), except that a file that was missing when the
    /// state was taken and is still missing has not changed.
    pub(crate) fn differs(&self, path: &Path) -> bool {
        if self.modified.is_none() {
            return std::fs::metadata(path).is_ok();
        }
        self.changed(path)
    }
}

impl FileStamp {
    pub fn capture(path: PathBuf) -> Self {
        let state = DiskState::capture(&path);
        FileStamp { path, state }
    }

    /// Whether the file on disk differs from the one this stamp was taken over.
    /// See [`DiskState::changed`].
    pub fn changed(&self) -> bool {
        self.state.changed(&self.path)
    }

    /// [`changed`](Self::changed), except that a file that was missing when the
    /// stamp was taken and is still missing has not changed. A configuration
    /// reads such files (`assemblies.xml`) only to see whether they exist.
    pub fn differs(&self) -> bool {
        self.state.differs(&self.path)
    }
}

impl Session {
    /// A session for `root`, with the default configuration.
    ///
    /// Reads nothing: the configuration is resolved and installed by whoever owns
    /// the workspace, and no file is indexed until a lookup reaches it.
    pub fn new(root: impl AsRef<Path>) -> Self {
        let config = AnalysisConfig::default();
        let db = AnalysisDatabase::new(config);
        let schema = SchemaHandle::new(&db, 0);
        Session {
            root: normalize_lexically(root.as_ref()),
            db,
            schema,
            buffers: HashMap::new(),
            closed: HashMap::new(),
            buffer_paths: HashMap::new(),
            config_generation: 0,
            files_epoch: 0,
            changed: ChangedFiles::default(),
            file_watchers: 0,
            clients: 0,
            editor_clients: 0,
            buffer_generation: 0,
            workspace: None,
            workspace_progress: None,
            completion: Arc::default(),
            subtypes: Arc::default(),
            tool_config: None,
            usage_wanted: false,
        }
    }

    /// Ask that each workspace pass keeps the usage rows of its files. The
    /// stored pass has none, so the next request for a pass runs a full one.
    pub(crate) fn want_usage(&mut self) {
        self.usage_wanted = true;
    }

    /// The kept subtype index and its build.
    pub(crate) fn subtype_slot(&self) -> Arc<crate::subtypes::IndexSlot> {
        Arc::clone(&self.subtypes)
    }

    /// The bases code completion reads.
    pub fn completion_bases(&self) -> Arc<crate::completion::Bases> {
        Arc::clone(&self.completion)
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    pub fn database(&self) -> &AnalysisDatabase {
        &self.db
    }

    pub fn database_mut(&mut self) -> &mut AnalysisDatabase {
        &mut self.db
    }

    pub fn schema_handle(&self) -> SchemaHandle {
        self.schema
    }

    pub fn config_generation(&self) -> u64 {
        self.config_generation
    }

    /// A file was created, deleted or renamed on disk: the next workspace pass
    /// walks the workspace for its files, and does not take the list of the
    /// pass before.
    pub fn note_files_changed(&mut self) {
        self.files_epoch += 1;
    }

    /// A client that watches the files says that `path` changed, came or
    /// went. A pass that follows a move of the buffers stamps the files that
    /// were named, and trusts the watch for the others.
    pub fn note_path_changed(&mut self, path: &Path) {
        self.changed.note(path);
    }

    /// What the session heard of its files, for a pass claimed now. `previous`
    /// is the mark of the pass before when this pass can trust the watch.
    pub(crate) fn heard(&self, previous: Option<u64>) -> Heard {
        Heard {
            mark: self.changed.mark(),
            watching: self.files_watched(),
            changed: previous.and_then(|mark| self.changed.since(mark)),
        }
    }

    /// The value that [`note_files_changed`](Self::note_files_changed) moves.
    pub fn files_epoch(&self) -> u64 {
        self.files_epoch
    }

    /// A client registered a watch of the files of the workspace: it will say
    /// when a file is created or deleted. The first watcher moves the epoch,
    /// because no event was heard before it.
    pub fn watch_files(&mut self) {
        if self.file_watchers == 0 {
            self.files_epoch += 1;
        }
        self.file_watchers += 1;
    }

    /// A client that [`watch_files`](Self::watch_files) went, or its watch was
    /// refused.
    pub fn unwatch_files(&mut self) {
        debug_assert!(self.file_watchers > 0, "an unwatch with no watch");
        self.file_watchers = self.file_watchers.saturating_sub(1);
    }

    /// Whether some client says when files come or go. Without one, nothing
    /// tells a pass that its list of files is stale, so each pass walks.
    pub fn files_watched(&self) -> bool {
        self.file_watchers > 0
    }

    pub fn clients(&self) -> u32 {
        self.clients
    }

    pub fn editor_clients(&self) -> u32 {
        self.editor_clients
    }

    /// How many buffers are open — the count that makes "a working tree" a quantity
    /// rather than a mood.
    pub fn open_buffers(&self) -> u32 {
        self.buffers.len() as u32
    }

    pub fn buffer_generation(&self) -> u64 {
        self.buffer_generation
    }

    /// The schema revision every diagnostics query reads. Bumped by
    /// [`bump_schema`](Self::bump_schema), so it doubles as the schema's own
    /// generation counter — a second counter beside it could only disagree with
    /// the revision that actually invalidated the queries.
    pub fn schema_revision(&self) -> u32 {
        *self.schema.revision(&self.db)
    }

    /// Everything a completed pass is judged against, read in one place.
    ///
    /// Read as a set rather than one counter at a time so a caller cannot capture
    /// two of the three and silently leave the workspace pass unguarded against
    /// the third.
    pub(crate) fn generations(&self) -> SessionGenerations {
        SessionGenerations {
            buffers: self.buffer_generation,
            config: self.config_generation,
            schema: self.schema_revision(),
            usage: self.usage_wanted,
        }
    }

    pub(crate) fn workspace(&self) -> Option<WorkspaceSnapshot> {
        self.workspace.clone()
    }

    /// Store a completed pass's snapshot, and retire the progress slot if this pass
    /// still holds it.
    ///
    /// The two halves are separate on purpose. A displaced pass did real work, so it
    /// still installs — throwing the graph away would spend a whole recursive scan
    /// for nothing. What it must not do is null a slot that now belongs to the pass
    /// which displaced it, because the next caller would read "no pass running" and
    /// start a second concurrent scan.
    ///
    /// The install itself is guarded by [`SessionGenerations::is_at_least`] rather
    /// than by the slot. Ordering by arrival would let a pass claimed before a
    /// schema change land after the pass claimed behind it and overwrite a current
    /// snapshot with a superseded one — which [`Session::workspace`]'s callers
    /// cannot detect, since they compare the stored snapshot's generations against
    /// the session's and a stale install carries the generations it was claimed at.
    pub(crate) fn install_workspace(
        &mut self,
        workspace: WorkspaceSnapshot,
        pass: &WorkspaceProgress,
    ) {
        let replaces = self
            .workspace
            .as_ref()
            .is_none_or(|stored| workspace.generations.is_at_least(&stored.generations));
        if replaces {
            self.workspace = Some(workspace);
        }
        self.clear_workspace_progress(pass);
    }

    pub(crate) fn workspace_progress(&self) -> Option<WorkspaceProgress> {
        self.workspace_progress.clone()
    }

    pub(crate) fn begin_workspace_pass(&mut self) -> WorkspaceProgress {
        let progress = WorkspaceProgress::default();
        self.workspace_progress = Some(progress.clone());
        progress
    }

    /// Claim the right to run a pass, or report that one is already running.
    ///
    /// Reading the state and claiming it has to be one step. Split across two, a
    /// caller that decides to start a pass because it saw none can be beaten to it
    /// by another caller doing the same — and the loser exists only to wait for a
    /// result it then discards.
    pub(crate) fn claim_workspace_pass(&mut self) -> Option<WorkspaceProgress> {
        if self.workspace_progress.is_some() {
            return None;
        }
        Some(self.begin_workspace_pass())
    }

    /// Retire the progress slot, but only if `pass` is the pass that holds it.
    ///
    /// A pass that was displaced while it ran clears nothing here. Clearing
    /// unconditionally nulls the replacement's slot, and the next caller reads that
    /// as "no pass running" and starts one concurrently with a pass that is already
    /// scanning the same tree.
    pub(crate) fn clear_workspace_progress(&mut self, pass: &WorkspaceProgress) {
        if self
            .workspace_progress
            .as_ref()
            .is_some_and(|held| held.is_same_pass(pass))
        {
            self.workspace_progress = None;
        }
    }

    /// Unsaved file buffers, keyed by their workspace path.
    ///
    /// Keyed by [`canonical_path`], which is the same resolution the root took at
    /// the handshake. A pass discovers files under the canonical root, so a key in
    /// the client's own spelling would match nothing and the pass would read the
    /// saved copy of every open file while still reporting a working tree.
    ///
    /// The resolution happened when the buffer was opened, so this is a pure map
    /// over cached values. It has to be: every caller runs it under the sessions
    /// lock, and that lock is shared by every workspace root the daemon serves.
    pub fn buffer_overlay(&self) -> HashMap<PathBuf, Arc<str>> {
        self.buffer_paths
            .iter()
            .filter_map(|(key, path)| {
                let buffer = self.buffers.get(key)?;
                Some((path.clone(), Arc::from(buffer.text(&self.db).as_str())))
            })
            .collect()
    }

    /// Record a client attaching. `contributes_buffers` is true for an editor,
    /// whose unsaved text becomes part of what every answer measures.
    pub fn attach(&mut self, contributes_buffers: bool) {
        self.clients += 1;
        if contributes_buffers {
            self.editor_clients += 1;
        }
    }

    /// Record a client detaching. Saturating, so a double detach cannot wrap the
    /// count into a very large number of imaginary clients.
    pub fn detach(&mut self, contributed_buffers: bool) {
        self.clients = self.clients.saturating_sub(1);
        if contributed_buffers {
            self.editor_clients = self.editor_clients.saturating_sub(1);
        }
    }

    /// The open buffer of the file at `path`, which [`canonical_path`] has
    /// resolved.
    pub fn buffer_for_path(&self, path: &Path) -> Option<Buffer> {
        let (key, _) = self.buffer_paths.iter().find(|(_, open)| *open == path)?;
        self.buffers.get(key).copied()
    }

    /// The buffer for `key`, if it is open.
    pub fn buffer(&self, key: &str) -> Option<Buffer> {
        self.buffers.get(key).copied()
    }

    /// Open or replace a buffer's text.
    ///
    /// `path` is resolved here, once, and only for a key this session has not seen
    /// before — the resolution is filesystem I/O and this runs on every keystroke.
    /// A later call for an open key keeps the path the buffer was opened with,
    /// which is the rule the salsa input already followed.
    pub fn set_buffer(&mut self, key: &str, text: String, path: Option<PathBuf>) -> Buffer {
        if let Some(path) = path.as_deref()
            && !self.buffer_paths.contains_key(key)
        {
            self.buffer_paths
                .insert(key.to_string(), canonical_path(path));
        }
        // The file of a buffer can be saved with no pass in between.
        if let Some(path) = self.buffer_paths.get(key) {
            self.changed.note(path);
        }
        match self.buffers.get(key).copied() {
            Some(buffer) => {
                if buffer.text(&self.db).as_str() != text {
                    buffer.set_text(&mut self.db).to(text);
                    self.buffer_generation = self.buffer_generation.wrapping_add(1);
                }
                buffer
            }
            None => {
                let buffer = match self.closed.remove(key) {
                    Some(buffer) => {
                        buffer.set_text(&mut self.db).to(text);
                        // A reopen may name the path differently, or name one
                        // where the first open had none. A set always
                        // invalidates, so set only a change.
                        if *buffer.path(&self.db) != path {
                            buffer.set_path(&mut self.db).to(path);
                        }
                        buffer
                    }
                    None => Buffer::new(&self.db, text, path),
                };
                self.buffers.insert(key.to_string(), buffer);
                self.buffer_generation = self.buffer_generation.wrapping_add(1);
                self.fit_buffer_capacity();
                buffer
            }
        }
    }

    /// Close a buffer. Salsa has no removal, so its input is emptied and kept for
    /// the key to reuse, and the results computed for it are freed once newer
    /// buffers need the room (see [`set_buffer_capacity`]).
    pub fn close_buffer(&mut self, key: &str) {
        if let Some(path) = self.buffer_paths.remove(key) {
            self.changed.note(&path);
        }
        self.completion.forget(key);
        if let Some(buffer) = self.buffers.remove(key) {
            buffer.set_text(&mut self.db).to(String::new());
            self.closed.insert(key.to_string(), buffer);
            self.buffer_generation = self.buffer_generation.wrapping_add(1);
            self.fit_buffer_capacity();
        }
    }

    /// Bound the cached results to the open buffers plus a few closed ones.
    fn fit_buffer_capacity(&mut self) {
        set_buffer_capacity(&mut self.db, self.buffers.len() + CLOSED_BUFFERS_CACHED);
    }

    /// Force an open buffer's incremental queries to re-read external inputs.
    ///
    /// The text is intentionally written back unchanged. This is for an include
    /// or search-path change, where the buffer bytes stayed put but expansion did
    /// not. Ordinary [`set_buffer`](Self::set_buffer) keeps its byte-identical
    /// early cut-off.
    pub fn retrigger_buffer(&mut self, key: &str) -> bool {
        let Some(buffer) = self.buffers.get(key).copied() else {
            return false;
        };
        let text = buffer.text(&self.db).clone();
        buffer.set_text(&mut self.db).to(text);
        true
    }

    /// Every open buffer's key.
    pub fn buffer_keys(&self) -> Vec<String> {
        let mut keys: Vec<String> = self.buffers.keys().cloned().collect();
        keys.sort_unstable();
        keys
    }

    /// Install a re-resolved configuration, bump the generation, and drop the
    /// stored workspace.
    ///
    /// # Who may call this
    ///
    /// Only a caller acting on a genuine configuration change — a client that has
    /// re-resolved its own settings, or a watcher that saw `oxabl.toml` or a schema
    /// file change. A **query handler must never call it**. The session is shared by
    /// every client on the root, so a query that installed the configuration it had
    /// resolved for its own pass would replace the configuration another client
    /// resolved, and answer that client's next request under rules it never chose.
    ///
    /// The write is invisible at the moment it lands, which is what makes the rule
    /// worth stating: the configuration is a plain field rather than a salsa input,
    /// so every memoized result stays valid and keeps being served. The first wrong
    /// answer arrives later, at the next recompute, with nothing to connect it to
    /// the query that caused it.
    ///
    /// The index registry is carried forward deliberately: the per-file salsa inputs
    /// live in the database and this map is the only way back to them, so a fresh
    /// handle would orphan every input and a later disk change would find nothing to
    /// bump.
    pub fn install_config(&mut self, pipeline: PipelineConfig) {
        let previous = self.db.config().clone();
        // A filesystem that reads disk follows the configured source encoding; a
        // client's own filesystem stays as it supplied it.
        let fs = previous
            .fs
            .with_decoding(pipeline.decoding)
            .unwrap_or_else(|| Arc::clone(&previous.fs));
        let config_root = pipeline.config_root.clone();
        let source_excludes = pipeline.source_excludes.clone();
        self.db.set_config(AnalysisConfig {
            fs,
            pipeline: Arc::new(pipeline),
            preprocess: previous.preprocess,
            index: Arc::clone(&previous.index),
        });
        self.completion.set_excludes(config_root, source_excludes);
        self.sync_index_preprocessor();
        self.config_generation += 1;
        self.workspace = None;
        self.completion.clear();
    }

    /// Replace the whole analysis configuration, for a caller that owns the
    /// filesystem too — the tests, and a client that supplies its own.
    pub fn install_analysis_config(&mut self, config: AnalysisConfig) {
        self.completion.set_excludes(
            config.pipeline.config_root.clone(),
            config.pipeline.source_excludes.clone(),
        );
        self.db.set_config(config);
        self.sync_index_preprocessor();
        self.config_generation += 1;
        self.workspace = None;
        self.completion.clear();
    }

    /// Carry the installed `[workspace.preprocessor]` and include paths to the
    /// registered index inputs.
    fn sync_index_preprocessor(&mut self) {
        let config = self.db.config().clone();
        config.index.set_environment(&mut self.db, &config.pipeline);
    }

    /// Whether the tools must install a configuration for `root` before they
    /// answer: when no client installed one, when the files of the one the tools
    /// installed changed, or when the one a client installed is left with no
    /// editor attached. A configuration that an attached editor installed is never
    /// replaced here (see [`install_config`](Self::install_config)): it follows
    /// that editor's file events, which the tools cannot see.
    pub(crate) fn tool_config_state(&self, root: &Path) -> ToolConfigState {
        match &self.tool_config {
            _ if self.config_generation == 0 => ToolConfigState::Needed { generation: 0 },
            Some(ours) if ours.generation == self.config_generation => {
                if ours.stamps.is_current(root) {
                    ToolConfigState::Installed {
                        warnings: Arc::clone(&ours.warnings),
                    }
                } else {
                    ToolConfigState::Needed {
                        generation: self.config_generation,
                    }
                }
            }
            _ if self.editor_clients > 0 => ToolConfigState::Installed {
                warnings: Arc::default(),
            },
            _ => ToolConfigState::Needed {
                generation: self.config_generation,
            },
        }
    }

    /// Install a configuration that the tools resolved, unless a client installed
    /// one since [`tool_config_state`](Self::tool_config_state) answered
    /// `expected`.
    pub(crate) fn install_tool_config(
        &mut self,
        expected: u64,
        pipeline: PipelineConfig,
        stamps: Arc<ConfigStamps>,
        warnings: Vec<String>,
    ) {
        if self.config_generation != expected {
            return;
        }
        self.install_config(pipeline);
        self.tool_config = Some(ToolConfig {
            generation: self.config_generation,
            stamps,
            warnings: Arc::new(warnings),
        });
    }

    /// The index to compare with the disk, for the tools: none when a client
    /// watches the files of the workspace, because that client says when one
    /// changes. The caller stats the files with no lock held
    /// ([`IndexHandle::disk_states`]) and then calls
    /// [`bump_disk_changes`](Self::bump_disk_changes).
    pub(crate) fn disk_probe(&self) -> Option<Arc<crate::db::IndexHandle>> {
        (!self.files_watched()).then(|| Arc::clone(&self.db.config().index))
    }

    /// Bump the index inputs of `paths`, the files that changed on disk since they
    /// were read: no client of this session need send file events for the tools to
    /// see an edit.
    pub(crate) fn bump_disk_changes(&mut self, paths: &[PathBuf]) {
        let index = Arc::clone(&self.db.config().index);
        index.bump_changed(&mut self.db, paths);
    }

    /// Bump the schema revision, invalidating every buffer's diagnostics.
    pub fn bump_schema(&mut self) {
        let revision = self.schema.revision(&self.db).wrapping_add(1);
        self.schema.set_revision(&mut self.db).to(revision);
        self.workspace = None;
        self.completion.clear();
    }

    /// Check all protocol-aware internal invariants of this session.
    pub fn check_invariants(&self) -> Result<crate::invariants::InvariantReport, String> {
        crate::invariants::check_session(self)
    }

    pub(crate) fn check_buffer_tables(&self) -> Result<(), String> {
        for key in self.buffer_paths.keys() {
            if !self.buffers.contains_key(key) {
                return Err(format!(
                    "buffer_paths holds stale entry for closed buffer `{key}`"
                ));
            }
        }
        for key in self.buffers.keys() {
            if self.closed.contains_key(key) {
                return Err(format!("buffer `{key}` is in both open and closed maps"));
            }
        }
        Ok(())
    }
}

/// One session per workspace root, held in a map (KTD21).
///
/// A map rather than a wider field on one session: the language server reads only
/// the first workspace folder today and its own comment says nothing in it can hold
/// two, so multi-root is a question of how many sessions exist rather than how much
/// each one holds.
///
/// The keys are lexical, and that is enough because the roots reaching them are
/// already resolved: the handshake canonicalises before it names a root here. A
/// caller that reaches this map with a raw client spelling gets one session per
/// spelling, which is why [`canonical_root`] is the boundary rather than a habit.
#[derive(Default)]
pub struct Sessions {
    by_root: HashMap<PathBuf, Session>,
}

impl Sessions {
    pub fn new() -> Self {
        Sessions::default()
    }

    /// The session for `root`, creating it on first sight.
    ///
    /// Creating one allocates a database and reads nothing, so a client naming a
    /// root it never queries costs an empty session and no I/O.
    pub fn for_root(&mut self, root: impl AsRef<Path>) -> &mut Session {
        let key = normalize_lexically(root.as_ref());
        self.by_root
            .entry(key.clone())
            .or_insert_with(|| Session::new(&key))
    }

    /// The session for `root`, if one exists.
    pub fn get(&self, root: impl AsRef<Path>) -> Option<&Session> {
        self.by_root.get(&normalize_lexically(root.as_ref()))
    }

    /// The mutable session for `root`, if one exists.
    pub fn get_mut(&mut self, root: impl AsRef<Path>) -> Option<&mut Session> {
        self.by_root.get_mut(&normalize_lexically(root.as_ref()))
    }

    /// How many sessions exist. Two clients on one root must leave this at one.
    pub fn len(&self) -> usize {
        self.by_root.len()
    }

    pub fn is_empty(&self) -> bool {
        self.by_root.is_empty()
    }

    /// Every root with a session, sorted.
    pub fn roots(&self) -> Vec<&Path> {
        let mut roots: Vec<&Path> = self.by_root.keys().map(PathBuf::as_path).collect();
        roots.sort_unstable();
        roots
    }
}

/// The sessions, shared by every connected client.
///
/// # The locking rule
///
/// Hold the lock to **write** — open a buffer, install a configuration, bump a
/// revision — or to **clone a snapshot**. Never hold it across a query. That is the
/// same write-on-main / read-on-snapshot discipline the substrate already documents,
/// and here it is also what keeps one client's slow answer from stalling another: a
/// handler that clones a snapshot and releases the lock leaves every other client
/// free, while one that queries under the lock serialises the whole daemon.
///
/// A handler therefore receives this host rather than `&mut Sessions`, so the shape
/// of the borrow is visible in the handler itself.
///
/// # Which roots this host will serve
///
/// A host behind a socket serves exactly the root its daemon was bound to, recorded
/// by [`bind_root`](SessionHost::bind_root) and enforced at **every** entrance onto
/// that socket (R26): the `oxabl/handshake` method, and the LSP `initialize` an
/// editor sends instead. Without that bound, any connected client could name any
/// directory — a home directory, or the filesystem root — and drive a shared daemon
/// into a full pass over an unrelated tree, which every other client of that daemon
/// pays for in memory and latency. One entrance left unchecked is the whole rule
/// unenforced, because a client picks which door it knocks on.
///
/// An unbound host serves whatever root a client names. That is the in-process case
/// — the language server and the tests — where the caller and the client are the
/// same program and there is no untrusted spelling to constrain.
pub struct SessionHost {
    sessions: Arc<std::sync::Mutex<Sessions>>,
    /// The one root this host serves, once a listener has bound one.
    ///
    /// A `OnceLock` rather than a constructor argument so the listener that knows
    /// the root can bind a host it was handed, and so a second binding cannot widen
    /// what a running daemon accepts.
    bound_root: Arc<std::sync::OnceLock<PathBuf>>,
    /// The clients and background work that keep a daemon from exiting idle.
    activity: Arc<crate::idle::Activity>,
    /// What [`with_overrides`](SessionHost::with_overrides) set.
    overrides: Option<Arc<ConfigOverrides>>,
}

impl Clone for SessionHost {
    fn clone(&self) -> Self {
        SessionHost {
            sessions: Arc::clone(&self.sessions),
            bound_root: Arc::clone(&self.bound_root),
            activity: Arc::clone(&self.activity),
            overrides: self.overrides.clone(),
        }
    }
}

impl Default for SessionHost {
    fn default() -> Self {
        SessionHost::new()
    }
}

impl SessionHost {
    pub fn new() -> Self {
        SessionHost {
            sessions: Arc::new(std::sync::Mutex::new(Sessions::new())),
            bound_root: Arc::new(std::sync::OnceLock::new()),
            activity: Arc::default(),
            overrides: None,
        }
    }

    /// A host that resolves its configuration with `overrides`, not with the
    /// process environment. The seam of the tests that run a daemon in process.
    pub fn with_overrides(overrides: ConfigOverrides) -> Self {
        SessionHost {
            overrides: Some(Arc::new(overrides)),
            ..SessionHost::new()
        }
    }

    /// The overrides that a configuration resolution of this host takes.
    pub(crate) fn config_overrides(&self) -> Cow<'_, ConfigOverrides> {
        match &self.overrides {
            Some(overrides) => Cow::Borrowed(overrides),
            None => Cow::Owned(ConfigOverrides::from_environment()),
        }
    }

    /// The clients and background work of the daemon this host serves.
    pub fn activity(&self) -> &Arc<crate::idle::Activity> {
        &self.activity
    }

    /// Record the one workspace root this host serves (R26).
    ///
    /// Resolved here by [`canonical_root`] — the same function the handshake uses —
    /// rather than by the caller, so the bound root and the root a handshake
    /// resolves cannot drift apart. The first binding wins: a host already bound
    /// keeps the root it was started for.
    ///
    /// A root that does not resolve fails here rather than binding leniently. The
    /// lenient resolution would leave the daemon holding its root lock while every
    /// handshake compared a client's canonical root against a spelling no
    /// canonicalisation produces — so it would serve nobody, including a client
    /// naming its own root, and the only symptom would be a refusal that names two
    /// paths a reader cannot tell apart.
    pub fn bind_root(&self, root: impl AsRef<Path>) -> std::io::Result<()> {
        let root = canonical_root(root.as_ref())?;
        let _ = self.bound_root.set(root);
        Ok(())
    }

    /// The root this host is bound to, or `None` when it serves any root a client
    /// names.
    pub fn bound_root(&self) -> Option<&Path> {
        self.bound_root.get().map(PathBuf::as_path)
    }

    /// Run `body` with the sessions locked.
    ///
    /// Keep the body short: take what is needed and get out. Poisoning is recovered
    /// from rather than propagated — a handler that unwound while holding the lock
    /// has already had its request failed, and the sessions behind it are a cache of
    /// per-root state that a partial update leaves usable.
    pub fn with<T>(&self, body: impl FnOnce(&mut Sessions) -> T) -> T {
        debug_assert!(
            SNAPSHOTS_HELD.get() == 0,
            "a thread locks the sessions while it holds a database snapshot: \
             a write that waits for the snapshot holds that lock"
        );
        let mut sessions = self
            .sessions
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        body(&mut sessions)
    }
}

thread_local! {
    static SNAPSHOTS_HELD: Cell<u32> = const { Cell::new(0) };
}

/// Marks its thread as one that reads a database snapshot, while it lives.
/// [`SessionHost::with`] asserts that its caller has none: a write waits under
/// the lock of the host until every snapshot drops.
pub(crate) struct HeldSnapshot(PhantomData<*const ()>);

impl HeldSnapshot {
    pub(crate) fn mark() -> HeldSnapshot {
        SNAPSHOTS_HELD.set(SNAPSHOTS_HELD.get() + 1);
        HeldSnapshot(PhantomData)
    }
}

impl Drop for HeldSnapshot {
    fn drop(&mut self) {
        SNAPSHOTS_HELD.set(SNAPSHOTS_HELD.get() - 1);
    }
}

/// The outcome of one guarded analysis.
///
/// Both `Option`s carry one contract: `None` means **no trustworthy answer**, from
/// a cancellation or from a contained panic. Neither may be committed as an empty
/// result. The dependency half is not a bare `Vec` for exactly that reason — an
/// empty dependency set is a real answer (a file with no includes), and recording
/// it for a file that has includes stops the watcher from ever re-triggering it.
///
/// `panicked` is what separates the two ways of having no answer. A client cannot
/// tell them apart from the outside, but scheduling must: a cancelled computation
/// is worth re-running, a panicked one is not.
pub struct Analysis {
    pub diagnostics: Option<CollectedDiagnostics>,
    pub dependencies: Option<Vec<PathBuf>>,
    /// The `&IF` branches the buffer does not compile, from the same
    /// expansion as `diagnostics`; see [`crate::db::buffer_inactive_regions`].
    pub inactive_regions: Option<Vec<oxabl_ast::Span>>,
    pub panicked: bool,
}

/// Compute a buffer's diagnostics **and** its include dependencies under one
/// shared panic guard, degrading both together on a panic.
///
/// **The guard must span both calls.** The dependency query runs the same buffer
/// through salsa one line later, so a genuine panic in expansion just past a
/// diagnostics-only guard would still kill the worker.
///
/// Each query carries its own `salsa::Cancelled::catch` *inside* this guard: a
/// cancellation is a race to abandon, not a bug to contain, and letting one reach
/// `catch_panic` would report every concurrent edit as a panic.
///
/// Returning normally on a panic is the contract a worker relies on: its send sits
/// after this call, so a contained panic still produces a result and the request
/// never stalls waiting on one that never arrives.
///
/// `label` names the buffer in the report.
pub fn analyze_guarded(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
    label: &str,
) -> Analysis {
    let computed = catch_panic(|| {
        let diagnostics = compute_diagnostics(snapshot, buffer, schema);
        // Dependency paths come from the (now-warm) expansion memo.
        let dependencies = buffer_dependencies(snapshot, buffer);
        let inactive_regions = buffer_inactive_regions(snapshot, buffer);
        (diagnostics, dependencies, inactive_regions)
    });
    match computed {
        Ok((diagnostics, dependencies, inactive_regions)) => Analysis {
            diagnostics,
            dependencies,
            inactive_regions,
            panicked: false,
        },
        Err(panic) => {
            use std::io::Write as _;
            let _ = writeln!(
                std::io::stderr(),
                "oxabl: analysis panicked for {label}: {panic}"
            );
            Analysis {
                diagnostics: None,
                dependencies: None,
                inactive_regions: None,
                panicked: true,
            }
        }
    }
}

/// What a completed computation is worth.
///
/// Three arms rather than a boolean, because "do not publish this" splits into two
/// opposite follow-ups and collapsing them is the bug: dropping a cancelled result
/// leaves an untouched file showing pre-edit answers, and retrying a panicked one
/// spins at the debounce interval forever.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Disposition {
    /// Current and trustworthy. Publish it.
    Publish,
    /// Irrelevant now, and nothing will make it relevant. Drop it.
    Drop,
    /// Irrelevant now, but the question is still open. Re-arm the computation.
    Retry,
}

/// What a completed computation looks like from the receiving end.
///
/// The facts the decision turns on, and no more — so the decision can be tested
/// without standing up a database, a worker, or a client.
#[derive(Debug, Clone, Copy)]
pub struct CompletedWork {
    /// The buffer version the worker read, and the version the session now holds.
    /// `None` for the session's version means the buffer is closed.
    pub read_version: i32,
    pub current_version: Option<i32>,
    /// The configuration generation the worker read, and the session's current one.
    pub read_generation: u64,
    pub current_generation: u64,
    /// Whether the computation produced diagnostics at all.
    pub has_diagnostics: bool,
    /// Whether the absent answer came from a genuine panic rather than a
    /// cancellation.
    pub panicked: bool,
}

/// Decide what to do with a completed computation.
///
/// The order of the gates is deliberate and the never-retry rule threads through
/// all of them: a panic that happens to land under a superseded generation must not
/// collect the one retry the rule exists to prevent.
pub fn dispose(work: CompletedWork) -> Disposition {
    // 1. The buffer closed, or its text moved on. Nothing to publish and nothing
    //    to retry: a newer edit has its own computation coming.
    match work.current_version {
        None => return Disposition::Drop,
        Some(current) if current != work.read_version => return Disposition::Drop,
        Some(_) => {}
    }

    // 2. Computed under a configuration the user has since replaced. Publishing it
    //    would show one round of answers under the old rules. The text did not
    //    move, so nothing else would ever re-fire this buffer.
    if work.read_generation != work.current_generation {
        return retry_unless_panicked(work);
    }

    // 3. No answer. A cancellation is a race worth re-running; a panic is
    //    deterministic in the text and must fail this request only.
    if !work.has_diagnostics {
        return retry_unless_panicked(work);
    }

    Disposition::Publish
}

/// A superseded or absent answer is retried — unless a panic produced it.
fn retry_unless_panicked(work: CompletedWork) -> Disposition {
    if work.panicked {
        Disposition::Drop
    } else {
        Disposition::Retry
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_semantic::{IndexAnswer, IndexName};

    /// The parent `pkg.Mid` declares, per the `{&OPSYS}` its directives read.
    fn mid_parent(session: &Session) -> String {
        match crate::db::indexed_class_for_test(session.database(), "pkg.Mid") {
            IndexAnswer::Found(class) => class.inherits.as_ref().map_or_else(
                || "none".to_string(),
                |name: &IndexName| name.as_str().to_string(),
            ),
            _ => "unavailable".to_string(),
        }
    }

    fn write_file(path: &Path, text: &str) {
        std::fs::write(path, text).unwrap();
    }

    #[test]
    fn an_untouched_file_has_not_changed() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.p");
        write_file(&path, "MESSAGE 1.\n");
        let state = DiskState::capture(&path);
        assert!(!state.changed(&path));
        assert!(!state.differs(&path));
    }

    #[test]
    fn a_rename_over_the_file_that_keeps_length_and_mtime_is_a_change() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.p");
        let staged = directory.path().join("staged.p");
        write_file(&path, "MESSAGE 1.\n");
        let state = DiskState::capture(&path);
        // The same length and the same mtime: only the inode and the ctime differ.
        write_file(&staged, "MESSAGE 2.\n");
        let modified = std::fs::metadata(&path).unwrap().modified().unwrap();
        std::fs::File::options()
            .write(true)
            .open(&staged)
            .unwrap()
            .set_modified(modified)
            .unwrap();
        std::fs::rename(&staged, &path).unwrap();
        let after = std::fs::metadata(&path).unwrap();
        assert_eq!(after.len(), state.len);
        assert_eq!(after.modified().unwrap(), modified);
        assert!(state.changed(&path));
    }

    #[test]
    fn a_vanished_file_is_changed_and_a_missing_one_that_stays_missing_is_not() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.p");
        let missing = DiskState::capture(&path);
        assert!(missing.changed(&path), "changed counts a missing file");
        assert!(!missing.differs(&path), "a file missing then and now");
        write_file(&path, "MESSAGE 1.\n");
        assert!(missing.differs(&path));
        let present = DiskState::capture(&path);
        std::fs::remove_file(&path).unwrap();
        assert!(present.changed(&path));
        assert!(present.differs(&path));
    }

    #[test]
    fn a_write_that_keeps_the_length_is_a_change() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.p");
        write_file(&path, "MESSAGE 1.\n");
        let state = DiskState::capture(&path);
        std::thread::sleep(Duration::from_millis(20));
        write_file(&path, "MESSAGE 2.\n");
        assert!(state.changed(&path));
    }

    #[test]
    fn a_changed_preprocessor_environment_invalidates_the_indexed_facts() {
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/src/pkg/Mid.cls"),
            "&IF \"{&OPSYS}\" = \"WIN32\" &THEN\n\
             CLASS pkg.Mid INHERITS pkg.WinBase:\n\
             &ELSE\n\
             CLASS pkg.Mid INHERITS pkg.Base:\n\
             &ENDIF\n\
             END CLASS.\n",
        );
        let configured = |opsys: &str| {
            let mut pipeline = PipelineConfig {
                include_paths: vec![PathBuf::from("/src")],
                ..PipelineConfig::default()
            };
            pipeline.preprocessor.opsys = opsys.to_string();
            pipeline
        };
        let mut session = Session::new("/src");
        session.install_analysis_config(AnalysisConfig {
            fs: Arc::new(fs),
            pipeline: Arc::new(configured("UNIX")),
            ..AnalysisConfig::default()
        });
        assert_eq!(mid_parent(&session), "pkg.base");

        session.install_config(configured("WIN32"));
        assert_eq!(mid_parent(&session), "pkg.winbase");
    }

    #[test]
    fn a_reinstalled_config_carries_the_source_encoding_to_the_disk_filesystem() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("latin.i");
        std::fs::write(&file, b"/* caf\xe9 */").unwrap();
        let mut session = Session::new(dir.path());
        assert!(session.database().config().fs.read(&file).is_err());

        let pipeline = PipelineConfig {
            decoding: oxabl_workspace::SourceDecoding::new(
                oxabl_workspace::SourceEncoding::Windows1252,
                None,
            ),
            ..PipelineConfig::default()
        };
        session.install_config(pipeline);
        let text = session.database().config().fs.read(&file).unwrap();
        assert_eq!(&*text, "/* caf\u{e9} */");
    }

    /// A computation that is current and produced an answer.
    fn healthy() -> CompletedWork {
        CompletedWork {
            read_version: 7,
            current_version: Some(7),
            read_generation: 3,
            current_generation: 3,
            has_diagnostics: true,
            panicked: false,
        }
    }

    #[test]
    fn a_current_result_publishes() {
        assert_eq!(dispose(healthy()), Disposition::Publish);
    }

    #[test]
    fn a_closed_buffer_drops_its_result() {
        assert_eq!(
            dispose(CompletedWork {
                current_version: None,
                ..healthy()
            }),
            Disposition::Drop
        );
    }

    #[test]
    fn a_superseded_buffer_version_does_not_overwrite_a_newer_result() {
        assert_eq!(
            dispose(CompletedWork {
                current_version: Some(8),
                ..healthy()
            }),
            Disposition::Drop,
            "a newer edit has its own computation coming"
        );
    }

    #[test]
    fn a_superseded_config_generation_is_dropped_and_retried() {
        assert_eq!(
            dispose(CompletedWork {
                read_generation: 2,
                ..healthy()
            }),
            Disposition::Retry,
            "the text did not move, so nothing else would re-fire this buffer"
        );
    }

    #[test]
    fn a_cancelled_computation_re_arms() {
        assert_eq!(
            dispose(CompletedWork {
                has_diagnostics: false,
                ..healthy()
            }),
            Disposition::Retry,
            "salsa cancels every live snapshot, so this buffer may not have changed"
        );
    }

    #[test]
    fn a_genuine_panic_fails_one_request_and_is_never_retried() {
        assert_eq!(
            dispose(CompletedWork {
                has_diagnostics: false,
                panicked: true,
                ..healthy()
            }),
            Disposition::Drop,
            "a panic is deterministic in the text; retrying spins forever"
        );
    }

    /// The gate order matters: a panic under a superseded generation reaches the
    /// generation check first, and must still not be retried.
    #[test]
    fn a_panic_under_a_superseded_generation_is_still_never_retried() {
        assert_eq!(
            dispose(CompletedWork {
                read_generation: 2,
                has_diagnostics: false,
                panicked: true,
                ..healthy()
            }),
            Disposition::Drop
        );
    }
}
#[test]
fn workspace_progress_advances_and_completes() {
    let progress = WorkspaceProgress::default();
    progress.set_total(3);
    progress.advance();
    assert_eq!(progress.values(), (1, 3));
    progress.complete();
    assert_eq!(progress.values(), (3, 3));
}

/// A waiter parks on the running pass instead of polling for it.
///
/// The polling this replaced woke about a hundred times a second and took the
/// session lock on every wake — the same lock the running pass needs to install
/// its result, so waiting contended with the work being waited for. Asserted here
/// as the property that matters: a waiter makes no progress until the pass ends,
/// and then returns promptly.
///
/// Scoped to the primitive rather than driven through a slow workspace pass:
/// `build_workspace` constructs its filesystem inline, so there is no seam to park
/// a real pass on without adding one.
#[test]
fn a_waiter_parks_until_the_pass_finishes() {
    use std::sync::atomic::AtomicBool;
    use std::time::Duration;

    let progress = WorkspaceProgress::default();
    let returned = Arc::new(AtomicBool::new(false));

    let waiter = {
        let progress = progress.clone();
        let returned = Arc::clone(&returned);
        std::thread::spawn(move || {
            progress.wait_until_finished(Duration::from_secs(30));
            returned.store(true, Ordering::SeqCst);
        })
    };

    std::thread::sleep(Duration::from_millis(50));
    assert!(
        !returned.load(Ordering::SeqCst),
        "the waiter must stay parked while the pass runs"
    );

    progress.finish();
    waiter.join().expect("the waiter wakes and returns");
    assert!(returned.load(Ordering::SeqCst));
}

/// The signal fires however the pass ended, and a waiter that arrives after it is
/// not left parked for a wake that already happened.
#[test]
fn a_finished_pass_releases_a_late_waiter_immediately() {
    use std::time::Duration;

    let progress = WorkspaceProgress::default();
    // The failure path finishes without ever calling `complete`, so a waiter must
    // be released by `finish` alone. Missing that wake is a hang, which is worse
    // than the polling this replaced.
    progress.finish();

    // The limit of the waiter is longer than the wait of the test for it.
    let (returned, waited) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        progress.wait_until_finished(Duration::from_secs(3600));
        let _ = returned.send(());
    });
    waited
        .recv_timeout(Duration::from_secs(60))
        .expect("a waiter arriving after the signal must not block");
}

/// Only one caller can claim a pass, so the loser never starts a second one.
///
/// Reading the state and claiming it used to be two steps, and between them a
/// second caller could read "no pass running" and spawn a thread whose only work
/// was to wait for a result it then discarded.
#[test]
fn only_one_caller_can_claim_a_pass() {
    let mut session = Session::new("/proj");

    let first = session.claim_workspace_pass();
    assert!(first.is_some(), "the first caller claims the pass");
    assert!(
        session.claim_workspace_pass().is_none(),
        "a second caller must not start its own pass"
    );

    session.clear_workspace_progress(&first.expect("the claimed pass"));
    assert!(
        session.claim_workspace_pass().is_some(),
        "the slot is claimable again once the pass ends"
    );
}

/// A pass displaced while it ran must not retire the slot that replaced it.
///
/// A caller out of parks claims the slot from under a running pass on purpose, and
/// the displaced pass keeps going. If its ending nulls the slot unconditionally,
/// the slot the replacement holds disappears, and the next caller reads "no pass
/// running" and starts a second pass concurrent with the replacement — a whole
/// recursive workspace scan spent to reintroduce the race the slot exists to
/// prevent.
#[test]
fn a_displaced_pass_does_not_retire_the_slot_that_replaced_it() {
    let mut session = Session::new("/proj/alpha");

    let displaced = session.begin_workspace_pass();
    let replacement = session.begin_workspace_pass();
    assert!(
        !displaced.is_same_pass(&replacement),
        "displacing a pass installs a different progress handle"
    );

    // The displaced pass ends the way a superseded one does. That must leave the
    // replacement holding the slot.
    session.clear_workspace_progress(&displaced);
    assert!(
        session
            .workspace_progress()
            .is_some_and(|held| held.is_same_pass(&replacement)),
        "a displaced pass cleared the slot the replacement holds"
    );
    assert!(
        session.claim_workspace_pass().is_none(),
        "a later caller must still see a pass running"
    );

    session.clear_workspace_progress(&replacement);
    assert!(
        session.workspace_progress().is_none(),
        "the pass that holds the slot retires it"
    );
}
