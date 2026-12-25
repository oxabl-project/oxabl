//! Coarse salsa 0.28 substrate (KTD2) with the write-on-main / read-on-snapshot
//! threading discipline (KTD7).
//!
//! The graph over one *open buffer* is deliberately coarse — one input per open
//! file, two tracked queries — while the graph over the *workspace files it
//! references* is fine-grained, one input per referenced file:
//!
//! ```text
//! Buffer(text, path) ──▶ expanded_text ──▶ diagnostics ◀── SchemaHandle(revision)
//!                                              │
//!                                              ▼ (one edge per file consulted)
//!             IndexedFile(disk_revision) ──▶ indexed_facts ──▶ indexed_class
//!       IndexedInclude(disk_revision) ──┘                  │
//!                                                          ├─▶ indexed_class_members
//!                                                          ├─▶ indexed_program
//!                                                          └─▶ indexed_defines_shared
//! ```
//!
//! - [`Buffer`] — a per-file salsa input holding the open buffer's text and the
//!   path it is a buffer of.
//! - [`SchemaHandle`] — a salsa input carrying a bumpable revision; bumping it
//!   invalidates the diagnostics query so a `.df` change hot-reloads without a
//!   restart (R16) and without re-setting every buffer.
//! - `expanded_text` — the shared pipeline's **first phase**, preprocessing the
//!   buffer into an [`Expansion`]; memoized so an edit with byte-identical
//!   expansion cuts off `diagnostics` early.
//! - `diagnostics` — the shared pipeline's **second phase** over that expansion.
//! - [`IndexedFile`] — **one input per workspace file the index has been asked
//!   about**, and the reason a dependency edit invalidates its dependents and
//!   nobody else (KTD12, R10). Explicitly *not* the `SchemaHandle`: one global
//!   handle would invalidate every open buffer on any indexed-file change.
//! - `indexed_*` — the four seam questions as tracked functions, keyed per
//!   referenced file and per class or name, which is where R9's early cutoff
//!   comes from: editing a method body in a parent re-extracts that parent's
//!   facts, they compare equal, and the buffers that inherit from it never
//!   recompute.
//!
//! Salsa's dependency graph **is** the cross-file reverse-dependency index. The
//! server keeps a hand-rolled path map for include files because a changed `.i`
//! has to force the *expansion* to re-read, which is a re-trigger rather than an
//! invalidation; a changed workspace file needs no such map, because bumping its
//! one input is already precise. See `Server::handle_watched_files`.
//!
//! The two queries are the *only* orchestration left here: expanding, parsing,
//! analyzing, and linting all live in [`oxabl_pipeline`], which the CLI and the
//! browser drive through the same handle. This crate holds the pipeline, decides
//! *when* to run each phase, and renders the result.
//!
//! ## Why two phases and not one `run` (KTD2)
//!
//! [`LintPipeline::run`] would be shorter, and it is what the non-incremental
//! clients call — but it is wrong here twice over. The intermediate
//! [`Expansion`] is what [`buffer_dependencies`] reads for the watcher's
//! changed-include → buffer matching, and memoizing it is what gives salsa its
//! early cutoff: [`Expansion`] is `Clone + PartialEq + Eq` precisely so an edit
//! whose expanded text is byte-identical backdates and skips the expensive
//! parse/semantic/lint entirely. `run` is also *guarded*, and a `catch_panic`
//! inside the salsa call would swallow the [`salsa::Cancelled`] unwind — turning
//! "abandon this stale snapshot" into "this file failed to analyze" and
//! publishing stale diagnostics. [`LintPipeline::expand`] and
//! [`LintPipeline::collect`] are unguarded on purpose so this crate can layer
//! its own guard *outside* its cancellation catch (KTD6); see
//! [`crate::analyze_guarded`].
//!
//! The resolved [`PipelineConfig`], the filesystem, and the preprocess switch
//! are **not** salsa inputs — they are plain db configuration (R17). Changing
//! them requires re-triggering affected buffers, which the watcher does; the
//! schema *revision* handle is the one exception that auto-invalidates.
//!
//! ## Threading (KTD7)
//!
//! Writes (`set_*` on `&mut db`) run on the main loop. Each diagnostics
//! computation runs on a **cloned snapshot** (`db.clone()`) on a worker thread
//! and is wrapped in [`salsa::Cancelled::catch`]: a concurrent write on the
//! main thread cancels in-flight snapshot reads via a `Cancelled` unwind, which
//! [`compute_diagnostics`] swallows. [`buffer_dependencies`] carries its own
//! catch for the same reason — every entry point that reads a snapshot needs
//! one, or a cancellation escapes as a panic. Version tag-and-discard in the
//! debounce layer (U6) is the primary correctness mechanism.
//!
//! Cancellation is **not** free on top of it: salsa flags every live snapshot,
//! not just the one whose buffer was written, so an edit in one file cancels
//! every other file's in-flight computation. A cancelled computation is
//! *abandoned work on a buffer that may not have changed at all*, so the server
//! re-arms that buffer's debounce timer when a cancelled result arrives
//! (`crate::Server::handle_result`) — dropping it would leave the untouched
//! file displaying pre-edit diagnostics until the user typed in it.
//!
//! **Those two are still the only snapshot-reading entry points.** The index
//! queries are reached exclusively from *inside* `diagnostics` — that nesting is
//! what forms the dependency edges in the first place — so they are covered by
//! `compute_diagnostics`'s catch and must not carry one of their own: a catch
//! inside a lookup would turn a cancelled recompute into `NotFound` and publish a
//! buffer with its cross-file names silently unresolved. The two `#[cfg(test)]`
//! helpers below read a snapshot without a catch because they run on the main
//! database with no concurrent writer; anything `pub` would take on the
//! obligation, which is why neither is.

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::{Arc, RwLock};

use oxabl_analyze::CollectedDiagnostics;
use oxabl_common::test_tally;
use oxabl_index::hierarchy::{ClassFile, ClassFiles, LookupMemo, SubtypeIndex};
use oxabl_index::search::{self, NameKind};
use oxabl_index::{FileFacts, IncludeContext, index_file_at, program_signatures_at};
use oxabl_pipeline::{
    ExpandedUnit, Expansion, FactsWanted, HintKinds, InlayHint, LintPipeline, NavigationModel,
    PipelineConfig, RawUnit, SearchOutlines, TransactionView,
};
use oxabl_semantic::{
    ClassDescriptor, ClassMembers, IndexAnswer, IndexName, IndexRevision, IndexedFileId,
    LocateKind, Located, WorkspaceIndex,
};
use oxabl_workspace::{FileSystem, PreprocessorConfig, RealFileSystem};
use salsa::{Setter, Storage};

/// The root buffer's file id, re-exported from its single owner (KTD12).
///
/// Each open file is analyzed independently (no cross-file salsa), and the
/// preprocessor assigns include file ids starting at `root + 1`, so a fixed root
/// of 1 never collides with an include. This crate used to declare its own
/// `FileId::new(1)` that happened to agree with the umbrella's; the pipeline now
/// owns the constant and both point here.
pub use oxabl_pipeline::ROOT_FILE_ID;

use crate::session::HeldSnapshot;

/// Per-file salsa input: the open buffer's current text, and the path it is a
/// buffer *of*.
///
/// The path never changes for the life of the input — a rename closes one
/// document and opens another — so reading it inside a query costs a dependency
/// edge that can never fire. It is here rather than in a side map because the
/// one place that needs it is the query: cross-file resolution has to know which
/// file it is analysing so that file can be excluded from its own lookups, and a
/// buffer is the unsaved text while the index answers from disk (see
/// [`SnapshotIndex`]).
///
/// `None` for a document whose URI is not a `file:` path — the server keeps
/// serving it, with no self-exclusion to apply.
#[salsa::input]
pub struct Buffer {
    #[returns(ref)]
    pub text: String,
    #[returns(ref)]
    pub path: Option<PathBuf>,
}

/// Per-file salsa input for **one file the cross-file index has been asked
/// about** (KTD12).
///
/// This is what makes a dependency edit invalidate its dependents at per-file
/// granularity (R10). The alternative — reusing the single [`SchemaHandle`]
/// revision every buffer's query already reads — would invalidate *every* open
/// buffer whenever *any* indexed file changed, which is the opposite of the
/// early cutoff R9 asks for.
///
/// - `path` and `index_id` are immutable: assigned when the file is first
///   registered and never touched again.
/// - `disk_revision` is the invalidation handle. The facts query reads it and
///   then reads the file through the configured [`FileSystem`] — the same
///   revision-handle-plus-untracked-read shape [`SchemaHandle`] uses, and for the
///   same reason: the *content* is not something the server can hand salsa, since
///   the server does not know a file is interesting until a lookup reaches it.
///   Bumping it (from [`IndexHandle::bump`]) is therefore the whole invalidation
///   protocol.
#[salsa::input]
pub struct IndexedFile {
    #[returns(ref)]
    pub path: PathBuf,
    /// The identity this file answers under, in the *index's* id space.
    pub index_id: u32,
    /// Bumped when the watcher reports this file changed on disk.
    pub disk_revision: u32,
}

/// Per-file salsa input for **one include file an indexed file's facts were read
/// through**.
///
/// A file whose declaration only exists after its includes are expanded is
/// indexed through them, so an edit to one of them must invalidate its facts.
/// Kept apart from [`IndexedFile`] because an include is no workspace file: it
/// has no index id, and the `SHARED`-producer scan must never index it as one.
/// `disk_revision` is bumped by [`IndexHandle::bump`], exactly as for an
/// [`IndexedFile`].
#[salsa::input]
pub struct IndexedInclude {
    #[returns(ref)]
    pub path: PathBuf,
    pub disk_revision: u32,
}

/// The environment every indexed file is expanded under: the predefined names
/// its directives read, and the paths its includes are found on.
///
/// One input shared by all [`IndexedFile`]s rather than a copy on each: a copy
/// is taken from whichever snapshot registers the file, and a worker on an old
/// snapshot would store an old `[workspace.preprocessor]` for good. Read by
/// [`indexed_facts`], so a changed value invalidates exactly the facts that
/// depended on it.
#[salsa::input]
pub struct IndexEnvironment {
    #[returns(ref)]
    pub preprocessor: PreprocessorConfig,
    #[returns(ref)]
    pub include_paths: Vec<PathBuf>,
    #[returns(ref)]
    pub root_relative_include_paths: Vec<PathBuf>,
}

/// Salsa input carrying a monotonically-bumped schema revision. The diagnostics
/// query reads it so bumping it (on a `.df` change) invalidates and recomputes
/// live (R16). The schema *value* itself is db configuration, not a salsa field.
#[salsa::input]
pub struct SchemaHandle {
    pub revision: u32,
}

/// The cross-file index's handle: the path → [`IndexedFile`] registry, and the
/// disk revision each of those inputs is currently set to.
///
/// # Why this and not an `Arc<dyn WorkspaceIndex>`
///
/// KTD8 asks for an `Arc`-shaped index handle in [`AnalysisConfig`], because the
/// configuration is cloned on every debounced recompute and `fs` and `pipeline`
/// are already `Arc` so that clone stays a pointer bump. This is that handle. It
/// is not the trait object itself, and it cannot be: answering a query means
/// *calling* tracked functions, so the answering value has to borrow a database
/// handle — and salsa deliberately makes a database `Send` but not `Sync`. So the
/// long-lived, shared, cloned-per-recompute part is this registry, and the
/// borrowing `SnapshotIndex` view is built inside the query that uses it.
///
/// # Why the registry survives a configuration change
///
/// The inputs live in the database; this map is the only way back to them. A
/// re-resolved configuration (an `oxabl.toml` or `.df` change) installs a fresh
/// [`AnalysisConfig`], and it must carry the *same* handle forward — a new one
/// would orphan every input, so a later disk change would find nothing to bump
/// and dependents would silently keep stale answers. See
/// `Server::install_config`.
#[derive(Default)]
pub struct IndexHandle {
    /// Interior mutability because registration happens *inside* a query, which
    /// holds only `&self` on the whole configuration.
    ///
    /// Not a hot-path lock: it is taken once per cross-file name that resolves to
    /// a path, not per token or per node, and only the first time each file is
    /// seen does it take the write side for a real insert. Poisoning is recovered
    /// from rather than propagated, for the same reason `oxabl_index`'s batch memo
    /// does it — a `salsa::Cancelled` travels as a panic payload, and a cancelled
    /// lookup must not leave the index permanently unusable.
    registry: RwLock<Registry>,
}

#[derive(Default)]
struct Registry {
    by_path: HashMap<PathBuf, Registered>,
    /// Indexed files in `index_id - 1` order for O(1) lookup by [`IndexedFileId`].
    by_id: Vec<IndexedFile>,
    /// The include files some indexed file's facts were read through, and the
    /// revision each input is set to.
    includes: HashMap<PathBuf, IncludeEntry>,
    /// Created once, by whichever of registration and [`IndexHandle::set_environment`]
    /// comes first; the main loop's sync reconciles its value either way.
    environment: Option<IndexEnvironment>,
    /// Ids are minted from 1 so a zero never reads as a real file in a dump,
    /// matching the batch index.
    next_id: u32,
}

/// One registered file: its salsa input, and the revision that input is set to.
///
/// The revision is mirrored here rather than read back from the database, so
/// bumping needs no database read at all — which keeps the watcher path off the
/// query graph entirely.
#[derive(Clone)]
struct Registered {
    input: IndexedFile,
    /// Mirrored for the same reason: the `SHARED`-producer scan needs every
    /// registered file's id, and reading them back one field at a time would put
    /// a database read on a path that has no snapshot to read from.
    index_id: u32,
    disk_revision: u32,
    /// The file as it was before it was first read, or last invalidated, for
    /// [`IndexHandle::disk_states`].
    stamp: crate::session::DiskState,
}

/// One include file: its salsa input, the revision that input is set to, and the
/// file as it was before it was first read or last invalidated.
struct IncludeEntry {
    input: IndexedInclude,
    revision: u32,
    stamp: crate::session::DiskState,
}

/// The paths in `states` whose file on disk differs from the state it was read in,
/// each once. A `stat` for each entry: call it with no lock held.
pub(crate) fn changed_on_disk(states: &[(PathBuf, crate::session::DiskState)]) -> Vec<PathBuf> {
    let mut changed: Vec<PathBuf> = states
        .iter()
        .filter(|(path, state)| state.differs(path))
        .map(|(path, _)| path.clone())
        .collect();
    changed.sort();
    changed.dedup();
    changed
}

impl IndexHandle {
    /// An empty registry. Nothing is read, and no file is known, until a lookup
    /// reaches one (R6).
    pub fn new() -> Self {
        IndexHandle::default()
    }

    /// The registry, recovering from poisoning — see the `registry` field.
    fn registry(&self) -> std::sync::RwLockWriteGuard<'_, Registry> {
        self.registry
            .write()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// The input for `path`, registering it on first sight.
    ///
    /// # Why an input may be created from inside a query
    ///
    /// Creating a salsa *input* allocates a value and nothing else: it does not
    /// bump the revision, does not cancel snapshots, and needs only `&db` (unlike
    /// `set_*`, which needs `&mut`). That is what makes lazy registration possible
    /// at all, and lazy registration is what R6 requires — the server cannot know
    /// which files matter without scanning the workspace, and a scan is exactly
    /// what "resolution proceeds outward from what was asked for" forbids.
    ///
    /// The map is what keeps the identity stable across re-executions: a query
    /// that runs again finds the entry rather than minting a second input for one
    /// file. Keyed on the *lexically normalized* path, for the same reason the
    /// batch memo is — two spellings of one file must not become two ids, or the
    /// exclusion check and the `SHARED`-producer scan both start lying.
    fn file_for(&self, db: &dyn AblDatabase, path: &Path) -> IndexedFile {
        let key = search::normalize_lexically(path);
        let mut registry = self.registry();
        if let Some(hit) = registry.by_path.get(&key) {
            return hit.input;
        }
        registry.next_id += 1;
        let index_id = registry.next_id;
        let input = IndexedFile::new(db, path.to_path_buf(), index_id, 0);
        debug_assert_eq!(registry.by_id.len() + 1, index_id as usize);
        registry.by_id.push(input);
        registry.by_path.insert(
            key.clone(),
            Registered {
                input,
                index_id,
                disk_revision: 0,
                stamp: crate::session::DiskState::capture(&key),
            },
        );
        input
    }

    /// The input for the include file at `path`, registering it on first sight.
    ///
    /// Created from inside [`indexed_facts`], for the reason
    /// [`file_for`](Self::file_for) gives.
    fn include_for(&self, db: &dyn AblDatabase, path: &Path) -> IndexedInclude {
        let key = search::normalize_lexically(path);
        let mut registry = self.registry();
        if let Some(entry) = registry.includes.get(&key) {
            return entry.input;
        }
        let input = IndexedInclude::new(db, key.clone(), 0);
        let stamp = crate::session::DiskState::capture(&key);
        registry.includes.insert(
            key,
            IncludeEntry {
                input,
                revision: 0,
                stamp,
            },
        );
        input
    }

    /// Every registered file, as `(input, id)` pairs.
    ///
    /// Snapshotted out from under the lock so the caller can run tracked queries
    /// without holding it — a query may unwind on cancellation, and unwinding
    /// through a held write guard is what poisons the lock.
    pub(crate) fn registered(&self) -> Vec<(IndexedFile, IndexedFileId)> {
        self.registry()
            .by_path
            .values()
            .map(|r| (r.input, IndexedFileId::new(r.index_id)))
            .collect()
    }

    /// Look up a single registered file by its [`IndexedFileId`] in O(1).
    pub(crate) fn file_by_id(&self, id: IndexedFileId) -> Option<IndexedFile> {
        let index = usize::try_from(id.raw().checked_sub(1)?).ok()?;
        let guard = self
            .registry
            .read()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        guard.by_id.get(index).copied()
    }

    /// Whether a lookup reached `path`, as an indexed file or as an include
    /// some indexed file was read through: the files [`bump`](Self::bump) acts on.
    pub fn has_read(&self, path: &Path) -> bool {
        let key = search::normalize_lexically(path);
        let registry = self.registry();
        registry.by_path.contains_key(&key) || registry.includes.contains_key(&key)
    }

    /// Bump the disk revision of the inputs for `path`, invalidating exactly the
    /// queries that read that file — and nothing else (R10).
    ///
    /// `path` may be an indexed file, an include some indexed file was read
    /// through, or both. Returns `false` when it is neither, which is the common
    /// case and a genuine early-out: a file no lookup has ever reached cannot be
    /// any buffer's dependency, so there is nothing to invalidate and no buffer to
    /// re-run.
    pub fn bump(&self, db: &mut AnalysisDatabase, path: &Path) -> bool {
        let key = search::normalize_lexically(path);
        let mut registry = self.registry();
        let file = registry.by_path.get_mut(&key).map(|entry| {
            entry.disk_revision = entry.disk_revision.wrapping_add(1);
            entry.stamp = crate::session::DiskState::capture(&key);
            (entry.input, entry.disk_revision)
        });
        let include = registry.includes.get_mut(&key).map(|entry| {
            entry.revision = entry.revision.wrapping_add(1);
            entry.stamp = crate::session::DiskState::capture(&key);
            (entry.input, entry.revision)
        });
        // The guard is dropped before the write: `set_*` waits for outstanding
        // snapshots to drop, and a worker thread blocked on this very lock while
        // holding a snapshot would deadlock.
        drop(registry);
        if let Some((input, revision)) = file {
            input.set_disk_revision(db).to(revision);
        }
        if let Some((input, revision)) = include {
            input.set_disk_revision(db).to(revision);
        }
        file.is_some() || include.is_some()
    }

    /// The state of each registered file and include as it was read, for a session
    /// whose clients send no file events: [`changed_on_disk`] compares them with
    /// the disk.
    ///
    /// Copied out under the registry lock, so the caller runs its `stat` calls
    /// with no lock held: a workspace has tens of thousands of entries.
    pub(crate) fn disk_states(&self) -> Vec<(PathBuf, crate::session::DiskState)> {
        let registry = self.registry();
        registry
            .by_path
            .iter()
            .map(|(path, entry)| (path.clone(), entry.stamp))
            .chain(
                registry
                    .includes
                    .iter()
                    .map(|(path, entry)| (path.clone(), entry.stamp)),
            )
            .collect()
    }

    /// Bump each of `paths`, which [`changed_on_disk`] found different: a write,
    /// so call it on the owning thread. Returns whether any was registered.
    pub(crate) fn bump_changed(&self, db: &mut AnalysisDatabase, paths: &[PathBuf]) -> bool {
        let mut any = false;
        for path in paths {
            any |= self.bump(db, path);
        }
        any
    }

    /// The shared environment input, created from the snapshot's configuration if
    /// the main loop has not installed one yet.
    ///
    /// A value created here from an old snapshot is corrected by the next
    /// [`set_environment`](Self::set_environment), whose setter cancels that
    /// snapshot.
    fn environment(&self, db: &dyn AblDatabase) -> IndexEnvironment {
        *self.registry().environment.get_or_insert_with(|| {
            let pipeline = &db.config().pipeline;
            IndexEnvironment::new(
                db,
                pipeline.preprocessor.clone(),
                pipeline.include_paths.clone(),
                pipeline.root_relative_include_paths.clone(),
            )
        })
    }

    /// Install the preprocessor configuration and include paths of `pipeline` as
    /// the environment of every indexed file, invalidating the facts of the files
    /// that read a different one.
    ///
    /// Call after the configuration is replaced. Always reconciles the one
    /// shared input, so no registration order leaves a stale value behind.
    pub fn set_environment(&self, db: &mut AnalysisDatabase, pipeline: &PipelineConfig) {
        let mut registry = self.registry();
        let Some(input) = registry.environment else {
            registry.environment = Some(IndexEnvironment::new(
                &*db,
                pipeline.preprocessor.clone(),
                pipeline.include_paths.clone(),
                pipeline.root_relative_include_paths.clone(),
            ));
            return;
        };
        // Dropped before the write, as in `bump`: `set_*` waits for snapshots.
        drop(registry);
        if *input.preprocessor(&*db) != pipeline.preprocessor {
            input.set_preprocessor(db).to(pipeline.preprocessor.clone());
        }
        if *input.include_paths(&*db) != pipeline.include_paths {
            input
                .set_include_paths(db)
                .to(pipeline.include_paths.clone());
        }
        if *input.root_relative_include_paths(&*db) != pipeline.root_relative_include_paths {
            input
                .set_root_relative_include_paths(db)
                .to(pipeline.root_relative_include_paths.clone());
        }
    }

    /// Whether `path` has been registered — i.e. whether any lookup has ever
    /// reached it.
    pub fn knows(&self, path: &Path) -> bool {
        let key = search::normalize_lexically(path);
        self.registry().by_path.contains_key(&key)
    }
}

/// Non-salsa db configuration shared by every query on a snapshot.
///
/// The resolved [`PipelineConfig`] — include paths, lint severities, style, and
/// the schema, all from **one** read of `oxabl.toml` (KTD3) — sits behind an
/// `Arc` for two reasons that both matter on the interactive path: cloning a
/// snapshot per debounced recompute is a pointer bump rather than a `Schema`
/// clone, and replacing the configuration on a watcher event is a pointer swap.
///
/// The two fields beside it are exactly what `PipelineConfig` deliberately does
/// not own: the filesystem include reads go through, and whether to preprocess
/// at all.
#[derive(Clone)]
pub struct AnalysisConfig {
    /// Filesystem used to read include files (real disk for the live server).
    pub fs: Arc<dyn FileSystem>,
    /// The one resolved configuration every phase runs under.
    pub pipeline: Arc<PipelineConfig>,
    /// Whether to run the preprocessor (always `true` for the live server, R6;
    /// the threading tests turn it off to isolate the substrate).
    pub preprocess: bool,
    /// The cross-file index's per-file input registry (KTD8). `Arc` for exactly
    /// the reason the two fields above are: this is cloned per debounced
    /// recompute, and it must be the *same* registry across configuration
    /// changes — see [`IndexHandle`].
    pub index: Arc<IndexHandle>,
}

impl Default for AnalysisConfig {
    fn default() -> Self {
        AnalysisConfig {
            fs: Arc::new(RealFileSystem),
            pipeline: Arc::new(PipelineConfig::default()),
            preprocess: true,
            index: Arc::new(IndexHandle::new()),
        }
    }
}

impl AnalysisConfig {
    /// The shared lint pipeline for this configuration.
    ///
    /// Built per query rather than stored, and that is the cheap direction:
    /// [`LintPipeline`] *borrows* its config and its filesystem, so this is two
    /// pointers and a bool — no `Schema` clone, no per-run allocation on the
    /// keystroke path (the 50ms interactivity budget, R14).
    pub fn lint_pipeline(&self) -> LintPipeline<'_> {
        // The language server shows the inactive `&IF` branches of this expansion.
        LintPipeline::new(&self.pipeline, &*self.fs)
            .with_preprocess(self.preprocess)
            .with_branch_tracking(true)
            .with_deferred_class_listing()
    }
}

/// Access to the non-salsa configuration from inside a query.
pub trait HasConfig {
    fn config(&self) -> &AnalysisConfig;
}

/// The database trait tracked queries are written against.
#[salsa::db]
pub trait AblDatabase: HasConfig + salsa::Database {}

#[salsa::db]
impl<T: HasConfig + salsa::Database> AblDatabase for T {}

/// The concrete analysis database. Cloning it produces a salsa snapshot that
/// shares memoized state for reads (KTD7).
#[salsa::db]
#[derive(Clone)]
pub struct AnalysisDatabase {
    storage: Storage<Self>,
    config: AnalysisConfig,
}

impl AnalysisDatabase {
    /// Create a database with the given configuration.
    pub fn new(config: AnalysisConfig) -> Self {
        AnalysisDatabase {
            storage: Storage::default(),
            config,
        }
    }

    /// Replace the non-salsa configuration (include paths, schema value, lint
    /// severities, …). Callers must re-trigger affected buffers afterwards
    /// (bump their input) so memoized results recompute (R17).
    pub fn set_config(&mut self, config: AnalysisConfig) {
        self.config = config;
    }

    /// Read the current configuration.
    pub fn config(&self) -> &AnalysisConfig {
        &self.config
    }

    /// A database that records the `Debug` rendering of every query salsa
    /// actually **executes**, so a test can assert an early cutoff rather than
    /// merely assert that two results happen to be equal (KTD2).
    ///
    /// Test-only, and deliberately not part of the public surface: the live
    /// server has no use for an event sink, and adding one would put a callback
    /// on the hottest path in the product.
    #[cfg(test)]
    pub(crate) fn recording(
        config: AnalysisConfig,
        executed: Arc<std::sync::Mutex<Vec<String>>>,
    ) -> Self {
        let sink = move |event: salsa::Event| {
            if let salsa::EventKind::WillExecute { database_key } = event.kind {
                executed.lock().unwrap().push(format!("{database_key:?}"));
            }
        };
        AnalysisDatabase {
            storage: Storage::new(Some(Box::new(sink))),
            config,
        }
    }

    /// A database that counts the checks for a pending write. Test-only, as
    /// [`recording`](Self::recording).
    #[cfg(test)]
    pub(crate) fn counting_checks(
        config: AnalysisConfig,
        checks: Arc<std::sync::atomic::AtomicUsize>,
    ) -> Self {
        let sink = move |event: salsa::Event| {
            if matches!(event.kind, salsa::EventKind::WillCheckCancellation) {
                checks.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            }
        };
        AnalysisDatabase {
            storage: Storage::new(Some(Box::new(sink))),
            config,
        }
    }
}

impl HasConfig for AnalysisDatabase {
    fn config(&self) -> &AnalysisConfig {
        &self.config
    }
}

#[salsa::db]
impl salsa::Database for AnalysisDatabase {}

// ---------------------------------------------------------------------------
// The cross-file index, backed by the incremental machinery
// ---------------------------------------------------------------------------

/// The generation this backend reports.
///
/// A constant, and deliberately so. [`IndexRevision`] exists for a consumer
/// holding results across an index *rebuild*, which is a batch cache's whole
/// staleness story — and it is the wrong mechanism here: this backend never
/// rebuilds, it invalidates per file, and a counter bumped on every disk change
/// would be a second global handle read by every buffer, which is exactly what
/// KTD12 removed. Salsa is the staleness mechanism; the number only has to say
/// "an index is present", which is what [`IndexRevision::ABSENT`] is the absence
/// of.
const SALSA_INDEX_REVISION: IndexRevision = IndexRevision::new(1);

/// The facts one indexed file contributes, memoized per file (R8, R10).
///
/// Reading `disk_revision` first is the dependency edge that makes an edit to
/// this file invalidate every buffer that consulted it — and only those buffers.
/// The file's *content* is then read through the configured filesystem, which is
/// an untracked read gated by that revision: the server cannot supply the content
/// as an input because it does not know a file is interesting until a lookup
/// reaches it.
///
/// Extraction is [`oxabl_index::index_file`] — the same routine the batch cache
/// calls. Only the memoization differs (KTD2), which is what makes "every client
/// resolves identically" structural rather than documented.
///
/// Unguarded, like every query here: a `salsa::Cancelled` travels as a panic
/// payload and must reach the entry point's catch.
#[salsa::tracked(returns(clone))]
fn indexed_facts(db: &dyn AblDatabase, file: IndexedFile) -> Arc<FileFacts> {
    // Establish the dependency edge on this file's disk revision *first*. Every
    // answer below is derived from it, and it is the whole invalidation protocol
    // (R10) — so it is read unconditionally, including on the unreadable-file path.
    let _revision = file.disk_revision(db);
    let environment = db.config().index.environment(db);
    let id = IndexedFileId::new(*file.index_id(db));
    let path = file.path(db);
    let Ok(source) = db.config().fs.read(path) else {
        // Located but unreadable is *knowably unusable*, which the seam spells
        // `NotFound` — not an error, and remembered so the read is not retried on
        // every reference until the file changes.
        return Arc::new(FileFacts::unparseable(id));
    };
    // The injection seam, ahead of the expensive work, and keyed on the
    // *referenced* file's text — so the test drives it by putting the marker in a
    // sibling file, not in the buffer.
    oxabl_common::panic_if_injected(oxabl_common::panic_sites::LSP_INDEX, &source);
    // Cooperative cancellation checkpoint (KTD7), in the same position as the one
    // in `diagnostics`: after the cheap read, before the parse. A concurrent
    // main-thread write has already made this answer irrelevant.
    db.unwind_if_revision_cancelled();
    let config = db.config();
    let includes = IncludeContext {
        fs: &*config.fs,
        include_paths: environment.include_paths(db),
        root_relative_paths: environment.root_relative_include_paths(db),
        predefined: environment.preprocessor(db),
    };
    let (facts, read) = index_file_at(id, path, &source, &includes);
    // The includes are read untracked, like the file itself, so each one's
    // revision is the edge that makes an edit to it re-extract these facts.
    for path in read {
        let _revision = config.index.include_for(db, &path).disk_revision(db);
    }
    Arc::new(facts)
}

/// One class's descriptor, keyed per file **and per class** (R9).
///
/// The per-class key is what buys early cutoff: [`indexed_facts`] re-executes
/// whenever its file's revision moves, but an equal `FileFacts` backdates, so an
/// edit that leaves this class's header alone stops here rather than reaching the
/// buffers that inherit from it.
#[salsa::tracked(returns(clone))]
fn indexed_class(
    db: &dyn AblDatabase,
    file: IndexedFile,
    name: IndexName,
) -> IndexAnswer<Arc<ClassDescriptor>> {
    // A located file that does not visibly declare the class is `Unusable`, not
    // `NotFound` — exactly as in the batch cache, and for the reason spelled out
    // there: the declaration may be behind an `{include}` that could not be read,
    // so "no file declares it" would be a false claim about a file that exists.
    let facts = indexed_facts(db, file);
    match facts.class(&name) {
        Some(class) => IndexAnswer::Found(Arc::clone(&class.descriptor)),
        None => IndexAnswer::Unusable,
    }
}

/// One class's own member list, keyed per file and per class.
///
/// A separate query from [`indexed_class`] rather than a projection of it,
/// because they invalidate independently: adding a member changes this answer and
/// not the descriptor, and changing `INHERITS` changes the descriptor and not
/// this. Both read the same `indexed_facts` memo, so the consumer's
/// descriptor-then-members pair still costs one extraction.
#[salsa::tracked(returns(clone))]
fn indexed_class_members(
    db: &dyn AblDatabase,
    file: IndexedFile,
    name: IndexName,
) -> IndexAnswer<Arc<ClassMembers>> {
    let facts = indexed_facts(db, file);
    match facts.class(&name) {
        Some(class) => IndexAnswer::Found(Arc::clone(&class.members)),
        None => IndexAnswer::Unusable,
    }
}

/// The parameter lists of one file, memoized per file and read on the first
/// question about them: a buffer whose rules ask none never reads the file for
/// them.
///
/// Reads the file and its includes the way [`indexed_facts`] does, and registers
/// each include's revision, so an edit to the file or to an include re-reads the
/// lists. An equal result backdates, so a body edit that leaves the parameters
/// alone stops here.
#[salsa::tracked(returns(clone))]
fn indexed_signatures(
    db: &dyn AblDatabase,
    file: IndexedFile,
) -> Option<Arc<oxabl_semantic::ProgramSignatures>> {
    let _revision = file.disk_revision(db);
    let environment = db.config().index.environment(db);
    let path = file.path(db);
    let source = db.config().fs.read(path).ok()?;
    db.unwind_if_revision_cancelled();
    let config = db.config();
    let includes = IncludeContext {
        fs: &*config.fs,
        include_paths: environment.include_paths(db),
        root_relative_paths: environment.root_relative_include_paths(db),
        predefined: environment.preprocessor(db),
    };
    let (signatures, read) = program_signatures_at(path, &source, &includes);
    for path in read {
        let _revision = config.index.include_for(db, &path).disk_revision(db);
    }
    signatures.map(Arc::new)
}

/// Whether a located file is usable as a `RUN` target, keyed per file.
///
/// A broken file answers `Unusable` — located, and oxabl could not read it, which
/// is a fact about oxabl rather than about the workspace.
#[salsa::tracked(returns(clone))]
fn indexed_program(db: &dyn AblDatabase, file: IndexedFile) -> IndexAnswer<IndexedFileId> {
    let facts = indexed_facts(db, file);
    if facts.parsed {
        IndexAnswer::Found(facts.file)
    } else {
        IndexAnswer::Unusable
    }
}

/// Whether one file produces a named `SHARED` definition, keyed per file and per
/// name.
///
/// Per name rather than "hand back the whole list", so the producer scan over the
/// registry gets early cutoff per pair: an edit elsewhere in a producing file
/// leaves every consumer's answer backdated.
#[salsa::tracked(returns(clone))]
fn indexed_defines_shared(db: &dyn AblDatabase, file: IndexedFile, name: IndexName) -> bool {
    indexed_facts(db, file).defines_shared(&name)
}

/// Locate `name` on the configured search paths, falling back to a
/// case-insensitive search when the workspace asked for one.
///
/// A lookup from a buffer whose base directory is `base` searches its
/// root-relative paths first.
fn find_path(
    config: &AnalysisConfig,
    base: Option<&Path>,
    name: &IndexName,
    kind: NameKind,
) -> IndexAnswer<PathBuf> {
    let pipeline = &config.pipeline;
    let paths = pipeline.include_paths_from(base);
    let answer = search::find_name_with(&*config.fs, &paths, name, kind, &pipeline.run_extensions);
    if pipeline.case_insensitive_lookup && answer == IndexAnswer::NotFound {
        return search::find_name_ignoring_case(
            &*config.fs,
            &paths,
            name,
            kind,
            &pipeline.run_extensions,
        );
    }
    answer
}

/// The [`WorkspaceIndex`] the language server answers from: the shared questions,
/// the shared search, and the shared extraction — memoized by salsa, per file.
///
/// Built *inside* the query that uses it and thrown away with it, because it
/// borrows the database handle. That is also why the trait is not `Send + Sync`:
/// salsa makes a database handle single-threaded on purpose (each worker clones
/// its own snapshot), so no value that can answer from one could ever be `Sync`.
/// The long-lived half — the registry of per-file inputs — is the `Arc` in
/// [`AnalysisConfig`].
///
/// # The search is deliberately *not* memoized
///
/// Turning a name into a path (`oxabl_index::search::find_name`) runs on every
/// execution of the query that asked. Memoizing it would key on the name and
/// would then have no way to notice a file *appearing* on the search paths: a
/// recorded `NotFound` would outlive the creation of the very file that answers
/// it, and there is no per-file input to bump for a file that was never
/// registered. Re-running it costs a couple of existence checks per unresolved
/// cross-file name, only on the executions that were going to happen anyway,
/// while the part that is actually expensive — parsing and declaring the
/// referenced file — sits behind [`indexed_facts`] (R12).
pub(crate) struct SnapshotIndex<'db> {
    db: &'db dyn AblDatabase,
    /// The analysed buffer's own path, lexically normalized, or `None` when the
    /// document has no `file:` path.
    analysed: Option<PathBuf>,
    /// The directory the buffer's root-relative paths are resolved against
    /// ([`Expansion::search_base`]).
    base: Option<PathBuf>,
}

impl<'db> SnapshotIndex<'db> {
    pub(crate) fn new(
        db: &'db dyn AblDatabase,
        analysed: Option<&Path>,
        base: Option<&Path>,
    ) -> Self {
        SnapshotIndex {
            db,
            analysed: analysed.map(search::normalize_lexically),
            base: base.map(Path::to_path_buf),
        }
    }

    /// Locate `name` and register the file it names, or decline.
    ///
    /// The self-exclusion is applied **here**, before registration, and that is
    /// the one place this backend differs from the batch cache — which has to
    /// compare ids after the fact because its search is buried inside its memo.
    /// Deciding on the path is both simpler and stricter: the analysed file is
    /// never even registered by its own lookups.
    ///
    /// Why exclude at all: the client analyses a *buffer* — for an editor, unsaved
    /// text — while the index answers from disk. Resolving a name to the analysed
    /// file would attribute that file's own, possibly stale, disk copy to it as a
    /// foreign file: a class inheriting from itself, or a `SHARED` consumer linked
    /// to a producer that is really its own earlier revision.
    fn locate(&self, name: &IndexName, kind: NameKind) -> IndexAnswer<IndexedFile> {
        let config = self.db.config();
        match find_path(config, self.base.as_deref(), name, kind) {
            IndexAnswer::Found(path) => {
                if self.is_analysed(&path) {
                    // `Unusable`, not `NotFound` — the file exists, it just cannot
                    // stand in as a foreign file for the buffer being analysed. A
                    // program that `RUN`s itself would otherwise be told its own
                    // path is absent from the workspace.
                    return IndexAnswer::Unusable;
                }
                IndexAnswer::Found(config.index.file_for(self.db, &path))
            }
            IndexAnswer::NotFound => IndexAnswer::NotFound,
            // `find_name` locates without reading, so it never mints this; the arm
            // is exhaustiveness and passes it through unchanged.
            IndexAnswer::Unusable => IndexAnswer::Unusable,
            IndexAnswer::Unknowable => IndexAnswer::Unknowable,
        }
    }

    /// Whether `path` is the file being analysed. `false` with no identity, which
    /// is what makes a path-less document behave exactly like an unexcluded index.
    fn is_analysed(&self, path: &Path) -> bool {
        self.analysed
            .as_ref()
            .is_some_and(|analysed| *analysed == search::normalize_lexically(path))
    }
}

impl WorkspaceIndex for SnapshotIndex<'_> {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        match self.locate(name, NameKind::Class) {
            IndexAnswer::Found(file) => indexed_class(self.db, file, name.clone()),
            IndexAnswer::NotFound => IndexAnswer::NotFound,
            IndexAnswer::Unusable => IndexAnswer::Unusable,
            IndexAnswer::Unknowable => IndexAnswer::Unknowable,
        }
    }

    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        match self.locate(class, NameKind::Class) {
            IndexAnswer::Found(file) => indexed_class_members(self.db, file, class.clone()),
            IndexAnswer::NotFound => IndexAnswer::NotFound,
            IndexAnswer::Unusable => IndexAnswer::Unusable,
            IndexAnswer::Unknowable => IndexAnswer::Unknowable,
        }
    }

    fn program(&self, target: &IndexName) -> IndexAnswer<IndexedFileId> {
        match self.locate(target, NameKind::Program) {
            IndexAnswer::Found(file) => indexed_program(self.db, file),
            IndexAnswer::NotFound => IndexAnswer::NotFound,
            IndexAnswer::Unusable => IndexAnswer::Unusable,
            IndexAnswer::Unknowable => IndexAnswer::Unknowable,
        }
    }

    fn signature(
        &self,
        program: &IndexName,
        procedure: Option<&IndexName>,
    ) -> Option<Arc<oxabl_semantic::Signature>> {
        let IndexAnswer::Found(file) = self.locate(program, NameKind::Program) else {
            return None;
        };
        let signatures = indexed_signatures(self.db, file)?;
        let list = match procedure {
            Some(name) => signatures.procedure(name),
            None => signatures.main.as_ref(),
        };
        list.map(|s| Arc::new(s.clone()))
    }

    fn located(&self, kind: LocateKind, name: &IndexName) -> Located {
        let config = self.db.config();
        let kind = match kind {
            LocateKind::Class => NameKind::Class,
            LocateKind::Program => NameKind::Program,
        };
        match find_path(config, self.base.as_deref(), name, kind) {
            IndexAnswer::Found(path) if self.is_analysed(&path) => Located::Itself,
            IndexAnswer::Found(path) => {
                let file = config.index.file_for(self.db, &path);
                Located::In(indexed_facts(self.db, file).file)
            }
            _ => Located::Nowhere,
        }
    }

    fn shared_producer(&self, name: &IndexName) -> IndexAnswer<IndexedFileId> {
        // A `SHARED` name maps onto no path, so — exactly as in the batch cache —
        // the only honest answers are "enumerate the workspace", which R6 forbids
        // and the `FileSystem` trait cannot do anyway, or "consult the files
        // something already pulled in". This is that second set: the registry.
        //
        // The registry's *membership* is not a tracked dependency, and that is a
        // conservative rather than a correctness gap: a file registered later does
        // not retroactively turn an earlier `NotFound` into a hit until the asking
        // buffer recomputes for some other reason. A missing link produces no
        // finding (the R11 firewall), which is the same direction the batch cache
        // errs in when nothing has pulled the producer in yet.
        //
        // Two producers is an ambiguity of the same shape the literal-`RUN` rule
        // declines to guess at, so it declines too — which also keeps the answer
        // independent of map iteration order.
        let mut found = None;
        for (file, id) in self.db.config().index.registered() {
            if self.is_analysed(file.path(self.db)) {
                continue;
            }
            if !indexed_defines_shared(self.db, file, name.clone()) {
                continue;
            }
            match found {
                None => found = Some(id),
                Some(_) => return IndexAnswer::Unknowable,
            }
        }
        found.map_or(IndexAnswer::NotFound, IndexAnswer::Found)
    }

    fn revision(&self) -> IndexRevision {
        SALSA_INDEX_REVISION
    }

    /// The analysis of a unit has no query boundary inside it, so salsa
    /// checks for a pending write only here: a write to a buffer waits for
    /// the snapshot of this analysis to drop.
    fn checkpoint(&self) {
        self.db.unwind_if_revision_cancelled();
    }

    /// The configured include paths, which are what `locate` searches. With none,
    /// a miss says "we did not look" rather than claiming a fact about the
    /// workspace — the same answer the CLI gives under the same configuration,
    /// which is what keeps the two clients from disagreeing about a diagnostic.
    fn searches_any_path(&self) -> bool {
        let pipeline = &self.db.config().pipeline;
        !pipeline.include_paths.is_empty()
            || (self.base.is_some() && !pipeline.root_relative_include_paths.is_empty())
    }

    /// The catalog of .NET types the configuration loaded, so the daemon's
    /// analyses judge .NET types as the CLI's do under the same configuration.
    fn dotnet(&self) -> Option<&oxabl_dotnet::DotnetCatalog> {
        self.db
            .config()
            .pipeline
            .dotnet
            .as_ref()
            .map(|types| types.catalog())
    }
}

/// Phase one, memoized: the shared pipeline's expansion of a buffer. Carries the
/// loud root-origin preprocessor errors on its fatal-failure arm rather than
/// making the caller handle an `Err` before it can ask a question.
#[salsa::tracked(returns(clone), lru = 16)]
pub(crate) fn expanded_text(db: &dyn AblDatabase, buffer: Buffer) -> Expansion {
    // The file's name is part of the expansion: `{&FILE-NAME}` expands to it, and
    // the edge set reads the same name.
    let run = db.config().lint_pipeline();
    match buffer.path(db).as_deref() {
        Some(path) => run.with_file(path).expand(buffer.text(db).as_str()),
        None => run.expand(buffer.text(db).as_str()),
    }
}

/// The buffer's text as written, lexed and parsed once for each revision: the
/// outline, the folding and selection ranges and Format Document read it.
/// When the expansion is the identity, it is the raw unit that
/// [`expanded_unit`] made; otherwise it does not make the expanded unit.
/// `None` when the lexer or the parser panicked; a
/// reader then runs on the text alone, and its own guard reports the panic.
/// The parse stops at a statement when an edit waits. `no_eq`: a unit is never
/// compared.
/// Cheap zero-I/O pre-check: returns `false` when `text` contains a `{` or `&`
/// outside comments and quoted strings (so it almost certainly expands an
/// include, reference, or directive). Returning `false` lets `raw_unit` parse
/// the raw text directly without invoking disk-I/O preprocessing on the LSP
/// main loop.
fn may_expand_to_itself(text: &str) -> bool {
    let bytes = text.as_bytes();
    if !bytes.iter().any(|&b| b == b'{' || b == b'&') {
        return true;
    }
    let mut i = 0usize;
    let mut block_depth = 0u32;
    let mut quote: Option<u8> = None;
    for _ in 0..bytes.len() {
        if i >= bytes.len() {
            break;
        }
        let b = bytes[i];
        if let Some(q) = quote {
            if b == b'~' {
                i += 2;
                continue;
            }
            if b == q {
                quote = None;
            }
            i += 1;
            continue;
        }
        if block_depth > 0 {
            if b == b'/' && bytes.get(i + 1) == Some(&b'*') {
                block_depth = block_depth.saturating_add(1);
                i += 2;
                continue;
            }
            if b == b'*' && bytes.get(i + 1) == Some(&b'/') {
                block_depth -= 1;
                i += 2;
                continue;
            }
            i += 1;
            continue;
        }
        if b == b'/' && bytes.get(i + 1) == Some(&b'*') {
            block_depth = 1;
            i += 2;
            continue;
        }
        if b == b'/' && bytes.get(i + 1) == Some(&b'/') {
            match bytes[i + 2..].iter().position(|&b| b == b'\n') {
                Some(off) => i += 2 + off + 1,
                None => break,
            }
            continue;
        }
        if b == b'"' || b == b'\'' {
            quote = Some(b);
            i += 1;
            continue;
        }
        if b == b'{' || b == b'&' {
            return false;
        }
        i += 1;
    }
    true
}

#[salsa::tracked(returns(clone), no_eq, lru = 16)]
pub(crate) fn raw_unit(db: &dyn AblDatabase, buffer: Buffer) -> Option<Arc<RawUnit>> {
    let text = buffer.text(db);
    if may_expand_to_itself(text.as_str()) {
        // `expanded_text` calls unguarded `LintPipeline::expand`; catch any
        // preprocessor panic here (letting `salsa::Cancelled` unwind) so raw
        // features such as outline and folding still work on the buffer text.
        let identity = oxabl_common::catch_panic(|| {
            expanded_text(db, buffer)
                .expanded()
                .is_some_and(|expanded| expanded.is_identity())
        })
        .unwrap_or(false);
        if identity {
            // When the expansion is the identity, reuse `expanded_unit`'s raw
            // unit directly; if its parse panicked (`None`), do not re-run the
            // same panicking parse here.
            let unit = expanded_unit(db, buffer)?;
            if let Some(raw) = unit.raw()
                && raw.text() == text.as_str()
            {
                return Some(Arc::clone(raw));
            }
            return None;
        }
    }
    let text: Arc<str> = Arc::from(text.as_str());
    // `catch_panic` lets a `Cancelled` unwind pass: its payload is not a message.
    oxabl_common::catch_panic(|| RawUnit::parse_between(text, || db.unwind_if_revision_cancelled()))
        .ok()
        .map(Arc::new)
}

/// The expansion of the buffer, lexed and parsed once for each revision: the
/// diagnostics, the navigation model and the database inlay hints read it.
/// When the expansion is the identity, the unit is a raw unit of the text,
/// with its comment table, and [`raw_unit`] gives it too: the buffer is lexed
/// and parsed once. It reads only [`expanded_text`], so an edit that leaves
/// the expansion equal does not run it or the queries that read it. `None`
/// when the preprocessing failed or the lexer or the parser panicked; a reader
/// then runs on the expansion alone, as before the unit existed. `no_eq`: a
/// unit is never compared; the queries that read it compare their own
/// results.
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
pub(crate) fn expanded_unit(db: &dyn AblDatabase, buffer: Buffer) -> Option<Arc<ExpandedUnit>> {
    let expansion = expanded_text(db, buffer);
    let expanded = Arc::new(expansion.expanded()?.clone());
    db.unwind_if_revision_cancelled();
    let checkpoint = || db.unwind_if_revision_cancelled();
    // `catch_panic` lets a `Cancelled` unwind pass: its payload is not a message.
    let unit = if expanded.is_identity() {
        let text: Arc<str> = Arc::from(expanded.text.as_str());
        oxabl_common::catch_panic(|| RawUnit::parse_between(text, checkpoint))
            .ok()
            .and_then(|raw| ExpandedUnit::of_raw(expanded, Arc::new(raw)))
    } else {
        oxabl_common::catch_panic(|| ExpandedUnit::parse_between(expanded, checkpoint)).ok()
    };
    unit.map(Arc::new)
}

/// Read and existence dependencies of a summary graph, including search misses.
struct SummaryFs {
    inner: Arc<dyn FileSystem>,
    paths: std::sync::Mutex<std::collections::BTreeSet<PathBuf>>,
}

impl FileSystem for SummaryFs {
    fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
        self.paths
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(path.to_path_buf());
        self.inner.read(path)
    }

    fn exists(&self, path: &Path) -> bool {
        self.paths
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(path.to_path_buf());
        self.inner.exists(path)
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        let resolved = self.inner.resolve_existing_in(dir, relative);
        let recorded = resolved.clone().unwrap_or_else(|| dir.join(relative));
        self.paths
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(recorded);
        resolved
    }
}

/// Cache the reachable graph per buffer revision. Solve cycles in the shared
/// pipeline, rather than making recursive incremental queries.
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
fn effect_summaries(
    db: &dyn AblDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
) -> Arc<oxabl_pipeline::WorkspaceEffects> {
    let _revision = schema.revision(db);
    let _environment = db.config().index.environment(db).preprocessor(db);
    let fs = SummaryFs {
        inner: Arc::clone(&db.config().fs),
        paths: Default::default(),
    };
    let run = LintPipeline::new(&db.config().pipeline, &fs).with_preprocess(db.config().preprocess);
    let path = buffer.path(db).as_deref().unwrap_or(Path::new(""));
    let handle = run.with_file(path);
    // The expansion and the unit that the diagnostics read. The includes of
    // the expansion are its own reads; the summaries read the rest.
    let expansion = expanded_text(db, buffer);
    let summaries = match expanded_unit(db, buffer) {
        Some(unit) => handle.build_effect_summaries_of(&expansion, &unit, &[]),
        None => handle.build_effect_summaries(&expansion, &[]),
    };
    // Only callee reads (and callee includes/misses) come through `SummaryFs`.
    // The buffer's own includes invalidate `expanded_text` via buffer retrigger
    // (as for `diagnostics`), not through `disk_revision` here.
    for path in fs.paths.lock().unwrap_or_else(|e| e.into_inner()).iter() {
        let file = db.config().index.file_for(db, path);
        let _revision = file.disk_revision(db);
    }
    db.unwind_if_revision_cancelled();
    Arc::new(summaries)
}

/// [`effect_summaries`] for a file that is not an open buffer, read from disk:
/// the root of a selected include context, or the class file of a method that
/// a hover names. Memoized per disk revision of each file it read, so a second
/// hover on the same routine reuses it.
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
fn file_effect_summaries(
    db: &dyn AblDatabase,
    file: IndexedFile,
    schema: SchemaHandle,
) -> Arc<oxabl_pipeline::WorkspaceEffects> {
    let _revision = schema.revision(db);
    let _environment = db.config().index.environment(db).preprocessor(db);
    let _disk = file.disk_revision(db);
    let path = file.path(db).clone();
    let fs = SummaryFs {
        inner: Arc::clone(&db.config().fs),
        paths: Default::default(),
    };
    let run = LintPipeline::new(&db.config().pipeline, &fs).with_preprocess(db.config().preprocess);
    let handle = run.with_file(&path);
    let summaries = match fs.read(&path) {
        Ok(text) => {
            if oxabl_common::count_requested("daemon.file-summaries", &text) {
                let built = path.display();
                crate::stderr::log(&format!("oxabl-test: file summaries built {built}"));
            }
            handle.build_effect_summaries(&handle.expand(&text), &[])
        }
        Err(_) => oxabl_pipeline::WorkspaceEffects::default(),
    };
    for path in fs.paths.lock().unwrap_or_else(|e| e.into_inner()).iter() {
        let file = db.config().index.file_for(db, path);
        let _revision = file.disk_revision(db);
    }
    db.unwind_if_revision_cancelled();
    Arc::new(summaries)
}

/// Phase two: the shared pipeline's collection over the memoized expansion,
/// yielding the full root-resolved diagnostic set. Depends on the expansion and
/// on the schema handle's revision (so schema hot-reload invalidates, R16).
#[salsa::tracked(returns(clone), lru = 16)]
fn diagnostics(db: &dyn AblDatabase, buffer: Buffer, schema: SchemaHandle) -> CollectedDiagnostics {
    // Establish the dependency edge on the schema revision (R16 hot-reload).
    let _revision = schema.revision(db);
    let expansion = expanded_text(db, buffer);
    // Cooperative cancellation checkpoint (KTD7): if a concurrent main-thread
    // write cancelled this snapshot while we were expanding, unwind here — before
    // the expensive parse/semantic/lint — rather than compute a doomed result.
    // This sits *between* the two phases deliberately: it is the one point where
    // the cheap work is done and the expensive work has not started.
    db.unwind_if_revision_cancelled();
    // The cross-file index, built per execution because it borrows this snapshot
    // (see `SnapshotIndex`). Constructing it reads nothing; every lookup it
    // answers becomes a nested tracked call, which is how this buffer acquires
    // dependency edges on the files it consulted (R8).
    let index = SnapshotIndex::new(db, buffer.path(db).as_deref(), expansion.search_base());
    // The pipeline's fatal-preprocessing arm already yields the preprocessor's
    // own diagnostics under `DiagnosticSource::Preproc`, so there is no second
    // mapping to keep in step here. `into_diagnostics` takes the set rather than
    // cloning it — this runs per keystroke.
    let file_of = |id| {
        let file = db.config().index.file_by_id(id);
        file.map(|file| file.path(db).clone())
    };
    let run = db.config().lint_pipeline();
    let handle = run
        .with_file(buffer.path(db).as_deref().unwrap_or(Path::new("")))
        .with_index(&index)
        .with_doc_comments(Some(&file_of));
    let handle = if handle.callee_summaries_enabled() {
        handle.with_effect_summaries(effect_summaries(db, buffer, schema))
    } else {
        handle
    };
    let result = match expanded_unit(db, buffer) {
        Some(unit) => handle.collect_unit(&expansion, &unit),
        None => handle.collect(&expansion),
    };
    // A comment is no part of a file's facts, so only this read sees it change.
    for path in result.comment_reads() {
        let file = db.config().index.file_for(db, path);
        let _revision = file.disk_revision(db);
    }
    result.into_diagnostics()
}

/// The navigation analysis of a buffer: the resolve pass with its sites
/// recorded, over the expansion that [`diagnostics`] reads. Kept per buffer
/// revision, so each cursor move after the first costs a pass over the sites and
/// no analysis. `no_eq`: a recomputed model is never compared.
#[salsa::tracked(returns(clone), no_eq, lru = 16)]
pub(crate) fn navigation_model(
    db: &dyn AblDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
) -> Option<Arc<NavigationModel>> {
    let _revision = schema.revision(db);
    let expansion = expanded_text(db, buffer);
    db.unwind_if_revision_cancelled();
    let index = SnapshotIndex::new(db, buffer.path(db).as_deref(), expansion.search_base());
    let run = db.config().lint_pipeline();
    let handle = run
        .with_file(buffer.path(db).as_deref().unwrap_or(Path::new("")))
        .with_index(&index);
    match expanded_unit(db, buffer) {
        Some(unit) => Some(Arc::new(handle.navigation_model_of(&unit))),
        None => handle.navigation_model(&expansion).map(Arc::new),
    }
}

/// Render cached effect summaries on a worker snapshot. Cancellation returns no answer.
/// This may populate the reachable graph; callers must keep it off the LSP thread.
pub fn compute_effect_lenses(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
) -> Option<Vec<(u32, String)>> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let path = buffer.path(snapshot).as_deref()?;
        let run = snapshot.config().lint_pipeline();
        if !run.with_file(path).effect_lenses_enabled() {
            return Some(Vec::new());
        }
        effect_summaries(snapshot, buffer, schema)
            .file(path)
            .map(|f| f.effect_lenses())
    }))
    .ok()
    .flatten()
}

/// What the database inlay hints of one open file are computed from. Built
/// from cheap clones on the thread that owns the session, it holds no
/// snapshot: a write waits for every snapshot to drop, and the analysis of a
/// large file takes tens of milliseconds, longer than a keystroke may wait.
/// So no other buffer's edit can cancel it either.
pub struct HintSource {
    /// The session's configuration.
    pub config: AnalysisConfig,
    /// The file the hints are shown in.
    pub file: PathBuf,
    /// Its text, as the request saw it.
    pub text: Arc<str>,
    /// The selected include context of an include: the root that is
    /// analysed, and the open buffers it reads over the disk.
    pub context: Option<(PathBuf, HashMap<PathBuf, Arc<str>>)>,
}

impl HintSource {
    /// Whether the file shows hints: for an include in a context, as the
    /// root's configuration says, as for its diagnostics.
    pub fn enabled(&self) -> bool {
        let shown = self.context.as_ref().map_or(&self.file, |(root, _)| root);
        self.config
            .lint_pipeline()
            .with_file(shown)
            .database_hints_enabled()
    }

    /// The hints of `kinds` for the whole file, in its own bytes, and the
    /// files the analysis read besides it (in a context: the root and every
    /// include its expansion read). Unguarded: run it inside a panic guard.
    /// Empty when the selected root cannot be read, fails to preprocess, or
    /// no longer includes the file.
    pub fn hints(&self, kinds: HintKinds) -> (Vec<InlayHint>, Vec<PathBuf>) {
        self.hints_over(kinds, None)
    }

    /// [`hints`](Self::hints) over `unit`, the expansion and the unit of the
    /// open buffer of the file that [`buffer_unit`] gave for this text: the
    /// text is not expanded, lexed or parsed again. A source with a context
    /// does not read `unit`.
    pub fn hints_over(
        &self,
        kinds: HintKinds,
        unit: Option<(Expansion, Arc<ExpandedUnit>)>,
    ) -> (Vec<InlayHint>, Vec<PathBuf>) {
        let (hints, _, read) = self.facts(kinds, unit, false);
        (hints, read)
    }

    /// [`hints_over`](Self::hints_over) and, when `view` is set, the
    /// transaction view of the file, from one analysis of its text.
    pub fn facts(
        &self,
        kinds: HintKinds,
        unit: Option<(Expansion, Arc<ExpandedUnit>)>,
        view: bool,
    ) -> (Vec<InlayHint>, TransactionView, Vec<PathBuf>) {
        let config = &self.config;
        let site = oxabl_common::panic_sites::LSP_INLAY_HINTS;
        let wanted = FactsWanted { kinds, view };
        match &self.context {
            None => {
                hold_hints(site, &self.text);
                let run = config.lint_pipeline();
                let handle = run.with_file(&self.file);
                let (hints, view) = match unit {
                    Some((expansion, unit)) => {
                        handle.database_facts(&self.text, &expansion, Some(&unit), wanted)
                    }
                    None => {
                        let expansion = handle.expand(&self.text);
                        handle.database_facts(&self.text, &expansion, None, wanted)
                    }
                };
                (hints, view, Vec::new())
            }
            Some((root, overlay)) => {
                let fs = OverlayFs {
                    overlay: overlay.clone(),
                    inner: Arc::clone(&config.fs),
                };
                let Ok(source) = fs.read(root) else {
                    let unread = TransactionView {
                        incomplete: view.then(|| "the selected root cannot be read".to_string()),
                        ..TransactionView::default()
                    };
                    return (Vec::new(), unread, vec![root.clone()]);
                };
                hold_hints(site, &source);
                let run =
                    LintPipeline::new(&config.pipeline, &fs).with_preprocess(config.preprocess);
                let handle = run.with_file(root);
                let expansion = handle.expand(&source);
                let mut read = vec![root.clone()];
                read.extend(expansion.dependency_paths().iter().cloned());
                let (hints, view) =
                    handle.database_facts_in_include(&expansion, &self.file, wanted);
                (hints, view, read)
            }
        }
    }

    /// A fingerprint of the open-buffer text of `paths`, as this source's
    /// context reads them: equal while none of them is edited, opened or
    /// closed. 0 for a file read alone.
    pub fn overlay_fingerprint(&self, paths: &[PathBuf]) -> u64 {
        use std::hash::{Hash, Hasher};
        let Some((_, overlay)) = &self.context else {
            return 0;
        };
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        for path in paths {
            path.hash(&mut hasher);
            let text = overlay
                .get(path)
                .or_else(|| overlay.get(&crate::session::canonical_path(path)));
            text.map(|t| &**t).hash(&mut hasher);
        }
        hasher.finish()
    }
}

/// The expansion and the expanded unit of the open `buffer` when its text is
/// `text`, for a reader that analyses them after it drops the snapshot (the
/// database inlay hints, [`HintSource::hints_over`]). The unit is made here
/// when no other request made it; its parse stops when an edit waits. `None`
/// when the buffer has other text, its preprocessing failed, the lexer or the
/// parser panicked, or a write cancelled the read.
pub fn buffer_unit(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    text: &str,
) -> Option<(Expansion, Arc<ExpandedUnit>)> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        if buffer.text(snapshot).as_str() != text {
            return None;
        }
        let unit = expanded_unit(snapshot, buffer)?;
        Some((expanded_text(snapshot, buffer), unit))
    }))
    .ok()
    .flatten()
}

/// The raw unit of the open `buffer` when its text is `text`: the outline,
/// the folding and selection ranges and Format Document of one revision read
/// one lex and parse. `None` when the buffer has other text, the lexer or the
/// parser panicked, or a write cancelled the read.
pub fn buffer_raw_unit(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    text: &str,
) -> Option<Arc<RawUnit>> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        if buffer.text(snapshot).as_str() != text {
            return None;
        }
        raw_unit(snapshot, buffer)
    }))
    .ok()
    .flatten()
}

/// The file system and the include path entries that the class listing of the
/// open `buffer` at `path` is read from, so that a caller can drop the
/// snapshot before it waits for the listing. `None` when a write cancelled the
/// read.
pub fn class_listing_entries(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    path: Option<&Path>,
) -> Option<(Arc<dyn FileSystem>, Vec<PathBuf>)> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let config = snapshot.config();
        let text = buffer.text(snapshot);
        oxabl_common::hold_if_injected_with(
            oxabl_common::panic_sites::LISTING_GATE,
            text.as_str(),
            || crate::stderr::log("oxabl-test: class listing gate held"),
        );
        // A write that waits for this snapshot cancels the read here.
        salsa::Database::unwind_if_revision_cancelled(snapshot);
        let entries = config.pipeline.class_listing_paths_for(path, text.as_str());
        (Arc::clone(&config.fs), entries.into_owned())
    }))
    .ok()
}

/// Keep the results of at most `buffers` buffers in each query keyed by a buffer
/// (the `lru` of [`expanded_text`], [`raw_unit`], [`expanded_unit`], [`effect_summaries`], [`diagnostics`] and [`navigation_model`]).
///
/// Salsa cannot remove an input, so without a bound the results of a closed
/// buffer stay in memory for good. The least recently used go first, and a
/// closed buffer is never read again. A write: call it on the owning thread.
pub fn set_buffer_capacity(db: &mut AnalysisDatabase, buffers: usize) {
    let buffers = buffers.max(1);
    expanded_text::set_lru_capacity(db, buffers);
    raw_unit::set_lru_capacity(db, buffers);
    expanded_unit::set_lru_capacity(db, buffers);
    effect_summaries::set_lru_capacity(db, buffers);
    diagnostics::set_lru_capacity(db, buffers);
    navigation_model::set_lru_capacity(db, buffers);
}

/// Compute diagnostics on a snapshot, swallowing a [`salsa::Cancelled`] unwind
/// (returns `None` when the read was cancelled by a concurrent write, KTD7).
///
/// Intended to run on a worker thread against a cloned snapshot; never call it
/// with the `&mut` main database.
pub fn compute_diagnostics(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
) -> Option<CollectedDiagnostics> {
    // The snapshot holds two things that are not `RefUnwindSafe`: an
    // `Arc<dyn FileSystem>`, and now an `Arc<IndexHandle>` whose registry is
    // behind a lock. Salsa's own snapshots are designed to cross the
    // `catch_unwind` boundary of `Cancelled::catch`, and the index handle is safe
    // to observe after an unwind for the reason its lock recovers from poisoning:
    // the registry is a monotonically growing cache of pure identities, so a
    // partially updated one is still correct — a half-registered file is simply
    // one that is registered. So asserting unwind-safety here is sound.
    oxabl_common::panic_if_injected(
        oxabl_common::panic_sites::LSP_DIAGNOSTICS,
        buffer.text(snapshot),
    );
    oxabl_common::abort_if_injected(
        oxabl_common::panic_sites::LSP_DIAGNOSTICS,
        buffer.text(snapshot),
    );
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        diagnostics(snapshot, buffer, schema)
    }))
    .ok()
}

/// The database effects of `file`, from the memoized summaries: of the open
/// `buffer` when there is one (its text may differ from the disk), else of the
/// file on disk. The path says how the summaries name the file. `None` when a
/// concurrent write cancelled the read.
pub fn compute_file_effects(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    file: &Path,
    buffer: Option<Buffer>,
) -> Option<(Arc<oxabl_pipeline::WorkspaceEffects>, PathBuf)> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| match buffer {
        Some(buffer) => {
            let spelled = buffer
                .path(snapshot)
                .clone()
                .unwrap_or_else(|| file.to_path_buf());
            (effect_summaries(snapshot, buffer, schema), spelled)
        }
        None => {
            let input = snapshot.config().index.file_for(snapshot, file);
            (
                file_effect_summaries(snapshot, input, schema),
                file.to_path_buf(),
            )
        }
    }))
    .ok()
}

/// What one root's compilation unit says about one include it expands.
#[derive(Debug, Clone)]
pub struct ContextDiagnostics {
    /// The semantic and lint findings in the include, with spans in its own bytes.
    pub findings: Vec<oxabl_analyze::IncludeOriginDiagnostic>,
    /// The files the labels of `findings` point into: the root, and each
    /// include of the expansion, with the text the analysis read.
    pub label_files: Vec<oxabl_analyze::LabelFile>,
    /// Why the root gives no answer for the include, when it gives none.
    pub failure: Option<String>,
    /// The `&IF` branches the root does not compile in the include, in the
    /// include's own bytes. Empty when the root gives no answer.
    pub inactive_regions: Vec<oxabl_ast::Span>,
    /// The root and every include its expansion read, for the watcher.
    pub dependencies: Vec<PathBuf>,
}

impl ContextDiagnostics {
    /// Whether a finding holds only when the workspace's class listing is
    /// complete ([`oxabl_common::Diagnostic::needs_complete_class_listing`]).
    pub fn needs_class_listing(&self) -> bool {
        self.findings
            .iter()
            .any(|finding| finding.diagnostic.needs_complete_class_listing)
    }

    /// Drop the findings that need a complete class listing.
    pub fn drop_class_listing_findings(&mut self) {
        self.findings
            .retain(|finding| !finding.diagnostic.needs_complete_class_listing);
    }

    /// The text the analysis read of the file `path`.
    pub fn text_of(&self, path: &Path) -> Option<Arc<str>> {
        self.label_files
            .iter()
            .find(|file| file.path == path)
            .and_then(|file| file.text.clone())
    }
}

/// Whether a path is the include that a context question is about. Each
/// distinct path is resolved once, because `canonical_path` asks the file
/// system and a root can name one include many times.
struct IsInclude {
    target: PathBuf,
    verdicts: RefCell<HashMap<PathBuf, bool>>,
}

impl IsInclude {
    fn new(include: &Path) -> Self {
        IsInclude {
            target: crate::session::canonical_path(include),
            verdicts: RefCell::default(),
        }
    }

    fn is(&self, path: &Path) -> bool {
        if let Some(&verdict) = self.verdicts.borrow().get(path) {
            return verdict;
        }
        let verdict = crate::session::canonical_path(path) == self.target;
        self.verdicts
            .borrow_mut()
            .insert(path.to_path_buf(), verdict);
        verdict
    }
}

/// Analyse `root` with `overlay` (the open buffers, by path) over the configured
/// file system, and keep the findings that sit in `include`.
///
/// Not memoized: it runs when the include or the root changes, on a worker
/// snapshot. The cross-file index is the snapshot's, as for any buffer. Returns
/// `None` when a concurrent write cancelled the read.
pub fn compute_context_diagnostics(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    include: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
) -> Option<ContextDiagnostics> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let target = IsInclude::new(include);
        let analysed = analyse_root(snapshot, schema, root, overlay, |expansion| {
            let included = expansion
                .dependency_paths()
                .iter()
                .any(|path| target.is(path));
            (!included).then(|| "it no longer includes this file".to_string())
        });
        match analysed {
            Ok(unit) => {
                let dependencies = unit.dependencies();
                let inactive_regions = unit
                    .expansion
                    .expanded()
                    .map(|expanded| expanded.inactive_regions_in(|path| target.is(path)))
                    .unwrap_or_default();
                let findings: Vec<_> = unit
                    .diagnostics
                    .include_origin
                    .into_iter()
                    .filter(|finding| target.is(&finding.path))
                    .collect();
                let mut label_files = unit.diagnostics.label_files;
                if let Some(expanded) = unit.expansion.expanded() {
                    label_files.push(oxabl_analyze::LabelFile {
                        file: expanded.root_file(),
                        path: unit.root.clone(),
                        text: unit.sources.get(&unit.root).cloned(),
                    });
                }
                ContextDiagnostics {
                    findings,
                    label_files,
                    failure: None,
                    inactive_regions,
                    dependencies,
                }
            }
            Err((reason, dependencies)) => ContextDiagnostics {
                findings: Vec::new(),
                label_files: Vec::new(),
                failure: Some(reason),
                inactive_regions: Vec::new(),
                dependencies,
            },
        }
    }))
    .ok()
}

/// One root's expanded compilation unit, analysed, with the text of every file
/// it read.
#[derive(Debug, Clone)]
pub struct ExpansionInspection {
    pub root: PathBuf,
    pub expansion: Expansion,
    /// Every finding of the root's analysis: root-origin ones in `diagnostics`,
    /// ones in includes in `include_origin`.
    pub diagnostics: CollectedDiagnostics,
    /// The text of the root and of each include the expansion read, as the
    /// expansion read it (open buffers over the disk).
    pub sources: HashMap<PathBuf, Arc<str>>,
}

impl ExpansionInspection {
    /// The root and every include its expansion read.
    pub fn dependencies(&self) -> Vec<PathBuf> {
        let mut paths = vec![self.root.clone()];
        paths.extend(self.expansion.dependency_paths().iter().cloned());
        paths
    }
}

/// Expand and analyse `root` with `overlay` over the configured file system,
/// for inspection. `Ok(Err(reason))` when the root cannot be read or its
/// preprocessing failed. `None` when a concurrent write cancelled the read.
pub fn compute_expansion_inspection(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
) -> Option<Result<ExpansionInspection, String>> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        analyse_root(snapshot, schema, root, overlay, |_| None).map_err(|(reason, _)| reason)
    }))
    .ok()
}

/// The shared run of [`compute_context_diagnostics`] and
/// [`compute_expansion_inspection`]. `refuse` can stop it after the expansion. A
/// failure carries its reason and the paths read so far.
fn analyse_root(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    refuse: impl FnOnce(&Expansion) -> Option<String>,
) -> Result<ExpansionInspection, (String, Vec<PathBuf>)> {
    let _revision = schema.revision(snapshot);
    let config = snapshot.config();
    let fs = OverlayFs {
        overlay,
        inner: Arc::clone(&config.fs),
    };
    let mut dependencies = vec![root.to_path_buf()];
    let source = fs
        .read(root)
        .map_err(|error| (format!("cannot read it: {error}"), dependencies.clone()))?;
    let run = LintPipeline::new(&config.pipeline, &fs)
        .with_preprocess(config.preprocess)
        .with_branch_tracking(true)
        .with_deferred_class_listing();
    let handle = run.with_file(root);
    let expansion = handle.expand(&source);
    dependencies.extend(expansion.dependency_paths().iter().cloned());
    if expansion.preprocessing_failed() {
        return Err(("its preprocessing failed".to_string(), dependencies));
    }
    if let Some(reason) = refuse(&expansion) {
        return Err((reason, dependencies));
    }
    salsa::Database::unwind_if_revision_cancelled(snapshot);
    let index = SnapshotIndex::new(snapshot, Some(root), expansion.search_base());
    let file_of = |id| {
        let file = config.index.file_by_id(id);
        file.map(|file| file.path(snapshot).clone())
    };
    let result = handle
        .with_index(&index)
        .with_doc_comments(Some(&file_of))
        .collect(&expansion);
    dependencies.extend(result.comment_reads().iter().cloned());
    let diagnostics = result.into_diagnostics();
    let mut sources = HashMap::new();
    sources.insert(root.to_path_buf(), source);
    for path in expansion.dependency_paths() {
        if let Ok(text) = fs.read(path) {
            sources.insert(path.clone(), text);
        }
    }
    Ok(ExpansionInspection {
        root: root.to_path_buf(),
        expansion,
        diagnostics,
        sources,
    })
}

/// What a navigation request asks of one compilation unit.
#[derive(Clone)]
pub enum NavigationQuery {
    /// The declarations of the name at byte `offset` of `file`, which is the
    /// root or an include its expansion reads.
    Definition { file: PathBuf, offset: u32 },
    /// What the name or keyword at byte `offset` of `file` is, which is the
    /// root or an include its expansion reads. A routine's hover adds its
    /// database effects, from the memoized summaries of `buffer` when the root
    /// is open, else from summaries built for this request.
    Hover {
        file: PathBuf,
        offset: u32,
        buffer: Option<Buffer>,
    },
    /// The documentation page of the name at byte `offset` of `file`: the
    /// answer of `oxabl/docEntry`.
    DocEntry { file: PathBuf, offset: u32 },
    /// The uses, in `file`, of the name at byte `offset` of `file`.
    Highlights { file: PathBuf, offset: u32 },
    /// The signatures of the call around byte `offset` of `file`, which is the
    /// root or an include its expansion reads.
    SignatureHelp { file: PathBuf, offset: u32 },
    /// The text that the call fill writes after the name that ends at byte
    /// `offset` of `file`, which is the root or an include its expansion
    /// reads: the answer of `oxabl/callArguments`.
    CallFill {
        file: PathBuf,
        offset: u32,
        arguments: oxabl_pipeline::completion::CallArguments,
    },
    /// The links written in the root itself.
    Links,
    /// The semantic tokens of `file`, which is the root or an include its
    /// expansion reads, in the bytes of `range` when given.
    SemanticTokens {
        file: PathBuf,
        range: Option<(u32, u32)>,
    },
}

/// The answer to a [`NavigationQuery`], with the text of every file it places a
/// span in, as the analysis read it, so a client can turn bytes into positions.
#[derive(Debug, Clone, Default)]
pub struct NavigationAnswer {
    pub definitions: Vec<oxabl_pipeline::Target>,
    pub links: Vec<oxabl_pipeline::Link>,
    /// The hover, and the file its span is in.
    pub hover: Option<(PathBuf, oxabl_pipeline::Hover)>,
    /// The page of a [`NavigationQuery::DocEntry`] name.
    pub doc_entry: Option<oxabl_pipeline::DocEntry>,
    /// The uses of a [`NavigationQuery::Highlights`] name; the text of the
    /// file is the only entry of `texts`.
    pub highlights: Vec<oxabl_pipeline::Highlight>,
    /// The signatures of a [`NavigationQuery::SignatureHelp`] call.
    pub signature_help: Option<oxabl_pipeline::SignatureHelp>,
    /// The snippet of a [`NavigationQuery::CallFill`], and whether the
    /// client then shows signature help.
    pub call_fill: Option<(String, bool)>,
    /// The tokens of a [`NavigationQuery::SemanticTokens`] file; the text of
    /// the file is the only entry of `texts`.
    pub tokens: Vec<oxabl_pipeline::SemanticToken>,
    /// The files a change to which can change the tokens of a
    /// [`NavigationQuery::SemanticTokens`] query: the includes the analysed
    /// expansion read, and the files of the doc comments.
    pub dependencies: Vec<PathBuf>,
    pub texts: HashMap<PathBuf, Arc<str>>,
}

/// Analyse `root` with `overlay` over the configured file system and answer
/// `query`. Not memoized: it runs per request, on a worker snapshot.
/// `Ok(Err(reason))` when the root cannot be read or its preprocessing failed.
/// `None` when a concurrent write cancelled the read.
///
/// A signature help query for a call that is still being typed has no answer
/// when the statement lacks its period, because the next statement merges into
/// it. It is asked again over the root's text with the call closed
/// ([`oxabl_pipeline::close_open_call`]); the second answer is kept only when
/// it holds a signature.
pub fn compute_navigation(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    query: &NavigationQuery,
) -> Option<Result<NavigationAnswer, String>> {
    if let NavigationQuery::CallFill {
        file,
        offset,
        arguments,
    } = query
    {
        return call_fill(
            snapshot,
            schema,
            root,
            overlay,
            CallFillParams {
                file,
                offset: *offset,
                arguments: *arguments,
            },
        );
    }
    let first = navigate(snapshot, schema, root, overlay.clone(), query)?;
    let (NavigationQuery::SignatureHelp { file, offset }, Ok(answer)) = (query, &first) else {
        return Some(first);
    };
    if answer.signature_help.is_some()
        || crate::session::canonical_path(file) != crate::session::canonical_path(root)
    {
        return Some(first);
    }
    let text = overlay
        .get(root)
        .cloned()
        .or_else(|| snapshot.config().fs.read(root).ok());
    let Some(closed) = text.and_then(|text| oxabl_pipeline::close_open_call(&text, *offset)) else {
        return Some(first);
    };
    let mut patched = overlay;
    patched.insert(root.to_path_buf(), Arc::from(closed));
    match navigate(snapshot, schema, root, patched, query) {
        Some(Ok(second)) if second.signature_help.is_some() => Some(Ok(second)),
        _ => Some(first),
    }
}

struct CallFillParams<'a> {
    file: &'a Path,
    offset: u32,
    arguments: oxabl_pipeline::completion::CallArguments,
}

/// The answer to a [`NavigationQuery::CallFill`]: one analysis of the
/// unit with the call after the name opened, as signature help reads a call
/// that is still being typed.
fn call_fill(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    mut overlay: HashMap<PathBuf, Arc<str>>,
    params: CallFillParams<'_>,
) -> Option<Result<NavigationAnswer, String>> {
    use oxabl_pipeline::completion::{CallFillRequest, fill_call, open_call};
    let key = crate::session::canonical_path(params.file);
    let text = overlay
        .get(&key)
        .cloned()
        .or_else(|| snapshot.config().fs.read(params.file).ok());
    let Some((text, opened)) =
        text.and_then(|text| Some((Arc::clone(&text), open_call(&text, params.offset)?)))
    else {
        return Some(Ok(NavigationAnswer::default()));
    };
    overlay.insert(key, Arc::from(opened.text.as_str()));
    let keyword_case = snapshot.config().pipeline.style.keyword_case;
    with_navigation(snapshot, schema, root, overlay, |unit| {
        let file = unit.spelled(params.file);
        NavigationAnswer {
            call_fill: fill_call(
                unit.navigation,
                &CallFillRequest {
                    file: &file,
                    text: &text,
                    offset: params.offset,
                    opened: &opened,
                    keyword_case,
                    mode: params.arguments,
                },
            ),
            ..NavigationAnswer::default()
        }
    })
}

fn navigate(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    query: &NavigationQuery,
) -> Option<Result<NavigationAnswer, String>> {
    with_navigation(snapshot, schema, root, overlay, |unit| {
        let mut answer = NavigationAnswer::default();
        match query {
            NavigationQuery::Definition { file, offset } => {
                let file = unit.spelled(file);
                answer.definitions = unit.navigation.definitions_with_sources(&file, *offset);
            }
            NavigationQuery::Hover {
                file,
                offset,
                buffer,
            } => {
                let file = unit.spelled(file);
                if let Some(mut hover) = unit.navigation.hover(&file, *offset) {
                    unit.navigation.add_doc(&mut hover);
                    if let Some(routine) = hover.routine.clone() {
                        let index = &snapshot.config().index;
                        let mut effects = match buffer {
                            Some(buffer) => effect_summaries(snapshot, *buffer, schema),
                            None => {
                                let input = index.file_for(snapshot, root);
                                file_effect_summaries(snapshot, input, schema)
                            }
                        };
                        // The file the summaries read from its buffer, not disk.
                        let mut from_buffer = buffer.map(|_| crate::session::canonical_path(root));
                        // A method of another class: the summaries of its file.
                        let file = routine.file();
                        if effects.file(file).is_none() {
                            let input = index.file_for(snapshot, file);
                            effects = file_effect_summaries(snapshot, input, schema);
                            from_buffer = None;
                        }
                        let unsaved = unsaved_sources(&effects, unit.fs, from_buffer.as_deref());
                        hover.add_effects(&effects, &unsaved);
                    }
                    let path = search::normalize_lexically(&file);
                    if hover.span.is_some()
                        && let Some(text) = unit.read(&file)
                    {
                        answer.texts.insert(path.clone(), text);
                    }
                    answer.hover = Some((path, hover));
                }
            }
            NavigationQuery::DocEntry { file, offset } => {
                let file = unit.spelled(file);
                answer.doc_entry = unit.navigation.doc_entry(&file, *offset);
            }
            NavigationQuery::Highlights { file, offset } => {
                let file = unit.spelled(file);
                answer.highlights = unit.navigation.highlights(&file, *offset);
                let text = unit
                    .fs
                    .read(&file)
                    .map_err(|error| format!("cannot read {}: {error}", file.display()))?;
                answer
                    .texts
                    .insert(search::normalize_lexically(&file), text);
            }
            NavigationQuery::SignatureHelp { file, offset } => {
                let file = unit.spelled(file);
                answer.signature_help = unit.navigation.signature_help(&file, *offset);
                if let Some(help) = &mut answer.signature_help {
                    unit.navigation.add_signature_docs(help);
                }
            }
            NavigationQuery::SemanticTokens { file, range } => {
                let file = unit.spelled(file);
                answer.dependencies = unit.expansion.dependency_paths().to_vec();
                answer.tokens = unit.navigation.semantic_tokens_reading(
                    &file,
                    to_span(*range),
                    &mut answer.dependencies,
                );
                let text = unit
                    .fs
                    .read(&file)
                    .map_err(|error| format!("cannot read {}: {error}", file.display()))?;
                answer
                    .texts
                    .insert(search::normalize_lexically(&file), text);
            }
            // Answered by `call_fill`.
            NavigationQuery::CallFill { .. } => {}
            NavigationQuery::Links => {
                answer.links = unit.navigation.links();
                answer
                    .texts
                    .insert(search::normalize_lexically(root), Arc::clone(&unit.source));
            }
        }
        for target in &answer.definitions {
            if target.span.is_some()
                && !answer.texts.contains_key(&target.path)
                && let Some(text) = unit.read(&target.path)
            {
                answer.texts.insert(target.path.clone(), text);
            }
        }
        Ok(answer)
    })
    .map(|result| result.and_then(|answer| answer))
}

/// The parameter-name hints of a file, and the other files they were read
/// from with the text that was read.
#[derive(Default)]
pub struct ParameterHints {
    pub hints: Vec<oxabl_pipeline::InlayHint>,
    pub reads: Vec<(PathBuf, Arc<str>)>,
}

/// `paths` and their texts through the open buffers over the disk, each file
/// once, without `file` itself. A path that cannot be read is left out.
fn read_texts(mut paths: Vec<PathBuf>, file: &Path, fs: &OverlayFs) -> Vec<(PathBuf, Arc<str>)> {
    for path in &mut paths {
        *path = crate::session::canonical_path(path);
    }
    paths.sort_unstable();
    paths.dedup();
    let file = crate::session::canonical_path(file);
    paths
        .into_iter()
        .filter(|path| *path != file)
        .filter_map(|path| {
            let text = fs.read(&path).ok()?;
            Some((path, text))
        })
        .collect()
}

/// The parameter-name hints of `file`, which is `root` or an include its
/// expansion reads, in the bytes of `file`. `Ok(Err(reason))` when the root
/// cannot be read or its preprocessing failed. `None` when a concurrent write
/// cancelled the read.
pub fn compute_parameter_hints(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    file: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
) -> Option<Result<ParameterHints, String>> {
    with_navigation(snapshot, schema, root, overlay, |unit| {
        let (hints, mut read) = unit
            .navigation
            .parameter_hints_with_reads(&unit.spelled(file));
        read.extend_from_slice(unit.expansion.dependency_paths());
        ParameterHints {
            hints,
            reads: read_texts(read, file, unit.fs),
        }
    })
}

/// The parameter-name hints of the open `buffer`, its own root, from the same
/// cached analysis as [`compute_highlights`] and with the same conditions.
pub fn compute_buffer_parameter_hints(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
    overlay: HashMap<PathBuf, Arc<str>>,
) -> Option<Result<ParameterHints, String>> {
    let mut hints = Vec::new();
    let mut read = buffer_dependencies(snapshot, buffer)?;
    let mut file = PathBuf::new();
    let fs = OverlayFs {
        overlay: overlay.clone(),
        inner: Arc::clone(&snapshot.config().fs),
    };
    let answer = cached_navigation(
        snapshot,
        buffer,
        schema,
        Some(overlay),
        |navigation, root| {
            let (found, called) = navigation.parameter_hints_with_reads(root);
            hints = found;
            read.extend(called);
            file = root.to_path_buf();
            NavigationAnswer::default()
        },
    )?;
    Some(answer.map(|_| ParameterHints {
        hints,
        reads: read_texts(read, &file, &fs),
    }))
}

/// One compilation unit analysed for navigation, as [`with_navigation`] hands
/// it to its caller.
pub struct NavigationUnit<'n, 's, 'a> {
    pub navigation: &'n oxabl_pipeline::Navigation<'s, 'a>,
    /// The root's text, as the analysis read it.
    pub source: Arc<str>,
    root: &'n Path,
    expansion: &'n Expansion,
    fs: &'n OverlayFs,
}

impl NavigationUnit<'_, '_, '_> {
    /// `file` as the expansion spells it, so a path that reaches it through a
    /// symbolic link or a `.` segment still names it.
    pub fn spelled(&self, file: &Path) -> PathBuf {
        spelled_as_expanded(self.expansion, self.root, file)
    }

    /// A file's text through the open buffers over the disk.
    pub fn read(&self, path: &Path) -> Option<Arc<str>> {
        self.fs.read(path).ok()
    }
}

/// Analyse `root` with `overlay` over the configured file system for
/// navigation and hand the analysis to `answer`. Not memoized: it runs per
/// request, on a worker snapshot. `Ok(Err(reason))` when the root cannot be
/// read or its preprocessing failed. `None` when a concurrent write cancelled
/// the read.
pub fn with_navigation<T>(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    root: &Path,
    overlay: HashMap<PathBuf, Arc<str>>,
    answer: impl FnOnce(&NavigationUnit<'_, '_, '_>) -> T,
) -> Option<Result<T, String>> {
    let outlines = SearchOutlines::default();
    let unit = SearchedRoot {
        root,
        outlines: &outlines,
    };
    with_shared_navigation(snapshot, schema, overlay, unit, answer)
}

/// One unit of a search: its root file, and the outlines that the search's
/// units share.
#[derive(Clone, Copy)]
pub(crate) struct SearchedRoot<'a> {
    pub root: &'a Path,
    pub outlines: &'a SearchOutlines,
}

/// [`with_navigation`] for one unit of a search.
pub(crate) fn with_shared_navigation<T>(
    snapshot: &AnalysisDatabase,
    schema: SchemaHandle,
    overlay: HashMap<PathBuf, Arc<str>>,
    SearchedRoot { root, outlines }: SearchedRoot<'_>,
    answer: impl FnOnce(&NavigationUnit<'_, '_, '_>) -> T,
) -> Option<Result<T, String>> {
    let _held = HeldSnapshot::mark();
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let _revision = schema.revision(snapshot);
        let config = snapshot.config();
        let fs = OverlayFs {
            overlay,
            inner: Arc::clone(&config.fs),
        };
        let source = fs
            .read(root)
            .map_err(|error| format!("cannot read it: {error}"))?;
        let run = LintPipeline::new(&config.pipeline, &fs)
            .with_preprocess(config.preprocess)
            .with_search_outlines(outlines);
        let handle = run.with_file(root);
        let expansion = handle.expand(&source);
        if expansion.preprocessing_failed() {
            return Err("its preprocessing failed".to_string());
        }
        salsa::Database::unwind_if_revision_cancelled(snapshot);
        let index = SnapshotIndex::new(snapshot, Some(root), expansion.search_base());
        let handle = handle.with_index(&index);
        let file_of = |id: IndexedFileId| {
            config
                .index
                .file_by_id(id)
                .map(|file| file.path(snapshot).clone())
        };
        let Some(navigation) = handle.navigation(&expansion, &file_of) else {
            return Err("its preprocessing failed".to_string());
        };
        Ok(answer(&NavigationUnit {
            navigation: &navigation,
            source: Arc::clone(&source),
            root,
            expansion: &expansion,
            fs: &fs,
        }))
    }))
    .ok()
}

/// The class files of a workspace as one snapshot reads them, for the
/// hierarchy requests: the facts of each file (an open buffer over the disk),
/// the resolution of the names a class header writes, and the file behind an
/// index id.
pub struct HierarchyUnit<'a> {
    snapshot: &'a AnalysisDatabase,
    fs: OverlayFs,
    /// One resolver for each search base: the base of a class file is its
    /// package root, so class files of different packages can differ.
    resolvers: RefCell<HashMap<Option<PathBuf>, Rc<LookupMemo<SnapshotIndex<'a>>>>>,
    /// The search base of each class file asked, so a file is read and
    /// lexed for it once in a request.
    bases: RefCell<HashMap<PathBuf, Option<PathBuf>>>,
    /// The facts of each open buffer asked for. Salsa keeps those of a file on
    /// disk; a buffer is indexed once in a request.
    opened: RefCell<HashMap<PathBuf, Arc<FileFacts>>>,
}

impl<'a> HierarchyUnit<'a> {
    /// The index that resolves the names the class file `path` writes, with
    /// the search paths the file has: the same answer as go to definition.
    pub fn resolver(&self, path: &Path) -> Rc<dyn WorkspaceIndex + 'a> {
        let config = self.snapshot.config();
        let base = if config.pipeline.root_relative_include_paths.is_empty() {
            None
        } else {
            let known = self.bases.borrow().get(path).cloned();
            known.unwrap_or_else(|| {
                let text = self.read(path);
                let base = config
                    .pipeline
                    .search_base(Some(path), text.as_deref().unwrap_or(""));
                self.bases
                    .borrow_mut()
                    .insert(path.to_path_buf(), base.clone());
                base
            })
        };
        let mut resolvers = self.resolvers.borrow_mut();
        let found = resolvers.entry(base.clone()).or_insert_with(|| {
            Rc::new(LookupMemo::new(SnapshotIndex::new(
                self.snapshot,
                None,
                base.as_deref(),
            )))
        });
        Rc::clone(found) as Rc<dyn WorkspaceIndex + 'a>
    }

    /// The facts of the class file `path`. An open buffer gives its own text;
    /// any other file is read through the memoized per-file facts, so only a
    /// file that changed is read again.
    pub fn facts(&self, path: &Path) -> Arc<FileFacts> {
        let config = self.snapshot.config();
        let file = config.index.file_for(self.snapshot, path);
        let open = self
            .fs
            .overlay
            .get(path)
            .or_else(|| self.fs.overlay.get(&crate::session::canonical_path(path)));
        let Some(text) = open else {
            return indexed_facts(self.snapshot, file);
        };
        if let Some(facts) = self.opened.borrow().get(path) {
            return Arc::clone(facts);
        }
        test_tally::count(test_tally::OPEN_FACTS);
        let environment = config.index.environment(self.snapshot);
        let includes = IncludeContext {
            fs: &self.fs,
            include_paths: environment.include_paths(self.snapshot),
            root_relative_paths: environment.root_relative_include_paths(self.snapshot),
            predefined: environment.preprocessor(self.snapshot),
        };
        let id = IndexedFileId::new(*file.index_id(self.snapshot));
        let facts = Arc::new(index_file_at(id, path, text, &includes).0);
        self.opened
            .borrow_mut()
            .insert(path.to_path_buf(), Arc::clone(&facts));
        facts
    }

    /// Unwind when a write waits for the snapshot, as a query does.
    pub fn check_cancelled(&self) {
        salsa::Database::unwind_if_revision_cancelled(self.snapshot);
    }

    /// The path of the file the index minted `id` for, if a lookup reached it.
    pub fn path_of(&self, id: IndexedFileId) -> Option<PathBuf> {
        self.snapshot
            .config()
            .index
            .file_by_id(id)
            .map(|file| file.path(self.snapshot).clone())
    }

    /// A file's text through the open buffers over the disk.
    pub fn read(&self, path: &Path) -> Option<Arc<str>> {
        self.fs.read(path).ok()
    }

    /// The folder that holds the class sources of the `OpenEdge.*` and `Ccs.*` built-in types
    /// (`[workspace.sources].dlc`, or `OXABL_DLC_SOURCES`), when one is set.
    pub fn builtin_sources_dir(&self) -> Option<&Path> {
        self.snapshot.config().pipeline.dlc_sources.as_deref()
    }

    /// The open buffers that hold a class file, by the path the editor gave.
    pub fn open_class_files(&self) -> Vec<PathBuf> {
        self.fs
            .overlay
            .keys()
            .filter(|path| {
                path.extension()
                    .and_then(|ext| ext.to_str())
                    .is_some_and(|ext| ext.eq_ignore_ascii_case("cls"))
            })
            .cloned()
            .collect()
    }

    /// The reverse inheritance index of `files`, class files of the
    /// workspace. `None` when `cancelled` says so, checked before each file.
    /// `read` is called after the facts of each file are read. In test builds,
    /// `marked` gets the text of each file before it is read.
    pub fn subtype_index(
        &self,
        files: &[PathBuf],
        cancelled: &dyn Fn() -> bool,
        read: &dyn Fn(),
        marked: &dyn Fn(&str),
    ) -> Option<SubtypeIndex> {
        let stopped = Cell::new(false);
        let built = SubtypeIndex::build(
            files.iter().map_while(|path| {
                if cancelled() {
                    stopped.set(true);
                    return None;
                }
                if oxabl_common::INJECTION_ENABLED
                    && let Some(text) = self.read(path)
                {
                    // A real read reaches a query boundary at each file, where a
                    // write that waits unwinds it: the hold does the same.
                    oxabl_common::hold_if_injected_unless(
                        oxabl_common::panic_sites::HIERARCHY_INDEX,
                        &text,
                        crate::subtypes::report_hold,
                        || {
                            salsa::Database::unwind_if_revision_cancelled(self.snapshot);
                            cancelled()
                        },
                    );
                    oxabl_common::panic_if_injected(
                        oxabl_common::panic_sites::HIERARCHY_INDEX,
                        &text,
                    );
                    marked(&text);
                }
                let facts = self.facts(path);
                read();
                Some(ClassFile {
                    path: path.clone(),
                    facts,
                })
            }),
            &|path| self.resolver(path),
        );
        (!stopped.get()).then_some(built)
    }
}

impl ClassFiles for HierarchyUnit<'_> {
    fn builtin_catalog_behind(&self) -> bool {
        self.snapshot.config().pipeline.builtin_catalog_behind()
    }

    fn path_of(&self, file: IndexedFileId) -> Option<PathBuf> {
        HierarchyUnit::path_of(self, file)
    }

    fn resolver(&self, path: &Path) -> Rc<dyn WorkspaceIndex + '_> {
        HierarchyUnit::resolver(self, path)
    }

    fn facts(&self, path: &Path) -> Arc<FileFacts> {
        HierarchyUnit::facts(self, path)
    }
}

/// Run `answer` over a snapshot with `overlay` over the configured file
/// system. `None` when a concurrent write cancelled the read.
pub fn with_hierarchy<T>(
    snapshot: &AnalysisDatabase,
    overlay: HashMap<PathBuf, Arc<str>>,
    answer: impl FnOnce(&HierarchyUnit<'_>) -> T,
) -> Option<T> {
    let _held = HeldSnapshot::mark();
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let config = snapshot.config();
        let unit = HierarchyUnit {
            snapshot,
            fs: OverlayFs {
                overlay,
                inner: Arc::clone(&config.fs),
            },
            resolvers: RefCell::default(),
            bases: RefCell::default(),
            opened: RefCell::default(),
        };
        answer(&unit)
    }))
    .ok()
}

/// The files `effects` read from disk that are open with other text: their
/// effects are not the ones the editor shows. `from_buffer` was read from its
/// buffer.
fn unsaved_sources(
    effects: &oxabl_pipeline::WorkspaceEffects,
    fs: &OverlayFs,
    from_buffer: Option<&Path>,
) -> Vec<PathBuf> {
    // The open buffers are few; the files the summaries read can be thousands.
    let mut unsaved: Vec<PathBuf> = fs
        .overlay
        .iter()
        .filter(|(path, _)| Some(path.as_path()) != from_buffer)
        .filter(|(path, _)| effects.reads(path, &crate::session::canonical_path))
        .filter(|(path, open)| fs.inner.read(path).ok().as_deref() != Some(open.as_ref()))
        .map(|(path, _)| path.clone())
        .collect();
    unsaved.sort();
    unsaved
}

/// The uses of the name at byte `offset` of the open `buffer`, from the cached
/// [`navigation_model`] and the expansion that diagnostics read: after the first
/// request on a revision of the buffer it analyses nothing. Includes are read as
/// diagnostics read them, from disk. The buffer is its own root, so a file with
/// a selected includer context goes through [`compute_navigation`].
///
/// `Ok(Err(reason))` when the preprocessing of the buffer failed. `None` when a
/// concurrent write cancelled the read.
pub fn compute_highlights(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
    offset: u32,
) -> Option<Result<NavigationAnswer, String>> {
    if oxabl_common::INJECTION_ENABLED
        && let Ok(text) = salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
            buffer.text(snapshot).clone()
        }))
    {
        oxabl_common::hold_if_injected_with(
            oxabl_common::panic_sites::LSP_HIGHLIGHTS,
            &text,
            || {
                use std::io::Write as _;
                let _ = writeln!(
                    std::io::stderr(),
                    "OXABL-TEST-HOLD started: {}",
                    oxabl_common::panic_sites::LSP_HIGHLIGHTS
                );
            },
        );
    }
    cached_navigation(snapshot, buffer, schema, None, |navigation, root| {
        NavigationAnswer {
            highlights: navigation.highlights(root, offset),
            ..NavigationAnswer::default()
        }
    })
}

/// The semantic tokens of the open `buffer`, in the bytes of `range` when
/// given, from the same cached analysis as [`compute_highlights`] and with the
/// same conditions.
pub fn compute_semantic_tokens(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
    range: Option<(u32, u32)>,
    overlay: HashMap<PathBuf, Arc<str>>,
) -> Option<Result<NavigationAnswer, String>> {
    cached_navigation(
        snapshot,
        buffer,
        schema,
        Some(overlay),
        |navigation, root| {
            let mut dependencies = Vec::new();
            let tokens =
                navigation.semantic_tokens_reading(root, to_span(range), &mut dependencies);
            NavigationAnswer {
                tokens,
                dependencies,
                ..NavigationAnswer::default()
            }
        },
    )
}

/// The document links of the open `buffer`, from the same cached analysis as
/// [`compute_highlights`] and [`compute_semantic_tokens`].
pub fn compute_links(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
) -> Option<Result<NavigationAnswer, String>> {
    cached_navigation(snapshot, buffer, schema, None, |navigation, _root| {
        NavigationAnswer {
            links: navigation.links(),
            ..NavigationAnswer::default()
        }
    })
}

fn to_span(range: Option<(u32, u32)>) -> Option<oxabl_pipeline::Span> {
    range.map(|(start, end)| oxabl_pipeline::Span { start, end })
}

/// Answer from the [`navigation_model`] of `buffer` and the expansion that
/// diagnostics read, with the buffer's own text as the only text of the answer.
fn cached_navigation(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
    schema: SchemaHandle,
    overlay: Option<HashMap<PathBuf, Arc<str>>>,
    answer: impl FnOnce(&oxabl_pipeline::Navigation<'_, '_>, &Path) -> NavigationAnswer,
) -> Option<Result<NavigationAnswer, String>> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        let root = buffer
            .path(snapshot)
            .clone()
            .ok_or_else(|| "the buffer has no path".to_string())?;
        let Some(model) = navigation_model(snapshot, buffer, schema) else {
            return Err("its preprocessing failed".to_string());
        };
        let expansion = expanded_text(snapshot, buffer);
        let index = SnapshotIndex::new(snapshot, Some(&root), expansion.search_base());
        let config = snapshot.config();
        let file_of = |id: IndexedFileId| {
            config
                .index
                .file_by_id(id)
                .map(|file| file.path(snapshot).clone())
        };
        let overlay_fs = overlay.map(|overlay| OverlayFs {
            overlay,
            inner: Arc::clone(&config.fs),
        });
        let fs: &dyn FileSystem = match &overlay_fs {
            Some(overlay_fs) => overlay_fs,
            None => &*config.fs,
        };
        let run = LintPipeline::new(&config.pipeline, fs).with_preprocess(config.preprocess);
        let handle = run.with_file(&root).with_index(&index);
        let navigation = match expanded_unit(snapshot, buffer) {
            Some(unit) => handle.navigation_with_unit(&expansion, &unit, model, &file_of),
            None => handle.navigation_with(&expansion, model, &file_of),
        };
        let Some(navigation) = navigation else {
            return Err("its preprocessing failed".to_string());
        };
        let mut answer = answer(&navigation, &root);
        answer.texts.insert(
            search::normalize_lexically(&root),
            Arc::from(buffer.text(snapshot).as_str()),
        );
        Ok(answer)
    }))
    .ok()
}

/// `file` as the expansion of `root` spells it, so a path that reaches it
/// through a symbolic link or a `.` segment still names it.
pub(crate) fn spelled_as_expanded(expansion: &Expansion, root: &Path, file: &Path) -> PathBuf {
    let wanted = crate::session::canonical_path(file);
    if crate::session::canonical_path(root) == wanted {
        return root.to_path_buf();
    }
    expansion
        .expanded()
        .into_iter()
        .flat_map(|expanded| expanded.include_expansions())
        .map(|expansion| expansion.path.to_path_buf())
        .find(|path| crate::session::canonical_path(path) == wanted)
        .unwrap_or_else(|| file.to_path_buf())
}

/// Open buffers over a file system, keyed by canonical path.
pub struct OverlayFs {
    pub overlay: HashMap<PathBuf, Arc<str>>,
    pub inner: Arc<dyn FileSystem>,
}

impl FileSystem for OverlayFs {
    fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
        // With no open buffer there is nothing to find, so no path to resolve.
        let text = (!self.overlay.is_empty())
            .then(|| {
                self.overlay
                    .get(path)
                    .or_else(|| self.overlay.get(&crate::session::canonical_path(path)))
            })
            .flatten();
        match text {
            Some(text) => Ok(Arc::clone(text)),
            None => self.inner.read(path),
        }
    }

    fn exists(&self, path: &Path) -> bool {
        self.overlay.contains_key(path) || self.inner.exists(path)
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        let candidate = dir.join(relative);
        if self.overlay.contains_key(&candidate) {
            return Some(candidate);
        }
        self.inner.resolve_existing_in(dir, relative)
    }

    /// The disk's entries: an open buffer is a file on disk or not at all.
    fn list_dir(&self, dir: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
        self.inner.list_dir(dir)
    }
}

/// The include file paths a buffer transitively depends on, for the watcher's
/// `*.i` → buffer matching (R17). Computed via the memoized expansion query, so
/// this is cheap on an unchanged buffer. Empty on a fatal preprocessing error.
///
/// `None` means the snapshot read was **cancelled** by a concurrent main-thread
/// write, exactly as in [`compute_diagnostics`] — and for the same reason it
/// needs its own [`salsa::Cancelled::catch`] rather than borrowing the caller's
/// panic guard. Salsa unwinds at the top of every fetch once the cancellation
/// flag is set, so without this catch a cancellation here surfaces as a
/// contained *panic*: the server logs an ordinary race as a bug, and the caller
/// — which cannot tell the two apart — would commit the empty dependency set
/// that a panic degrades to. A buffer with no recorded dependencies is never
/// re-triggered by an edit to an `.i` it includes, so it silently stops being
/// re-analyzed until it is edited directly. An absent answer is the honest one:
/// the previous dependency set is still the best information available.
pub fn buffer_dependencies(snapshot: &AnalysisDatabase, buffer: Buffer) -> Option<Vec<PathBuf>> {
    oxabl_common::panic_if_injected(
        oxabl_common::panic_sites::LSP_DEPENDENCIES,
        buffer.text(snapshot),
    );
    // Unwind-safety is asserted for the same reason as in `compute_diagnostics`:
    // the snapshot's `Arc<dyn FileSystem>` and `Arc<IndexHandle>` are not
    // `RefUnwindSafe`, but salsa's snapshots are designed to cross
    // `Cancelled::catch`'s boundary and the index registry stays correct across
    // one — see the fuller note there.
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        expanded_text(snapshot, buffer).dependency_paths().to_vec()
    }))
    .ok()
}

/// The text of the `&IF` branches a buffer does not compile, in its own bytes,
/// from the memoized expansion its diagnostics read
/// ([`oxabl_analyze::ExpandedFile::inactive_regions`]). Empty on a fatal
/// preprocessing error. `None` when a concurrent write cancelled the read, as
/// in [`buffer_dependencies`].
pub fn buffer_inactive_regions(
    snapshot: &AnalysisDatabase,
    buffer: Buffer,
) -> Option<Vec<oxabl_ast::Span>> {
    salsa::Cancelled::catch(std::panic::AssertUnwindSafe(|| {
        expanded_text(snapshot, buffer)
            .expanded()
            .map(|expanded| expanded.inactive_regions())
            .unwrap_or_default()
    }))
    .ok()
}

/// The tracked expansion query, exposed for tests that exercise early cutoff.
#[cfg(test)]
pub(crate) fn expanded_text_for_test(db: &AnalysisDatabase, buffer: Buffer) -> Expansion {
    expanded_text(db, buffer)
}

/// One index question driven directly, for the tests that pin per-key early
/// cutoff.
///
/// Test-only, and deliberately not a public entry point: the server has no reason
/// to ask the index anything outside a query — every real lookup is nested inside
/// `diagnostics`, which is what forms the dependency edges. A public sibling would
/// be a second way in, with its own cancellation-catch obligation and nothing
/// calling it.
#[cfg(test)]
pub(crate) fn indexed_members_for_test(
    db: &AnalysisDatabase,
    class: &str,
) -> IndexAnswer<Arc<ClassMembers>> {
    SnapshotIndex::new(db, None, None).class_members(&IndexName::new(class))
}

/// The class descriptor lookup, for the same reason as the members one.
#[cfg(test)]
pub(crate) fn indexed_class_for_test(
    db: &AnalysisDatabase,
    class: &str,
) -> IndexAnswer<Arc<ClassDescriptor>> {
    SnapshotIndex::new(db, None, None).class(&IndexName::new(class))
}

/// Wait at the hold site of the hint analysis, in test builds, after a line on
/// stderr that tells a test the analysis runs.
fn hold_hints(site: &str, text: &str) {
    let mut held = false;
    oxabl_common::hold_if_injected_with(site, text, || {
        held = true;
        crate::stderr::log(&format!("OXABL-TEST-HOLD started: {site}"));
    });
    if held {
        crate::stderr::log(&format!("OXABL-TEST-HOLD ended: {site}"));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use salsa::Setter;

    fn config_with(source_fs: oxabl_workspace::InMemoryFileSystem) -> AnalysisConfig {
        AnalysisConfig {
            fs: Arc::new(source_fs),
            preprocess: true,
            ..Default::default()
        }
    }

    fn db_with(source_fs: oxabl_workspace::InMemoryFileSystem) -> AnalysisDatabase {
        AnalysisDatabase::new(config_with(source_fs))
    }

    /// The tools find an edit that no client announced by comparing the state each
    /// registered file was read in with the disk: only a file that differs is
    /// found, and bumping it makes it read as current again.
    #[test]
    fn only_the_files_that_changed_on_disk_are_found_and_bumped() {
        let dir = tempfile::tempdir().expect("a directory");
        let at = |name: &str| search::normalize_lexically(&dir.path().join(name));
        let (kept, edited, include, late) = (at("kept.p"), at("edited.p"), at("x.i"), at("late.p"));
        for path in [&kept, &edited, &include] {
            std::fs::write(path, "MESSAGE 1.\n").expect("a file");
        }
        let mut db = AnalysisDatabase::new(AnalysisConfig::default());
        let index = Arc::clone(&db.config().index);
        for path in [&kept, &edited, &late] {
            index.file_for(&db, path);
        }
        index.include_for(&db, &include);
        assert!(
            changed_on_disk(&index.disk_states()).is_empty(),
            "nothing changed yet, and a file that is missing in both places has not changed"
        );

        std::fs::write(&edited, "MESSAGE 1000.\n").expect("a longer file");
        std::fs::remove_file(&include).expect("a deleted include");
        std::fs::write(&late, "MESSAGE 2.\n").expect("a file that appeared");
        let mut expected = vec![edited, include, late];
        expected.sort();
        let found = changed_on_disk(&index.disk_states());
        assert_eq!(found, expected, "the unchanged file must not be found");

        assert!(index.bump_changed(&mut db, &found));
        assert!(
            changed_on_disk(&index.disk_states()).is_empty(),
            "a bumped file reads as current"
        );
    }

    /// The registry keeps one state for each file it reads, so the state must not
    /// carry a second copy of the path that keys it.
    #[test]
    fn a_registered_state_holds_no_path() {
        assert!(
            std::mem::size_of::<crate::session::DiskState>() <= 64,
            "{} bytes",
            std::mem::size_of::<crate::session::DiskState>()
        );
    }

    /// A snapshot taken before a configuration change registers a file after it:
    /// the file must still read the installed environment, not the snapshot's.
    #[test]
    fn a_file_registered_from_an_old_snapshot_reads_the_installed_environment() {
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
        let old = AnalysisConfig {
            fs: Arc::new(fs),
            pipeline: Arc::new(configured("UNIX")),
            ..Default::default()
        };
        let index = Arc::clone(&old.index);
        let mut db = AnalysisDatabase::new(old.clone());
        let snapshot = db.clone();

        let new_pipeline = configured("WIN32");
        index.set_environment(&mut db, &new_pipeline);
        db.set_config(AnalysisConfig {
            pipeline: Arc::new(new_pipeline),
            ..old
        });

        let parent = |db: &AnalysisDatabase| match indexed_class_for_test(db, "pkg.Mid") {
            IndexAnswer::Found(class) => class.inherits.as_ref().map(|n| n.as_str().to_string()),
            _ => None,
        };
        assert_eq!(parent(&snapshot).as_deref(), Some("pkg.winbase"));
        assert_eq!(parent(&db).as_deref(), Some("pkg.winbase"));
    }

    /// The shared guard both diagnostics paths go through (R8). Client-observable
    /// behavior cannot tell a contained panic from a dead worker thread, so the
    /// guard's real contract — *return normally* with both halves degraded, so
    /// the worker's later `send` is reached — is pinned here rather than e2e.
    ///
    /// Injected panics via `oxabl_common`'s test-only `test-panics` feature; no
    /// ABL input panics.
    #[test]
    fn analyze_guarded_contains_a_panic_in_either_query() {
        for site in [
            oxabl_common::panic_sites::LSP_DIAGNOSTICS,
            oxabl_common::panic_sites::LSP_DEPENDENCIES,
        ] {
            let db = db_with(oxabl_workspace::InMemoryFileSystem::new());
            let text =
                format!("/* OXABL-TEST-PANIC:{site} */\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
            let buffer = Buffer::new(&db, text, None);
            let schema = SchemaHandle::new(&db, 0);

            let previous = std::panic::take_hook();
            std::panic::set_hook(Box::new(|_| {}));
            let analysis = crate::analyze_guarded(&db, buffer, schema, "file:///injected.p");
            std::panic::set_hook(previous);

            assert!(
                analysis.diagnostics.is_none(),
                "a panic at {site} must degrade to no diagnostics"
            );
            assert!(
                analysis.dependencies.is_none(),
                "a panic at {site} must degrade dependencies together with diagnostics"
            );
            assert!(
                analysis.panicked,
                "a panic at {site} must be reported as a panic, not as a cancellation — \
                 the scheduler retries the latter and must not retry the former"
            );
        }
    }

    /// The healthy shape of the dependency half: `Some`, so "no trustworthy
    /// answer" (`None`) stays distinguishable from "this file includes nothing"
    /// (`Some(vec![])`). The distinction is what keeps a cancelled run from
    /// erasing a buffer's watcher registration.
    #[test]
    fn dependencies_are_present_on_a_healthy_buffer() {
        let db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let buffer = Buffer::new(&db, "MESSAGE \"hi\".\n".to_string(), None);

        assert_eq!(
            buffer_dependencies(&db, buffer),
            Some(Vec::new()),
            "a file with no includes has an empty set, not an absent one"
        );
    }

    /// The same helper on a healthy buffer still returns real results, so the
    /// guard has not swallowed the normal path.
    #[test]
    fn analyze_guarded_passes_through_a_healthy_buffer() {
        let db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let buffer = Buffer::new(
            &db,
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n".to_string(),
            None,
        );
        let schema = SchemaHandle::new(&db, 0);

        let analysis = crate::analyze_guarded(&db, buffer, schema, "file:///healthy.p");
        assert!(!analysis.panicked);
        let diagnostics = analysis
            .diagnostics
            .expect("a healthy buffer yields diagnostics");
        assert!(diagnostics.all().any(|c| c.diagnostic.code.0 == "LINT0002"));
    }

    #[test]
    fn diagnostics_recompute_on_change_memo_on_stable() {
        let mut db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let buffer = Buffer::new(
            &db,
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n".to_string(),
            None,
        );
        let schema = SchemaHandle::new(&db, 0);

        // An unused variable → LINT0002.
        let d1 = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(d1.all().any(|c| c.diagnostic.code.0 == "LINT0002"));

        // Recompute on unchanged input returns the same set (memo hit; equal).
        let d2 = compute_diagnostics(&db, buffer, schema).unwrap();
        assert_eq!(d1, d2);

        // Editing the buffer to *read* x clears the unused-variable diagnostic.
        buffer
            .set_text(&mut db)
            .to("DEFINE VARIABLE x AS INTEGER NO-UNDO.\nMESSAGE x.\n".to_string());
        let d3 = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(
            !d3.all().any(|c| c.diagnostic.code.0 == "LINT0002"),
            "expected the unused-variable diagnostic to clear, got {:?}",
            d3.all().map(|c| c.diagnostic.code.0).collect::<Vec<_>>()
        );
    }

    /// `{&FILE-NAME}` is the buffer's own name in the expansion the diagnostics
    /// read, as it is in the edge set: a buffer with a path decides a branch on it,
    /// and one with none has no name to decide on.
    #[test]
    fn the_expansion_names_the_buffer_for_file_name() {
        let db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let text = "&IF \"{&FILE-NAME}\" MATCHES \"*.w\" &THEN\nMESSAGE 1.\n&ENDIF\n";
        let has_unknown_name = |path: Option<&str>| {
            let buffer = Buffer::new(&db, text.to_string(), path.map(std::path::PathBuf::from));
            let schema = SchemaHandle::new(&db, 0);
            compute_diagnostics(&db, buffer, schema)
                .unwrap()
                .all()
                .any(|c| c.diagnostic.code.0 == "PREPROC009")
        };

        assert!(!has_unknown_name(Some("/proj/main.w")));
        assert!(has_unknown_name(None));
    }

    #[test]
    fn early_cutoff_on_byte_identical_edit() {
        let mut db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let text = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n".to_string();
        let buffer = Buffer::new(&db, text.clone(), None);

        let e1 = expanded_text_for_test(&db, buffer);

        // Setting the input to a byte-identical value bumps the input revision,
        // so `expanded_text` re-executes — but produces an equal `Expansion`,
        // which salsa backdates. This is the enabling property: `Expansion`
        // derives `PartialEq`/`Eq` for exactly this comparison (KTD2).
        buffer.set_text(&mut db).to(text);
        let e2 = expanded_text_for_test(&db, buffer);
        assert_eq!(e1, e2, "byte-identical edit must yield identical expansion");
    }

    /// The checks for a pending write of one computation of the diagnostics of
    /// `statements` statements after `head`, with the rule `off` turned off.
    fn checks_of(head: &str, statements: usize, off: Option<&str>) -> usize {
        let checks = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let mut fs = oxabl_workspace::InMemoryFileSystem::new();
        fs.insert(
            PathBuf::from("/inc.i"),
            "DEFINE VARIABLE y AS INTEGER NO-UNDO.\n",
        );
        let mut config = config_with(fs);
        if let Some(rule) = off {
            let severities = &mut Arc::make_mut(&mut config.pipeline).lint_severities;
            severities.base_mut().set_rule(rule, None);
        }
        let db = AnalysisDatabase::counting_checks(config, Arc::clone(&checks));
        let text = format!(
            "{head}DEFINE VARIABLE x AS INTEGER NO-UNDO.\n{}MESSAGE x.\n",
            "x = x + 1.\n".repeat(statements)
        );
        let buffer = Buffer::new(&db, text, None);
        let schema = SchemaHandle::new(&db, 0);
        compute_diagnostics(&db, buffer, schema).unwrap();
        checks.load(std::sync::atomic::Ordering::Relaxed)
    }

    /// A write to a buffer waits until a running analysis stops, and it stops
    /// only where it checks for the write. So the parse and each walk of the
    /// statements must check at each statement: an analysis of a large file
    /// then never makes an edit wait for its end.
    #[test]
    fn an_analysis_checks_for_a_pending_write_at_each_statement_of_each_walk() {
        // Without an include the parse of the text serves the analysis; with
        // one the expansion is parsed.
        for head in ["", "{/inc.i}\n"] {
            let (small, large) = (checks_of(head, 100, None), checks_of(head, 1100, None));
            // The parse, the two passes of the resolve and the check.
            assert!(
                large - small >= 4 * 1000,
                "{head:?}: a walk of the statements does not check: {small} checks, then \
                 {large} with 1000 statements more"
            );
        }
    }

    /// Each lint rule walks the whole file, so the analysis also checks before
    /// each rule that runs.
    #[test]
    fn an_analysis_checks_for_a_pending_write_at_each_lint_rule() {
        let all = checks_of("", 100, None);
        let without = checks_of("", 100, Some("LINT0002"));
        assert!(
            without < all,
            "a rule that runs does not check: {all} checks with it, {without} without it"
        );
    }

    /// The property the two-phase split exists for (KTD2): after a byte-identical
    /// edit the expansion re-executes and backdates, so the *expensive* second
    /// phase — parse, semantic, lint — is skipped entirely.
    ///
    /// Asserted on salsa's own execution events rather than on equal outputs,
    /// because equal outputs are also what a full recompute produces: only the
    /// event log can tell a cutoff from a coincidence. Rewiring the queries onto
    /// the pipeline is exactly the edit that could lose this.
    #[test]
    fn byte_identical_edit_skips_the_collect_phase() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut db = AnalysisDatabase::recording(
            config_with(oxabl_workspace::InMemoryFileSystem::new()),
            Arc::clone(&executed),
        );
        let text = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nMESSAGE x.\n".to_string();
        let buffer = Buffer::new(&db, text.clone(), None);
        let schema = SchemaHandle::new(&db, 0);

        let first = compute_diagnostics(&db, buffer, schema).unwrap();
        {
            let log = executed.lock().unwrap();
            assert!(
                log.iter().any(|e| e.contains("diagnostics")),
                "the cold run must execute the collect phase, got {log:?}"
            );
        }

        executed.lock().unwrap().clear();
        buffer.set_text(&mut db).to(text);
        let second = compute_diagnostics(&db, buffer, schema).unwrap();

        let log = executed.lock().unwrap();
        assert!(
            log.iter().any(|e| e.contains("expanded_text")),
            "the expansion itself re-executes (its input revision moved), got {log:?}"
        );
        assert!(
            !log.iter().any(|e| e.contains("diagnostics")),
            "an equal expansion must backdate and skip parse/semantic/lint, got {log:?}"
        );
        assert_eq!(first, second);
    }

    /// A buffer that expands to itself has one unit: the raw unit that the
    /// outline reads is the one the diagnostics made, and a byte-identical
    /// edit makes neither again.
    #[test]
    fn an_identity_buffer_is_lexed_and_parsed_once_for_its_revision() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut db = AnalysisDatabase::recording(
            config_with(oxabl_workspace::InMemoryFileSystem::new()),
            Arc::clone(&executed),
        );
        let text = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nMESSAGE x.\n".to_string();
        let buffer = Buffer::new(&db, text.clone(), Some(PathBuf::from("/src/main.p")));
        let schema = SchemaHandle::new(&db, 0);

        compute_diagnostics(&db, buffer, schema).unwrap();
        let raw = buffer_raw_unit(&db, buffer, &text).expect("a raw unit");
        let unit = buffer_unit(&db, buffer, &text).expect("an expanded unit").1;
        assert!(
            unit.raw().is_some_and(|made| Arc::ptr_eq(made, &raw)),
            "the outline reads the unit that the diagnostics made"
        );
        assert!(buffer_raw_unit(&db, buffer, "other text").is_none());
        let made = |log: &[String]| {
            log.iter()
                .filter(|e| e.contains("expanded_unit") || e.contains("raw_unit"))
                .count()
        };
        assert_eq!(
            made(&executed.lock().unwrap()),
            2,
            "{:?}",
            executed.lock().unwrap()
        );

        executed.lock().unwrap().clear();
        buffer.set_text(&mut db).to(text.clone());
        compute_diagnostics(&db, buffer, schema).unwrap();
        let again = buffer_raw_unit(&db, buffer, &text).expect("a raw unit");
        assert!(
            Arc::ptr_eq(&again, &raw),
            "a byte-identical edit keeps the unit"
        );
        let log = executed.lock().unwrap();
        assert!(
            !log.iter().any(|e| e.contains("expanded_unit")),
            "a byte-identical edit does not make the expanded unit again: {log:?}"
        );
    }

    #[test]
    fn schema_handle_revision_invalidates() {
        // Bumping the schema handle recomputes diagnostics even though the
        // buffer is unchanged (the R16 hot-reload dependency edge exists).
        let mut db = db_with(oxabl_workspace::InMemoryFileSystem::new());
        let buffer = Buffer::new(&db, "MESSAGE \"hi\".\n".to_string(), None);
        let schema = SchemaHandle::new(&db, 0);

        let _ = compute_diagnostics(&db, buffer, schema).unwrap();
        schema.set_revision(&mut db).to(1);
        // Recompute succeeds after the bump (no panic / stale-handle issue).
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();
    }

    // -----------------------------------------------------------------------
    // The incremental cross-file index (U11: R8, R9, R10)
    // -----------------------------------------------------------------------

    /// A filesystem whose contents can change *after* the database was built —
    /// which is the whole subject here, and something `InMemoryFileSystem` cannot
    /// do because its `insert` takes `&mut self` and the config holds it behind an
    /// `Arc`.
    struct EditableFs {
        files: std::sync::RwLock<HashMap<PathBuf, String>>,
    }

    impl EditableFs {
        fn new(files: &[(&str, &str)]) -> Arc<Self> {
            Arc::new(EditableFs {
                files: std::sync::RwLock::new(
                    files
                        .iter()
                        .map(|(p, s)| (PathBuf::from(p), (*s).to_string()))
                        .collect(),
                ),
            })
        }

        /// Rewrite a file, as a save in another editor or a branch switch would.
        fn write(&self, path: &str, source: &str) {
            self.files
                .write()
                .unwrap()
                .insert(PathBuf::from(path), source.to_string());
        }
    }

    impl FileSystem for EditableFs {
        fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
            self.files
                .read()
                .unwrap()
                .get(path)
                .map(|s| Arc::from(s.as_str()))
                .ok_or_else(|| std::io::Error::from(std::io::ErrorKind::NotFound))
        }

        fn exists(&self, path: &Path) -> bool {
            self.files.read().unwrap().contains_key(path)
        }
    }

    /// A parent class with one public method. Synthetic.
    const PARENT: &str = "CLASS orders.calc-base:\n\
                          METHOD PUBLIC INTEGER calc-total():\n\
                          RETURN 0.\n\
                          END METHOD.\n\
                          END CLASS.";

    /// The same parent with a different method *body* and an identical header and
    /// member list — the edit whose facts compare equal, so an incremental cache
    /// must backdate rather than propagate.
    const PARENT_OTHER_BODY: &str = "CLASS orders.calc-base:\n\
                                     METHOD PUBLIC INTEGER calc-total():\n\
                                     RETURN 1 + 1.\n\
                                     END METHOD.\n\
                                     END CLASS.";

    /// The same parent with the method gone. Now the child's call resolves to
    /// nothing, which is the observable a stale cached answer would hide.
    const PARENT_WITHOUT_MEMBER: &str = "CLASS orders.calc-base:\n\
                                         END CLASS.";

    /// An unrelated class in an unrelated file, so "invalidates that parent and
    /// not this one" has two keys to distinguish.
    const OTHER: &str = "CLASS orders.audit-log:\n\
                         METHOD PUBLIC VOID note():\n\
                         END METHOD.\n\
                         END CLASS.";

    const PARENT_PATH: &str = "/src/orders/calc-base.cls";
    const OTHER_PATH: &str = "/src/orders/audit-log.cls";
    const CHILD_PATH: &str = "/src/orders/child.cls";

    /// A subclass calling the inherited method. With the parent resolved this is
    /// clean; with it unresolved — or with the member gone — the call is a
    /// `LINT0001` undefined-symbol finding.
    const CHILD: &str = "CLASS orders.child INHERITS orders.calc-base:\n\
                         METHOD PUBLIC VOID run-it():\n\
                         DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n\
                         v-total = calc-total().\n\
                         MESSAGE v-total.\n\
                         END METHOD.\n\
                         END CLASS.";

    fn searching_config(fs: Arc<dyn FileSystem>) -> AnalysisConfig {
        AnalysisConfig {
            fs,
            pipeline: Arc::new(PipelineConfig {
                include_paths: vec![PathBuf::from("/src")],
                ..PipelineConfig::default()
            }),
            preprocess: true,
            ..Default::default()
        }
    }

    fn undefined(diagnostics: &CollectedDiagnostics) -> bool {
        diagnostics.all().any(|c| c.diagnostic.code.0 == "LINT0001")
    }

    /// Bump one file's index input the way the watcher does. Cloned out of the
    /// configuration first because the bump needs `&mut db`.
    fn bump(db: &mut AnalysisDatabase, path: &str) -> bool {
        let index = Arc::clone(&db.config().index);
        index.bump(db, Path::new(path))
    }

    /// A label in an include carries the include's text as the expansion read
    /// it, so a client places it against the same bytes even after the file
    /// changes on disk before the watcher reports it.
    #[test]
    fn a_label_in_an_include_keeps_the_text_the_expansion_read() {
        let first = "DEFINE VARIABLE dup-v AS INTEGER NO-UNDO.\n";
        let fs = EditableFs::new(&[("/src/dup.i", first)]);
        let db = AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(
            &db,
            "{dup.i}\nDEFINE VARIABLE dup-v AS INTEGER NO-UNDO.\nMESSAGE dup-v.\n".to_string(),
            Some(PathBuf::from("/src/dup.p")),
        );
        let schema = SchemaHandle::new(&db, 0);
        let label_text = |d: &CollectedDiagnostics| {
            let found = d
                .all()
                .find(|c| c.diagnostic.code.0 == "SEM0001")
                .expect("the root declares the name again");
            let label = &found.diagnostic.labels[0];
            let file = d
                .label_files
                .iter()
                .find(|f| f.file == label.span.file)
                .expect("the label's file is listed");
            assert_eq!(file.path, PathBuf::from("/src/dup.i"));
            let text = file.text.as_deref().expect("the text the expansion read");
            text[label.span.span.start as usize..label.span.span.end as usize].to_string()
        };
        assert_eq!(
            label_text(&compute_diagnostics(&db, buffer, schema).unwrap()),
            "dup-v"
        );

        // Saved elsewhere, not yet reported: the memoized answer still holds
        // the bytes its offsets are in.
        fs.write(
            "/src/dup.i",
            "/* a longer first line */\nDEFINE VARIABLE dup-v AS INTEGER.\n",
        );
        assert_eq!(
            label_text(&compute_diagnostics(&db, buffer, schema).unwrap()),
            "dup-v"
        );
    }

    /// AE4 at the substrate level: the child resolves against the parent, the
    /// parent changes on disk, and the child's next computation reflects the
    /// change instead of the memoized answer.
    #[test]
    fn a_parent_change_on_disk_recomputes_the_dependent_buffer() {
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT), (CHILD_PATH, PARENT)]);
        let mut db =
            AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(
            &db,
            CHILD.to_string(),
            Some(PathBuf::from("/src/orders/child.cls")),
        );
        let schema = SchemaHandle::new(&db, 0);

        let before = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(
            !undefined(&before),
            "the inherited call resolves through the index, got {:?}",
            before
                .all()
                .map(|c| c.diagnostic.code.0)
                .collect::<Vec<_>>()
        );

        // The parent loses the method, and the watcher reports it.
        fs.write(PARENT_PATH, PARENT_WITHOUT_MEMBER);
        assert!(bump(&mut db, PARENT_PATH), "the parent was registered");

        let after = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(
            undefined(&after),
            "a dependency edit must reach the dependent buffer, not be served from \
             the memo: {:?}",
            after.all().map(|c| c.diagnostic.code.0).collect::<Vec<_>>()
        );
    }

    /// A parent whose member comes from an include is indexed through it, so an
    /// edit to the include must reach the dependent buffer as an edit to the
    /// parent would.
    #[test]
    fn an_include_the_parent_was_indexed_through_recomputes_the_dependent_buffer() {
        const BODY_PATH: &str = "/src/orders/calc-body.i";
        let fs = EditableFs::new(&[
            (
                PARENT_PATH,
                "CLASS orders.calc-base:\n{orders/calc-body.i}\nEND CLASS.",
            ),
            (
                BODY_PATH,
                "METHOD PUBLIC INTEGER calc-total():\nRETURN 0.\nEND METHOD.\n",
            ),
        ]);
        let mut db =
            AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(&db, CHILD.to_string(), Some(PathBuf::from(CHILD_PATH)));
        let schema = SchemaHandle::new(&db, 0);

        let before = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(
            !undefined(&before),
            "the inherited call resolves through the include"
        );

        fs.write(BODY_PATH, "");
        assert!(bump(&mut db, BODY_PATH), "the include was registered");

        let after = compute_diagnostics(&db, buffer, schema).unwrap();
        assert!(
            undefined(&after),
            "an edit to the include must reach the dependent buffer"
        );
    }

    /// The other half of R10: a change to a file this buffer never consulted must
    /// not recompute it. Asserted on salsa's execution log, because equal
    /// diagnostics are also what a full recompute produces — only the log can tell
    /// a validated memo from a repeat of the work.
    #[test]
    fn an_unrelated_file_change_does_not_recompute_the_buffer() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT), (OTHER_PATH, OTHER)]);
        let mut db = AnalysisDatabase::recording(
            searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>),
            Arc::clone(&executed),
        );
        let buffer = Buffer::new(&db, CHILD.to_string(), Some(PathBuf::from(CHILD_PATH)));
        let schema = SchemaHandle::new(&db, 0);
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();

        // Pull the unrelated file into the index so the change below has something
        // to bump — a file nothing ever looked at would be filtered out one step
        // earlier, which would make this a weaker test.
        assert!(matches!(
            indexed_members_for_test(&db, "orders.audit-log"),
            IndexAnswer::Found(_)
        ));

        executed.lock().unwrap().clear();
        fs.write(OTHER_PATH, "CLASS orders.audit-log:\nEND CLASS.");
        assert!(bump(&mut db, OTHER_PATH));
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();

        let log = executed.lock().unwrap();
        assert!(
            !log.iter().any(|e| e.contains("diagnostics")),
            "the buffer never consulted that file, so nothing about it may \
             recompute, got {log:?}"
        );
    }

    /// Per-key early cutoff, the sharp version: an edit to a parent's method
    /// **body** re-extracts that parent's facts, they compare equal, and the
    /// member-list query — which every consumer reads — never runs again.
    #[test]
    fn a_method_body_edit_backdates_before_reaching_the_member_list() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT), (OTHER_PATH, OTHER)]);
        let mut db = AnalysisDatabase::recording(
            searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>),
            Arc::clone(&executed),
        );
        let first = indexed_members_for_test(&db, "orders.calc-base");
        assert!(matches!(first, IndexAnswer::Found(_)));

        executed.lock().unwrap().clear();
        fs.write(PARENT_PATH, PARENT_OTHER_BODY);
        assert!(bump(&mut db, PARENT_PATH));
        let second = indexed_members_for_test(&db, "orders.calc-base");

        let log = executed.lock().unwrap();
        assert!(
            log.iter().any(|e| e.contains("indexed_facts")),
            "the file's revision moved, so its facts are re-extracted, got {log:?}"
        );
        assert!(
            !log.iter().any(|e| e.contains("indexed_class_members")),
            "equal facts must backdate, so the member list is not recomputed, \
             got {log:?}"
        );
        assert_eq!(first, second);
    }

    /// And when the member list genuinely *does* change, exactly one key
    /// recomputes: the edited parent's, not the unrelated class's.
    #[test]
    fn a_member_list_change_recomputes_one_key_not_both() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT), (OTHER_PATH, OTHER)]);
        let mut db = AnalysisDatabase::recording(
            searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>),
            Arc::clone(&executed),
        );
        let other_before = indexed_members_for_test(&db, "orders.audit-log");
        let _ = indexed_members_for_test(&db, "orders.calc-base");

        executed.lock().unwrap().clear();
        fs.write(PARENT_PATH, PARENT_WITHOUT_MEMBER);
        assert!(bump(&mut db, PARENT_PATH));
        let parent_after = indexed_members_for_test(&db, "orders.calc-base");
        let other_after = indexed_members_for_test(&db, "orders.audit-log");

        let log = executed.lock().unwrap();
        assert_eq!(
            log.iter()
                .filter(|e| e.contains("indexed_class_members"))
                .count(),
            1,
            "one member list changed, so one key recomputes, got {log:?}"
        );
        assert_eq!(
            log.iter().filter(|e| e.contains("indexed_facts")).count(),
            1,
            "and only the edited file is re-extracted, got {log:?}"
        );
        // The class is still declared, so it is still found — with an empty member
        // list. That distinction is the answer that changed.
        assert_eq!(
            parent_after,
            IndexAnswer::Found(Arc::default()),
            "the class still exists and now declares nothing"
        );
        assert_eq!(
            other_after, other_before,
            "the unrelated class's answer is untouched"
        );
    }

    /// The self-exclusion, in this backend: the buffer *is* the parent's file, and
    /// the buffer now declares a subclass of the class that file used to hold.
    /// Resolving it would inherit from the buffer's own — possibly stale — copy on
    /// disk.
    #[test]
    fn a_buffer_does_not_resolve_a_class_to_its_own_file_on_disk() {
        // An unread parent leaves the inherited call silent, so resolution is
        // observed through the type mismatch only a resolved call can produce.
        const MISMATCHED_CHILD: &str = "CLASS orders.child INHERITS orders.calc-base:\n\
                                        METHOD PUBLIC VOID run-it():\n\
                                        DEFINE VARIABLE v-flag AS LOGICAL NO-UNDO.\n\
                                        v-flag = calc-total().\n\
                                        MESSAGE v-flag.\n\
                                        END METHOD.\n\
                                        END CLASS.";
        fn judged(diagnostics: &CollectedDiagnostics) -> bool {
            diagnostics.all().any(|c| c.diagnostic.code.0 == "LINT0004")
        }
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT)]);
        let db = AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let schema = SchemaHandle::new(&db, 0);

        let itself = Buffer::new(
            &db,
            MISMATCHED_CHILD.to_string(),
            Some(PathBuf::from("/src/orders/./calc-base.cls")),
        );
        assert!(
            !judged(&compute_diagnostics(&db, itself, schema).unwrap()),
            "a file must not resolve a class to itself — including through a \
             differently spelled path"
        );

        // The control: any other file's buffer still resolves it.
        let neighbour = Buffer::new(
            &db,
            MISMATCHED_CHILD.to_string(),
            Some(PathBuf::from(CHILD_PATH)),
        );
        assert!(judged(
            &compute_diagnostics(&db, neighbour, schema).unwrap()
        ));

        // And a document with no path at all behaves like an unexcluded index,
        // which is the browser-shaped case.
        let anonymous = Buffer::new(&db, MISMATCHED_CHILD.to_string(), None);
        assert!(judged(
            &compute_diagnostics(&db, anonymous, schema).unwrap()
        ));
    }

    /// A panic while indexing somebody *else's* file is contained and reports no
    /// answer — never an empty diagnostic set committed as if the buffer were
    /// clean. The marker lives in the referenced file, which is what makes this a
    /// test of the index query rather than of the two guards already pinned above.
    #[test]
    fn a_panic_while_indexing_a_referenced_file_is_contained() {
        let site = oxabl_common::panic_sites::LSP_INDEX;
        let poisoned = format!("/* OXABL-TEST-PANIC:{site} */\n{PARENT}");
        let fs = EditableFs::new(&[(PARENT_PATH, &poisoned)]);
        let db = AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(&db, CHILD.to_string(), Some(PathBuf::from(CHILD_PATH)));
        let schema = SchemaHandle::new(&db, 0);

        let previous = std::panic::take_hook();
        std::panic::set_hook(Box::new(|_| {}));
        let analysis = crate::analyze_guarded(&db, buffer, schema, "file:///child.cls");
        std::panic::set_hook(previous);

        assert!(
            analysis.diagnostics.is_none(),
            "a panic in the index must degrade to no diagnostics, not to a clean file"
        );
        assert!(
            analysis.dependencies.is_none(),
            "and both halves degrade together"
        );
    }

    /// The registry is the watcher's early-out, and it must not answer for a file
    /// no lookup ever reached: there is nothing to invalidate and nothing to
    /// re-run.
    #[test]
    fn an_untouched_file_is_not_registered_and_cannot_be_bumped() {
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT), (OTHER_PATH, OTHER)]);
        let mut db =
            AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(&db, CHILD.to_string(), Some(PathBuf::from(CHILD_PATH)));
        let schema = SchemaHandle::new(&db, 0);
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();

        let index = Arc::clone(&db.config().index);
        assert!(
            index.knows(Path::new(PARENT_PATH)),
            "the parent was consulted, so it is registered"
        );
        assert!(
            !index.knows(Path::new(OTHER_PATH)),
            "nothing referenced the other file, so R6 keeps it unread"
        );
        assert!(
            !bump(&mut db, OTHER_PATH),
            "an unregistered file cannot be anyone's dependency"
        );
    }

    /// A configuration change (an `oxabl.toml` or `.df` edit) replaces the
    /// `AnalysisConfig`, and the index handle must survive it: it is the only route
    /// back to the per-file inputs, so a fresh registry would orphan them and every
    /// later disk change would silently invalidate nothing.
    #[test]
    fn the_index_handle_survives_a_configuration_change() {
        let fs = EditableFs::new(&[(PARENT_PATH, PARENT)]);
        let mut db =
            AnalysisDatabase::new(searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(&db, CHILD.to_string(), Some(PathBuf::from(CHILD_PATH)));
        let schema = SchemaHandle::new(&db, 0);
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();

        // What `Server::install_config` does: a new configuration carrying the same
        // handle forward.
        let carried = Arc::clone(&db.config().index);
        db.set_config(AnalysisConfig {
            index: carried,
            ..searching_config(Arc::clone(&fs) as Arc<dyn FileSystem>)
        });

        fs.write(PARENT_PATH, PARENT_WITHOUT_MEMBER);
        assert!(
            bump(&mut db, PARENT_PATH),
            "the file registered before the configuration change is still known"
        );
        assert!(undefined(
            &compute_diagnostics(&db, buffer, schema).unwrap()
        ));
    }
    /// A path that the effect summaries read as written. They make each path
    /// absolute first, and `/src/a.p` has no drive on Windows, so there it
    /// would become `C:\src\a.p` and miss the file of the test file system.
    fn abs(path: &str) -> String {
        match cfg!(windows) {
            true => format!("C:{}", path.replace('/', "\\")),
            false => path.to_string(),
        }
    }

    fn strict_config(fs: Arc<dyn FileSystem>) -> AnalysisConfig {
        let mut config = searching_config(fs);
        let pipeline = Arc::make_mut(&mut config.pipeline);
        pipeline.include_paths = vec![PathBuf::from(abs("/src"))];
        pipeline.schema = oxabl_schema::test_support::customer_schema();
        pipeline.schema_loaded = true;
        pipeline
            .lint_severities
            .base_mut()
            .enable_group("strict.transactions");
        config
    }

    fn tx004(db: &AnalysisDatabase, buffer: Buffer, schema: SchemaHandle) -> usize {
        compute_diagnostics(db, buffer, schema)
            .unwrap()
            .all()
            .filter(|d| d.diagnostic.code.0 == "TX004")
            .count()
    }

    #[test]
    fn summaries_cache_and_invalidate_transitive_callee_bodies() {
        let (a, b, main) = (abs("/src/a.p"), abs("/src/b.p"), abs("/src/main.p"));
        let fs = EditableFs::new(&[(&a, "RUN b.p."), (&b, "FIND FIRST Customer NO-LOCK.")]);
        let mut db = AnalysisDatabase::new(strict_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(
            &db,
            "DO TRANSACTION: RUN a.p. END.".into(),
            Some(main.clone().into()),
        );
        let schema = SchemaHandle::new(&db, 0);
        assert_eq!(tx004(&db, buffer, schema), 0);
        let first = effect_summaries(&db, buffer, schema);
        assert!(Arc::ptr_eq(&first, &effect_summaries(&db, buffer, schema)));
        fs.write(&b, "CREATE Customer.");
        assert!(bump(&mut db, &b));
        assert_eq!(tx004(&db, buffer, schema), 1);
        fs.write(&b, "FIND FIRST Customer NO-LOCK.");
        assert!(bump(&mut db, &b));
        assert_eq!(tx004(&db, buffer, schema), 0);
    }

    fn calls_config(fs: Arc<dyn FileSystem>) -> AnalysisConfig {
        let mut config = searching_config(fs);
        Arc::make_mut(&mut config.pipeline)
            .lint_severities
            .base_mut()
            .enable_group("strict.calls");
        config
    }

    fn cl003(db: &AnalysisDatabase, buffer: Buffer, schema: SchemaHandle) -> usize {
        compute_diagnostics(db, buffer, schema)
            .unwrap()
            .all()
            .filter(|d| d.diagnostic.code.0 == "CL003")
            .count()
    }

    #[test]
    fn class_contracts_follow_edits_to_the_supertypes_and_to_nothing_else() {
        let (base, shape, other, child) = (
            abs("/src/Base.cls"),
            abs("/src/Shape.cls"),
            abs("/src/Other.cls"),
            abs("/src/Child.cls"),
        );
        let fs = EditableFs::new(&[
            (&base, "CLASS Base ABSTRACT:\nEND CLASS."),
            (
                &abs("/src/Mid.cls"),
                "CLASS Mid ABSTRACT INHERITS Base:\nEND CLASS.",
            ),
            (&shape, "INTERFACE Shape:\nEND INTERFACE."),
            (&other, "CLASS Other:\nEND CLASS."),
        ]);
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut config = calls_config(Arc::clone(&fs) as Arc<dyn FileSystem>);
        Arc::make_mut(&mut config.pipeline).include_paths = vec![PathBuf::from(abs("/src"))];
        let mut db = AnalysisDatabase::recording(config, Arc::clone(&executed));
        let subclass = Buffer::new(
            &db,
            "CLASS Child INHERITS Mid IMPLEMENTS Shape:\nEND CLASS.".into(),
            Some(child.into()),
        );
        let apart = Buffer::new(
            &db,
            "CLASS Apart:\nEND CLASS.".into(),
            Some(abs("/src/Apart.cls").into()),
        );
        let schema = SchemaHandle::new(&db, 0);
        let codes = |db: &AnalysisDatabase, buffer: Buffer| -> Vec<String> {
            let found = compute_diagnostics(db, buffer, schema).unwrap();
            let codes = found.all().map(|d| d.diagnostic.code.0.to_string());
            codes.filter(|code| code.starts_with("CL")).collect()
        };
        assert_eq!(codes(&db, subclass), [""; 0]);
        assert_eq!(codes(&db, apart), [""; 0]);

        // A file that neither class reaches: no analysis runs again.
        assert!(matches!(
            indexed_members_for_test(&db, "Other"),
            IndexAnswer::Found(_)
        ));
        executed.lock().unwrap().clear();
        fs.write(
            &other,
            "CLASS Other:\nMETHOD PUBLIC VOID m():\nEND.\nEND CLASS.",
        );
        assert!(bump(&mut db, &other));
        assert_eq!(codes(&db, subclass), [""; 0]);
        assert_eq!(codes(&db, apart), [""; 0]);
        assert!(
            !executed
                .lock()
                .unwrap()
                .iter()
                .any(|e| e.contains("diagnostics"))
        );

        // The superclass of the superclass, then the interface: the subclass
        // is analysed again and the other class is not.
        let edits = [
            (
                &base,
                "CLASS Base ABSTRACT:\nMETHOD PUBLIC ABSTRACT VOID Draw().\nEND CLASS.",
                vec!["CL009"],
            ),
            (
                &shape,
                "INTERFACE Shape:\nMETHOD PUBLIC VOID Area().\nEND INTERFACE.",
                vec!["CL008", "CL009"],
            ),
        ];
        for (path, text, expected) in edits {
            executed.lock().unwrap().clear();
            fs.write(path, text);
            assert!(bump(&mut db, path));
            assert_eq!(codes(&db, apart), [""; 0]);
            assert!(
                !executed
                    .lock()
                    .unwrap()
                    .iter()
                    .any(|e| e.contains("diagnostics"))
            );
            let mut found = codes(&db, subclass);
            found.sort();
            assert_eq!(found, expected);
        }
    }

    #[test]
    fn parameter_lists_follow_edits_to_the_callee_and_its_includes() {
        let fs = EditableFs::new(&[
            (
                "/src/callee.p",
                "DEFINE INPUT PARAMETER a AS INTEGER NO-UNDO.",
            ),
            ("/src/other.p", "{head.i}\nMESSAGE 1."),
            (
                "/src/head.i",
                "DEFINE OUTPUT PARAMETER b AS INTEGER NO-UNDO.",
            ),
        ]);
        let mut db = AnalysisDatabase::new(calls_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(
            &db,
            "RUN callee.p (INPUT 1, INPUT 2).\nRUN other.p (INPUT 1).".into(),
            Some("/src/main.p".into()),
        );
        let schema = SchemaHandle::new(&db, 0);
        // The count differs for `callee.p`; the mode differs for `other.p`, whose
        // parameter an include defines.
        assert_eq!(cl003(&db, buffer, schema), 2);

        fs.write(
            "/src/callee.p",
            "DEFINE INPUT PARAMETER a AS INTEGER NO-UNDO.\nDEFINE INPUT PARAMETER c AS INTEGER NO-UNDO.",
        );
        assert!(bump(&mut db, "/src/callee.p"));
        assert_eq!(cl003(&db, buffer, schema), 1);

        fs.write(
            "/src/head.i",
            "DEFINE INPUT PARAMETER b AS INTEGER NO-UNDO.",
        );
        assert!(bump(&mut db, "/src/head.i"));
        assert_eq!(cl003(&db, buffer, schema), 0);
    }

    #[test]
    fn summaries_invalidate_includes_and_search_misses() {
        let (a, body_i, missing, main) = (
            abs("/src/a.p"),
            abs("/src/body.i"),
            abs("/src/missing.p"),
            abs("/src/main.p"),
        );
        let fs = EditableFs::new(&[(&a, "{body.i}"), (&body_i, "RUN missing.p.")]);
        let mut db = AnalysisDatabase::new(strict_config(Arc::clone(&fs) as Arc<dyn FileSystem>));
        let buffer = Buffer::new(
            &db,
            "DO TRANSACTION: RUN a.p. END.".into(),
            Some(main.clone().into()),
        );
        let schema = SchemaHandle::new(&db, 0);
        assert_eq!(tx004(&db, buffer, schema), 1);
        fs.write(&missing, "FIND FIRST Customer NO-LOCK.");
        assert!(bump(&mut db, &missing));
        assert_eq!(tx004(&db, buffer, schema), 0);
        fs.write(&body_i, "CREATE Customer.");
        assert!(bump(&mut db, &body_i));
        assert_eq!(tx004(&db, buffer, schema), 1);
        buffer.set_text(&mut db).to("MESSAGE \"hi\".".into());
        assert_eq!(tx004(&db, buffer, schema), 0);
    }

    /// A highlight costs at most one analysis of the open buffer, and shares its
    /// expansion with diagnostics. Counted on salsa's execution log, not on time:
    /// every cursor move asks again.
    #[test]
    fn highlights_share_one_cached_analysis_with_diagnostics() {
        let executed = Arc::new(std::sync::Mutex::new(Vec::new()));
        let mut db = AnalysisDatabase::recording(
            config_with(oxabl_workspace::InMemoryFileSystem::new()),
            Arc::clone(&executed),
        );
        let text = "DEFINE VARIABLE iA AS INTEGER NO-UNDO.\niA = iA + 1.\n";
        let path = PathBuf::from("/src/main.p");
        let buffer = Buffer::new(&db, text.to_string(), Some(path.clone()));
        let schema = SchemaHandle::new(&db, 0);
        let _ = compute_diagnostics(&db, buffer, schema).unwrap();
        let count = |name: &str| {
            executed
                .lock()
                .unwrap()
                .iter()
                .filter(|query| query.contains(name))
                .count()
        };
        assert_eq!(count("expanded_text"), 1);

        let at = text.find("iA = ").unwrap() as u32;
        for moved in 0..5 {
            let answer = compute_highlights(&db, buffer, schema, at + (moved % 2))
                .expect("not cancelled")
                .expect("the buffer analyses");
            assert_eq!(answer.highlights.len(), 3, "{answer:?}");
        }
        assert_eq!(
            count("navigation_model"),
            1,
            "five cursor moves analyse the buffer once"
        );
        assert_eq!(
            count("expanded_text"),
            1,
            "the expansion is the one that diagnostics read"
        );

        buffer.set_text(&mut db).to(format!("{text}MESSAGE iA.\n"));
        let answer = compute_highlights(&db, buffer, schema, at)
            .unwrap()
            .unwrap();
        assert_eq!(answer.highlights.len(), 4, "an edit is seen");
        assert_eq!(count("navigation_model"), 2);
    }
}
