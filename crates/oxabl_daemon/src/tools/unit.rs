//! What a tool call reads: the session's database, its schema and its open
//! buffers, after the tools made sure the configuration and the index follow the
//! disk.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::completion::WalkedCatalog;
use crate::db::{
    AnalysisConfig, AnalysisDatabase, Buffer, IndexHandle, SchemaHandle, changed_on_disk,
};
use crate::session::{ConfigStamps, HeldSnapshot, SessionHost, ToolConfigState, canonical_path};

/// How often a call reads again after an edit cancelled its analysis.
pub(super) const ATTEMPTS: usize = 3;

/// What one tool call knows about the session, with no database handle in it.
///
/// A call never keeps a [`Snapshot`] across a call of [`SessionHost::with`]. An
/// edit is a write under the lock of the host, and a write waits until every
/// snapshot is dropped; a thread that keeps one and then asks for the lock waits
/// for the writer, which waits for it. So a snapshot lives only inside
/// [`settle`](Self::settle), for one read, and a workspace-wide call takes one for
/// each file: an editor's edit waits at most for one of them.
pub(crate) struct Unit<'h> {
    pub host: &'h SessionHost,
    /// The workspace root of the connection.
    pub root: PathBuf,
    /// The configuration when the call began: the filesystem and the pipeline.
    pub config: AnalysisConfig,
    /// The open buffers of the editors, by path, when the call began.
    pub overlay: HashMap<PathBuf, Arc<str>>,
    /// What the resolution of the configuration said, in words.
    pub warnings: Arc<Vec<String>>,
    /// Set when the client no longer wants the answer.
    pub cancel: &'h AtomicBool,
    /// The classes under the include paths, each entry walked once for the
    /// call, on the call thread, so a class file that the caller just wrote is
    /// in it (the session's listing can be a minute old for a client that does
    /// not watch the files). A cancelled call stops the walk, and a finding that
    /// needs a whole listing is dropped when this one is not whole.
    pub classes: WalkedCatalog<'h>,
}

/// One snapshot of the session's database, for one read.
pub(super) struct Snapshot {
    pub db: AnalysisDatabase,
    pub schema: SchemaHandle,
    /// The open buffers of the editors, by path, as of this snapshot.
    pub overlay: HashMap<PathBuf, Arc<str>>,
    _held: HeldSnapshot,
}

impl<'h> Unit<'h> {
    /// Make the session ready for a tool.
    ///
    /// A configuration is resolved and installed only when no attached editor
    /// installed one, or when the files of one that the tools installed changed.
    /// The index bumps each file that changed on disk since it was read, so an edit
    /// that no editor announced is still seen.
    pub(crate) fn open(
        host: &'h SessionHost,
        root: &Path,
        cancel: &'h AtomicBool,
    ) -> Result<Self, String> {
        prepare(host, root);
        let (config, overlay, warnings) = host.with(|sessions| {
            let session = sessions.for_root(root);
            let warnings = match session.tool_config_state(root) {
                ToolConfigState::Installed { warnings } => warnings,
                ToolConfigState::Needed { .. } => Arc::default(),
            };
            (
                session.database().config().clone(),
                session.buffer_overlay(),
                warnings,
            )
        });
        Ok(Unit {
            host,
            root: root.to_path_buf(),
            classes: WalkedCatalog::shared(Arc::clone(&config.fs))
                .with_excludes(
                    config.pipeline.config_root.clone(),
                    config.pipeline.source_excludes.clone(),
                )
                .cancelled_by(cancel),
            config,
            overlay,
            warnings,
            cancel,
        })
    }

    /// Whether the client cancelled the call. A walk over files asks before each.
    pub(super) fn cancelled(&self) -> bool {
        self.cancel.load(Ordering::Relaxed)
    }

    /// A snapshot of the session. The caller drops it before it asks the host for
    /// anything.
    fn snapshot(&self) -> Snapshot {
        self.host.with(|sessions| {
            let session = sessions.for_root(&self.root);
            Snapshot {
                db: session.database().clone(),
                schema: session.schema_handle(),
                overlay: session.buffer_overlay(),
                _held: HeldSnapshot::mark(),
            }
        })
    }

    /// Run `run` and, each time an edit cancels it (`None`), once more up to
    /// [`ATTEMPTS`] times, after the session follows the disk again. It holds no
    /// snapshot: a call that asks the host for its own, as the search of references
    /// does, runs here.
    pub(super) fn attempts<T>(
        &self,
        run: impl FnMut() -> Option<Result<T, String>>,
    ) -> Result<T, String> {
        self.attempts_unless_edited(run)
            .unwrap_or_else(|| Err(edited()))
    }

    /// [`attempts`](Self::attempts), with `None` when edits cancelled each one.
    fn attempts_unless_edited<T>(
        &self,
        mut run: impl FnMut() -> Option<Result<T, String>>,
    ) -> Option<Result<T, String>> {
        for attempt in 0..ATTEMPTS {
            if attempt > 0 {
                prepare(self.host, &self.root);
            }
            if let Some(answer) = run() {
                return Some(answer);
            }
        }
        None
    }

    /// Run `read` on a snapshot, and on a new one each time an edit cancels the
    /// analysis (`None`), up to [`ATTEMPTS`] times. The snapshot is dropped when
    /// `read` returns.
    pub(super) fn settle<T>(
        &self,
        read: impl FnMut(&Snapshot) -> Option<Result<T, String>>,
    ) -> Result<T, String> {
        self.settle_unless_edited(read)
            .unwrap_or_else(|| Err(edited()))
    }

    /// [`settle`](Self::settle), with `None` when edits cancelled each read.
    pub(super) fn settle_unless_edited<T>(
        &self,
        mut read: impl FnMut(&Snapshot) -> Option<Result<T, String>>,
    ) -> Option<Result<T, String>> {
        self.attempts_unless_edited(|| {
            let snapshot = self.snapshot();
            read(&snapshot)
        })
    }

    /// The place `path` names, with its links resolved: absolute, or relative to
    /// the workspace root, and below the root or an include path. It need not
    /// exist.
    pub(super) fn inside(&self, path: &str) -> Result<PathBuf, String> {
        if path.is_empty() {
            return Err("the path is empty".to_string());
        }
        let given = Path::new(path);
        let joined = if given.is_absolute() {
            given.to_path_buf()
        } else {
            self.root.join(given)
        };
        let place = canonical_path(&joined);
        if !self.inside_workspace(&place) {
            return Err(format!(
                "{path} is outside the workspace: a file is below {} or below one of its include \
                 paths",
                self.root.display()
            ));
        }
        Ok(place)
    }

    /// The file `path` names: absolute, or relative to the workspace root.
    pub(crate) fn file(&self, path: &str) -> Result<PathBuf, String> {
        let file = self.inside(path)?;
        if self.overlay.contains_key(&file) || file.is_file() {
            Ok(file)
        } else {
            Err(format!(
                "{path} is not a file (looked for {})",
                file.display()
            ))
        }
    }

    /// Whether `file`, which [`canonical_path`] resolved, is below the workspace
    /// root or one of the include paths of its configuration. The tools read no
    /// other file: the daemon serves one root.
    fn inside_workspace(&self, file: &Path) -> bool {
        let pipeline = &self.config.pipeline;
        let relative = pipeline
            .root_relative_include_paths
            .iter()
            .map(|path| self.root.join(path));
        std::iter::once(self.root.clone())
            .chain(pipeline.include_paths.iter().cloned())
            .chain(relative)
            .any(|dir| file.starts_with(canonical_path(&dir)))
    }

    /// The text of `file` as the analysis reads it: the open buffer, else the disk.
    pub(crate) fn read(&self, file: &Path) -> Result<Arc<str>, String> {
        if let Some(text) = self.overlay.get(file) {
            return Ok(Arc::clone(text));
        }
        self.config
            .fs
            .read(file)
            .map_err(|error| format!("cannot read {}: {error}", self.display(file)))
    }

    /// `file` as the answers name it: relative to the workspace root when it is
    /// below it. The parts are joined again, because an include path keeps the
    /// separators it was written with: on Windows `inc/rd.i` and `src\a.p` must
    /// not appear in one answer.
    pub(super) fn display(&self, file: &Path) -> String {
        file.strip_prefix(&self.root)
            .unwrap_or(file)
            .components()
            .collect::<PathBuf>()
            .display()
            .to_string()
    }

    /// The open buffer of `file`, when an editor holds it. Ask it before a snapshot
    /// is taken.
    pub(super) fn buffer(&self, file: &Path) -> Option<Buffer> {
        self.host
            .with(|sessions| sessions.get(&self.root)?.buffer_for_path(file))
    }
}

/// The answer of a call that edits cancelled each time.
pub(super) fn edited() -> String {
    format!("an edit replaced the analysis {ATTEMPTS} times in a row; ask again")
}

/// Make the session ready for a tool: install the configuration the tools own
/// when it is missing or out of date, and bump the files that changed on disk.
/// Holds no database handle, and the locks only for the short steps.
fn prepare(host: &SessionHost, root: &Path) {
    let state = host.with(|sessions| sessions.for_root(root).tool_config_state(root));
    if let ToolConfigState::Needed { generation } = state {
        // Outside the lock: it reads `oxabl.toml` and the schema files.
        let (config, warnings, inputs) = oxabl_pipeline::PipelineConfig::resolve_with_inputs(
            root,
            &oxabl_pipeline::ConfigOverrides::from_environment(),
        );
        let warnings = warnings.iter().map(ToString::to_string).collect();
        let stamps = Arc::new(ConfigStamps::capture(inputs));
        host.with(|sessions| {
            sessions
                .for_root(root)
                .install_tool_config(generation, config, stamps, warnings);
        });
    }
    refresh_disk(host, root);
}

/// Bump the index inputs of the files that changed on disk. The `stat` of every
/// registered file runs with no lock held; only the changed files are bumped
/// under it. A session whose client watches the files has nothing to look for.
fn refresh_disk(host: &SessionHost, root: &Path) {
    refresh_disk_with(host, root, |index| changed_on_disk(&index.disk_states()));
}

/// [`refresh_disk`], with `find` as the look at the disk.
fn refresh_disk_with(
    host: &SessionHost,
    root: &Path,
    find: impl FnOnce(&IndexHandle) -> Vec<PathBuf>,
) {
    let Some(index) = host.with(|sessions| sessions.for_root(root).disk_probe()) else {
        return;
    };
    let changed = find(&index);
    if !changed.is_empty() {
        host.with(|sessions| sessions.for_root(root).bump_disk_changes(&changed));
    }
}

#[cfg(test)]
mod tests {
    use std::sync::mpsc;
    use std::time::Duration;

    use super::*;

    /// Asks for the lock of `host` on another thread, and says whether it got it
    /// while the caller waited.
    fn lock_is_free(host: &SessionHost) -> bool {
        let (sender, receiver) = mpsc::channel();
        let host = host.clone();
        std::thread::spawn(move || {
            host.with(|_| ());
            sender.send(()).ok();
        });
        receiver.recv_timeout(Duration::from_secs(5)).is_ok()
    }

    #[cfg(debug_assertions)]
    #[test]
    #[should_panic(expected = "while it holds a database snapshot")]
    fn a_second_snapshot_on_one_thread_is_refused() {
        let host = SessionHost::new();
        let cancel = AtomicBool::new(false);
        let unit = Unit::open(&host, Path::new("/workspace"), &cancel).unwrap();
        let _first = unit.snapshot();
        unit.snapshot();
    }

    #[cfg(debug_assertions)]
    #[test]
    #[should_panic(expected = "while it holds a database snapshot")]
    fn a_read_of_a_class_hierarchy_cannot_lock_the_sessions() {
        let host = SessionHost::new();
        let db = host.with(|sessions| sessions.for_root("/workspace").database().clone());
        crate::db::with_hierarchy(&db, HashMap::new(), |_| host.with(|_| ()));
    }

    #[test]
    fn a_dropped_snapshot_leaves_the_sessions_free() {
        let host = SessionHost::new();
        let cancel = AtomicBool::new(false);
        let unit = Unit::open(&host, Path::new("/workspace"), &cancel).unwrap();
        drop(unit.snapshot());
        assert!(lock_is_free(&host));
        drop(unit.snapshot());
    }

    #[test]
    fn the_disk_is_looked_at_with_no_lock_held() {
        let host = SessionHost::new();
        let root = Path::new("/workspace");
        let mut free = None;
        refresh_disk_with(&host, root, |_| {
            free = Some(lock_is_free(&host));
            Vec::new()
        });
        assert_eq!(
            free,
            Some(true),
            "the stat of every file held the lock of the host"
        );
    }

    #[test]
    fn a_session_with_a_watching_client_is_not_looked_at() {
        let host = SessionHost::new();
        let root = Path::new("/workspace");
        host.with(|sessions| sessions.for_root(root).watch_files());
        refresh_disk_with(&host, root, |_| {
            panic!("the client says when a file changes")
        });
        host.with(|sessions| sessions.for_root(root).unwatch_files());
        let mut asked = false;
        refresh_disk_with(&host, root, |_| {
            asked = true;
            Vec::new()
        });
        assert!(asked, "a session with no watching client must be looked at");
    }
}
