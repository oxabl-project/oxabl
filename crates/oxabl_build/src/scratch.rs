//! A scratch database: a throwaway database that `oxabl build` makes for one
//! run, a worker that connects only it, and the removal of both afterwards
//! (`docs/design/build-tool/config.md`, `[build.scratch]`).
//!
//! A `.df` file loads only into a scratch database. The database lives in
//! `<state>/scratch/<id>/db`, or the databases of one run in `db0`, `db1` and
//! so on there, never under a logical name (the directory is private to the
//! current user), and a lock file in the directory says that a process still
//! uses it. A run removes the directory by its name when the
//! [`ScratchDb`] drops, also after a failure, and a run that finds directories
//! of earlier runs that no process holds lists and removes them by name.
//!
//! `oxabl db up` makes the same databases in a directory of its own
//! ([`ScratchDb::create_in`]), and they stay once [`ScratchDb::keep`] is called
//! (`docs/design/build-tool/test-databases.md`).
//!
//! Unix only: on another system [`ScratchDb::create`] fails with
//! [`ScratchError::Unsupported`].

use std::fmt;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

use oxabl_common::lock::{LockOutcome, WorkspaceLock, try_acquire_file};

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::worker::command;
use crate::worker::random;
use crate::worker::{Cancel, Pool, PoolError, PoolSpec, ScratchDatabase, ScratchTarget};

/// The directory below the state directory.
pub const DIRECTORY: &str = "scratch";

/// The lock a run holds on its own directory while it uses the database.
const RUN_LOCK: &str = "scratch.lock";

/// The lock that keeps one run from removing the directory that another is
/// about to lock.
const REGISTRY_LOCK: &str = "registry.lock";

/// The file in a scratch directory that receives the output of `create`.
const CREATE_LOG: &str = "create.log";

/// The most directories that one scan of `<state>/scratch` looks at.
const MAX_ENTRIES: usize = 1_000;

/// How many times the registry lock is tried, 20 ms apart.
const REGISTRY_TRIES: usize = 250;

/// The most bytes of the output of the create command that an error shows.
const OUTPUT_TAIL: usize = 2_000;

/// The text of the refusal on a system with no scratch databases.
pub const UNSUPPORTED: &str =
    "scratch databases are Unix only: [build.scratch] cannot be used on this system";

/// Why a scratch database could not be made or started.
#[derive(Debug, PartialEq, Eq)]
pub enum ScratchError {
    /// This system has no scratch databases: exit code 2.
    Unsupported,
    /// `[build.scratch]` is incomplete or wrong: exit code 2.
    NotConfigured(String),
    /// The directory or the create command failed: exit code 3.
    Create(String),
    /// A cancel arrived: exit code 130.
    Cancelled,
}

impl fmt::Display for ScratchError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ScratchError::Unsupported => f.write_str(UNSUPPORTED),
            ScratchError::NotConfigured(message) | ScratchError::Create(message) => {
                f.write_str(message)
            }
            ScratchError::Cancelled => f.write_str("cancelled"),
        }
    }
}

impl std::error::Error for ScratchError {}

impl From<ScratchError> for BuildError {
    fn from(error: ScratchError) -> Self {
        match error {
            ScratchError::Unsupported | ScratchError::NotConfigured(_) => {
                BuildError::Usage(error.to_string())
            }
            ScratchError::Create(message) => BuildError::Infrastructure(message),
            ScratchError::Cancelled => BuildError::Cancelled,
        }
    }
}

/// A scratch database that exists until it drops, unless it is kept.
pub struct ScratchDb {
    dir: PathBuf,
    target: ScratchTarget,
    command: Vec<String>,
    stale: Vec<String>,
    /// The directory of the load locks, which every run of a workspace shares.
    locks: PathBuf,
    kept: bool,
    // Dropped after `drop` has removed the directory. `None` when the caller
    // holds the lock of the directory.
    _lock: Option<WorkspaceLock>,
}

/// That this system has scratch databases and `[build.scratch]` says how to
/// make one.
pub fn configured(workspace: &BuildWorkspace) -> Result<(), ScratchError> {
    if !cfg!(unix) {
        return Err(ScratchError::Unsupported);
    }
    let scratch = &workspace.config.build.scratch;
    if scratch.create.is_empty() || scratch.command.is_empty() {
        return Err(ScratchError::NotConfigured(
            "this needs a scratch database; set [build.scratch].create and [build.scratch].command (docs/design/build-tool/config.md)"
                .into(),
        ));
    }
    Ok(())
}

fn is_id(name: &str) -> bool {
    name.len() == 16
        && name
            .bytes()
            .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b))
}

fn registry_lock(root: &Path) -> Result<WorkspaceLock, ScratchError> {
    for _ in 0..REGISTRY_TRIES {
        match try_acquire_file(root, REGISTRY_LOCK) {
            LockOutcome::Held(lock) => return Ok(lock),
            LockOutcome::Busy(_) => std::thread::sleep(Duration::from_millis(20)),
            LockOutcome::Unavailable(why) => {
                return Err(ScratchError::Create(format!(
                    "cannot lock {}: {why}",
                    root.display()
                )));
            }
        }
    }
    Err(ScratchError::Create(format!(
        "{} stays locked by another oxabl",
        root.join(REGISTRY_LOCK).display()
    )))
}

/// Removes the directories below `root` that an earlier run left and that no
/// process holds, by name, and returns their names sorted. A name that is not
/// an id, a link and a file stay. The caller holds the registry lock.
fn remove_unheld(root: &Path) -> Vec<String> {
    let Ok(entries) = std::fs::read_dir(root) else {
        return Vec::new();
    };
    let mut removed = Vec::new();
    for entry in entries.flatten().take(MAX_ENTRIES) {
        let name = entry.file_name().to_string_lossy().into_owned();
        let real_directory = entry.file_type().is_ok_and(|kind| kind.is_dir());
        if !is_id(&name) || !real_directory {
            continue;
        }
        if let LockOutcome::Held(_held) = try_acquire_file(&entry.path(), RUN_LOCK)
            && std::fs::remove_dir_all(entry.path()).is_ok()
        {
            removed.push(name);
        }
    }
    removed.sort();
    removed
}

/// Lists and removes the scratch directories of earlier runs that no process
/// holds, by name. Returns the names, sorted.
pub fn remove_stale(state_dir: &Path) -> Result<Vec<String>, ScratchError> {
    let root = state_dir.join(DIRECTORY);
    if !root.is_dir() {
        return Ok(Vec::new());
    }
    let _registry = registry_lock(&root)?;
    Ok(remove_unheld(&root))
}

/// The last lines of a file, at most [`OUTPUT_TAIL`] bytes, or empty.
fn output_tail(path: &Path) -> String {
    let bytes = std::fs::read(path).unwrap_or_default();
    let start = bytes.len().saturating_sub(OUTPUT_TAIL);
    String::from_utf8_lossy(&bytes[start..]).trim().to_string()
}

/// Runs the create command and waits for it, up to `timeout`; a cancel or the
/// deadline stops it. Its output goes to `log`.
fn run_create(
    argv: &[String],
    workspace: &BuildWorkspace,
    log: &Path,
    cancel: &Cancel,
) -> Result<(), ScratchError> {
    let fail = |why: String| ScratchError::Create(format!("[build.scratch].create {why}"));
    let (program, args) = argv.split_first().ok_or_else(|| fail("is empty".into()))?;
    let output = std::fs::File::create(log)
        .and_then(|file| file.try_clone().map(|again| (file, again)))
        .map_err(|error| fail(format!("cannot open its log: {error}")))?;
    let mut child = Command::new(program)
        .args(args)
        .current_dir(&workspace.settings.root)
        .envs(&workspace.config.build.workers.env)
        .stdin(Stdio::null())
        .stdout(output.0)
        .stderr(output.1)
        .spawn()
        .map_err(|error| fail(format!("cannot start {program}: {error}")))?;
    let deadline = Instant::now() + workspace.config.build.workers.start_timeout.0;
    loop {
        match child.try_wait() {
            Ok(Some(status)) if status.success() => return Ok(()),
            Ok(Some(status)) => {
                return Err(fail(format!("failed with {status}:\n{}", output_tail(log))));
            }
            Ok(None) => {}
            Err(error) => return Err(fail(format!("cannot be waited for: {error}"))),
        }
        if cancel.is_cancelled() || Instant::now() >= deadline {
            drop(child.kill());
            drop(child.wait());
            return Err(match cancel.is_cancelled() {
                true => ScratchError::Cancelled,
                false => fail("did not finish within [build.workers].start_timeout".into()),
            });
        }
        std::thread::sleep(Duration::from_millis(20));
    }
}

impl ScratchDb {
    /// Makes `<state>/scratch/<id>/` and the empty database in it with
    /// `[build.scratch].create`, under whatever logical name the scratch
    /// command gives it. Earlier directories that no process holds are
    /// removed first, and their names are in [`ScratchDb::stale`]. The
    /// directory is removed again when the value drops, and when this fails.
    pub fn create(workspace: &BuildWorkspace, cancel: &Cancel) -> Result<ScratchDb, ScratchError> {
        ScratchDb::make(workspace, &[], cancel)
    }

    /// As [`ScratchDb::create`], with one empty database for each of the
    /// logical names `databases`, in their order. `create` runs once for each.
    pub fn create_named(
        workspace: &BuildWorkspace,
        databases: &[String],
        cancel: &Cancel,
    ) -> Result<ScratchDb, ScratchError> {
        ScratchDb::make(workspace, databases, cancel)
    }

    /// As [`ScratchDb::create_named`], in the new directory `dir`, which the
    /// caller holds the lock of. It fails when `dir` exists, so the databases
    /// that a worker of this value connects are always new. The empty file
    /// `marker` is written in the directory before any database is made. The
    /// directory is removed when the value drops, and when this fails, unless
    /// [`ScratchDb::keep`] is called.
    pub fn create_in(
        workspace: &BuildWorkspace,
        dir: PathBuf,
        marker: &str,
        databases: &[String],
        cancel: &Cancel,
    ) -> Result<ScratchDb, ScratchError> {
        configured(workspace)?;
        let failed = |what: &str, error: std::io::Error| {
            ScratchError::Create(format!("cannot {what} {}: {error}", dir.display()))
        };
        if let Some(parent) = dir.parent() {
            std::fs::create_dir_all(parent).map_err(|error| failed("make", error))?;
        }
        oxabl_sys::security::create_private_dir(&dir).map_err(|error| failed("make", error))?;
        let written = std::fs::File::create_new(dir.join(marker));
        if let Err(error) = written {
            drop(std::fs::remove_dir_all(&dir));
            return Err(failed("write in", error));
        }
        let mut made = ScratchDb::of(workspace, dir, databases);
        made.make_databases(workspace, cancel)?;
        Ok(made)
    }

    /// Leaves the directory and its databases in place.
    pub fn keep(mut self) {
        drop(std::fs::remove_file(self.dir.join(CREATE_LOG)));
        self.kept = true;
    }

    /// No name makes the one database `db`.
    fn make(
        workspace: &BuildWorkspace,
        databases: &[String],
        cancel: &Cancel,
    ) -> Result<ScratchDb, ScratchError> {
        configured(workspace)?;
        let root = workspace.settings.state_dir.join(DIRECTORY);
        std::fs::create_dir_all(&root).map_err(|error| {
            ScratchError::Create(format!("cannot make {}: {error}", root.display()))
        })?;
        let registry = registry_lock(&root)?;
        let stale = remove_unheld(&root);
        let id: String = random::bytes::<8>()
            .iter()
            .map(|byte| format!("{byte:02x}"))
            .collect();
        let dir = root.join(&id);
        oxabl_sys::security::create_private_dir(&dir).map_err(|error| {
            ScratchError::Create(format!("cannot make {}: {error}", dir.display()))
        })?;
        let lock = match try_acquire_file(&dir, RUN_LOCK) {
            LockOutcome::Held(lock) => lock,
            LockOutcome::Busy(_) | LockOutcome::Unavailable(_) => {
                drop(std::fs::remove_dir_all(&dir));
                return Err(ScratchError::Create(format!(
                    "cannot lock {}",
                    dir.display()
                )));
            }
        };
        drop(registry);
        let mut made = ScratchDb::of(workspace, dir, databases);
        made.stale = stale;
        made._lock = Some(lock);
        made.make_databases(workspace, cancel)?;
        Ok(made)
    }

    /// The value for the databases that are still to be made in `dir`.
    fn of(workspace: &BuildWorkspace, dir: PathBuf, databases: &[String]) -> ScratchDb {
        let path = |name: String| dir.join(name).to_string_lossy().into_owned();
        let target = if databases.is_empty() {
            ScratchTarget::One {
                db: path("db".to_string()),
            }
        } else {
            let named = databases.iter().enumerate();
            ScratchTarget::Named(
                named
                    .map(|(index, ldb)| ScratchDatabase {
                        ldb: ldb.clone(),
                        db: path(format!("db{index}")),
                    })
                    .collect(),
            )
        };
        ScratchDb {
            target,
            dir,
            command: workspace.config.build.scratch.command.clone(),
            stale: Vec::new(),
            locks: workspace.settings.state_dir.join(DIRECTORY),
            kept: false,
            _lock: None,
        }
    }

    fn make_databases(
        &mut self,
        workspace: &BuildWorkspace,
        cancel: &Cancel,
    ) -> Result<(), ScratchError> {
        let values: Vec<Vec<(&str, String)>> = match &self.target {
            ScratchTarget::One { db } => vec![vec![("db", db.clone())]],
            ScratchTarget::Named(databases) => databases
                .iter()
                .map(|database| vec![("db", database.db.clone()), ("ldb", database.ldb.clone())])
                .collect(),
        };
        for values in values {
            let argv = command::expand_values(&workspace.config.build.scratch.create, &values)
                .map_err(|message| {
                    ScratchError::NotConfigured(format!("[build.scratch].create {message}"))
                })?;
            run_create(&argv, workspace, &self.dir.join(CREATE_LOG), cancel)?;
        }
        Ok(())
    }

    /// The databases that a worker of this scratch database connects.
    pub fn target(&self) -> &ScratchTarget {
        &self.target
    }

    /// Takes the lock that serialises the loads of every run in this
    /// workspace for the logical name `ldb`, waiting up to `wait`. The Dictionary's
    /// load writes its errors to `<ldb>.e` in the working directory of the
    /// worker, which all runs of a workspace share, so two loads at once would
    /// read each other's error file. Hold the lock for one load, no longer.
    pub fn lock_load(
        &self,
        ldb: &str,
        wait: Duration,
        cancel: &Cancel,
    ) -> Result<WorkspaceLock, ScratchError> {
        let root = &self.locks;
        let name = format!(
            "load-{}.lock",
            ldb.chars()
                .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
                .collect::<String>()
        );
        let end = Instant::now() + wait;
        loop {
            match try_acquire_file(root, &name) {
                LockOutcome::Held(lock) => return Ok(lock),
                LockOutcome::Busy(_) => {}
                LockOutcome::Unavailable(why) => {
                    return Err(ScratchError::Create(format!(
                        "cannot lock {}: {why}",
                        root.join(&name).display()
                    )));
                }
            }
            if cancel.is_cancelled() {
                return Err(ScratchError::Cancelled);
            }
            if Instant::now() >= end {
                return Err(ScratchError::Create(format!(
                    "another oxabl is loading a .df file under the name {ldb}: {} stays locked",
                    root.join(&name).display()
                )));
            }
            std::thread::sleep(Duration::from_millis(20));
        }
    }

    /// The directory below the state directory.
    pub fn dir(&self) -> &Path {
        &self.dir
    }

    /// The names of the directories of earlier runs that [`ScratchDb::create`]
    /// removed.
    pub fn stale(&self) -> &[String] {
        &self.stale
    }

    /// Starts the one worker that connects this database. `base` is the spec
    /// of the build's own workers: the scratch worker keeps its root, build
    /// id, timeouts and environment, and replaces the command. It runs no
    /// startup program, because that program is the project's and may name
    /// databases that this worker does not connect. The start fails when the
    /// worker connects anything but this database.
    pub fn start_worker(
        &self,
        base: &PoolSpec,
        cancel: &Cancel,
    ) -> Result<(Pool, crate::key::Profile, Vec<String>), PoolError> {
        let mut spec = base.clone();
        spec.command = self.command.clone();
        spec.count = 1;
        spec.images = None;
        spec.startup = None;
        spec.scratch = Some(self.target.clone());
        Pool::start_one(&spec, cancel)
    }
}

impl Drop for ScratchDb {
    fn drop(&mut self) {
        if !self.kept {
            drop(std::fs::remove_dir_all(&self.dir));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::is_id;

    #[test]
    fn only_a_run_id_names_a_scratch_directory() {
        assert!(is_id("0123456789abcdef"));
        for other in [
            "",
            "registry.lock",
            "0123456789ABCDEF",
            "0123456789abcde",
            "x123456789abcdef",
        ] {
            assert!(!is_id(other), "{other}");
        }
    }
}
