//! Worker logs: `<state>/logs/<build id>/worker-<n>.log`.

use std::fs::{self, File, OpenOptions};
use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_common::lock::{self, LockOutcome, WorkspaceLock};

/// The start of the name of the file that `latest.log` is staged in. A crash
/// can leave one; `Logs::create` removes them.
pub const STAGED_PREFIX: &str = ".latest.log.";

/// Builds whose logs stay on disk.
const KEPT_BUILDS: usize = 5;

/// The directory of the logs of views, `<state>/logs/view/<id>`. A build's
/// removal of old logs never counts it.
const VIEW_LOGS: &str = "view";

/// Views whose logs stay on disk, besides the views that still run.
const KEPT_VIEWS: usize = 10;

/// The lock a view holds in its log directory while it runs.
const RUNNING_LOCK: &str = "running.lock";

/// The log directory of one build.
#[derive(Clone, Debug)]
pub struct Logs {
    directory: PathBuf,
    /// Held for the logs of a view, until the last clone goes.
    _running: Option<Arc<WorkspaceLock>>,
}

impl Logs {
    /// Creates the directory and removes the logs of all but the newest
    /// builds. Build ids sort by time.
    pub fn create(state_dir: &Path, build_id: &str) -> io::Result<Logs> {
        let parent = state_dir.join("logs");
        let directory = parent.join(build_id);
        fs::create_dir_all(&directory)?;
        remove_staged_latest(&parent);
        let mut builds: Vec<String> = fs::read_dir(&parent)?
            .filter_map(|entry| entry.ok())
            .filter(|entry| entry.path().is_dir())
            .filter_map(|entry| entry.file_name().into_string().ok())
            .filter(|name| name != VIEW_LOGS)
            .collect();
        builds.sort();
        let excess = builds.len().saturating_sub(KEPT_BUILDS);
        for old in builds.iter().take(excess).filter(|name| *name != build_id) {
            let _ = fs::remove_dir_all(parent.join(old));
        }
        Ok(Logs {
            directory,
            _running: None,
        })
    }

    /// Creates `<state>/logs/view/<id>` and removes the logs of all but the
    /// newest views and of the views that still run. View ids sort by time.
    pub fn create_view(state_dir: &Path, id: &str) -> io::Result<Logs> {
        let parent = state_dir.join("logs").join(VIEW_LOGS);
        let directory = parent.join(id);
        let running = match lock::try_acquire_file(&directory, RUNNING_LOCK) {
            LockOutcome::Held(held) => held,
            LockOutcome::Busy(_) => {
                return Err(io::Error::other(format!("view {id} runs already")));
            }
            LockOutcome::Unavailable(error) => {
                return Err(io::Error::other(format!("cannot lock view {id}: {error}")));
            }
        };
        let mut views: Vec<String> = fs::read_dir(&parent)?
            .filter_map(|entry| entry.ok())
            .filter(|entry| entry.path().is_dir())
            .filter_map(|entry| entry.file_name().into_string().ok())
            .collect();
        views.sort();
        let excess = views.len().saturating_sub(KEPT_VIEWS);
        for old in views.iter().take(excess).filter(|name| *name != id) {
            remove_finished_view(&parent.join(old));
        }
        Ok(Logs {
            directory,
            _running: Some(Arc::new(running)),
        })
    }

    pub fn path(&self, worker: usize) -> PathBuf {
        self.directory.join(format!("worker-{worker}.log"))
    }

    /// Opens the log of `worker` for appending.
    pub fn open(&self, worker: usize) -> io::Result<File> {
        OpenOptions::new()
            .create(true)
            .append(true)
            .open(self.path(worker))
    }
}

/// Removes the logs of one view, unless its process still holds its lock.
fn remove_finished_view(directory: &Path) {
    match lock::try_acquire_file(directory, RUNNING_LOCK) {
        // The lock is let go first: Windows keeps a directory that holds an
        // open file. No view takes the lock of an old id again.
        LockOutcome::Held(held) => drop(held),
        LockOutcome::Busy(_) => return,
        LockOutcome::Unavailable(error) => {
            oxabl_common::stderr_line(format_args!(
                "warning: cannot lock {}: {error}",
                directory.display()
            ));
            return;
        }
    }
    match fs::remove_dir_all(directory) {
        Err(error) if error.kind() != io::ErrorKind::NotFound => {
            oxabl_common::stderr_line(format_args!(
                "warning: cannot remove {}: {error}",
                directory.display()
            ));
        }
        _ => {}
    }
}

/// The last `lines` lines of a log; empty when it cannot be read.
pub fn tail(path: &Path, lines: usize) -> String {
    let text = fs::read(path)
        .map(|bytes| String::from_utf8_lossy(&bytes).into_owned())
        .unwrap_or_default();
    let all: Vec<&str> = text.lines().collect();
    all[all.len().saturating_sub(lines)..].join("\n")
}

/// Removes the files that an earlier build staged `latest.log` in and did not
/// move, after a crash. The build holds the lock of the workspace, so no other
/// build stages one now.
fn remove_staged_latest(logs: &Path) {
    let Ok(entries) = fs::read_dir(logs) else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        if name.to_string_lossy().starts_with(STAGED_PREFIX) && entry.path().is_file() {
            fs::remove_file(entry.path()).ok();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Two views at the same time write two logs, and a build's removal of old
    /// logs never counts or removes them.
    #[test]
    fn each_view_has_its_own_log_directory_and_a_build_never_removes_it() {
        let state = tempfile::tempdir().unwrap();
        let first = Logs::create_view(state.path(), "01A").unwrap();
        let second = Logs::create_view(state.path(), "01B").unwrap();
        assert_ne!(first.path(1), second.path(1));
        for build in ["b1", "b2", "b3", "b4", "b5", "b6", "b7"] {
            Logs::create(state.path(), build).unwrap();
        }
        assert!(state.path().join("logs/view/01A").is_dir());
        assert!(state.path().join("logs/view/01B").is_dir());
        assert!(!state.path().join("logs/b1").exists(), "builds still prune");
    }

    #[test]
    fn newer_views_keep_the_logs_of_a_running_view_and_remove_them_after_it() {
        let state = tempfile::tempdir().unwrap();
        let running = Logs::create_view(state.path(), "0100").unwrap();
        let held = running.clone();
        drop(running);
        for at in 1..KEPT_VIEWS + 4 {
            Logs::create_view(state.path(), &format!("01{at:02}")).unwrap();
        }
        assert!(state.path().join("logs/view/0100").is_dir());
        assert!(!state.path().join("logs/view/0101").exists());

        drop(held);
        Logs::create_view(state.path(), "0199").unwrap();
        assert!(!state.path().join("logs/view/0100").exists());
    }

    #[test]
    fn the_logs_of_old_views_are_removed_and_the_new_one_stays() {
        let state = tempfile::tempdir().unwrap();
        for at in 0..KEPT_VIEWS + 4 {
            Logs::create_view(state.path(), &format!("01{at:02}")).unwrap();
        }
        let kept = fs::read_dir(state.path().join("logs/view"))
            .unwrap()
            .count();
        assert_eq!(kept, KEPT_VIEWS);
        assert!(state.path().join("logs/view/0113").is_dir());
        assert!(!state.path().join("logs/view/0100").exists());
    }
}
