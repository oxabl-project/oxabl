//! The log file of a build: `<state>/logs/<build id>/build.log`, and a copy
//! at `<state>/logs/latest.log`.

use std::fs;
use std::io;
use std::path::{Path, PathBuf};

use crate::files;
use crate::worker::logs::STAGED_PREFIX;

use super::report::{BuildReport, Listing};

/// The copy of the log of the last build that wrote one.
pub const LATEST: &str = "latest.log";

/// The text of the log: the notes, then the text of the build as
/// `oxabl build` prints it by default.
pub fn text(report: &BuildReport) -> String {
    let mut out = String::new();
    for note in &report.notes {
        out.push_str(&format!("warning: {note}\n"));
    }
    out.push_str(&report.to_text(Listing::Touched));
    out
}

/// What [`write`] did.
pub struct Written {
    /// `build.log` of the build.
    pub path: PathBuf,
    /// Why [`LATEST`] is not the log of this build, when it is not.
    pub latest_error: Option<io::Error>,
}

/// Writes the log of `report` into the log directory of its build, copies it
/// to [`LATEST`], and removes the worker logs of the build that stayed empty:
/// a worker log holds only what a worker prints outside the protocol. An error
/// is only a failure to write `build.log`; the copy is reported apart, since
/// the log of the build exists without it.
pub fn write(state_dir: &Path, report: &BuildReport) -> io::Result<Written> {
    assert!(!report.build.is_empty());
    let logs = state_dir.join("logs");
    let directory = logs.join(&report.build);
    fs::create_dir_all(&directory)?;
    remove_empty_worker_logs(&directory);
    let text = text(report);
    let path = directory.join("build.log");
    fs::write(&path, &text)?;
    let latest_error = copy_to_latest(&logs, &report.build, &text).err();
    Ok(Written { path, latest_error })
}

/// Replaces [`LATEST`] through a staged file, which does not stay when the
/// copy fails.
fn copy_to_latest(logs: &Path, build: &str, text: &str) -> io::Result<()> {
    let staged = logs.join(format!("{STAGED_PREFIX}{build}"));
    let copied = fs::write(&staged, text)
        .and_then(|()| files::rename_replacing(&staged, &logs.join(LATEST)));
    if copied.is_err() {
        let _ = fs::remove_file(&staged);
    }
    copied
}

fn remove_empty_worker_logs(directory: &Path) {
    let Ok(entries) = fs::read_dir(directory) else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let name = name.to_string_lossy();
        let worker_log = name.starts_with("worker-") && name.ends_with(".log");
        let empty = entry
            .metadata()
            .is_ok_and(|meta| meta.is_file() && meta.len() == 0);
        // An empty log that cannot be removed is only noise: the build goes on.
        if worker_log && empty && fs::remove_file(entry.path()).is_err() {
            continue;
        }
    }
}
