//! `<state>/db`, the directories that `oxabl db up` makes, and the only code
//! that removes one (`docs/design/build-tool/test-databases.md`, "Safety").

use std::fs::{self, OpenOptions};
use std::io::{ErrorKind, Write};
use std::path::{Path, PathBuf};

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_common::lock::{LockOutcome, WorkspaceLock, try_acquire_file};
use oxabl_workspace::dlc_sources_from_environment;

use crate::build_cmd::overlay_file;

/// The directory below the state directory.
const DIRECTORY: &str = "db";

/// The file that names what a finished `up` made.
pub(super) const RECORD: &str = "oxabl-db.json";

/// The file that is in a directory while `up` or a removal works on it.
pub(super) const MARKER: &str = "oxabl-db.unfinished";

/// The parameters for a `-pf`.
pub(super) const CONNECT: &str = "connect.pf";

/// The format of [`Record`].
pub(super) const FORMAT: u32 = 1;

const NAME_MAX: usize = 32;

/// The most entries that one scan of `<state>/db` or of a directory in it
/// reads.
const ENTRIES_MAX: usize = 1_000;

/// The largest record that is read.
const RECORD_BYTES_MAX: u64 = 1 << 20;

/// Where the workspace is, as `oxabl build` takes it.
#[derive(clap::Args)]
pub struct Place {
    /// The workspace root (default: the nearest `oxabl.toml` at or above the
    /// current directory).
    #[arg(long, value_name = "DIR")]
    root: Option<PathBuf>,
    /// A TOML file that sets `[build]` and `[workspace]` keys over
    /// `oxabl.toml`.
    #[arg(long, value_name = "FILE")]
    config_overlay: Option<PathBuf>,
}

impl Place {
    pub(super) fn open(&self) -> Result<BuildWorkspace, BuildError> {
        let overlay = overlay_file(self.config_overlay.as_deref());
        let dlc = dlc_sources_from_environment();
        BuildWorkspace::open_with(self.root.as_deref(), overlay.as_ref(), dlc.as_deref())
    }
}

/// The name of one set of test databases: a plain word, so that it can never
/// name a path.
pub(super) struct Name(pub(super) String);

impl Name {
    pub(super) fn parse(text: &str) -> Result<Name, BuildError> {
        if !is_name(text) {
            return Err(BuildError::Usage(format!(
                "`{text}` is not a name of test databases: use 1 to {NAME_MAX} ASCII letters, digits, `-` and `_`, and no Windows device name"
            )));
        }
        Ok(Name(text.to_string()))
    }
}

fn is_name(text: &str) -> bool {
    let plain = |b: u8| b.is_ascii_alphanumeric() || b == b'-' || b == b'_';
    if text.is_empty() || text.len() > NAME_MAX || !text.bytes().all(plain) {
        return false;
    }
    let lower = text.to_ascii_lowercase();
    let numbered = ["com", "lpt"].iter().any(|device| {
        lower
            .strip_prefix(device)
            .is_some_and(|rest| rest.len() == 1 && rest.bytes().all(|b| b.is_ascii_digit()))
    });
    !numbered && !["con", "prn", "aux", "nul"].contains(&lower.as_str())
}

/// One database of a [`Record`].
#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Database {
    pub(super) ldb: String,
    pub(super) path: String,
}

/// The content of [`RECORD`].
#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Record {
    pub(super) format: u32,
    pub(super) databases: Vec<Database>,
    /// The digest of the schema files that were loaded.
    pub(super) schema: String,
}

/// What is at a name.
pub(super) enum State {
    Absent,
    /// An empty directory.
    Empty,
    /// A directory with the marker.
    Unfinished,
    Finished(Record),
    /// Something that `up` did not make, and why: nothing removes it.
    Foreign(String),
}

/// `<state>/db`.
pub(super) struct Store {
    root: PathBuf,
}

impl Store {
    pub(super) fn open(workspace: &BuildWorkspace) -> Result<Store, BuildError> {
        let root = workspace.settings.state_dir.join(DIRECTORY);
        match fs::symlink_metadata(&root) {
            Ok(found) if !found.is_dir() => Err(BuildError::Usage(format!(
                "{} is a link or a file, not a directory",
                root.display()
            ))),
            Ok(_) => Ok(Store { root }),
            Err(error) if error.kind() == ErrorKind::NotFound => Ok(Store { root }),
            Err(error) => Err(failed("read", &root, &error)),
        }
    }

    pub(super) fn exists(&self) -> bool {
        self.root.is_dir()
    }

    pub(super) fn dir(&self, name: &Name) -> PathBuf {
        self.root.join(&name.0)
    }

    /// The lock of a name. It is beside the directory, and it stays, so that two
    /// processes can never lock two different files of one name.
    pub(super) fn lock(&self, name: &Name) -> Result<WorkspaceLock, BuildError> {
        let file = format!("{}.lock", name.0);
        let path = self.root.join(&file);
        // Taking a lock empties the lock file: never through a link.
        if fs::symlink_metadata(&path).is_ok_and(|found| !found.is_file()) {
            return Err(BuildError::Usage(format!(
                "{} is not a plain file",
                path.display()
            )));
        }
        match try_acquire_file(&self.root, &file) {
            LockOutcome::Held(lock) => Ok(lock),
            LockOutcome::Busy(_) => Err(BuildError::Infrastructure(format!(
                "{} is in use: another oxabl holds {}",
                self.dir(name).display(),
                path.display()
            ))),
            LockOutcome::Unavailable(why) => Err(BuildError::Infrastructure(format!(
                "cannot lock {}: {why}",
                path.display()
            ))),
        }
    }

    /// The names that have an entry, sorted.
    pub(super) fn names(&self) -> Result<Vec<Name>, BuildError> {
        if !self.exists() {
            return Ok(Vec::new());
        }
        let mut names: Vec<String> = entries(&self.root)?
            .into_iter()
            .filter_map(|entry| entry.file_name()?.to_str().map(str::to_string))
            .filter(|name| is_name(name))
            .collect();
        names.sort();
        Ok(names.into_iter().map(Name).collect())
    }

    /// What is at `name`. It follows no link.
    pub(super) fn state(&self, name: &Name) -> Result<State, BuildError> {
        let dir = self.dir(name);
        match fs::symlink_metadata(&dir) {
            Ok(found) if found.is_dir() => {}
            Ok(_) => {
                return Ok(State::Foreign(
                    "is a link or a file, not a directory".into(),
                ));
            }
            Err(error) if error.kind() == ErrorKind::NotFound => return Ok(State::Absent),
            Err(error) => return Err(failed("read", &dir, &error)),
        }
        if entries(&dir)?.is_empty() {
            return Ok(State::Empty);
        }
        let marked = match fs::symlink_metadata(dir.join(MARKER)) {
            Ok(found) if found.is_file() => true,
            Ok(_) => return Ok(State::Foreign(format!("has a {MARKER} that is no file"))),
            Err(error) if error.kind() == ErrorKind::NotFound => false,
            Err(error) => return Err(failed("read", &dir.join(MARKER), &error)),
        };
        Ok(match (read_record(&dir), marked) {
            (Ok(record), marked) => match foreign_path(&dir, &record) {
                Some(path) => State::Foreign(format!(
                    "has a {RECORD} that names {path}, which is not in this directory (was it copied or moved?)"
                )),
                None if marked => State::Unfinished,
                None => State::Finished(record),
            },
            // A record that was not written whole.
            (Err(_), true) => State::Unfinished,
            (Err(why), false) => State::Foreign(why),
        })
    }

    /// Removes the directory of `name`, which the caller has locked and whose
    /// state says that `up` made it. A database that is in use stays, and so
    /// does the whole directory. The marker is there from before the first
    /// removal until after the last one, so that an interrupted removal leaves
    /// a directory that the next one knows.
    pub(super) fn remove(&self, name: &Name) -> Result<(), BuildError> {
        let dir = self.dir(name);
        let found = entries(&dir)?;
        let locked = |path: &&PathBuf| path.extension().is_some_and(|ext| ext == "lk");
        if let Some(lk) = found.iter().find(locked) {
            return Err(BuildError::Infrastructure(format!(
                "{} is in use: {} exists. Disconnect from the database; if no program uses it, remove that file by hand",
                dir.display(),
                lk.display()
            )));
        }
        let marker = dir.join(MARKER);
        match write_new(&marker, b"") {
            Err(error) if error.kind() != ErrorKind::AlreadyExists => {
                return Err(failed("write", &marker, &error));
            }
            _ => {}
        }
        for path in found.iter().filter(|path| **path != marker) {
            // `DirEntry` and `symlink_metadata` give the link, not its target.
            let kind = fs::symlink_metadata(path);
            let removed = match kind {
                Ok(found) if found.is_dir() => fs::remove_dir_all(path),
                Ok(_) => fs::remove_file(path),
                Err(error) => Err(error),
            };
            removed.map_err(|error| failed("remove", path, &error))?;
        }
        fs::remove_file(&marker).map_err(|error| failed("remove", &marker, &error))?;
        fs::remove_dir(&dir).map_err(|error| failed("remove", &dir, &error))
    }
}

pub(super) fn failed(what: &str, path: &Path, error: &std::io::Error) -> BuildError {
    BuildError::Infrastructure(format!("cannot {what} {}: {error}", path.display()))
}

/// The refusal of a directory that `up` did not make.
pub(super) fn foreign(dir: &Path, why: &str) -> BuildError {
    BuildError::Usage(format!(
        "{} {why}: `oxabl db up` did not make it, so it stays; remove it by hand",
        dir.display()
    ))
}

/// The paths in `dir`. More than [`ENTRIES_MAX`] is a failure: a removal that
/// cannot see every entry cannot say that no database is in use.
fn entries(dir: &Path) -> Result<Vec<PathBuf>, BuildError> {
    let mut found = Vec::new();
    for entry in fs::read_dir(dir).map_err(|error| failed("read", dir, &error))? {
        if found.len() == ENTRIES_MAX {
            return Err(BuildError::Infrastructure(format!(
                "{} holds more than {ENTRIES_MAX} entries",
                dir.display()
            )));
        }
        found.push(entry.map_err(|error| failed("read", dir, &error))?.path());
    }
    Ok(found)
}

/// Writes a file that must not exist yet, so never through a link.
pub(super) fn write_new(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    let mut file = OpenOptions::new().write(true).create_new(true).open(path)?;
    file.write_all(bytes)
}

/// The record of `dir`, or why it has none that can be read.
fn read_record(dir: &Path) -> Result<Record, String> {
    let path = dir.join(RECORD);
    let missing = || format!("has no {RECORD} and no {MARKER}");
    let found = fs::symlink_metadata(&path).map_err(|_| missing())?;
    if !found.is_file() || found.len() > RECORD_BYTES_MAX {
        return Err(format!("has a {RECORD} that cannot be read"));
    }
    let bytes = fs::read(&path).map_err(|_| missing())?;
    let record: Record = serde_json::from_slice(&bytes)
        .map_err(|error| format!("has a {RECORD} that cannot be read ({error})"))?;
    if record.format != FORMAT || record.databases.is_empty() {
        return Err(format!(
            "has a {RECORD} of a format that this oxabl does not know"
        ));
    }
    Ok(record)
}

/// The first path of `record` that is not a database of `dir`.
fn foreign_path(dir: &Path, record: &Record) -> Option<String> {
    let own = dir.canonicalize().ok();
    let in_dir = |path: &Path| {
        let numbered = path
            .file_name()
            .and_then(|name| name.to_str())
            .and_then(|name| name.strip_prefix("db"))
            .is_some_and(|rest| rest.bytes().all(|b| b.is_ascii_digit()));
        let parent = path.parent().and_then(|parent| parent.canonicalize().ok());
        numbered && own.is_some() && parent == own
    };
    let mut paths = record.databases.iter().map(|database| &database.path);
    paths.find(|path| !in_dir(Path::new(path))).cloned()
}

#[cfg(test)]
mod tests {
    use super::is_name;

    #[test]
    fn a_name_is_a_plain_word_and_no_windows_device() {
        for name in [
            "default",
            "a",
            "T-1_x",
            "com",
            "com10",
            "console",
            &"a".repeat(32),
        ] {
            assert!(is_name(name), "{name}");
        }
        let long = "a".repeat(33);
        for name in [
            "", ".", "..", "a.b", "a/b", "a\\b", "a b", "é", "CON", "prn", "Aux", "NUL", "com0",
            "COM9", "lpt1", &long,
        ] {
            assert!(!is_name(name), "{name}");
        }
    }
}
