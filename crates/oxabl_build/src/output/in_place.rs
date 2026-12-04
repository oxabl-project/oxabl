//! R-code beside the source: what a build deletes before it compiles, and the
//! directories it must be able to write.

use std::collections::{BTreeSet, HashSet};
use std::io;
use std::path::Path;

use crate::files::remove_file_retrying;

/// The volume and the file id of a file: two paths with the same one are the same file.
type FileIdentity = (u64, u64, u64);

/// The identity of the file at `path`, or `None` when there is none. A link is a file
/// of its own on Unix: deleting it never deletes its target, so a link and its target are
/// two files. On Windows the identity is that of the target, which keeps r-code that a
/// link leads to and so never deletes more than the Unix rule does.
fn file_identity(path: &Path) -> Option<FileIdentity> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        std::fs::symlink_metadata(path)
            .ok()
            .map(|meta| (meta.dev(), 0, meta.ino()))
    }
    #[cfg(not(unix))]
    {
        oxabl_sys::file_facts_at(path)
            .ok()
            .map(|facts| (facts.volume, facts.file_id_high, facts.file_id_low))
    }
}

/// The path of the r-code beside the unit `unit`: its path with the
/// extension `.r`.
pub fn rcode_path(unit: &str) -> String {
    let stem = match unit.rsplit_once('.') {
        Some((stem, extension)) if !extension.contains('/') => stem,
        _ => unit,
    };
    format!("{stem}.r")
}

/// What a build in place clears before its first compile or fetch.
pub struct Clear<'a> {
    /// The units of the workspace that do not compile.
    pub skipped: &'a [String],
    /// The r-code paths of the units that compile: never deleted for a skipped
    /// unit, also when a link or the case of a name makes them one file.
    pub compiling: &'a [String],
    /// The r-code paths of the class units that compile or fetch in this
    /// build: a user must never bind r-code that is older than its class.
    pub classes: &'a [String],
}

/// Deletes the r-code beside each skipped unit and each class unit of the
/// build. The number of files deleted, or every file that stays.
pub fn clear(root: &Path, clear: &Clear<'_>) -> Result<usize, Vec<String>> {
    let identity = |path: &str| file_identity(&root.join(path));
    let kept: HashSet<FileIdentity> = clear
        .compiling
        .iter()
        .filter_map(|path| identity(path))
        .collect();
    let skipped = clear
        .skipped
        .iter()
        .filter(|unit| !crate::paths::windows::is_library_or_absolute(unit))
        .map(|unit| rcode_path(unit))
        .filter(|path| identity(path).is_some_and(|id| !kept.contains(&id)));
    let mut deleted = 0;
    let mut failed = Vec::new();
    let paths: BTreeSet<String> = skipped.chain(clear.classes.iter().cloned()).collect();
    for path in paths {
        match remove_file_retrying(&root.join(&path)) {
            Ok(()) => deleted += 1,
            Err(error) if error.kind() == io::ErrorKind::NotFound => {}
            Err(error) => failed.push(format!("{path}: {error}")),
        }
    }
    match failed.is_empty() {
        true => Ok(deleted),
        false => Err(failed),
    }
}

/// The directories of `paths` (root-relative r-code paths) that a build
/// cannot write, each with the reason. oxabl creates no directory beside the
/// sources.
pub fn unwritable(root: &Path, paths: &[String]) -> Vec<String> {
    let directories: BTreeSet<&str> = paths
        .iter()
        .map(|path| {
            path.rsplit_once('/')
                .map_or(".", |(directory, _)| directory)
        })
        .collect();
    directories
        .into_iter()
        .filter_map(|directory| {
            let real = root.join(directory);
            directory_write_error(&real).map(|error| format!("{directory}: {error}"))
        })
        .collect()
}

/// Why a build cannot write in `directory`, or `None` when it can: `access(2)` with
/// `W_OK` on Unix.
fn directory_write_error(directory: &Path) -> Option<io::Error> {
    #[cfg(unix)]
    {
        rustix::fs::access(directory, rustix::fs::Access::WRITE_OK)
            .err()
            .map(io::Error::from)
    }
    #[cfg(not(unix))]
    {
        // Windows has no `access` for a directory: the read-only attribute of a
        // directory does not stop a write in it, so the check is that the directory is
        // there, and a real write that an ACL refuses fails at its own error.
        match std::fs::metadata(directory) {
            Ok(meta) if meta.is_dir() => None,
            Ok(_) => Some(io::Error::new(
                io::ErrorKind::NotADirectory,
                "not a directory",
            )),
            Err(error) => Some(error),
        }
    }
}
