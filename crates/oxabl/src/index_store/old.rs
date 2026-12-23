//! The removal of old stores, after each write. It removes only files with the
//! names that the store makes, and a directory only when it is empty.

use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use crate::cache_dir;

/// Builds that keep their facts for one root: an editor extension and the
/// `oxabl` on `PATH` can be two.
const BUILDS_KEPT: usize = 2;
const DAY: Duration = Duration::from_secs(24 * 60 * 60);
/// A root whose store was not read or written for this long goes.
const ROOT_AGE_MAX: Duration = Duration::from_secs(30 * 24 * 60 * 60);
/// The bytes of all stores together.
const ALL_BYTES_MAX: u64 = 2 << 30;
/// What one removal looks at.
const ROOTS_SCANNED_MAX: usize = 4096;
const ENTRIES_SCANNED_MAX: usize = 256;

struct StoreFile {
    path: PathBuf,
    bytes: u64,
    age: Duration,
    temporary: bool,
}

/// Remove what is old below `directory`. `written` is the facts file of this
/// process: it and its root stay.
pub(super) fn remove(directory: &Path, written: &Path) {
    if !cache_dir::is_private_directory(directory) {
        return;
    }
    let Ok(entries) = fs::read_dir(directory) else {
        return;
    };
    let now = SystemTime::now();
    // The other roots that stay, with the age of their last use and their bytes.
    let mut others: Vec<(Duration, u64, PathBuf)> = Vec::new();
    let mut bytes = 0u64;
    for entry in entries.take(ROOTS_SCANNED_MAX).flatten() {
        let root = entry.path();
        let is_directory = entry.file_type().is_ok_and(|kind| kind.is_dir());
        let is_root = entry.file_name().to_str().is_some_and(is_hash);
        if !is_directory || !is_root || !cache_dir::is_private_directory(&root) {
            continue;
        }
        let files = store_files(&root, now);
        let root_bytes: u64 = files.iter().map(|file| file.bytes).sum();
        if written.parent() == Some(root.as_path()) {
            bytes = bytes.saturating_add(remove_old_builds(files, written));
        } else if let Some(age) = files.iter().map(|file| file.age).min() {
            if age > ROOT_AGE_MAX {
                remove_root(&root, &files);
            } else {
                bytes = bytes.saturating_add(root_bytes);
                others.push((age, root_bytes, root));
            }
        }
    }
    others.sort_unstable_by_key(|(age, ..)| *age);
    while bytes > ALL_BYTES_MAX
        && let Some((_, root_bytes, root)) = others.pop()
    {
        remove_root(&root, &store_files(&root, now));
        bytes = bytes.saturating_sub(root_bytes);
    }
}

/// Keep `written` and the other facts file that was used last, and remove the
/// temporary files that no writer can still have open. Returns the bytes that
/// stay.
fn remove_old_builds(mut files: Vec<StoreFile>, written: &Path) -> u64 {
    files.sort_unstable_by_key(|file| (file.path != written, file.age));
    let (mut builds, mut bytes) = (0usize, 0u64);
    for file in files {
        let stays = if file.temporary {
            file.age < DAY
        } else {
            builds += 1;
            builds <= BUILDS_KEPT
        };
        if stays {
            bytes = bytes.saturating_add(file.bytes);
        } else {
            removed(&file.path, fs::remove_file(&file.path));
        }
    }
    bytes
}

/// The files of the store in `root`: the facts of each build, and the
/// temporary files of the writers.
fn store_files(root: &Path, now: SystemTime) -> Vec<StoreFile> {
    let Ok(entries) = fs::read_dir(root) else {
        return Vec::new();
    };
    let file = |entry: fs::DirEntry| {
        let name = entry.file_name();
        let (build, rest) = name.to_str()?.split_once('.')?;
        let temporary = rest.ends_with(".tmp");
        if !is_hash(build) || !(temporary || rest == "facts") {
            return None;
        }
        let meta = entry.metadata().ok().filter(fs::Metadata::is_file)?;
        // A time in the future is a use of now.
        let age = now
            .duration_since(meta.modified().ok()?)
            .unwrap_or_default();
        Some(StoreFile {
            path: entry.path(),
            bytes: meta.len(),
            age,
            temporary,
        })
    };
    let entries = entries.take(ENTRIES_SCANNED_MAX).flatten();
    entries.filter_map(file).collect()
}

fn remove_root(root: &Path, files: &[StoreFile]) {
    for file in files {
        removed(&file.path, fs::remove_file(&file.path));
    }
    // It stays when it holds a file of another program.
    removed(root, fs::remove_dir(root));
}

/// Log a removal that failed. The next write tries again. Another daemon can
/// have removed the path first.
fn removed(path: &Path, result: std::io::Result<()>) {
    use std::io::ErrorKind::{DirectoryNotEmpty, NotFound};
    if let Err(error) = result
        && !matches!(error.kind(), NotFound | DirectoryNotEmpty)
    {
        oxabl_daemon::stderr::log(&format!(
            "oxabl: an old workspace index is not removed: {}: {error}",
            path.display()
        ));
    }
}

/// The hex of a BLAKE3 hash, as the store names a root and a build.
fn is_hash(name: &str) -> bool {
    name.len() == 64 && name.bytes().all(|byte| byte.is_ascii_hexdigit())
}
