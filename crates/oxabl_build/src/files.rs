//! The file operations whose Unix and Windows forms differ: a rename and a delete that
//! another process can hold up, and the flush that makes written files durable
//! (`docs/design/windows.md`, "Durability").
//!
//! On Unix each function is the plain call. On Windows a rename or a delete fails for
//! a few milliseconds when an indexer or a virus scanner holds the file open without
//! delete sharing, so those calls retry a bounded number of times and then return the
//! real error.

use std::fs;
use std::io;
use std::path::{Path, PathBuf};

/// The most tries of a rename or a delete that another process holds up.
#[cfg(windows)]
const RETRY_ATTEMPTS: u32 = 10;

/// The pause between two tries.
#[cfg(windows)]
const RETRY_PAUSE: std::time::Duration = std::time::Duration::from_millis(20);

/// `ERROR_ACCESS_DENIED` and `ERROR_SHARING_VIOLATION`: another process holds the file.
#[cfg(any(windows, test))]
const TRANSIENT_OS_ERRORS: [i32; 2] = [5, 32];

/// Whether a failed rename or delete is one that waiting can cure.
#[cfg(any(windows, test))]
fn is_transient(error: &io::Error) -> bool {
    error.kind() == io::ErrorKind::PermissionDenied
        || error
            .raw_os_error()
            .is_some_and(|code| TRANSIENT_OS_ERRORS.contains(&code))
}

/// Runs `operation` until it succeeds, fails with an error that waiting cannot cure, or
/// has run `attempts` times. The result is that of the last run, never a guess.
#[cfg(any(windows, test))]
fn retrying<T>(
    attempts: u32,
    pause: std::time::Duration,
    mut operation: impl FnMut() -> io::Result<T>,
) -> io::Result<T> {
    assert!(attempts > 0);
    let mut attempt = 1;
    loop {
        match operation() {
            Err(error) if is_transient(&error) && attempt < attempts => {
                attempt += 1;
                std::thread::sleep(pause);
            }
            other => return other,
        }
    }
}

/// `std::fs::rename`, which replaces `to`. On Windows it retries a rename that another
/// process holds up (ten tries, 20 ms apart).
pub fn rename_replacing(from: &Path, to: &Path) -> io::Result<()> {
    #[cfg(windows)]
    {
        retrying(RETRY_ATTEMPTS, RETRY_PAUSE, || fs::rename(from, to))
    }
    #[cfg(not(windows))]
    {
        fs::rename(from, to)
    }
}

/// `std::fs::remove_file`, retried on Windows as [`rename_replacing`] is.
pub fn remove_file_retrying(path: &Path) -> io::Result<()> {
    #[cfg(windows)]
    {
        retrying(RETRY_ATTEMPTS, RETRY_PAUSE, || fs::remove_file(path))
    }
    #[cfg(not(windows))]
    {
        fs::remove_file(path)
    }
}

/// Calls `fsync` on a directory, so that a name created or renamed in it stays.
///
/// Windows has no directory flush: a directory cannot be opened without
/// `FILE_FLAG_BACKUP_SEMANTICS`, and NTFS journals its metadata, so a rename that
/// succeeded is durable after the next journal write. The rule there is a flush of each
/// file before its rename, which [`flush_batch`] and `File::sync_all` give.
pub fn sync_directory(directory: &Path) -> io::Result<()> {
    #[cfg(unix)]
    {
        fs::File::open(directory)?.sync_all()
    }
    #[cfg(not(unix))]
    {
        let _ = directory;
        Ok(())
    }
}

/// Makes the bytes of a batch of written files durable before the caller renames or
/// records them.
///
/// On Unix this is one `syncfs` of the file system that holds `anchor`, and `trees`
/// is not read. On Windows no call flushes a whole volume, so each regular file below
/// each path of `trees` is flushed with `FlushFileBuffers` (`File::sync_all`).
///
/// # Errors
///
/// The first error. A caller that needs durability treats it as "not durable".
pub fn flush_batch(anchor: &Path, trees: impl IntoIterator<Item = PathBuf>) -> io::Result<()> {
    #[cfg(unix)]
    {
        let _ = trees;
        let base = fs::File::open(anchor)?;
        rustix::fs::syncfs(&base).map_err(io::Error::from)
    }
    #[cfg(not(unix))]
    {
        let _ = anchor;
        for tree in trees {
            for entry in walkdir::WalkDir::new(tree) {
                let entry = entry.map_err(io::Error::from)?;
                if entry.file_type().is_file() {
                    fs::OpenOptions::new()
                        .write(true)
                        .open(entry.path())?
                        .sync_all()?;
                }
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::Cell;
    use std::time::Duration;

    fn denied() -> io::Error {
        io::Error::from(io::ErrorKind::PermissionDenied)
    }

    #[test]
    fn a_held_file_is_tried_again_until_it_is_free() {
        let runs = Cell::new(0);
        let result = retrying(10, Duration::ZERO, || {
            runs.set(runs.get() + 1);
            if runs.get() < 4 { Err(denied()) } else { Ok(7) }
        });
        assert_eq!(result.unwrap(), 7);
        assert_eq!(runs.get(), 4);
    }

    #[test]
    fn the_last_error_comes_back_after_the_last_try() {
        let runs = Cell::new(0);
        let result: io::Result<()> = retrying(10, Duration::ZERO, || {
            runs.set(runs.get() + 1);
            Err(denied())
        });
        assert_eq!(result.unwrap_err().kind(), io::ErrorKind::PermissionDenied);
        assert_eq!(runs.get(), 10);
    }

    #[test]
    fn an_error_that_waiting_cannot_cure_is_not_tried_again() {
        let runs = Cell::new(0);
        let result: io::Result<()> = retrying(10, Duration::ZERO, || {
            runs.set(runs.get() + 1);
            Err(io::Error::from(io::ErrorKind::NotFound))
        });
        assert_eq!(result.unwrap_err().kind(), io::ErrorKind::NotFound);
        assert_eq!(runs.get(), 1);
    }

    #[test]
    fn a_sharing_violation_and_an_access_denied_are_transient() {
        for code in TRANSIENT_OS_ERRORS {
            assert!(is_transient(&io::Error::from_raw_os_error(code)));
        }
        assert!(!is_transient(&io::Error::from_raw_os_error(2)));
    }

    #[test]
    fn a_rename_replaces_its_target() {
        let dir = tempfile::TempDir::new().unwrap();
        let (from, to) = (dir.path().join("a"), dir.path().join("b"));
        fs::write(&from, "new").unwrap();
        fs::write(&to, "old").unwrap();
        rename_replacing(&from, &to).unwrap();
        assert_eq!(fs::read_to_string(&to).unwrap(), "new");
        assert!(!from.exists());
    }

    #[test]
    fn a_missing_file_is_an_error_to_delete() {
        let dir = tempfile::TempDir::new().unwrap();
        let error = remove_file_retrying(&dir.path().join("none")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }

    #[test]
    fn a_batch_flush_of_a_directory_succeeds_and_a_missing_anchor_fails() {
        let dir = tempfile::TempDir::new().unwrap();
        fs::write(dir.path().join("x"), "x").unwrap();
        flush_batch(dir.path(), [dir.path().to_path_buf()]).unwrap();
        #[cfg(unix)]
        assert!(flush_batch(&dir.path().join("none"), []).is_err());
    }
}
