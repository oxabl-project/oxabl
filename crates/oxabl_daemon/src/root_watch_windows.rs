//! Whether the workspace root of a daemon is still the directory it started for, on
//! Windows (`docs/design/windows.md`, "The lifecycle of the daemon").
//!
//! The daemon holds **no handle** to the root. A directory handle that stays open
//! blocks the rename and the delete of the directory, and a person must be able to
//! rename the folder of a project that an editor has open. [`RootWatch::new`] reads the
//! identity of the root (`volume`, `file_id_high`, `file_id_low`) with
//! `oxabl_sys::file_facts_at`, which opens the root for attribute reads with every
//! share mode and closes it again before it returns. Each [`RootWatch::check`] does the
//! same and compares.
//!
//! The same rules as on Unix (`root_watch.rs`) decide what ends a daemon. Only a proof
//! ends a daemon that has a client: the path is missing ([`RootState::Gone`]). A path
//! that now names another file id is [`RootState::Replaced`], which ends a daemon with
//! no client only. Any other error is [`RootState::Unknown`] and the daemon keeps
//! serving. A directory that is being deleted refuses a new open with an access error
//! until its last handle closes, and a scanner or an indexer holds a file for a few
//! milliseconds: neither proves that the root is gone, so both are `Unknown` and the
//! next look (one second later) decides.
//!
//! The decision is a pure function of the identity at the start and of what one look
//! found ([`judge`]), so the tests of it run on every system.

use std::io;
use std::path::{Path, PathBuf};
use std::time::Duration;

use oxabl_sys::FileFacts;

/// How often the root watch thread looks at the root.
pub const CHECK_INTERVAL: Duration = Duration::from_secs(1);

/// What a check of the root found.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RootState {
    /// The same directory as at the start.
    Present,
    /// The root is deleted, or its path is missing or names no directory.
    Gone(String),
    /// The path names a directory with another volume or file id.
    Replaced(String),
    /// The check failed for a reason that does not prove anything.
    Unknown(String),
}

/// The workspace root of a daemon, and its identity at the start. It holds no handle.
#[derive(Debug)]
pub struct RootWatch {
    path: PathBuf,
    start: FileFacts,
}

impl RootWatch {
    /// Record the identity of the directory `path`, which must be absolute.
    pub fn new(path: &Path) -> io::Result<RootWatch> {
        assert!(path.is_absolute());
        let start = oxabl_sys::file_facts_at(path)?;
        Ok(RootWatch {
            path: path.to_path_buf(),
            start,
        })
    }

    /// Whether the root is still the directory that [`RootWatch::new`] saw.
    pub fn check(&self) -> RootState {
        judge(
            &self.path,
            &self.start,
            oxabl_sys::file_facts_at(&self.path),
        )
    }
}

/// What one look at `path` says, given the identity of the start.
fn judge(path: &Path, start: &FileFacts, now: io::Result<FileFacts>) -> RootState {
    match now {
        Ok(now)
            if (now.volume, now.file_id_high, now.file_id_low)
                != (start.volume, start.file_id_high, start.file_id_low) =>
        {
            RootState::Replaced(format!("{} was replaced", path.display()))
        }
        Ok(_) => RootState::Present,
        Err(error) if path_is_gone(&error) => {
            RootState::Gone(format!("{} was removed", path.display()))
        }
        // `ERROR_ACCESS_DENIED` (5) is also what a directory in the state "delete
        // pending" gives, and `ERROR_SHARING_VIOLATION` (32) is a file that another
        // process holds. Neither says that the root is gone.
        Err(error) => {
            RootState::Unknown(format!("{} could not be checked: {error}", path.display()))
        }
    }
}

/// Whether `error` proves that the root path is gone.
///
/// `std` maps `ERROR_INVALID_DRIVE` (15), `ERROR_BAD_NETPATH` (53) and
/// `ERROR_BAD_NET_NAME` (67) to `ErrorKind::NotFound`. A mapped drive that a VPN
/// disconnect removed, or a server that is not reachable for a moment, gives one of
/// those. None of them proves that the directory is gone, so only the codes that name a
/// missing path count: `ERROR_FILE_NOT_FOUND` (2), `ERROR_PATH_NOT_FOUND` (3) and
/// `ERROR_DIRECTORY` (267).
fn path_is_gone(error: &io::Error) -> bool {
    matches!(error.raw_os_error(), Some(2 | 3 | 267))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn present_facts() -> FileFacts {
        FileFacts {
            volume: 7,
            file_id_high: 1,
            file_id_low: 2,
            change_time_ns: 0,
            modified_time_ns: 0,
            len: 0,
        }
    }

    fn state_for_error(error: io::Error) -> RootState {
        judge(Path::new("root"), &present_facts(), Err(error))
    }

    #[test]
    fn the_same_identity_is_present() {
        let start = present_facts();
        assert_eq!(
            judge(Path::new("root"), &start, Ok(start)),
            RootState::Present
        );
    }

    #[test]
    fn any_part_of_the_identity_that_differs_is_a_replacement() {
        let start = present_facts();
        for now in [
            FileFacts { volume: 8, ..start },
            FileFacts {
                file_id_high: 9,
                ..start
            },
            FileFacts {
                file_id_low: 9,
                ..start
            },
        ] {
            assert!(
                matches!(
                    judge(Path::new("root"), &start, Ok(now)),
                    RootState::Replaced(_)
                ),
                "{now:?}"
            );
        }
    }

    /// The change time, the modified time and the length move whenever a file is
    /// written in the root. None of them is identity.
    #[test]
    fn a_change_of_times_or_length_is_not_a_replacement() {
        let start = present_facts();
        let now = FileFacts {
            change_time_ns: 5,
            modified_time_ns: 6,
            len: 7,
            ..start
        };
        assert_eq!(
            judge(Path::new("root"), &start, Ok(now)),
            RootState::Present
        );
    }

    #[test]
    fn a_missing_path_is_gone() {
        for code in [2, 3, 267] {
            assert!(
                matches!(
                    state_for_error(io::Error::from_raw_os_error(code)),
                    RootState::Gone(_)
                ),
                "{code}"
            );
        }
    }

    /// `std` reports 15 (`ERROR_INVALID_DRIVE`), 53 (`ERROR_BAD_NETPATH`) and 67
    /// (`ERROR_BAD_NET_NAME`) as `NotFound`. A drive or a network path that is away for
    /// a moment is not a root that is gone, so the daemon keeps serving.
    #[test]
    fn a_drive_or_network_path_that_is_away_proves_nothing() {
        for code in [15, 53, 67] {
            let error = io::Error::from_raw_os_error(code);
            assert!(
                matches!(state_for_error(error), RootState::Unknown(_)),
                "{code}"
            );
        }
    }

    /// `ERROR_ACCESS_DENIED` and `ERROR_SHARING_VIOLATION` prove nothing, so the daemon
    /// keeps serving. This is the one that must never be `Gone`: a directory in the
    /// state "delete pending" gives it, and so does a root a scanner holds.
    #[test]
    fn an_access_or_sharing_error_proves_nothing() {
        for error in [
            io::Error::from(io::ErrorKind::PermissionDenied),
            io::Error::from_raw_os_error(5),
            io::Error::from_raw_os_error(32),
            io::Error::other("anything else"),
        ] {
            let text = error.to_string();
            assert!(
                matches!(state_for_error(error), RootState::Unknown(_)),
                "{text}"
            );
        }
    }

    #[test]
    fn a_watched_root_that_is_removed_is_gone() {
        let parent = tempfile::tempdir().unwrap();
        let root = parent.path().join("project");
        std::fs::create_dir(&root).unwrap();
        let watch = RootWatch::new(&root).unwrap();
        assert_eq!(watch.check(), RootState::Present);

        std::fs::remove_dir(&root).unwrap();

        assert!(matches!(watch.check(), RootState::Gone(_)));
    }

    /// The old directory is kept under another name, so its id cannot be given to the
    /// new one.
    #[test]
    fn a_watched_root_that_another_directory_replaces_is_replaced() {
        let parent = tempfile::tempdir().unwrap();
        let root = parent.path().join("project");
        std::fs::create_dir(&root).unwrap();
        let watch = RootWatch::new(&root).unwrap();

        std::fs::rename(&root, parent.path().join("kept")).unwrap();
        std::fs::create_dir(&root).unwrap();

        assert!(matches!(watch.check(), RootState::Replaced(_)));
    }

    /// The reason for the design: a watch holds no handle, so the person can rename the
    /// folder of the project and delete it. On Windows an open directory handle fails
    /// both with a sharing violation.
    #[test]
    fn a_watched_root_can_be_renamed_and_deleted() {
        let parent = tempfile::tempdir().unwrap();
        let root = parent.path().join("project");
        std::fs::create_dir(&root).unwrap();
        std::fs::write(root.join("a.p"), "x").unwrap();
        let watch = RootWatch::new(&root).unwrap();
        let renamed = parent.path().join("renamed");

        std::fs::rename(&root, &renamed).unwrap();
        assert!(matches!(watch.check(), RootState::Gone(_)));
        std::fs::rename(&renamed, &root).unwrap();
        assert_eq!(watch.check(), RootState::Present);
        std::fs::remove_dir_all(&root).unwrap();

        assert!(matches!(watch.check(), RootState::Gone(_)));
    }

    /// The identity is of the directory and not of what is in it.
    #[test]
    fn a_write_in_the_root_leaves_it_present() {
        let parent = tempfile::tempdir().unwrap();
        let root = parent.path().join("project");
        std::fs::create_dir(&root).unwrap();
        let watch = RootWatch::new(&root).unwrap();

        std::fs::write(root.join("new.p"), "DEFINE VARIABLE x AS INTEGER.").unwrap();

        assert_eq!(watch.check(), RootState::Present);
    }

    #[test]
    fn a_root_that_is_not_on_disk_cannot_be_watched() {
        let parent = tempfile::tempdir().unwrap();
        let error = RootWatch::new(&parent.path().join("nothing")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }
}
