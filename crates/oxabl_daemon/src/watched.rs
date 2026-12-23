//! Which files a workspace pass can trust without a look at the disk.
//!
//! A pass that follows an edit of a buffer, for a client that watches the files,
//! does not stamp a file that the watch [reports](reporting_dir), that no event
//! and no buffer named since the pass before, and whose directory did not
//! change.

use std::ffi::OsString;
use std::io;
use std::path::{Component, Path, PathBuf};

use oxabl_workspace::ROOT_EXTENSIONS;

/// How many changed file names a session remembers. With more, the next pass
/// stamps every file.
const CHANGED_NAMES_MAX: usize = 64;

/// The files that a client reported changed, and those with a buffer that moved.
///
/// Only the file name is kept and it is compared without case, so no spelling of
/// a path (a symbolic link, another case) hides a change. A file that shares the
/// name is stamped too.
#[derive(Debug, Default)]
pub(crate) struct ChangedFiles {
    /// Each name with the mark of its last change.
    names: Vec<(u64, OsString)>,
    /// Counts the changes.
    mark: u64,
    /// The mark at which changes were last forgotten for lack of room.
    lost: u64,
}

impl ChangedFiles {
    pub fn note(&mut self, path: &Path) {
        self.mark += 1;
        let Some(name) = path.file_name() else {
            self.forget();
            return;
        };
        if let Some((at, _)) = self
            .names
            .iter_mut()
            .find(|(_, known)| known.eq_ignore_ascii_case(name))
        {
            *at = self.mark;
        } else if self.names.len() < CHANGED_NAMES_MAX {
            self.names.push((self.mark, name.to_owned()));
        } else {
            self.forget();
        }
    }

    fn forget(&mut self) {
        self.names.clear();
        self.lost = self.mark;
    }

    /// The mark of the last change.
    pub fn mark(&self) -> u64 {
        self.mark
    }

    /// The names that changed after `mark`, or `None` when some are forgotten.
    pub fn since(&self, mark: u64) -> Option<Vec<OsString>> {
        (self.lost <= mark).then(|| {
            self.names
                .iter()
                .filter(|(at, _)| *at > mark)
                .map(|(_, name)| name.clone())
                .collect()
        })
    }
}

/// What a session heard of its files when it claimed a pass.
#[derive(Debug, Default)]
pub(crate) struct Heard {
    /// [`ChangedFiles::mark`] at the claim.
    pub mark: u64,
    /// A client watches the files.
    pub watching: bool,
    /// The names that changed since the pass before. `None` when this pass must
    /// stamp every file.
    pub changed: Option<Vec<OsString>>,
}

/// Whether a watch of the files of `root` sends an event for each change of
/// `path`: it is below `root`, has an extension that is watched, and no symbolic
/// link leads to it. `None` for each doubt.
///
/// When it does, the answer is the directory whose stamp moves when the path
/// comes or goes: its parent, or the last directory that is there on the way to
/// a path that is not.
pub(crate) fn reporting_dir(root: &Path, path: &Path) -> Option<PathBuf> {
    // The globs of the watch match the lower case spelling only on Linux.
    let watched_extension = path
        .extension()
        .is_some_and(|ext| ext == "i" || ROOT_EXTENSIONS.iter().any(|root| ext == *root));
    if !watched_extension || path.components().any(|part| part == Component::ParentDir) {
        return None;
    }
    // A link counts as there also when its target does not.
    let there = path.ancestors().find(|entry| {
        !matches!(entry.symlink_metadata(), Err(error) if error.kind() == io::ErrorKind::NotFound)
    })?;
    if !oxabl_common::canonical_path(there).is_ok_and(|real| real == *there) {
        return None;
    }
    let dir = if there == path { path.parent()? } else { there };
    dir.starts_with(root).then(|| dir.to_path_buf())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn more_names_than_fit_are_forgotten_and_said_so() {
        let mut changed = ChangedFiles::default();
        changed.note(Path::new("/w/a.p"));
        let before = changed.mark();
        for n in 0..CHANGED_NAMES_MAX {
            changed.note(Path::new(&format!("/w/f{n}.p")));
        }
        assert_eq!(changed.since(before), None);
        let after = changed.mark();
        changed.note(Path::new("/w/b.p"));
        assert_eq!(changed.since(after), Some(vec![OsString::from("b.p")]));
    }

    #[test]
    fn a_name_that_changed_again_is_new_again_in_any_case() {
        let mut changed = ChangedFiles::default();
        changed.note(Path::new("/w/a.i"));
        let before = changed.mark();
        assert_eq!(changed.since(before), Some(Vec::new()));
        changed.note(Path::new("/w/other/A.I"));
        assert_eq!(changed.since(before), Some(vec![OsString::from("a.i")]));
    }
}
