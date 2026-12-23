//! What a rename that moves a file reads of the workspace.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};

use oxabl_index::search::normalize_lexically;

use super::Held;
use crate::SessionHost;
use crate::pass::OverlayFileSystem;
use crate::references::{ReferenceAnswer, installation_sources};
use crate::session::WorkspaceSnapshot;

/// The workspace of the answer, the files with a buffer and the file system
/// that reads the buffers. `None`, and a volatile answer, when the workspace
/// pass of the answer is no longer current.
pub(super) fn current(
    (host, session_root): (&SessionHost, &Path),
    answer: &mut ReferenceAnswer,
) -> Option<(WorkspaceSnapshot, Vec<PathBuf>, OverlayFileSystem)> {
    let held = host.with(|sessions| {
        let session = sessions.get(session_root)?;
        Some((session.workspace()?, session.buffer_overlay()))
    });
    let held = held.filter(|(workspace, _)| {
        answer
            .pass
            .as_ref()
            .is_some_and(|pass| pass.is_of(&workspace.graph))
    });
    let Some((workspace, overlay)) = held else {
        answer.volatile = true;
        return None;
    };
    let open: Vec<PathBuf> = overlay.keys().cloned().collect();
    let fs = OverlayFileSystem {
        overlay,
        disk: workspace.config.file_system(),
    };
    Some((workspace, open, fs))
}

/// The source files of the workspace, open buffers included.
pub(super) fn source_files(workspace: &WorkspaceSnapshot, open: &[PathBuf]) -> Vec<PathBuf> {
    let installation = installation_sources(workspace);
    let mut files = workspace.graph.tracked_files();
    files.extend(open.iter().cloned());
    files.retain(|file| {
        let source = !file.extension().is_some_and(|extension| {
            extension.eq_ignore_ascii_case("df") || extension.eq_ignore_ascii_case("r")
        });
        source && !installation.iter().any(|folder| file.starts_with(folder))
    });
    files.sort();
    files.dedup();
    files
}

/// Why a file of `written` can have uses that the rename does not list: the
/// workspace also reaches it by another name, through a link. The search
/// follows one name of a file.
pub(super) fn linked_names(
    held: Held<'_>,
    answer: &mut ReferenceAnswer,
    written: &BTreeSet<PathBuf>,
) -> Vec<String> {
    // With no pass the names are those of one unit, whose text is one text
    // under each name of its file.
    if written.is_empty() || answer.pass.is_none() {
        return Vec::new();
    }
    let Some((workspace, _, _)) = current(held, answer) else {
        return Vec::new();
    };
    let real = |path: &Path| oxabl_common::canonical_path(path).ok();
    let targets: BTreeMap<PathBuf, &PathBuf> = written
        .iter()
        .filter_map(|path| Some((real(path)?, path)))
        .collect();
    let others = workspace
        .graph
        .depended_files()
        .chain(written.iter().map(PathBuf::as_path));
    let mut reasons: Vec<String> = others
        .filter_map(|other| {
            let path = *targets.get(&real(other)?)?;
            (!same_spelling(other, path)).then(|| {
                format!(
                    "{} and {} are one file through a symbolic link: a rename finds the uses \
                     through one name only",
                    other.display(),
                    path.display()
                )
            })
        })
        .collect();
    reasons.sort();
    reasons.dedup();
    reasons
}

/// Whether two paths are one name, also where the file system ignores case.
fn same_spelling(a: &Path, b: &Path) -> bool {
    let (a, b) = (normalize_lexically(a), normalize_lexically(b));
    if cfg!(any(windows, target_os = "macos")) {
        a.as_os_str().eq_ignore_ascii_case(b.as_os_str())
    } else {
        a == b
    }
}

/// Why the file that a rename moves cannot be moved.
pub(super) fn link_that_moves(file: &Path) -> Option<String> {
    file.symlink_metadata().ok()?.is_symlink().then(|| {
        format!(
            "{} is a symbolic link: a rename moves the file, and oxabl does not move a link",
            file.display()
        )
    })
}

/// Why `new` cannot be written: a file beside it, other than `moved` that the
/// rename moves, has a name that differs from its name only in case.
pub(super) fn case_twin(new: &Path, moved: &Path) -> Option<String> {
    let name = new.file_name()?.to_str()?;
    let moved = oxabl_common::canonical_path(moved).ok();
    let twin = std::fs::read_dir(new.parent()?)
        .ok()?
        .flatten()
        .find(|entry| {
            entry
                .file_name()
                .to_str()
                .is_some_and(|found| found != name && found.eq_ignore_ascii_case(name))
                && oxabl_common::canonical_path(entry.path()).ok() != moved
        })?;
    Some(format!(
        "{} exists: Windows does not tell upper and lower case apart, so it and {name} are one \
         file there",
        twin.path().display()
    ))
}

pub(super) fn line_of(text: &str, offset: u32) -> usize {
    text.get(..offset as usize)
        .map_or(0, |head| head.matches('\n').count())
        + 1
}
