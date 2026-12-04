//! Windows spellings of the paths that a worker and the host exchange.
//!
//! The AVM accepts a forward slash in a path, so oxabl sends only forward
//! slashes. What the AVM sends back may have backslashes, a different case for
//! the drive letter and the directories (the file system ignores case), and a
//! drive or a share in front. These functions are pure text rules, so the
//! tests run on every system. They never act on a path that is not a Windows
//! path: a backslash is a file name character on Unix.

use std::borrow::Cow;
use std::path::Path;

/// Whether `text` starts with a drive (`C:` then nothing, `/` or `\`) or is a
/// share (`\\server\share`, or `//server/share` after the slashes were
/// turned).
pub fn is_windows_path(text: &str) -> bool {
    let bytes = text.as_bytes();
    let drive = bytes.first().is_some_and(u8::is_ascii_alphabetic)
        && bytes.get(1) == Some(&b':')
        && matches!(bytes.get(2), None | Some(b'/' | b'\\'));
    drive || text.starts_with("\\\\")
}

/// Whether `text` is a path that starts at a root: `/` first and, when
/// `windows`, a drive or a share. It is the spelling of a path that has no
/// portable form.
pub fn is_absolute_on(text: &str, windows: bool) -> bool {
    text.starts_with('/') || (windows && is_windows_path(text))
}

/// [`is_absolute_on`] for the system of this process: on Unix `C:/x` is a
/// relative path.
pub fn is_absolute(text: &str) -> bool {
    is_absolute_on(text, cfg!(windows))
}

/// Whether `text` is a path with no portable form: a library or `$DLC` entry (`$` first), or a
/// path that starts at a root (`/` first, and on Windows a drive or a share). A unit or an entry
/// like that is outside the workspace root.
pub fn is_library_or_absolute(text: &str) -> bool {
    text.starts_with('$') || is_absolute(text)
}

/// `text` with each backslash turned into a slash. Call it for text that is
/// known to be a Windows path or to come from a Windows worker.
pub fn forward(text: &str) -> Cow<'_, str> {
    match text.contains('\\') {
        true => Cow::Owned(text.replace('\\', "/")),
        false => Cow::Borrowed(text),
    }
}

/// Whether a worker runs on Windows: its root or its DLC, as it names them,
/// is a Windows path.
pub fn is_windows_worker(worker_root: &str, worker_dlc: &str) -> bool {
    is_windows_path(worker_root) || is_windows_path(worker_dlc)
}

/// A file name that a worker sent, in the form of a unit path: with forward
/// slashes when the worker runs on Windows, as it is otherwise.
pub fn worker_name(name: &str, windows_worker: bool) -> Cow<'_, str> {
    match windows_worker {
        true => forward(name),
        false => Cow::Borrowed(name),
    }
}

/// A host path as it is sent to a worker: with no verbatim prefix (`\\?\`) and
/// on Windows with forward slashes.
pub fn worker_text(path: &Path) -> String {
    let path = oxabl_common::strip_verbatim_prefix(path);
    let text = path.to_string_lossy();
    match cfg!(windows) {
        true => forward(&text).into_owned(),
        false => text.into_owned(),
    }
}

/// The part of `name` below the directory `prefix`, with the separators of
/// `name` kept, or `None` when `name` is not below it. When `prefix` is a
/// Windows path the match ignores case and takes a slash or a backslash at
/// each separator. Any other prefix matches as it is written, and only a `/`
/// ends it.
pub fn below<'a>(name: &'a str, prefix: &str) -> Option<&'a str> {
    if !is_windows_path(prefix) {
        let rest = name.strip_prefix(prefix)?;
        return rest.strip_prefix('/');
    }
    let prefix = prefix.trim_end_matches(['/', '\\']);
    let head = name.get(..prefix.len())?;
    let same = head
        .bytes()
        .zip(prefix.bytes())
        .all(|(a, b)| a.eq_ignore_ascii_case(&b) || (is_separator(a) && is_separator(b)));
    if !same {
        return None;
    }
    let rest = &name[prefix.len()..];
    rest.strip_prefix(['/', '\\'])
}

fn is_separator(byte: u8) -> bool {
    byte == b'/' || byte == b'\\'
}

/// `text` without trailing separators, unless that leaves nothing. A
/// backslash is a separator only in a Windows path.
pub fn trim_separators(text: &str) -> &str {
    let trimmed = match is_windows_path(text) {
        true => text.trim_end_matches(['/', '\\']),
        false => text.trim_end_matches('/'),
    };
    if trimmed.is_empty() { text } else { trimmed }
}

/// Whether `a` and `b` are the same place: equal text, or two Windows paths
/// that differ only in case, in separators or in a trailing separator.
pub fn same_place(a: &str, b: &str) -> bool {
    match is_windows_path(a) && is_windows_path(b) {
        true => oxabl_common::windows_path_key(a) == oxabl_common::windows_path_key(b),
        false => a == b,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_library_or_a_root_path_is_outside_the_workspace_and_a_relative_one_is_not() {
        for text in ["$LIB:acme", "$DLC/tty", "/w/ext/a.p"] {
            assert!(is_library_or_absolute(text), "{text}");
        }
        for text in ["src/a.p", "../ext/a.p", "a.p", ""] {
            assert!(!is_library_or_absolute(text), "{text}");
        }
        // A drive is a root only where the system has drives.
        assert_eq!(is_library_or_absolute("C:/w/ext/a.p"), cfg!(windows));
        assert!(is_library_or_absolute("//server/share/a.p"));
    }

    #[test]
    fn a_drive_or_a_share_is_a_windows_path() {
        for text in [r"C:\w", "c:/w", "C:", r"\\server\share", "D:/"] {
            assert!(is_windows_path(text), "{text}");
        }
        for text in ["/w", "w/src", "C:file", "CC:/w", "", "//server/share"] {
            assert!(!is_windows_path(text), "{text}");
        }
    }

    #[test]
    fn a_path_with_no_portable_form_starts_at_a_root() {
        assert!(is_absolute_on("/opt/x", false));
        assert!(is_absolute_on("C:/x", true));
        assert!(is_absolute_on(r"\\host\share\x", true));
        assert!(!is_absolute_on("src/a.p", true));
        assert!(!is_absolute_on("$DLC/src", true));
    }

    #[test]
    fn on_unix_a_drive_spelling_is_a_relative_path() {
        assert!(!is_absolute_on("C:/x", false));
        assert!(!is_absolute_on(r"\\host\share", false));
    }

    #[test]
    fn forward_turns_backslashes_and_leaves_other_text() {
        assert_eq!(
            forward(r"C:\Progress\OpenEdge\src"),
            "C:/Progress/OpenEdge/src"
        );
        assert!(matches!(forward("a/b"), Cow::Borrowed(_)));
    }

    #[test]
    fn only_the_name_from_a_windows_worker_gets_forward_slashes() {
        assert!(is_windows_worker("C:/w", ""));
        assert!(is_windows_worker("/c", r"C:\Progress\OpenEdge"));
        assert!(!is_windows_worker("/c", "/psc/dlc"));
        assert_eq!(worker_name(r"src\broken.p", true), "src/broken.p");
        assert_eq!(worker_name(r"src\broken.p", false), r"src\broken.p");
    }

    #[test]
    fn a_windows_prefix_matches_by_case_and_separator() {
        assert_eq!(
            below(r"C:\Progress\OpenEdge\src\x.i", "c:/progress/openedge"),
            Some(r"src\x.i")
        );
        assert_eq!(
            below("c:/progress/openedge/src/x.i", r"C:\Progress\OpenEdge\"),
            Some("src/x.i")
        );
        assert_eq!(
            below(r"C:\Progress\OpenEdgeX\x.i", r"C:\Progress\OpenEdge"),
            None
        );
        assert_eq!(
            below(r"D:\Progress\OpenEdge\x.i", r"C:\Progress\OpenEdge"),
            None
        );
        assert_eq!(
            below(r"C:\Progress\OpenEdge", r"C:\Progress\OpenEdge"),
            None
        );
    }

    #[test]
    fn a_unix_prefix_matches_as_written() {
        assert_eq!(below("/opt/dlc/src/x.i", "/opt/dlc"), Some("src/x.i"));
        assert_eq!(below("/OPT/dlc/src/x.i", "/opt/dlc"), None);
        assert_eq!(below("/opt/dlcx/x.i", "/opt/dlc"), None);
        assert_eq!(below(r"/opt/dlc\src", "/opt/dlc"), None);
    }

    #[test]
    fn trailing_separators_go_in_the_form_of_their_system() {
        assert_eq!(trim_separators(r"C:\w\"), r"C:\w");
        assert_eq!(trim_separators("C:/w//"), "C:/w");
        assert_eq!(trim_separators("/w/"), "/w");
        assert_eq!(trim_separators(r"/w\"), r"/w\");
        assert_eq!(trim_separators("/"), "/");
    }

    #[test]
    fn two_spellings_of_one_windows_place_are_the_same_place() {
        assert!(same_place(r"C:\Work\App", "c:/work/app/"));
        assert!(!same_place(r"C:\Work\App", "c:/work/other"));
        assert!(!same_place("/Work", "/work"));
        assert!(same_place("/work", "/work"));
    }

    #[test]
    fn a_verbatim_prefix_never_reaches_a_worker() {
        let sent = worker_text(Path::new(r"\\?\C:\w"));
        assert!(!sent.starts_with(r"\\?\"), "{sent}");
    }
}
