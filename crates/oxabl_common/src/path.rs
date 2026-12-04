//! One spelling of a path across Unix and Windows.
//!
//! `std::fs::canonicalize` on Windows returns a verbatim path (`\\?\C:\work`,
//! `\\?\UNC\server\share`). Such a path never equals the path a client or a
//! person typed, so a key, a prefix test or a URI built from it fails to match.
//! [`canonical_path`] gives the simple spelling when the simple spelling names the
//! same file, and the exact `std::fs::canonicalize` result on Unix.
//!
//! The string-level helpers (`*_str`, `*_windows_str`) hold the Windows rules as
//! pure functions of text, so the tests run on every platform.

use std::borrow::Cow;
use std::io;
use std::path::{Path, PathBuf};

/// The most components of a path that [`strip_prefix_windows_str`] and
/// [`path_starts_with_windows_str`] look at. A longer path is not a path of a
/// workspace; the cap keeps the loops bounded.
const COMPONENTS_MAX: usize = 4096;

/// Resolve symbolic links and make `path` absolute, as `std::fs::canonicalize`
/// does, but with no `\\?\` prefix on Windows when the path has a simple spelling.
///
/// On Unix this is exactly `std::fs::canonicalize`.
///
/// # Errors
///
/// Fails when the path is not on disk, like `std::fs::canonicalize`.
pub fn canonical_path<P: AsRef<Path>>(path: P) -> io::Result<PathBuf> {
    dunce::canonicalize(path)
}

/// `path` without a Windows verbatim prefix: `\\?\C:\a` becomes `C:\a` and
/// `\\?\UNC\server\share\a` becomes `\\server\share\a`. Any other path is
/// returned as it is.
///
/// A pure function of the text. [`canonical_path`] is the one to use for a path
/// on disk: it also keeps a verbatim path whose simple spelling would name another
/// file (a reserved device name, a path over `MAX_PATH`).
#[must_use]
pub fn strip_verbatim_prefix(path: &Path) -> PathBuf {
    match path.to_str() {
        Some(text) => PathBuf::from(strip_verbatim_prefix_str(text).into_owned()),
        None => path.to_path_buf(),
    }
}

/// The text form of [`strip_verbatim_prefix`].
#[must_use]
pub fn strip_verbatim_prefix_str(path: &str) -> Cow<'_, str> {
    let Some(rest) = path.strip_prefix(r"\\?\") else {
        return Cow::Borrowed(path);
    };
    if let Some(unc) = strip_prefix_ignore_case(rest, r"UNC\") {
        // `\\?\UNC\` with no server is not a share: keep it.
        if unc.is_empty() || unc.starts_with('\\') {
            return Cow::Borrowed(path);
        }
        return Cow::Owned(format!(r"\\{unc}"));
    }
    if has_drive(rest) {
        return Cow::Borrowed(rest);
    }
    Cow::Borrowed(path)
}

/// Whether `path` is `base` or lies under it, in the rules of the platform.
///
/// On Unix: `Path::starts_with`, which compares whole components and is case
/// sensitive. On Windows: [`path_starts_with_windows_str`], which ignores ASCII
/// case, accepts `/` for `\` and ignores a verbatim prefix. A path that is not
/// valid Unicode falls back to `Path::starts_with` on Windows.
#[must_use]
pub fn path_starts_with_os(path: &Path, base: &Path) -> bool {
    #[cfg(windows)]
    {
        if let (Some(path), Some(base)) = (path.to_str(), base.to_str()) {
            return path_starts_with_windows_str(path, base);
        }
    }
    path.starts_with(base)
}

/// Whether the Windows path `path` is `base` or lies under it.
///
/// Both are normalised first: a verbatim prefix is dropped, `/` counts as `\`,
/// an empty component and a `.` component are ignored, and components compare
/// equal when they match ignoring ASCII case. A UNC path never lies under a drive
/// path, and a drive path never under a UNC path. A `..` component is not
/// resolved: the callers hold paths that are already canonical.
#[must_use]
pub fn path_starts_with_windows_str(path: &str, base: &str) -> bool {
    strip_prefix_windows_str(path, base).is_some()
}

/// The part of the Windows path `path` below `base`, as components joined by
/// `\`, or `None` when `path` is not under `base`. The part is empty when the two
/// are the same place. The normalisation is that of
/// [`path_starts_with_windows_str`].
///
/// The case comparison is ASCII-only. A non-ASCII name compares only in its exact
/// spelling, so two spellings of one such name meet only when the canonical on-disk
/// spelling from [`canonical_path`] gives both.
#[must_use]
pub fn strip_prefix_windows_str(path: &str, base: &str) -> Option<String> {
    let path = strip_verbatim_prefix_str(path);
    let base = strip_verbatim_prefix_str(base);
    let (path_unc, path_parts) = windows_components(&path);
    let (base_unc, base_parts) = windows_components(&base);
    if path_unc != base_unc {
        return None;
    }
    let mut path_parts = path_parts.take(COMPONENTS_MAX);
    for expected in base_parts.take(COMPONENTS_MAX) {
        let actual = path_parts.next()?;
        if !actual.eq_ignore_ascii_case(expected) {
            return None;
        }
    }
    let mut rest = String::new();
    for part in path_parts {
        if !rest.is_empty() {
            rest.push('\\');
        }
        rest.push_str(part);
    }
    Some(rest)
}

/// The identity of a Windows path as text: no verbatim prefix, one `\` between
/// components, no empty or `.` component, no trailing separator, ASCII lower case,
/// and a leading `\\` for a share. Two spellings that
/// [`path_starts_with_windows_str`] treats as equal have one key, so the key serves
/// as a map key.
///
/// The case folding is ASCII-only. A non-ASCII name keeps its case, so two spellings
/// of one such name have one key only when the canonical on-disk spelling from
/// [`canonical_path`] gives both.
#[must_use]
pub fn windows_path_key(path: &str) -> String {
    let path = strip_verbatim_prefix_str(path);
    let (unc, parts) = windows_components(&path);
    let mut key = String::with_capacity(path.len());
    if unc {
        key.push_str(r"\\");
    }
    for (index, part) in parts.take(COMPONENTS_MAX).enumerate() {
        if index > 0 {
            key.push('\\');
        }
        key.push_str(&part.to_ascii_lowercase());
    }
    key
}

/// Whether the text is the Windows path of a share (`\\server\share`, or `//`).
/// A verbatim UNC path counts.
#[must_use]
pub fn is_unc_windows_str(path: &str) -> bool {
    windows_components(&strip_verbatim_prefix_str(path)).0
}

/// The components of a Windows path (no verbatim prefix) and whether it starts
/// with two separators, as a UNC path does.
fn windows_components(path: &str) -> (bool, impl Iterator<Item = &str>) {
    let unc = is_separator(path.as_bytes().first()) && is_separator(path.as_bytes().get(1));
    let parts = path
        .split(['\\', '/'])
        .filter(|part| !part.is_empty() && *part != ".");
    (unc, parts)
}

fn is_separator(byte: Option<&u8>) -> bool {
    matches!(byte, Some(b'\\' | b'/'))
}

/// Whether the text starts with a drive: a letter, a colon, and then a separator
/// or the end.
fn has_drive(text: &str) -> bool {
    let bytes = text.as_bytes();
    let drive = bytes.first().is_some_and(u8::is_ascii_alphabetic) && bytes.get(1) == Some(&b':');
    drive && (bytes.len() == 2 || is_separator(bytes.get(2)))
}

fn strip_prefix_ignore_case<'a>(text: &'a str, prefix: &str) -> Option<&'a str> {
    let head = text.get(..prefix.len())?;
    head.eq_ignore_ascii_case(prefix)
        .then(|| &text[prefix.len()..])
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn canonical_path_is_std_canonicalize_on_unix() {
        let dir = std::env::temp_dir();
        let file = dir.join(".").join("..").join(dir.file_name().unwrap());
        for path in [dir.as_path(), file.as_path(), Path::new("/")] {
            assert_eq!(
                canonical_path(path).unwrap(),
                std::fs::canonicalize(path).unwrap()
            );
        }
        let missing = dir.join("oxabl-no-such-path-for-canonical");
        assert_eq!(
            canonical_path(&missing).unwrap_err().kind(),
            std::fs::canonicalize(&missing).unwrap_err().kind()
        );
    }

    #[cfg(windows)]
    #[test]
    fn canonical_path_has_no_verbatim_prefix_on_windows() {
        let canonical = canonical_path(std::env::temp_dir()).unwrap();
        let text = canonical.to_str().unwrap();
        assert!(!text.starts_with(r"\\?\"), "{text}");
        assert!(has_drive(text) || is_unc_windows_str(text), "{text}");
    }

    #[test]
    fn a_verbatim_prefix_is_stripped_when_the_simple_spelling_is_the_same_path() {
        let cases = [
            (r"\\?\C:\work\a.p", r"C:\work\a.p"),
            (r"\\?\c:\work", r"c:\work"),
            (r"\\?\C:\", r"C:\"),
            (r"\\?\C:", "C:"),
            (r"\\?\UNC\server\share\a.p", r"\\server\share\a.p"),
            (r"\\?\unc\server\share", r"\\server\share"),
        ];
        for (verbatim, simple) in cases {
            assert_eq!(strip_verbatim_prefix_str(verbatim), simple, "{verbatim}");
            assert_eq!(
                strip_verbatim_prefix(Path::new(verbatim)),
                PathBuf::from(simple)
            );
        }
    }

    #[test]
    fn a_path_that_is_not_a_drive_or_share_verbatim_path_is_kept() {
        for text in [
            r"C:\work\a.p",
            r"\\server\share\a.p",
            "/home/dev/a.p",
            r"\\?\Volume{01234567-89ab-cdef-0123-456789abcdef}\a",
            r"\\?\GLOBALROOT\Device\x",
            r"\\?\UNC\",
            r"\\?\UNC\\share",
            r"\\?\CC:\a",
            r"\\.\pipe\oxabl",
            "",
        ] {
            assert_eq!(strip_verbatim_prefix_str(text), text, "{text}");
        }
    }

    #[test]
    fn windows_prefix_matching_ignores_ascii_case_separators_and_verbatim_prefixes() {
        let under = [
            (r"C:\Work\src\a.p", r"c:\work"),
            (r"C:\work\a.p", r"C:\work"),
            (r"C:\work", r"C:\work"),
            (r"C:\work\a.p", r"C:\work\"),
            (r"C:/work/a.p", r"C:\work"),
            (r"C:\work\.\a.p", r"C:\work"),
            (r"\\?\C:\Work\a.p", r"c:\work"),
            (r"C:\Work\a.p", r"\\?\c:\work"),
            (r"\\?\UNC\Server\Share\a.p", r"\\server\share"),
            (r"\\Server\Share\sub\a.p", r"\\server\SHARE\sub"),
            (r"C:\anything", ""),
        ];
        for (path, base) in under {
            assert!(path_starts_with_windows_str(path, base), "{path} {base}");
        }
    }

    #[test]
    fn windows_prefix_matching_compares_whole_components() {
        let not_under = [
            (r"C:\work2\a.p", r"C:\work"),
            (r"C:\wor\a.p", r"C:\work"),
            (r"C:\work", r"C:\work\src"),
            (r"D:\work\a.p", r"C:\work"),
            (r"C:\a.p", r"\\server\share"),
            (r"\\server\share\a.p", r"C:\server\share"),
            (r"\\server\share\a.p", r"server\share"),
            // Only ASCII letters fold; a non-ASCII pair that differs in case does not.
            ("C:\\\u{c4}\\a.p", "C:\\\u{e4}"),
        ];
        for (path, base) in not_under {
            assert!(!path_starts_with_windows_str(path, base), "{path} {base}");
        }
    }

    #[test]
    fn windows_prefix_stripping_gives_the_part_below_the_base() {
        assert_eq!(
            strip_prefix_windows_str(r"\\fileserver\erp\sub\b.p", r"\\FILESERVER\erp").as_deref(),
            Some(r"sub\b.p")
        );
        assert_eq!(
            strip_prefix_windows_str(r"c:/Work/a.p", r"C:\work").as_deref(),
            Some("a.p")
        );
        assert_eq!(
            strip_prefix_windows_str(r"C:\work", r"C:\work\").as_deref(),
            Some("")
        );
        assert_eq!(strip_prefix_windows_str(r"C:\other", r"C:\work"), None);
    }

    #[test]
    fn spellings_of_one_windows_path_have_one_key() {
        let one = windows_path_key(r"C:\Work\App\a.p");
        assert_eq!(one, r"c:\work\app\a.p");
        for spelling in [
            r"c:/work/app/a.p",
            r"\\?\C:\WORK\App\a.p",
            r"C:\Work\.\App\\a.p",
        ] {
            assert_eq!(windows_path_key(spelling), one, "{spelling}");
        }
        assert_eq!(
            windows_path_key(r"\\?\UNC\Server\Share\a"),
            windows_path_key(r"//server/SHARE/a/")
        );
        assert_eq!(windows_path_key(r"\\server\share"), r"\\server\share");
        assert_ne!(
            windows_path_key(r"\\server\share"),
            windows_path_key(r"C:\server\share")
        );
        assert_ne!(windows_path_key(r"C:\work"), windows_path_key(r"C:\work2"));
    }

    #[test]
    fn a_share_is_told_from_a_drive() {
        assert!(is_unc_windows_str(r"\\server\share"));
        assert!(is_unc_windows_str(r"\\?\UNC\server\share"));
        assert!(is_unc_windows_str("//server/share"));
        assert!(!is_unc_windows_str(r"C:\server\share"));
        assert!(!is_unc_windows_str(r"\\?\C:\server"));
    }

    #[cfg(not(windows))]
    #[test]
    fn the_os_prefix_test_is_exact_on_unix() {
        assert!(path_starts_with_os(
            Path::new("/w/alpha/a.p"),
            Path::new("/w/alpha")
        ));
        assert!(!path_starts_with_os(
            Path::new("/w/Alpha/a.p"),
            Path::new("/w/alpha")
        ));
        assert!(!path_starts_with_os(
            Path::new("/w/alpha2/a.p"),
            Path::new("/w/alpha")
        ));
    }

    #[cfg(windows)]
    #[test]
    fn the_os_prefix_test_folds_case_on_windows() {
        assert!(path_starts_with_os(
            Path::new(r"C:\Work\src\a.p"),
            Path::new(r"c:\work")
        ));
        assert!(!path_starts_with_os(
            Path::new(r"C:\Work2\a.p"),
            Path::new(r"c:\work")
        ));
    }
}
