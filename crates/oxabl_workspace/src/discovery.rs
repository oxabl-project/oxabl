//! File discovery: the single extension policy for what counts as an ABL
//! *root*, plus the walk primitive every client shares (R8).
//!
//! Before this module existed the CLI and [`Workspace`](crate::Workspace) each
//! carried a private walker, and they disagreed on two axes at once — which
//! extensions are roots, and whether matching is case-sensitive. Two policies
//! meant a file could be analyzed by `oxabl check` and invisible to an
//! `oxabl.toml`-driven [`FileSet`](oxabl_common::FileSet), or the reverse. R8
//! collapses that to one policy, stated once, here.
//!
//! # Why `.i` is never a root (R9)
//!
//! Include fragments are textual splices, not compilation units: they routinely
//! do not parse standalone (a fragment may open a block another file closes, or
//! consist of bare field lists). Walking them as roots manufactures parse
//! errors for files that are perfectly valid in the position they are actually
//! used. They still get analyzed — the preprocessor pulls them in through
//! include resolution, at the site that gives them their meaning.
//!
//! An **explicitly named** path is a different question, and
//! [`discover_path`] answers it differently: naming a file on the command line
//! is a direct instruction, so the path is returned unfiltered, `.i` included.
//! The policy governs what a *walk* volunteers, not what a user demands.
//!
//! # Why this is unconditional (KTD11)
//!
//! `walkdir` is already a plain, non-optional dependency of this crate and the
//! `wasm32-unknown-unknown` target builds with it compiled in, so there is no
//! wasm problem for a feature gate to solve. Gating would instead force a
//! `cfg` on the already-public [`Workspace::from_path`](crate::Workspace::from_path).
//!
//! # Two call shapes, one policy (KTD10)
//!
//! Callers need different shapes: the CLI walks one arbitrary path into a
//! `Vec<PathBuf>`, while `Workspace::from_path` walks each declared
//! `[workspace.sources].directories` entry into a `FileSet`. So the shared
//! pieces are [`is_root_file`] and [`walk_directory`] — a predicate and a
//! walk-one-directory primitive — rather than one top-level function contorted
//! to serve both.

use std::collections::HashSet;
use std::path::{Path, PathBuf};

use crate::exclude::Excludes;

/// Extensions that make a file an ABL *root* — a unit worth analyzing on its
/// own. Matched case-insensitively by [`is_root_file`]; `.i` is deliberately
/// absent (R9, see the module docs).
pub const ROOT_EXTENSIONS: &[&str] = &["p", "w", "cls", "v"];

/// Whether `path` names an ABL include fragment.
///
/// Kept beside [`is_root_file`] so every client uses the same case-insensitive
/// extension policy when deciding whether a root buffer is a compilation unit
/// or a textual fragment opened out of its including context.
pub fn is_include_fragment(path: &Path) -> bool {
    path.extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| ext.eq_ignore_ascii_case("i"))
}

/// Whether `path`'s extension makes it an ABL root (R8).
///
/// Case-insensitive: `.CLS` and `.cls` are the same root kind. ABL extensions
/// are ASCII, so folding with [`str::eq_ignore_ascii_case`] avoids the
/// allocation a `to_lowercase()` would cost per candidate on a large tree.
///
/// A path with no extension, or a non-UTF-8 extension, is not a root.
pub fn is_root_file(path: &Path) -> bool {
    is_root_file_in(path, ROOT_EXTENSIONS)
}

/// [`is_root_file`] under a configured extension set
/// (`[workspace.sources].root_extensions`, as normalized by
/// [`normalize_root_extensions`](crate::normalize_root_extensions)).
pub fn is_root_file_in<E: AsRef<str>>(path: &Path, extensions: &[E]) -> bool {
    path.extension()
        .and_then(|ext| ext.to_str())
        .is_some_and(|ext| {
            extensions
                .iter()
                .any(|known| known.as_ref().eq_ignore_ascii_case(ext))
        })
}

/// Whether a walked entry is a hidden directory — a `.`-prefixed name that the
/// walk must not descend into.
///
/// Only directories: a hidden *file* with a root extension is still a file
/// someone wrote, and the walk has no business second-guessing it. What this
/// prunes is the machinery directories that live in every source tree (`.git`,
/// `.svn`, editor and tool caches), whose contents are not the project's ABL.
fn is_hidden_directory(entry: &walkdir::DirEntry) -> bool {
    entry.file_type().is_dir()
        && entry
            .file_name()
            .to_str()
            .is_some_and(|name| name.starts_with('.'))
}

/// Recursively collect the ABL roots under `dir`, sorted and deduplicated.
///
/// **Skips** entries it cannot read rather than failing the walk: one
/// permission-denied subdirectory in a large tree should not cost the caller
/// every other file. Non-files (directories, and anything else the OS reports)
/// are filtered out, so the result is roots only.
///
/// The result is sorted, which makes discovery order deterministic across runs
/// on the same tree — `walkdir` gives no ordering guarantee, and unstable
/// diagnostic order would make CLI output and snapshot tests flaky.
///
/// A `dir` that does not exist (or is not a directory) yields an empty vec;
/// callers that need to tell "absent" from "empty" apart should check first, as
/// [`discover_path`] does.
///
/// # Symlinks: followed, but each real file appears once
///
/// The walk follows links, because a source tree that reaches part of itself
/// through a symlinked directory is an ordinary layout and refusing to descend
/// would silently under-report it. The hazard is the other half: a symlinked
/// *ancestor* makes one real file reachable by two paths, and a caller that
/// lints twice reports every finding twice — while a caller that rewrites files
/// formats the same bytes twice, the second pass working from what the first
/// already wrote. So the result is deduplicated by canonicalized path: two
/// spellings of one file collapse to the lexicographically first, which keeps
/// the choice deterministic. A path that will not canonicalize (a broken link,
/// a race) stands in for itself rather than being dropped.
///
/// # Hidden directories are pruned
///
/// `.`-prefixed directories are not descended into, so `.git`'s objects and a
/// tool cache's scratch copies are never mistaken for project source. The root
/// the caller named is exempt: pointing the walk *at* `.hidden/` is an explicit
/// instruction, and honoring the prefix there would silently find nothing.
pub fn walk_directory(dir: &Path) -> Vec<PathBuf> {
    walk_matching(dir, is_root_file)
}

/// [`walk_directory`] under a configured root-extension set.
pub fn walk_directory_in<E: AsRef<str>>(dir: &Path, extensions: &[E]) -> Vec<PathBuf> {
    walk_matching(dir, |path| is_root_file_in(path, extensions))
}

/// [`walk_directory`] with the `[workspace.sources].exclude` globs applied.
///
/// `root` is the directory that holds `oxabl.toml`. The walk does not enter a
/// directory whose root-relative path matches an exclude, so an excluded
/// template tree is never read.
pub fn walk_directory_excluding(dir: &Path, root: &Path, excludes: &Excludes) -> Vec<PathBuf> {
    walk_matching_excluding(dir, root, excludes, is_root_file)
}

/// [`walk_directory_in`] with the `[workspace.sources].exclude` globs applied.
pub fn walk_directory_in_excluding<E: AsRef<str>>(
    dir: &Path,
    extensions: &[E],
    root: &Path,
    excludes: &Excludes,
) -> Vec<PathBuf> {
    walk_matching_excluding(dir, root, excludes, |path| {
        is_root_file_in(path, extensions)
    })
}

/// Recursively collect the include fragments (`.i`) under `dir`, sorted and
/// deduplicated, by the same walk as [`walk_directory`].
///
/// A walk of roots never volunteers these (R9). A client that checks an
/// include file for findings that need no includer, such as the context-free
/// strict rules, asks for them here and nowhere else.
pub fn walk_include_fragments(dir: &Path) -> Vec<PathBuf> {
    walk_matching(dir, is_include_fragment)
}

/// [`walk_include_fragments`] with the `[workspace.sources].exclude` globs
/// applied.
pub fn walk_include_fragments_excluding(
    dir: &Path,
    root: &Path,
    excludes: &Excludes,
) -> Vec<PathBuf> {
    walk_matching_excluding(dir, root, excludes, is_include_fragment)
}

/// The files a workspace walk found, and whether the walk met a symbolic link
/// below the root.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiscoveredPath {
    pub files: Vec<PathBuf>,
    pub reached_by_link: bool,
}

fn walk_matching(dir: &Path, wanted: impl Fn(&Path) -> bool) -> Vec<PathBuf> {
    walk_matching_detailed(dir, wanted).files
}

fn walk_matching_excluding(
    dir: &Path,
    root: &Path,
    excludes: &Excludes,
    wanted: impl Fn(&Path) -> bool,
) -> Vec<PathBuf> {
    walk_matching_detailed_excluding(dir, root, excludes, wanted).files
}

fn walk_matching_detailed(dir: &Path, wanted: impl Fn(&Path) -> bool) -> DiscoveredPath {
    let mut reached_by_link = false;
    let mut files: Vec<PathBuf> = walkdir::WalkDir::new(dir)
        .follow_links(true)
        .into_iter()
        // Depth 0 is the root the caller named — never pruned, however it is
        // spelled.
        .filter_entry(|entry| entry.depth() == 0 || !is_hidden_directory(entry))
        .filter_map(|entry| entry.ok())
        .inspect(|entry| reached_by_link |= entry.depth() > 0 && entry.path_is_symlink())
        .filter(|entry| entry.file_type().is_file())
        .filter(|entry| wanted(entry.path()))
        .map(walkdir::DirEntry::into_path)
        .collect();
    files.sort();

    // Without a link below the root, each file has the one spelling that the
    // walk gave it, and the canonical path of every file would cost a
    // `realpath` for nothing.
    if !reached_by_link {
        return DiscoveredPath {
            files,
            reached_by_link: false,
        };
    }

    // Dedupe *after* sorting so the surviving spelling of a doubly-reachable
    // file is the lexicographically first one, not whichever the walk happened
    // to reach first.
    let mut seen: HashSet<PathBuf> = HashSet::new();
    files.retain(|path| {
        seen.insert(oxabl_common::canonical_path(path).unwrap_or_else(|_| path.clone()))
    });
    DiscoveredPath {
        files,
        reached_by_link: true,
    }
}

/// [`walk_matching_detailed`] with the exclude globs. The `filter_entry` prunes
/// a matched directory before the walk reads it, so an excluded tree is not
/// listed at all.
fn walk_matching_detailed_excluding(
    dir: &Path,
    root: &Path,
    excludes: &Excludes,
    wanted: impl Fn(&Path) -> bool,
) -> DiscoveredPath {
    if excludes.is_empty() {
        return walk_matching_detailed(dir, wanted);
    }
    let mut reached_by_link = false;
    let mut files: Vec<PathBuf> = walkdir::WalkDir::new(dir)
        .follow_links(true)
        .into_iter()
        // Depth 0 is the directory the caller named. A configured source
        // directory is still filtered file by file below, so an excluded one
        // yields nothing without a special case here.
        .filter_entry(|entry| {
            entry.depth() == 0
                || (!is_hidden_directory(entry) && !excludes.excludes_path(root, entry.path()))
        })
        .filter_map(|entry| entry.ok())
        .inspect(|entry| reached_by_link |= entry.depth() > 0 && entry.path_is_symlink())
        .filter(|entry| entry.file_type().is_file())
        .filter(|entry| wanted(entry.path()))
        .map(walkdir::DirEntry::into_path)
        .collect();
    files.sort();

    if !reached_by_link {
        return DiscoveredPath {
            files,
            reached_by_link: false,
        };
    }

    let mut seen: HashSet<PathBuf> = HashSet::new();
    files.retain(|path| seen.insert(std::fs::canonicalize(path).unwrap_or_else(|_| path.clone())));
    DiscoveredPath {
        files,
        reached_by_link: true,
    }
}

/// Resolve one user-supplied path into the set of files to process.
///
/// A **file** path is returned as-is, without extension filtering: naming a
/// file is an explicit instruction, and refusing it because of its extension
/// would make `oxabl check some.i` — or any project using an unconventional
/// suffix — impossible. A **directory** is walked under the root policy
/// ([`walk_directory`]).
///
/// # Errors
///
/// Returns `Err` when the path does not exist, or exists but is neither a file
/// nor a directory. Both are distinct from `Ok(vec![])`, which means "walked a
/// real directory and it held no ABL roots" — callers report those differently
/// (a typo'd path versus an empty source tree).
pub fn discover_path(path: &Path) -> Result<Vec<PathBuf>, String> {
    discover_path_in(path, ROOT_EXTENSIONS)
}

/// [`discover_path`] with a directory walked under a configured root-extension
/// set instead of [`ROOT_EXTENSIONS`].
pub fn discover_path_in<E: AsRef<str>>(
    path: &Path,
    extensions: &[E],
) -> Result<Vec<PathBuf>, String> {
    discover_path_in_detailed(path, extensions).map(|found| found.files)
}

/// [`discover_path_in`], also reporting whether the walk met a symbolic link
/// below the root.
pub fn discover_path_in_detailed<E: AsRef<str>>(
    path: &Path,
    extensions: &[E],
) -> Result<DiscoveredPath, String> {
    if !path.exists() {
        return Err(format!("Path does not exist: {}", path.display()));
    }

    if path.is_file() {
        return Ok(DiscoveredPath {
            files: vec![path.to_path_buf()],
            reached_by_link: false,
        });
    }

    if !path.is_dir() {
        return Err(format!(
            "Path is not a file or directory: {}",
            path.display()
        ));
    }

    Ok(walk_matching_detailed(path, |file| {
        is_root_file_in(file, extensions)
    }))
}

/// [`discover_path_in`] with the `[workspace.sources].exclude` globs applied to
/// a directory walk. An explicitly named file is still returned as it is.
pub fn discover_path_in_excluding<E: AsRef<str>>(
    path: &Path,
    extensions: &[E],
    root: &Path,
    excludes: &Excludes,
) -> Result<Vec<PathBuf>, String> {
    discover_path_in_detailed_excluding(path, extensions, root, excludes).map(|found| found.files)
}

/// [`discover_path_in_excluding`], also reporting whether the walk met a
/// symbolic link below the root.
pub fn discover_path_in_detailed_excluding<E: AsRef<str>>(
    path: &Path,
    extensions: &[E],
    root: &Path,
    excludes: &Excludes,
) -> Result<DiscoveredPath, String> {
    if !path.exists() {
        return Err(format!("Path does not exist: {}", path.display()));
    }

    if path.is_file() {
        // Naming a file is an explicit instruction: it is read even when an
        // exclude pattern matches it.
        return Ok(DiscoveredPath {
            files: vec![path.to_path_buf()],
            reached_by_link: false,
        });
    }

    if !path.is_dir() {
        return Err(format!(
            "Path is not a file or directory: {}",
            path.display()
        ));
    }

    Ok(walk_matching_detailed_excluding(
        path,
        root,
        excludes,
        |file| is_root_file_in(file, extensions),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Build a fixture tree containing every extension the policy has an
    /// opinion about, plus one it should ignore outright.
    fn fixture_tree() -> tempfile::TempDir {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::create_dir_all(root.join("nested")).unwrap();
        for name in [
            "alpha.p",
            "beta.w",
            "Gamma.cls",
            "delta.v",
            "fragment.i",
            "notes.txt",
            "Makefile",
        ] {
            std::fs::write(root.join(name), "").unwrap();
        }
        std::fs::write(root.join("nested/epsilon.p"), "").unwrap();
        std::fs::write(root.join("nested/nested-fragment.i"), "").unwrap();
        tmp
    }

    fn file_names(paths: &[PathBuf]) -> Vec<String> {
        paths
            .iter()
            .map(|p| p.file_name().unwrap().to_string_lossy().into_owned())
            .collect()
    }

    #[test]
    fn root_policy_accepts_four_kinds_case_insensitively() {
        for name in ["a.p", "a.P", "a.w", "a.W", "a.cls", "a.CLS", "a.v", "a.V"] {
            assert!(is_root_file(Path::new(name)), "{name} should be a root");
        }
    }

    #[test]
    fn root_policy_rejects_include_fragments_and_non_abl() {
        // R9: `.i` is never a root, in any casing.
        assert!(!is_root_file(Path::new("fragment.i")));
        assert!(!is_root_file(Path::new("fragment.I")));
        assert!(!is_root_file(Path::new("notes.txt")));
        assert!(!is_root_file(Path::new("Makefile")));
        assert!(!is_root_file(Path::new("no_extension")));
    }

    #[test]
    fn include_fragment_policy_is_case_insensitive_and_specific() {
        for name in ["fragment.i", "fragment.I"] {
            assert!(is_include_fragment(Path::new(name)), "{name}");
        }
        for name in [
            "program.p",
            "window.w",
            "class.cls",
            "legacy.v",
            "notes.txt",
        ] {
            assert!(!is_include_fragment(Path::new(name)), "{name}");
        }
    }

    #[test]
    fn walk_returns_only_roots_sorted() {
        let tmp = fixture_tree();
        let found = walk_directory(tmp.path());

        // Only the four root kinds; `.i`, `.txt`, and the extensionless file
        // are absent. Order is path-sorted, so `nested/` sorts after the
        // top-level names.
        assert_eq!(
            file_names(&found),
            vec!["Gamma.cls", "alpha.p", "beta.w", "delta.v", "epsilon.p"]
        );

        let mut sorted = found.clone();
        sorted.sort();
        assert_eq!(found, sorted, "walk_directory must return sorted paths");
    }

    #[test]
    fn include_walk_returns_only_fragments_sorted_and_prunes_hidden_directories() {
        let tmp = fixture_tree();
        std::fs::create_dir_all(tmp.path().join(".git")).unwrap();
        std::fs::write(tmp.path().join(".git/hook.i"), "").unwrap();
        std::fs::write(tmp.path().join("Upper.I"), "").unwrap();
        assert_eq!(
            file_names(&walk_include_fragments(tmp.path())),
            vec!["Upper.I", "fragment.i", "nested-fragment.i"]
        );
    }

    #[test]
    fn walk_discovers_uppercase_extensions() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("Upper.P"), "").unwrap();
        std::fs::write(tmp.path().join("Shouty.CLS"), "").unwrap();
        std::fs::write(tmp.path().join("Frag.I"), "").unwrap();

        assert_eq!(
            file_names(&walk_directory(tmp.path())),
            vec!["Shouty.CLS", "Upper.P"]
        );
    }

    #[test]
    fn walk_ordering_is_stable_across_runs() {
        let tmp = fixture_tree();
        let first = walk_directory(tmp.path());
        for _ in 0..3 {
            assert_eq!(walk_directory(tmp.path()), first);
        }
    }

    #[test]
    fn walk_of_empty_directory_is_empty_not_an_error() {
        let tmp = tempfile::tempdir().unwrap();
        assert!(walk_directory(tmp.path()).is_empty());
        assert_eq!(discover_path(tmp.path()), Ok(Vec::new()));
    }

    #[test]
    fn walk_skips_unreadable_subdirectory() {
        // A chmod 000 directory is still readable by root, which would make
        // this test pass without exercising anything. Skip rather than lie.
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;

            let tmp = tempfile::tempdir().unwrap();
            std::fs::write(tmp.path().join("visible.p"), "").unwrap();
            let locked = tmp.path().join("locked");
            std::fs::create_dir(&locked).unwrap();
            std::fs::write(locked.join("hidden.p"), "").unwrap();
            std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o000)).unwrap();

            if std::fs::read_dir(&locked).is_ok() {
                // Permissions are not being enforced for this process (root, or
                // an fs that ignores modes). Restore and skip: asserting here
                // would pass without testing the skip path.
                std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o755)).unwrap();
                eprintln!("skipping unreadable-subdirectory case: mode 0o000 is still readable");
                return;
            }

            let found = walk_directory(tmp.path());

            // Restore before the TempDir drop tries to clean up.
            std::fs::set_permissions(&locked, std::fs::Permissions::from_mode(0o755)).unwrap();

            assert_eq!(file_names(&found), vec!["visible.p"]);
        }
    }

    #[test]
    fn explicit_file_path_is_returned_unfiltered() {
        let tmp = tempfile::tempdir().unwrap();
        let fragment = tmp.path().join("fragment.i");
        std::fs::write(&fragment, "").unwrap();
        let notes = tmp.path().join("notes.txt");
        std::fs::write(&notes, "").unwrap();

        // Naming a file is an instruction: honored regardless of extension.
        assert_eq!(discover_path(&fragment), Ok(vec![fragment.clone()]));
        assert_eq!(discover_path(&notes), Ok(vec![notes]));

        // The same fragment inside a walked directory is not volunteered (R9).
        assert!(!walk_directory(tmp.path()).contains(&fragment));
    }

    #[test]
    fn missing_path_is_an_error_distinct_from_finding_nothing() {
        let tmp = tempfile::tempdir().unwrap();
        let missing = tmp.path().join("no-such-place");

        let err = discover_path(&missing).unwrap_err();
        assert!(err.contains("does not exist"), "unexpected message: {err}");

        // The empty-but-real directory is the contrasting case.
        assert_eq!(discover_path(tmp.path()), Ok(Vec::new()));
    }

    #[test]
    fn walk_prunes_hidden_directories() {
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("visible.p"), "").unwrap();
        std::fs::create_dir(tmp.path().join(".git")).unwrap();
        std::fs::write(tmp.path().join(".git/objects.p"), "").unwrap();
        std::fs::create_dir_all(tmp.path().join(".cache/deep")).unwrap();
        std::fs::write(tmp.path().join(".cache/deep/stale.cls"), "").unwrap();

        assert_eq!(file_names(&walk_directory(tmp.path())), vec!["visible.p"]);
    }

    #[test]
    fn walk_does_not_prune_the_hidden_root_it_was_pointed_at() {
        // Pruning by prefix must apply to what the walk *descends into*, not to
        // the directory the caller explicitly named.
        let tmp = tempfile::tempdir().unwrap();
        let hidden_root = tmp.path().join(".hidden-project");
        std::fs::create_dir(&hidden_root).unwrap();
        std::fs::write(hidden_root.join("alpha.p"), "").unwrap();
        std::fs::create_dir(hidden_root.join("nested")).unwrap();
        std::fs::write(hidden_root.join("nested/beta.cls"), "").unwrap();

        assert_eq!(
            file_names(&walk_directory(&hidden_root)),
            vec!["alpha.p", "beta.cls"]
        );
        assert_eq!(
            discover_path(&hidden_root).unwrap(),
            walk_directory(&hidden_root)
        );
    }

    #[test]
    #[cfg(unix)]
    fn walk_yields_a_symlink_reachable_file_once() {
        // `src/alpha.p` is reachable as itself and as `link/alpha.p`. Linting it
        // twice would double every finding; formatting it twice would rewrite
        // bytes the first pass just wrote.
        let tmp = tempfile::tempdir().unwrap();
        let src = tmp.path().join("src");
        std::fs::create_dir(&src).unwrap();
        std::fs::write(src.join("alpha.p"), "").unwrap();
        std::os::unix::fs::symlink(&src, tmp.path().join("link")).unwrap();

        let found = walk_directory(tmp.path());
        assert_eq!(
            found.len(),
            1,
            "one real file must be discovered once, got {found:?}"
        );
        assert_eq!(file_names(&found), vec!["alpha.p"]);

        // Deterministic: the lexicographically first spelling survives, and it
        // is the same one on every run.
        assert!(
            found[0].starts_with(tmp.path().join("link")),
            "expected the lexicographically first spelling, got {:?}",
            found[0]
        );
        for _ in 0..3 {
            assert_eq!(walk_directory(tmp.path()), found);
        }
    }

    #[test]
    #[cfg(unix)]
    fn walk_yields_a_file_reachable_through_a_file_link_once() {
        // A link to a file, and no link to a directory: the dedupe still runs.
        let tmp = tempfile::tempdir().unwrap();
        std::fs::write(tmp.path().join("alpha.p"), "").unwrap();
        std::os::unix::fs::symlink(tmp.path().join("alpha.p"), tmp.path().join("beta.p")).unwrap();

        let found = walk_directory(tmp.path());
        assert_eq!(found.len(), 1, "one real file, got {found:?}");
    }

    #[test]
    #[cfg(unix)]
    fn walk_follows_a_symlinked_root_and_a_symlinked_subdirectory() {
        // Dedupe must not turn into "ignore symlinks": a tree legitimately
        // reached through a link still has to be walked.
        let tmp = tempfile::tempdir().unwrap();
        let real = tmp.path().join("real");
        std::fs::create_dir(&real).unwrap();
        std::fs::write(real.join("alpha.p"), "").unwrap();

        let link_root = tmp.path().join("via-link");
        std::os::unix::fs::symlink(&real, &link_root).unwrap();

        // The root the caller named is a symlink: followed, contents reported.
        assert_eq!(file_names(&walk_directory(&link_root)), vec!["alpha.p"]);

        // A symlinked subdirectory pointing outside the walked tree is followed
        // too, and its file is not a duplicate of anything.
        let elsewhere = tempfile::tempdir().unwrap();
        std::fs::write(elsewhere.path().join("beta.cls"), "").unwrap();
        std::os::unix::fs::symlink(elsewhere.path(), real.join("outside")).unwrap();

        assert_eq!(
            file_names(&walk_directory(&real)),
            vec!["alpha.p", "beta.cls"]
        );
    }

    #[test]
    fn discover_path_walks_a_directory() {
        let tmp = fixture_tree();
        let found = discover_path(tmp.path()).unwrap();
        assert_eq!(found, walk_directory(tmp.path()));
        assert!(!found.is_empty());
    }

    #[test]
    fn exclude_globs_prune_directories_and_leave_an_explicit_file_alone() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        std::fs::create_dir_all(root.join("src/templates/deep")).unwrap();
        std::fs::create_dir_all(root.join("src/generated")).unwrap();
        std::fs::create_dir_all(root.join("src/app")).unwrap();
        for name in [
            "src/app/main.p",
            "src/templates/T.cls",
            "src/templates/deep/U.cls",
            "src/generated/G.cls",
        ] {
            std::fs::write(root.join(name), "").unwrap();
        }
        let excludes =
            crate::Excludes::new(&["**/templates".to_string(), "src/generated".to_string()])
                .unwrap();

        let found = walk_directory_in_excluding(root, ROOT_EXTENSIONS, root, &excludes);
        assert_eq!(file_names(&found), vec!["main.p"]);

        // A directory named on the command line is walked under the same
        // rules, but a file named on it is an explicit instruction.
        let template = root.join("src/templates/T.cls");
        assert_eq!(
            discover_path_in_excluding(&template, ROOT_EXTENSIONS, root, &excludes),
            Ok(vec![template])
        );
        assert!(
            discover_path_in_excluding(
                &root.join("src/templates"),
                ROOT_EXTENSIONS,
                root,
                &excludes
            )
            .unwrap()
            .is_empty()
        );
    }

    #[test]
    fn configured_root_extensions_replace_the_default_set() {
        let tmp = tempfile::tempdir().unwrap();
        for name in ["a.p", "b.pp", "c.CGI", "d.cls"] {
            std::fs::write(tmp.path().join(name), "").unwrap();
        }
        let found = walk_directory_in(tmp.path(), &["pp", "cgi"]);
        assert_eq!(file_names(&found), vec!["b.pp", "c.CGI"]);
        assert_eq!(
            file_names(&walk_directory(tmp.path())),
            vec!["a.p", "d.cls"]
        );
        assert_eq!(
            discover_path_in(tmp.path(), &["pp"]).unwrap(),
            vec![tmp.path().join("b.pp")]
        );
    }
}
