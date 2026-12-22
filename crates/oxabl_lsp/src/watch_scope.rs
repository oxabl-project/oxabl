//! Which `workspace/didChangeWatchedFiles` events a session needs.
//!
//! The server registers its watchers with plain globs, and a client such as VS Code
//! applies a glob to every workspace folder. The server of one folder then hears of
//! every file that changes in the others, thousands of them after a branch switch.
//! An event for a file the session never reads must cost nothing: no
//! re-resolution of the configuration, no pass, no invalidation.

use std::collections::HashMap;
use std::path::{Component, Path, PathBuf};

use oxabl_common::path_starts_with_os;
use oxabl_pipeline::ConfiguredInputs;

/// What the configuration of the session says about watched files.
pub(crate) struct Watched {
    scope: WatchScope,
    /// The file that `[workspace.schema].classes` names.
    classes_file: Option<Place>,
}

impl Default for Watched {
    fn default() -> Self {
        Watched {
            scope: WatchScope::All,
            classes_file: None,
        }
    }
}

impl Watched {
    /// The arguments of [`WatchScope::new`].
    pub(crate) fn new(
        root: Option<&Path>,
        include_paths: &[PathBuf],
        inputs: &ConfiguredInputs,
    ) -> Watched {
        Watched {
            scope: WatchScope::new(root, include_paths, inputs),
            classes_file: inputs.classes_file.as_deref().map(Place::new),
        }
    }

    /// Whether a watched file is configuration: `oxabl.toml`, `assemblies.xml`,
    /// a startup parameter file, or the classes file.
    pub(crate) fn is_config(&self, path: &Path) -> bool {
        let name = path.file_name().and_then(|n| n.to_str()).unwrap_or("");
        name == "oxabl.toml"
            || name == "assemblies.xml"
            || path
                .extension()
                .and_then(|e| e.to_str())
                .is_some_and(|e| e.eq_ignore_ascii_case("pf"))
            || self
                .classes_file
                .as_ref()
                .is_some_and(|file| file.is(&Place::new(path)))
    }

    /// Whether `path` is a `.toml` file that no configuration names. The client
    /// watches `*.toml` for the configuration, so it sends these too.
    pub(crate) fn is_unread_toml(&self, path: &Path) -> bool {
        path.extension()
            .is_some_and(|extension| extension.eq_ignore_ascii_case("toml"))
            && !self.is_config(path)
    }
}

impl std::ops::Deref for Watched {
    type Target = WatchScope;

    fn deref(&self) -> &WatchScope {
        &self.scope
    }
}

/// `path` through the symbolic links of the part of it that exists, so that a
/// file has one spelling before it is made, while it is there and after it is
/// deleted.
fn resolved_path(path: &Path) -> PathBuf {
    path.ancestors()
        .find_map(|ancestor| {
            let real = oxabl_common::canonical_path(ancestor).ok()?;
            let rest = path.strip_prefix(ancestor).ok()?;
            // `join` of an empty path adds a separator.
            Some(match rest.as_os_str().is_empty() {
                true => real,
                false => real.join(rest),
            })
        })
        .unwrap_or_else(|| path.to_path_buf())
}

/// Whether `a` and `b` name one place, where `under` is the rule of the system
/// for a path that lies under another.
fn same_place(a: &Path, b: &Path, under: impl Fn(&Path, &Path) -> bool) -> bool {
    under(a, b) && under(b, a)
}

/// A path in its two spellings: normalized without the disk, and resolved through
/// the symbolic links that exist.
pub(crate) struct Place {
    lexical: PathBuf,
    real: PathBuf,
}

impl Place {
    fn new(path: &Path) -> Place {
        let lexical = normalize(path);
        let real = resolved_path(&lexical);
        Place { lexical, real }
    }

    /// Whether both are one file, in either spelling.
    fn is(&self, other: &Place) -> bool {
        same_place(&self.lexical, &other.lexical, path_starts_with_os)
            || same_place(&self.real, &other.real, path_starts_with_os)
    }
}

/// The places a session reads: a file under one of them, a file it has read, or an
/// `oxabl.toml` above its root is an event it needs.
pub(crate) enum WatchScope {
    /// No filter: the client declared no root, a path is not absolute, or the
    /// configuration reads directories that no list names.
    All,
    Places {
        root: Place,
        /// The workspace root, the include paths, and what the configuration
        /// names.
        places: Vec<Place>,
    },
}

impl WatchScope {
    /// Whether the scope keeps every event.
    pub(crate) fn keeps_all(&self) -> bool {
        matches!(self, WatchScope::All)
    }

    /// The scope of a session with `root`, the resolved `include_paths` and the
    /// other `inputs` of its configuration. A path that is not absolute (a client
    /// that sent a malformed root) gives a scope that keeps every event.
    pub(crate) fn new(
        root: Option<&Path>,
        include_paths: &[PathBuf],
        inputs: &ConfiguredInputs,
    ) -> WatchScope {
        let Some(root) = root else {
            return WatchScope::All;
        };
        let all = std::iter::once(root)
            .chain(include_paths.iter().map(PathBuf::as_path))
            .chain(inputs.paths.iter().map(PathBuf::as_path));
        if inputs.unbounded || all.clone().any(|path| !path.is_absolute()) {
            return WatchScope::All;
        }
        WatchScope::Places {
            root: Place::new(root),
            places: all.map(Place::new).collect(),
        }
    }

    /// Whether the session needs the event for `path`. `read` says whether the
    /// session has read a path: it is asked about the spelling of the event, and
    /// again with the symbolic links resolved. `directories` keeps the resolved
    /// directories of one batch of events, so a directory that many events share
    /// is read from the disk once.
    pub(crate) fn keeps(
        &self,
        path: &Path,
        directories: &mut HashMap<PathBuf, PathBuf>,
        read: &mut dyn FnMut(&Path) -> bool,
    ) -> bool {
        // An event path that is not absolute cannot be placed: keep it.
        let WatchScope::Places { root, places } = self else {
            return true;
        };
        if !path.is_absolute() {
            return true;
        }
        let lexical = normalize(path);
        if is_config_above_root(root, &lexical) || holds(places, &lexical, false) || read(&lexical)
        {
            return true;
        }
        // The disk is read only for an event that no spelling of the path
        // accepted: the common case of an event for a sibling folder.
        let real = match (lexical.parent(), lexical.file_name()) {
            (Some(dir), Some(name)) => {
                let dir = directories.entry(dir.to_path_buf()).or_insert_with(|| {
                    oxabl_common::canonical_path(dir).unwrap_or_else(|_| dir.to_path_buf())
                });
                dir.join(name)
            }
            _ => return false,
        };
        is_config_above_root(root, &real)
            || holds(places, &real, true)
            || (real != lexical && read(&real))
    }
}

/// Whether `path` is under one of `places`, in the spelling `real` selects. On
/// Windows the comparison ignores ASCII case and a verbatim prefix, as the file
/// system does: `C:\Work\src\a.p` is under `c:\work`.
fn holds(places: &[Place], path: &Path, real: bool) -> bool {
    places
        .iter()
        .any(|place| path_starts_with_os(path, if real { &place.real } else { &place.lexical }))
}

/// An `oxabl.toml` in the root or in a directory above it: the one that governs
/// the root may be any of them, and one may appear.
fn is_config_above_root(root: &Place, path: &Path) -> bool {
    path.file_name().is_some_and(is_config_name)
        && path.parent().is_some_and(|dir| {
            path_starts_with_os(&root.lexical, dir) || path_starts_with_os(&root.real, dir)
        })
}

/// The name of the configuration file; Windows does not tell `OXABL.TOML` from it.
fn is_config_name(name: &std::ffi::OsStr) -> bool {
    if cfg!(windows) {
        name.eq_ignore_ascii_case("oxabl.toml")
    } else {
        name == "oxabl.toml"
    }
}

/// `path` with its `.` and `..` components resolved without the disk. A `..` at
/// the root stays at the root.
fn normalize(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    let mut rooted = false;
    for part in path.components() {
        match part {
            Component::CurDir => {}
            Component::ParentDir => {
                if !out.pop() && !rooted {
                    out.push("..");
                }
            }
            Component::RootDir => {
                rooted = true;
                out.push(part.as_os_str());
            }
            other => out.push(other.as_os_str()),
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `path` as an absolute path of this system: `/w/a` is `C:\w\a` on
    /// Windows, where a path with no drive is not absolute. A path that does not
    /// start with `/` is relative and stays as it is.
    fn abs(path: &str) -> PathBuf {
        match cfg!(windows) && path.starts_with('/') {
            true => PathBuf::from(format!("C:{}", path.replace('/', "\\"))),
            false => PathBuf::from(path),
        }
    }

    fn scope(include_paths: &[&str], inputs: &[&str]) -> WatchScope {
        let inputs = ConfiguredInputs {
            paths: inputs.iter().map(|path| abs(path)).collect(),
            ..ConfiguredInputs::default()
        };
        let include_paths: Vec<PathBuf> = include_paths.iter().map(|path| abs(path)).collect();
        WatchScope::new(Some(&abs("/w/alpha")), &include_paths, &inputs)
    }

    fn keeps(scope: &WatchScope, path: &str) -> bool {
        scope.keeps(&abs(path), &mut HashMap::new(), &mut |_| false)
    }

    #[test]
    fn keeps_what_the_session_reads_and_drops_the_rest() {
        let scope = scope(&["/w/alpha/../shared", "/opt/dlc/src"], &["/w/db"]);
        for kept in [
            "/w/alpha/a.p",
            "/w/alpha/sub/x.i",
            "/w/shared/ext.i",
            "/opt/dlc/src/std.i",
            "/w/db/a.df",
            "/w/oxabl.toml",
            "/oxabl.toml",
            "/w/alpha/oxabl.toml",
        ] {
            assert!(keeps(&scope, kept), "{kept}");
        }
        for dropped in [
            "/w/beta/x.p",
            "/w/beta/inc.i",
            "/w/beta/db/b.df",
            "/w/beta/oxabl.toml",
            "/w/alpha2/a.p",
            "/w/alpha/../beta/x.p",
        ] {
            assert!(!keeps(&scope, dropped), "{dropped}");
        }
    }

    #[test]
    fn keeps_a_file_the_session_has_read() {
        let scope = scope(&[], &[]);
        assert!(!keeps(&scope, "/w/beta/inc.i"));
        let read = abs("/w/beta/inc.i");
        assert!(scope.keeps(&read, &mut HashMap::new(), &mut |p| p == read));
    }

    #[test]
    fn keeps_everything_without_a_root_or_with_a_search_path_that_leaves_its_file() {
        let none = WatchScope::new(None, &[], &ConfiguredInputs::default());
        assert!(keeps(&none, "/w/beta/x.p"));
        let unbounded = WatchScope::new(
            Some(&abs("/w/alpha")),
            &[],
            &ConfiguredInputs {
                unbounded: true,
                ..ConfiguredInputs::default()
            },
        );
        assert!(keeps(&unbounded, "/w/beta/x.p"));
    }

    #[cfg(unix)]
    #[test]
    fn follows_a_symbolic_link_to_a_kept_place() {
        let dir = tempfile::tempdir().unwrap();
        let real = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::create_dir_all(real.join("alpha")).unwrap();
        std::fs::create_dir_all(real.join("shared")).unwrap();
        std::os::unix::fs::symlink(real.join("shared"), real.join("alpha/link")).unwrap();
        let scope = WatchScope::new(
            Some(&real.join("alpha")),
            &[real.join("alpha/link")],
            &ConfiguredInputs::default(),
        );
        assert!(keeps(&scope, real.join("shared/ext.i").to_str().unwrap()));
        assert!(!keeps(&scope, real.join("other/ext.i").to_str().unwrap()));
    }

    #[test]
    fn keeps_every_event_for_a_path_that_cannot_be_placed() {
        let relative = WatchScope::new(
            Some(Path::new("w/alpha")),
            &[],
            &ConfiguredInputs::default(),
        );
        assert!(relative.keeps_all());
        let relative_include = WatchScope::new(
            Some(&abs("/w/alpha")),
            &[PathBuf::from("inc")],
            &ConfiguredInputs::default(),
        );
        assert!(relative_include.keeps_all());
        let scope = scope(&[], &[]);
        assert!(!scope.keeps_all());
        assert!(keeps(&scope, "x.p"), "an event path that is not absolute");
    }

    #[test]
    fn a_parent_component_at_the_root_stays_at_the_root() {
        assert_eq!(normalize(&abs("/../w/./a/../b")), abs("/w/b"));
        assert_eq!(normalize(Path::new("../a")), Path::new("../a"));
        assert!(!keeps(&scope(&[], &[]), "/../w/beta/x.p"));
        assert!(keeps(&scope(&[], &[]), "/../w/alpha/x.p"));
    }

    #[test]
    fn resolves_the_directory_of_a_batch_once() {
        let scope = scope(&[], &[]);
        let mut directories = HashMap::new();
        for name in ["a.p", "b.p", "c.p"] {
            let path = abs("/w/beta").join(name);
            assert!(!scope.keeps(&path, &mut directories, &mut |_| false));
        }
        assert_eq!(directories.len(), 1);
    }

    #[cfg(unix)]
    #[test]
    fn keeps_the_config_above_the_root_through_a_symbolic_link() {
        let dir = tempfile::tempdir().unwrap();
        let real = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::create_dir_all(real.join("parent/alpha")).unwrap();
        std::os::unix::fs::symlink(real.join("parent"), real.join("link")).unwrap();
        let scope = WatchScope::new(
            Some(&real.join("parent/alpha")),
            &[],
            &ConfiguredInputs::default(),
        );
        let through_link = real.join("link/oxabl.toml");
        assert!(keeps(&scope, through_link.to_str().unwrap()));
        let other = real.join("link/beta/oxabl.toml");
        assert!(!keeps(&scope, other.to_str().unwrap()));
    }

    #[test]
    fn lexical_hits_skip_disk_resolution_and_read_checks() {
        let scope = scope(&[], &[]);
        for path in ["/w/alpha/a.p", "/w/oxabl.toml"] {
            let mut directories = HashMap::new();
            let mut read_calls = 0usize;
            assert!(scope.keeps(Path::new(path), &mut directories, &mut |_| {
                read_calls += 1;
                false
            }));
            assert!(directories.is_empty(), "{path} should not touch the disk");
            assert_eq!(read_calls, 0, "{path} should not query read");
        }
    }

    #[cfg(unix)]
    #[test]
    fn symlink_outside_scope_is_kept_only_when_resolved_target_was_read() {
        let dir = tempfile::tempdir().unwrap();
        let real = dir.path().canonicalize().unwrap();
        std::fs::create_dir_all(real.join("alpha")).unwrap();
        std::fs::create_dir_all(real.join("outside")).unwrap();
        std::os::unix::fs::symlink(real.join("outside"), real.join("outside_link")).unwrap();
        let scope = WatchScope::new(Some(&real.join("alpha")), &[], &ConfiguredInputs::default());
        let via_link = real.join("outside_link/inc.i");
        let resolved = real.join("outside/inc.i");
        assert!(
            !scope.keeps(&via_link, &mut HashMap::new(), &mut |_| false),
            "unread symlink outside scope must be dropped"
        );
        assert!(
            scope.keeps(&via_link, &mut HashMap::new(), &mut |p| p == resolved),
            "symlink whose resolved target was read must be kept"
        );
    }

    #[cfg(unix)]
    #[test]
    fn keeps_config_above_a_symlinked_root_on_either_lexical_or_real_ancestors() {
        let dir = tempfile::tempdir().unwrap();
        let real = dir.path().canonicalize().unwrap();
        std::fs::create_dir_all(real.join("actual/target/alpha")).unwrap();
        std::fs::create_dir_all(real.join("alias")).unwrap();
        std::os::unix::fs::symlink(real.join("actual/target"), real.join("alias/link")).unwrap();
        let scope = WatchScope::new(
            Some(&real.join("alias/link/alpha")),
            &[],
            &ConfiguredInputs::default(),
        );
        assert!(keeps(
            &scope,
            real.join("alias/oxabl.toml").to_str().unwrap()
        ));
        assert!(keeps(
            &scope,
            real.join("actual/oxabl.toml").to_str().unwrap()
        ));
        assert!(!keeps(
            &scope,
            real.join("other/oxabl.toml").to_str().unwrap()
        ));
    }

    /// The Windows rules that `holds` takes through `path_starts_with_os`, on the
    /// text of the paths that a client sends, so they run on every system.
    #[test]
    fn the_windows_rules_match_a_root_by_case_and_verbatim_prefix() {
        use oxabl_common::path_starts_with_windows_str as under;
        let root = r"c:\work";
        for kept in [
            r"C:\Work\src\a.p",
            r"C:\WORK\oxabl.toml",
            r"C:/work/src/a.p",
            r"\\?\C:\Work\src\a.p",
        ] {
            assert!(under(kept, root), "{kept}");
        }
        for dropped in [r"C:\Work2\a.p", r"D:\work\a.p", r"C:\wor\a.p"] {
            assert!(!under(dropped, root), "{dropped}");
        }
        // A config above the root: the directory of the file holds the root.
        assert!(under(r"C:\Work\app\sub", r"c:\WORK"));
        assert!(!under(r"C:\Work", r"c:\work\app"));
    }

    #[test]
    fn a_classes_file_is_one_place_in_any_windows_spelling() {
        let windows = |a: &Path, b: &Path| {
            let text = |p: &Path| p.to_str().unwrap().to_string();
            oxabl_common::path_starts_with_windows_str(&text(a), &text(b))
        };
        let file = Path::new(r"c:\work\classes.toml");
        for same in [
            r"C:\Work\Classes.TOML",
            r"\\?\C:\work\classes.toml",
            r"C:/work/classes.toml",
        ] {
            assert!(same_place(file, Path::new(same), windows), "{same}");
        }
        for other in [
            r"C:\work",
            r"C:\work\classes.toml\x",
            r"D:\work\classes.toml",
        ] {
            assert!(!same_place(file, Path::new(other), windows), "{other}");
        }
    }

    #[test]
    fn a_path_that_does_not_exist_resolves_as_far_as_it_exists() {
        let dir = tempfile::tempdir().unwrap();
        let real = oxabl_common::canonical_path(dir.path()).unwrap();
        let missing = dir.path().join("no/such.toml");
        assert_eq!(resolved_path(&missing), real.join("no").join("such.toml"));
        assert_eq!(resolved_path(dir.path()), real);
    }

    #[cfg(windows)]
    #[test]
    fn keeps_a_path_whose_case_or_verbatim_prefix_differs_on_windows() {
        let scope = WatchScope::new(
            Some(Path::new(r"c:\work\alpha")),
            &[PathBuf::from(r"C:\Shared")],
            &ConfiguredInputs::default(),
        );
        for kept in [
            r"C:\Work\Alpha\a.p",
            r"C:\WORK\ALPHA\sub\x.i",
            r"\\?\C:\work\alpha\a.p",
            r"c:\shared\ext.i",
            r"C:\Work\OXABL.TOML",
            r"C:\oxabl.toml",
        ] {
            assert!(keeps(&scope, kept), "{kept}");
        }
        for dropped in [
            r"C:\Work\Beta\a.p",
            r"C:\Work\Alpha2\a.p",
            r"D:\work\alpha\a.p",
        ] {
            assert!(!keeps(&scope, dropped), "{dropped}");
        }
    }
}
