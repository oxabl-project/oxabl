use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;

use rustc_hash::FxHashMap;

use crate::encoding::{DecodedSource, InvalidUtf8, SourceDecoding};
use crate::observations::Observations;

/// Abstraction over file I/O so that every component that reads files
/// (preprocessor, workspace scanner, LSP document sync) can be tested
/// hermetically with [`InMemoryFileSystem`].
pub trait FileSystem: Send + Sync {
    /// Read the entire contents of a file.
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error>;

    /// Check whether a path exists.
    fn exists(&self, path: &Path) -> bool;

    /// Check whether `dir.join(relative)` exists and return its actual on-disk
    /// spelling. On a case-insensitive filesystem (Windows), `exists` succeeds
    /// for a path whose casing differs from the directory entry; resolving the
    /// `relative` tail to its on-disk casing keeps cross-file references keyed
    /// to the same `PathBuf` as workspace discovery.
    ///
    /// The default returns `self.exists(&candidate).then_some(candidate)`,
    /// which is exact on case-sensitive filesystems and in-memory maps.
    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        let candidate = dir.join(relative);
        self.exists(&candidate).then_some(candidate)
    }

    /// Search `include_paths` in order for a file named `name`, returning the
    /// first match or `None` if not found.
    ///
    /// PROPATH resolution rules (matching the AVM):
    ///
    /// 1. **First-match-wins, in order.** Earlier `include_paths` entries shadow
    ///    later ones — the list is a PROPATH, not a set.
    /// 2. **Absolute vs relative.** `dir.join(name)` follows Rust's
    ///    [`Path::join`] semantics: an absolute `name` replaces `dir` entirely
    ///    (so `{/abs/x.i}` is an absolute reference); a relative `name` (the
    ///    common case) is appended to `dir`. Callers normalize every search
    ///    `dir` to an absolute path before calling, so relative-vs-absolute
    ///    ambiguity is resolved at the config boundary and this function stays
    ///    semantics-free.
    /// 3. **No implicit current directory.** Unlike some AVM configurations we
    ///    do not auto-prepend `"."`; users add it to `include_paths` explicitly
    ///    if they want cwd searched.
    fn resolve_include(&self, include_paths: &[PathBuf], name: &str) -> Option<PathBuf> {
        for dir in include_paths {
            let candidate = dir.join(name);
            if self.exists(&candidate) {
                return Some(candidate);
            }
        }
        None
    }

    /// Every existing file under `dir` whose path below `dir` equals `relative`
    /// when each component is compared ignoring ASCII case. The returned paths
    /// carry the on-disk spelling.
    ///
    /// The default finds nothing, which is right for a filesystem that is
    /// already case-insensitive or one that cannot list directories. Callers
    /// reach for it only after an exact lookup missed, and only when the
    /// workspace opted in.
    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        let _ = (dir, relative);
        Vec::new()
    }

    /// [`find_ignoring_case`](Self::find_ignoring_case), also pushing onto
    /// `listed` each directory the lookup listed.
    ///
    /// A filesystem that overrides `find_ignoring_case` overrides this too, as
    /// [`ObservingFileSystem`](crate::ObservingFileSystem) reads the
    /// directories from here. The default reports `dir`, the least a lookup
    /// that finds anything lists.
    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        listed.push(dir.to_path_buf());
        self.find_ignoring_case(dir, relative)
    }

    /// The entries of directory `dir`, in no fixed order. `None` when this
    /// filesystem cannot list it: the directory is missing or unreadable, or
    /// the filesystem cannot list at all (the default). `None` never means an
    /// empty directory.
    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        let _ = dir;
        None
    }

    /// Whether [`observe`](Self::observe) records what runs under it. `false`
    /// by default.
    fn observes(&self) -> bool {
        false
    }

    /// Run `run`, and return what the questions it asked this filesystem on
    /// this thread observed. The default runs `run` and returns `None`: this
    /// filesystem does not observe.
    ///
    /// What the run observed is returned and is not added to an enclosing
    /// run; [`attribute`](Self::attribute) adds it.
    fn observe(&self, run: &mut dyn FnMut()) -> Option<Arc<Observations>> {
        run();
        None
    }

    /// Add `observations` to the run that [`observe`](Self::observe) has open
    /// on this thread, if any. The default does nothing.
    ///
    /// A memo calls it for each use of an entry, so that every run that uses
    /// the entry observes what computing it observed.
    fn attribute(&self, observations: &Observations) {
        let _ = observations;
    }

    /// This filesystem reading with `decoding`, or `None` when its source of
    /// text has no encoding to configure (the default).
    ///
    /// A long-lived client that holds a filesystem and re-resolves
    /// `oxabl.toml` calls it to carry a changed `encoding` over.
    fn with_decoding(&self, decoding: SourceDecoding) -> Option<Arc<dyn FileSystem>> {
        let _ = decoding;
        None
    }
}

/// One entry of a directory that [`FileSystem::list_dir`] listed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DirEntry {
    /// The entry's file name, as the disk spells it.
    pub name: String,
    pub is_dir: bool,
}

/// The entries of `dir` on disk. A name that is not valid UTF-8 is left out.
fn list_dir_on_disk(dir: &Path) -> Option<Vec<DirEntry>> {
    let entries = std::fs::read_dir(dir).ok()?;
    Some(
        entries
            .flatten()
            .filter_map(|entry| {
                let name = entry.file_name().into_string().ok()?;
                // A symbolic link counts as what it points to.
                let is_dir = std::fs::metadata(entry.path()).ok()?.is_dir();
                Some(DirEntry { name, is_dir })
            })
            .collect(),
    )
}

/// Components of `relative` as text; `None` when one is not a plain name.
fn plain_components(relative: &Path) -> Option<Vec<&std::ffi::OsStr>> {
    relative
        .components()
        .map(|c| match c {
            std::path::Component::Normal(part) => Some(part),
            _ => None,
        })
        .collect()
}

/// [`FileSystem`] implementation that reads UTF-8 from the real filesystem. A
/// leading byte order mark is removed. For another encoding use
/// [`EncodedFileSystem`].
#[derive(Debug, Default)]
pub struct RealFileSystem;

impl FileSystem for RealFileSystem {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        EncodedFileSystem::default().read(path)
    }

    fn exists(&self, path: &Path) -> bool {
        path.exists()
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        resolve_on_disk_in(dir, relative)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        find_on_disk_ignoring_case(dir, relative, None)
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        list_dir_on_disk(dir)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        find_on_disk_ignoring_case(dir, relative, Some(listed))
    }

    fn with_decoding(&self, decoding: SourceDecoding) -> Option<Arc<dyn FileSystem>> {
        Some(Arc::new(EncodedFileSystem::new(decoding)))
    }
}

/// [`FileSystem`] implementation that reads from the real filesystem and decodes
/// each file as the configured [`SourceDecoding`]
/// (`[workspace.sources].encoding`).
#[derive(Debug, Default, Clone)]
pub struct EncodedFileSystem {
    decoding: SourceDecoding,
    utf8_note: Option<Arc<str>>,
}

impl EncodedFileSystem {
    pub fn new(decoding: SourceDecoding) -> Self {
        EncodedFileSystem {
            decoding,
            utf8_note: None,
        }
    }

    /// Put `note` after the text of each [`InvalidUtf8`] error of a read.
    pub fn with_utf8_note(mut self, note: Arc<str>) -> Self {
        self.utf8_note = Some(note);
        self
    }

    /// The file at `path`, decoded, with what writing it back needs.
    pub fn read_file(&self, path: &Path) -> io::Result<DecodedSource> {
        self.decoding
            .read_file(path)
            .map_err(|error| match &self.utf8_note {
                Some(note) => InvalidUtf8::with_note(error, note),
                None => error,
            })
    }
}

impl FileSystem for EncodedFileSystem {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        let source = self.read_file(path)?;
        Ok(Arc::from(source.text))
    }

    fn exists(&self, path: &Path) -> bool {
        oxabl_common::test_tally::count_path(path, oxabl_common::test_tally::FILE_LOOKUP);
        path.exists()
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        resolve_on_disk_in(dir, relative)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        find_on_disk_ignoring_case(dir, relative, None)
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        list_dir_on_disk(dir)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        find_on_disk_ignoring_case(dir, relative, Some(listed))
    }

    fn with_decoding(&self, decoding: SourceDecoding) -> Option<Arc<dyn FileSystem>> {
        Some(Arc::new(EncodedFileSystem::new(decoding)))
    }
}

fn resolve_on_disk_in(dir: &Path, relative: &Path) -> Option<PathBuf> {
    let candidate = dir.join(relative);
    if !candidate.exists() {
        return None;
    }
    #[cfg(windows)]
    {
        let Ok(canon_cand) = oxabl_common::canonical_path(&candidate) else {
            return Some(candidate);
        };
        let Ok(canon_dir) = oxabl_common::canonical_path(dir) else {
            return Some(canon_cand);
        };
        match canon_cand.strip_prefix(&canon_dir) {
            Ok(tail) => Some(dir.join(tail)),
            Err(_) => Some(candidate),
        }
    }
    #[cfg(not(windows))]
    {
        Some(candidate)
    }
}

fn find_on_disk_ignoring_case(
    dir: &Path,
    relative: &Path,
    mut listed: Option<&mut Vec<PathBuf>>,
) -> Vec<PathBuf> {
    let Some(parts) = plain_components(relative) else {
        return Vec::new();
    };
    let mut level = vec![dir.to_path_buf()];
    for part in parts {
        let mut next = Vec::new();
        for parent in &level {
            if let Some(listed) = listed.as_deref_mut() {
                listed.push(parent.clone());
            }
            let Ok(entries) = std::fs::read_dir(parent) else {
                continue;
            };
            for entry in entries.flatten() {
                if entry.file_name().eq_ignore_ascii_case(part) {
                    next.push(entry.path());
                }
            }
        }
        if next.is_empty() {
            return next;
        }
        level = next;
    }
    level.sort();
    level
}

/// [`FileSystem`] implementation backed by an in-memory hash map.
///
/// The map is unseeded so a lookup costs the same on every run; a random seed
/// changes how often a probe compares whole paths.
///
/// Used for hermetic tests and for the LSP server (where file contents
/// come from document sync, not disk).
#[derive(Debug, Default)]
pub struct InMemoryFileSystem {
    files: FxHashMap<PathBuf, Arc<str>>,
}

impl InMemoryFileSystem {
    pub fn new() -> Self {
        Self::default()
    }

    /// Insert a file. Overwrites any previous content at the same path.
    pub fn insert(&mut self, path: PathBuf, content: impl Into<Arc<str>>) {
        self.files.insert(path, content.into());
    }

    /// Remove a file. Returns `true` if a file existed at `path`.
    pub fn remove(&mut self, path: &Path) -> bool {
        self.files.remove(path).is_some()
    }

    /// Iterate over all paths in the file system.
    pub fn paths(&self) -> impl Iterator<Item = &Path> {
        self.files.keys().map(|p| p.as_path())
    }
}

impl FileSystem for InMemoryFileSystem {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        self.files
            .get(path)
            .cloned()
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, format!("{}", path.display())))
    }

    fn exists(&self, path: &Path) -> bool {
        self.files.contains_key(path)
    }

    /// The files and directories below `dir` that the map holds. `None` when
    /// no file lies below `dir`.
    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        let mut entries: Vec<DirEntry> = Vec::new();
        let mut seen: rustc_hash::FxHashSet<(&std::ffi::OsStr, bool)> = Default::default();
        for path in self.files.keys() {
            let Ok(below) = path.strip_prefix(dir) else {
                continue;
            };
            let mut parts = below.components();
            let Some(std::path::Component::Normal(first)) = parts.next() else {
                continue;
            };
            let is_dir = parts.next().is_some();
            if seen.insert((first, is_dir)) {
                entries.push(DirEntry {
                    name: first.to_string_lossy().into_owned(),
                    is_dir,
                });
            }
        }
        (!entries.is_empty()).then_some(entries)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.find_ignoring_case_listing(dir, relative, &mut Vec::new())
    }

    /// Lists `dir` and each directory below it that matches a leading
    /// component of `relative` and holds a file.
    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        let Some(parts) = plain_components(relative) else {
            return Vec::new();
        };
        let matching = |path: &PathBuf, depth: usize| {
            let Ok(below) = path.strip_prefix(dir) else {
                return false;
            };
            let mut actual = below.components();
            parts[..depth].iter().all(|part| {
                matches!(actual.next(), Some(std::path::Component::Normal(a)) if a.eq_ignore_ascii_case(part))
            })
        };
        listed.push(dir.to_path_buf());
        for depth in 1..parts.len() {
            let mut level: Vec<PathBuf> = self
                .files
                .keys()
                .filter(|path| matching(path, depth))
                .filter_map(|path| {
                    let below = path.strip_prefix(dir).ok()?;
                    Some(dir.join(below.components().take(depth).collect::<PathBuf>()))
                })
                .collect();
            level.sort();
            level.dedup();
            listed.extend(level);
        }
        let mut found: Vec<PathBuf> = self
            .files
            .keys()
            .filter(|path| {
                matching(path, parts.len())
                    && path
                        .strip_prefix(dir)
                        .is_ok_and(|below| below.components().count() == parts.len())
            })
            .cloned()
            .collect();
        found.sort();
        found
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sorted(mut entries: Vec<DirEntry>) -> Vec<(String, bool)> {
        entries.sort_by(|a, b| a.name.cmp(&b.name));
        entries.into_iter().map(|e| (e.name, e.is_dir)).collect()
    }

    #[test]
    fn list_dir_lists_files_and_directories_in_memory() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/w/top.p"), "");
        fs.insert(PathBuf::from("/w/util/helper.p"), "");
        fs.insert(PathBuf::from("/w/util/deep/x.i"), "");
        assert_eq!(
            sorted(fs.list_dir(Path::new("/w")).unwrap()),
            vec![("top.p".to_string(), false), ("util".to_string(), true)]
        );
        assert_eq!(
            sorted(fs.list_dir(Path::new("/w/util")).unwrap()),
            vec![("deep".to_string(), true), ("helper.p".to_string(), false)]
        );
        assert_eq!(fs.list_dir(Path::new("/w/missing")), None);
    }

    #[test]
    fn list_dir_lists_files_and_directories_on_disk() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("top.p"), "").unwrap();
        std::fs::create_dir(dir.path().join("util")).unwrap();
        std::fs::create_dir(dir.path().join("empty")).unwrap();
        let expected = vec![
            ("empty".to_string(), true),
            ("top.p".to_string(), false),
            ("util".to_string(), true),
        ];
        assert_eq!(
            sorted(RealFileSystem.list_dir(dir.path()).unwrap()),
            expected
        );
        let encoded = EncodedFileSystem::default();
        assert_eq!(sorted(encoded.list_dir(dir.path()).unwrap()), expected);
        let cached = crate::CachedFileSystem::new(RealFileSystem);
        assert_eq!(sorted(cached.list_dir(dir.path()).unwrap()), expected);
        assert_eq!(
            RealFileSystem.list_dir(&dir.path().join("empty")),
            Some(Vec::new()),
            "an empty directory is listed"
        );
        assert_eq!(RealFileSystem.list_dir(&dir.path().join("missing")), None);
        assert_eq!(RealFileSystem.list_dir(&dir.path().join("top.p")), None);
    }

    #[cfg(windows)]
    #[test]
    fn resolve_existing_in_returns_on_disk_casing() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir(dir.path().join("Pkg")).unwrap();
        std::fs::write(dir.path().join("Pkg").join("Foo.cls"), "").unwrap();
        assert_eq!(
            RealFileSystem.resolve_existing_in(dir.path(), Path::new("pkg\\foo.cls")),
            Some(dir.path().join("Pkg").join("Foo.cls"))
        );
    }

    #[test]
    fn real_file_system_is_strict_utf8_and_drops_a_bom() {
        let dir = tempfile::tempdir().unwrap();
        let bom = dir.path().join("bom.p");
        std::fs::write(&bom, b"\xef\xbb\xbfMESSAGE 'caf\xc3\xa9'.").unwrap();
        assert_eq!(&*RealFileSystem.read(&bom).unwrap(), "MESSAGE 'caf\u{e9}'.");

        let latin = dir.path().join("latin.p");
        std::fs::write(&latin, b"MESSAGE 'caf\xe9'.").unwrap();
        let err = RealFileSystem.read(&latin).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::InvalidData);
    }

    #[test]
    fn encoded_file_system_decodes_a_single_byte_file() {
        use crate::{SourceDecoding, SourceEncoding};
        let dir = tempfile::tempdir().unwrap();
        let latin = dir.path().join("latin.p");
        std::fs::write(&latin, b"MESSAGE '\x93caf\xe9\x94'.").unwrap();
        let fs = EncodedFileSystem::new(SourceDecoding::new(SourceEncoding::Windows1252, None));
        assert_eq!(
            &*fs.read(&latin).unwrap(),
            "MESSAGE '\u{201c}caf\u{e9}\u{201d}'."
        );
    }

    #[test]
    fn with_decoding_upgrades_the_disk_filesystems_only() {
        use crate::{SourceDecoding, SourceEncoding};
        let decoding = SourceDecoding::new(SourceEncoding::Windows1252, None);
        assert!(RealFileSystem.with_decoding(decoding).is_some());
        assert!(InMemoryFileSystem::new().with_decoding(decoding).is_none());
    }

    #[test]
    fn in_memory_read_existing() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/src/main.p"), "MESSAGE 'hello'.".to_string());

        let content = fs.read(Path::new("/src/main.p")).unwrap();
        assert_eq!(&*content, "MESSAGE 'hello'.");
    }

    #[test]
    fn in_memory_read_missing() {
        let fs = InMemoryFileSystem::new();
        let err = fs.read(Path::new("/nope.p")).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::NotFound);
    }

    #[test]
    fn in_memory_exists() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/a.p"), "");
        assert!(fs.exists(Path::new("/a.p")));
        assert!(!fs.exists(Path::new("/b.p")));
    }

    #[test]
    fn resolve_include_finds_first_match() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/inc2/shared.i"), "/* shared */");

        let paths = vec![PathBuf::from("/inc1"), PathBuf::from("/inc2")];
        let result = fs.resolve_include(&paths, "shared.i");
        assert_eq!(result, Some(PathBuf::from("/inc2/shared.i")));
    }

    #[test]
    fn resolve_include_prefers_earlier_path() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/inc1/shared.i"), "/* first */");
        fs.insert(PathBuf::from("/inc2/shared.i"), "/* second */");

        let paths = vec![PathBuf::from("/inc1"), PathBuf::from("/inc2")];
        let result = fs.resolve_include(&paths, "shared.i");
        assert_eq!(result, Some(PathBuf::from("/inc1/shared.i")));
    }

    #[test]
    fn resolve_include_returns_none_when_not_found() {
        let fs = InMemoryFileSystem::new();
        let paths = vec![PathBuf::from("/inc1")];
        assert_eq!(fs.resolve_include(&paths, "missing.i"), None);
    }

    #[test]
    fn in_memory_overwrite() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/a.p"), "old");
        fs.insert(PathBuf::from("/a.p"), "new");

        let content = fs.read(Path::new("/a.p")).unwrap();
        assert_eq!(&*content, "new");
    }

    #[test]
    fn in_memory_remove() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/dir/a.p"), "MESSAGE 'hi'.");

        assert!(fs.remove(Path::new("/dir/a.p")));
        assert!(!fs.exists(Path::new("/dir/a.p")));
        assert_eq!(
            fs.read(Path::new("/dir/a.p")).unwrap_err().kind(),
            io::ErrorKind::NotFound
        );
        assert_eq!(fs.list_dir(Path::new("/dir")), None);
        assert!(!fs.remove(Path::new("/dir/a.p")));
    }

    #[test]
    fn find_ignoring_case_matches_every_component_on_a_real_tree() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("sub")).unwrap();
        std::fs::write(dir.path().join("sub/prog.p"), "").unwrap();
        let fs = RealFileSystem;
        assert_eq!(
            fs.find_ignoring_case(dir.path(), Path::new("Sub/Prog.p")),
            [dir.path().join("sub/prog.p")]
        );
        assert!(
            fs.find_ignoring_case(dir.path(), Path::new("Sub/Other.p"))
                .is_empty()
        );
        assert!(
            fs.find_ignoring_case(dir.path(), Path::new("../x.p"))
                .is_empty()
        );
    }

    #[test]
    fn find_ignoring_case_default_finds_nothing() {
        struct Plain;
        impl FileSystem for Plain {
            fn read(&self, _: &Path) -> Result<Arc<str>, io::Error> {
                Err(io::ErrorKind::NotFound.into())
            }
            fn exists(&self, _: &Path) -> bool {
                true
            }
        }
        assert!(
            Plain
                .find_ignoring_case(Path::new("/"), Path::new("a.p"))
                .is_empty()
        );
    }
}
