//! [`CachedFileSystem`]: a [`FileSystem`] that remembers what another one
//! answered, for a run over files that do not change while it lasts.

use std::ffi::OsStr;
use std::hash::{BuildHasher, Hash};
use std::io;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock, RwLock};

use rustc_hash::{FxBuildHasher, FxHashMap};

use crate::encoding::SourceDecoding;
use crate::file_system::FileSystem;

const SHARDS: usize = 32;

/// The longest text of one file that a [`CachedFileSystem`] keeps. An include
/// that a run reads thousands of times is small; a large one is read again
/// rather than take the room of hundreds of small ones.
const KEPT_FILE_BYTES: usize = 64 << 10;

/// The most text that one [`CachedFileSystem`] keeps. The shared includes that
/// make nearly all the reads of a run are a few hundred small files, asked for
/// early. More room saves few further reads, and each mebibyte of it adds to the
/// peak memory of a run, which on one thread is about 150 MB over ten thousand
/// files.
const KEPT_TOTAL_BYTES: usize = 2 << 20;

/// A [`FileSystem`] that answers each question once and remembers the answer.
///
/// A walk that analyses every compile root of a tree reads each shared include
/// once per root that includes it, and resolves its name on the search path
/// again each time. When names resolve ignoring case, a miss in one directory
/// lists that directory. Wrapped in this, the walk reads, decodes and resolves
/// each include once, also when many threads ask for it at the same time.
///
/// The text of a file is kept from its first read, up to 64 KiB for one file
/// and 2 MiB for all of them. Nothing is kept of a
/// program (`.p`, `.w`, `.cls`) by its path: a run reads it for its own
/// analysis and not often again, the programs of a tree are far larger than
/// the bound, and a path for each of them costs memory for no read saved.
/// Name resolutions, existence checks and reads of an include
/// that fail for a reason the file itself gives (it is missing, a directory,
/// or its bytes do not decode) are kept too. Other failed reads, such as a
/// denied or interrupted one, are not kept: the next read asks again, as it
/// would without the cache. A name resolution or existence answer is kept even
/// when a transient failure caused it: the filesystem answers those with no
/// error to tell them apart.
///
/// Every answer is kept for the life of the value, so build one per run and
/// drop it, or [`clear`](Self::clear) it, when the run ends. A client that
/// lives across edits, such as a language server or a daemon, makes one for
/// each pass: it answers with the files as they were. It is `Sync`, so the
/// threads of a run share one. [`with_decoding`](FileSystem::with_decoding)
/// returns the wrapped filesystem with the other decoding, uncached.
///
/// It owns what it wraps. `F` may be unsized, so a boxed
/// `CachedFileSystem<SomeFs>` coerces to `Box<CachedFileSystem<dyn FileSystem>>`.
/// To wrap a filesystem held only as a `Box<dyn FileSystem>` or a
/// `&dyn FileSystem`, wrap a local type that forwards each method to it.
pub struct CachedFileSystem<F: ?Sized> {
    shards: Box<[RwLock<Shard>]>,
    /// The bytes of the texts kept, at most [`KEPT_TOTAL_BYTES`].
    kept_bytes: AtomicUsize,
    inner: F,
}

#[derive(Default)]
struct Shard {
    /// Keyed, as `exists` is, by the exact spelling: `x.i/` compares equal to
    /// `x.i` as a [`Path`] and does not read as it, and the hash of the bytes
    /// of a long path costs less than that of its components.
    reads: FxHashMap<Box<OsStr>, Arc<Read>>,
    exists: FxHashMap<Box<OsStr>, bool>,
    /// Keyed by a hash of the search path and the name; the entries compare
    /// both, so a hash collision costs a search and never a wrong answer.
    resolved: FxHashMap<u64, Vec<Resolved>>,
    ignoring_case: FxHashMap<(PathBuf, PathBuf), Arc<IgnoringCase>>,
    /// The on-disk spelling of `dir.join(relative)`, including a miss. Only
    /// Windows lists a directory to resolve one, so only Windows keeps it.
    #[cfg(windows)]
    resolved_in: FxHashMap<(PathBuf, PathBuf), Option<PathBuf>>,
}

/// What the cache knows of the reads of one path.
#[derive(Default)]
struct Read {
    answer: OnceLock<Answer>,
    /// Held over a read while there is no answer, so the threads that ask at
    /// the same time wait for one read of this file.
    first: Mutex<()>,
}

enum Answer {
    Text(Arc<str>),
    Failed(Failure),
    /// The text does not fit in the bound: each read asks again.
    NotKept,
}

impl Answer {
    /// The answer of a kept read, or `None` when the file must be read again.
    fn give(&self) -> Option<Result<Arc<str>, io::Error>> {
        match self {
            Answer::Text(text) => Some(Ok(Arc::clone(text))),
            Answer::Failed(failure) => Some(Err(failure.error())),
            Answer::NotKept => None,
        }
    }
}

/// A kept failed read, rebuilt as an equal [`io::Error`] on each answer.
struct Failure {
    kind: io::ErrorKind,
    os_code: Option<i32>,
    message: String,
    encrypted: bool,
}

impl Failure {
    /// The failure of `error`, if a read of the same unchanged file fails
    /// the same way every time.
    fn kept(error: &io::Error) -> Option<Self> {
        use io::ErrorKind::{InvalidData, IsADirectory, NotADirectory, NotFound};
        matches!(
            error.kind(),
            NotFound | IsADirectory | NotADirectory | InvalidData
        )
        .then(|| Failure {
            kind: error.kind(),
            os_code: error.raw_os_error(),
            message: error.to_string(),
            encrypted: crate::is_encrypted(error),
        })
    }

    fn error(&self) -> io::Error {
        if self.encrypted {
            return crate::EncryptedSource.into();
        }
        match self.os_code {
            Some(code) => io::Error::from_raw_os_error(code),
            None => io::Error::new(self.kind, self.message.clone()),
        }
    }
}

/// Whether `path` names a program, of which no read or lookup is kept.
fn is_program(path: &Path) -> bool {
    path.extension().is_some_and(|extension| {
        ["p", "w", "cls"]
            .iter()
            .any(|program| extension.eq_ignore_ascii_case(program))
    })
}

/// What one case-insensitive lookup found and listed.
struct IgnoringCase {
    found: Vec<PathBuf>,
    listed: Vec<PathBuf>,
}

struct Resolved {
    include_paths: Box<[PathBuf]>,
    name: Box<str>,
    found: Option<PathBuf>,
}

impl<F: FileSystem> CachedFileSystem<F> {
    /// Remember what `inner` answers.
    pub fn new(inner: F) -> Self {
        CachedFileSystem {
            shards: (0..SHARDS).map(|_| RwLock::default()).collect(),
            kept_bytes: AtomicUsize::new(0),
            inner,
        }
    }
}

impl<F: FileSystem + ?Sized> CachedFileSystem<F> {
    /// The wrapped filesystem.
    pub fn inner(&self) -> &F {
        &self.inner
    }

    /// Forget every answer, so the next question reads the files as they are
    /// now. A read that is under way on another thread is not waited for, so
    /// call it between the steps of a run.
    pub fn clear(&self) {
        for shard in &self.shards {
            *write_lock(shard) = Shard::default();
        }
        self.kept_bytes.store(0, Ordering::Relaxed);
    }

    /// The entry of the reads of `path`.
    fn read_of(&self, path: &Path) -> Arc<Read> {
        let key = path.as_os_str();
        let shard = self.shard_of(key);
        if let Some(known) = read_lock(shard).reads.get(key) {
            return Arc::clone(known);
        }
        Arc::clone(write_lock(shard).reads.entry(key.into()).or_default())
    }

    /// Take room for a text of `bytes`, or `false` when it is past a bound.
    fn reserve(&self, bytes: usize) -> bool {
        bytes <= KEPT_FILE_BYTES
            && self
                .kept_bytes
                .try_update(Ordering::Relaxed, Ordering::Relaxed, |kept| {
                    kept.checked_add(bytes)
                        .filter(|kept| *kept <= KEPT_TOTAL_BYTES)
                })
                .is_ok()
    }

    fn shard(&self, hash: u64) -> &RwLock<Shard> {
        let index = hash % (SHARDS as u64);
        let Ok(index) = usize::try_from(index) else {
            unreachable!("an index below SHARDS fits in usize");
        };
        &self.shards[index]
    }

    fn shard_of(&self, key: &(impl Hash + ?Sized)) -> &RwLock<Shard> {
        self.shard(FxBuildHasher.hash_one(key))
    }
}

impl<F: FileSystem + ?Sized> CachedFileSystem<F> {
    fn ignoring_case(&self, dir: &Path, relative: &Path) -> Arc<IgnoringCase> {
        let key = (dir.to_path_buf(), relative.to_path_buf());
        let shard = self.shard_of(&key);
        if let Some(known) = read_lock(shard).ignoring_case.get(&key) {
            return Arc::clone(known);
        }
        let mut listed = Vec::new();
        let found = self
            .inner
            .find_ignoring_case_listing(dir, relative, &mut listed);
        let lookup = Arc::new(IgnoringCase { found, listed });
        write_lock(shard)
            .ignoring_case
            .insert(key, Arc::clone(&lookup));
        lookup
    }
}

fn read_lock(shard: &RwLock<Shard>) -> std::sync::RwLockReadGuard<'_, Shard> {
    shard.read().unwrap_or_else(|e| e.into_inner())
}

fn write_lock(shard: &RwLock<Shard>) -> std::sync::RwLockWriteGuard<'_, Shard> {
    shard.write().unwrap_or_else(|e| e.into_inner())
}

impl<F: FileSystem + ?Sized> FileSystem for CachedFileSystem<F> {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        if is_program(path) {
            return self.inner.read(path);
        }
        let known = self.read_of(path);
        if let Some(answer) = known.answer.get() {
            return answer.give().unwrap_or_else(|| self.inner.read(path));
        }
        let first = known.first.lock().unwrap_or_else(|e| e.into_inner());
        // Another thread may have read the file while this one waited.
        if let Some(answer) = known.answer.get() {
            drop(first);
            return answer.give().unwrap_or_else(|| self.inner.read(path));
        }
        let read = self.inner.read(path);
        let answer = match &read {
            Ok(text) if self.reserve(text.len()) => Some(Answer::Text(Arc::clone(text))),
            Ok(_) => Some(Answer::NotKept),
            Err(error) => Failure::kept(error).map(Answer::Failed),
        };
        if let Some(answer) = answer {
            // Only the holder of `first` sets the answer, so this one is stored.
            known.answer.get_or_init(|| answer);
        }
        read
    }

    fn exists(&self, path: &Path) -> bool {
        // A run looks for a program once, and a tree holds many of them.
        if is_program(path) {
            return self.inner.exists(path);
        }
        let key = path.as_os_str();
        let shard = self.shard_of(key);
        if let Some(known) = read_lock(shard).exists.get(key) {
            return *known;
        }
        let exists = self.inner.exists(path);
        write_lock(shard).exists.insert(key.into(), exists);
        exists
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        #[cfg(windows)]
        {
            let candidate = dir.join(relative);
            let shard = self.shard_of(&candidate);
            let key = (dir.to_path_buf(), relative.to_path_buf());
            if let Some(known) = read_lock(shard).resolved_in.get(&key) {
                return known.clone();
            }
            let found = self.inner.resolve_existing_in(dir, relative);
            write_lock(shard).resolved_in.insert(key, found.clone());
            found
        }
        #[cfg(not(windows))]
        {
            let candidate = dir.join(relative);
            self.exists(&candidate).then_some(candidate)
        }
    }

    fn resolve_include(&self, include_paths: &[PathBuf], name: &str) -> Option<PathBuf> {
        let hash = FxBuildHasher.hash_one((include_paths, name));
        let shard = self.shard(hash);
        let same = |r: &Resolved| *r.include_paths == *include_paths && *r.name == *name;
        if let Some(known) = read_lock(shard)
            .resolved
            .get(&hash)
            .and_then(|entries| entries.iter().find(|r| same(r)))
        {
            return known.found.clone();
        }
        let found = self.inner.resolve_include(include_paths, name);
        let mut shard = write_lock(shard);
        let entries = shard.resolved.entry(hash).or_default();
        if !entries.iter().any(same) {
            entries.push(Resolved {
                include_paths: include_paths.into(),
                name: name.into(),
                found: found.clone(),
            });
        }
        found
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.ignoring_case(dir, relative).found.clone()
    }

    /// Not cached: a listing answers what the disk holds now.
    fn list_dir(&self, dir: &Path) -> Option<Vec<crate::DirEntry>> {
        self.inner.list_dir(dir)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        let lookup = self.ignoring_case(dir, relative);
        listed.extend(lookup.listed.iter().cloned());
        lookup.found.clone()
    }

    /// `inner` with `decoding`, uncached, as a filesystem with another
    /// decoding reads other text.
    fn with_decoding(&self, decoding: SourceDecoding) -> Option<Arc<dyn FileSystem>> {
        self.inner.with_decoding(decoding)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::InMemoryFileSystem;
    use std::sync::Mutex;

    /// Counts the questions that reach the wrapped filesystem.
    #[derive(Default)]
    struct Counting {
        inner: InMemoryFileSystem,
        calls: Mutex<Vec<String>>,
    }

    impl Counting {
        fn calls(&self, prefix: &str) -> usize {
            self.calls
                .lock()
                .unwrap()
                .iter()
                .filter(|c| c.starts_with(prefix))
                .count()
        }
    }

    impl FileSystem for Counting {
        fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
            self.calls
                .lock()
                .unwrap()
                .push(format!("read {}", path.display()));
            self.inner.read(path)
        }

        fn exists(&self, path: &Path) -> bool {
            self.calls
                .lock()
                .unwrap()
                .push(format!("exists {}", path.display()));
            self.inner.exists(path)
        }

        fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
            self.calls.lock().unwrap().push("ignoring_case".to_string());
            self.inner.find_ignoring_case(dir, relative)
        }
    }

    fn fs() -> CachedFileSystem<Counting> {
        let mut inner = InMemoryFileSystem::new();
        inner.insert(PathBuf::from("/a/x.i"), "/* a */");
        inner.insert(PathBuf::from("/b/x.i"), "/* b */");
        inner.insert(PathBuf::from("/b/Y.i"), "/* y */");
        CachedFileSystem::new(Counting {
            inner,
            calls: Mutex::default(),
        })
    }

    #[test]
    fn a_text_is_kept_from_its_first_read() {
        let fs = fs();
        for _ in 0..5 {
            assert_eq!(&*fs.read(Path::new("/a/x.i")).unwrap(), "/* a */");
        }
        assert_eq!(fs.inner().calls("read"), 1);
    }

    #[test]
    fn nothing_is_kept_of_a_program() {
        for name in ["/a/x.p", "/a/x.W", "/a/x.cls"] {
            let mut inner = InMemoryFileSystem::new();
            inner.insert(PathBuf::from(name), "/* program */");
            let fs = CachedFileSystem::new(Counting {
                inner,
                calls: Mutex::default(),
            });
            for _ in 0..3 {
                assert_eq!(&*fs.read(Path::new(name)).unwrap(), "/* program */");
                assert!(fs.exists(Path::new(name)));
            }
            assert_eq!(fs.inner().calls("read"), 3, "{name}");
            assert_eq!(fs.inner().calls("exists"), 3, "{name}");
        }
    }

    #[test]
    fn a_long_file_and_the_files_past_the_total_are_read_again() {
        let mut inner = InMemoryFileSystem::new();
        let long = "x".repeat(KEPT_FILE_BYTES + 1);
        inner.insert(PathBuf::from("/long.i"), long.as_str());
        let full = "x".repeat(KEPT_FILE_BYTES);
        let fit = KEPT_TOTAL_BYTES / KEPT_FILE_BYTES;
        let name = |n: usize| PathBuf::from(format!("/{n}.i"));
        for n in 0..=fit {
            inner.insert(name(n), full.as_str());
        }
        let fs = CachedFileSystem::new(Counting {
            inner,
            calls: Mutex::default(),
        });
        for _ in 0..2 {
            assert_eq!(fs.read(Path::new("/long.i")).unwrap().len(), long.len());
        }
        assert_eq!(fs.inner().calls("read"), 2, "a long file is not kept");
        for _ in 0..2 {
            for n in 0..=fit {
                assert_eq!(fs.read(&name(n)).unwrap().len(), full.len());
            }
        }
        // Each file once, and the one past the total a second time.
        assert_eq!(fs.inner().calls("read"), 2 + fit + 2);
        assert_eq!(fs.kept_bytes.load(Ordering::Relaxed), KEPT_TOTAL_BYTES);
    }

    /// `x.i/` is the same [`Path`] as `x.i` and names no file.
    #[test]
    fn each_spelling_has_its_own_answer() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("x.i");
        std::fs::write(&path, "/* a */").unwrap();
        let mut slashed = path.clone().into_os_string();
        slashed.push("/");
        let slashed = PathBuf::from(slashed);
        let fs = CachedFileSystem::new(crate::RealFileSystem);
        assert!(fs.exists(&path));
        assert!(fs.read(&path).is_ok());
        assert_eq!(fs.exists(&slashed), crate::RealFileSystem.exists(&slashed));
        assert_eq!(
            fs.read(&slashed).map_err(|e| e.kind()),
            crate::RealFileSystem.read(&slashed).map_err(|e| e.kind())
        );
    }

    #[test]
    fn a_cleared_cache_reads_the_file_as_it_is_now() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("x.i");
        std::fs::write(&path, "/* before */").unwrap();
        let fs = CachedFileSystem::new(crate::RealFileSystem);
        assert_eq!(&*fs.read(&path).unwrap(), "/* before */");
        std::fs::write(&path, "/* after */").unwrap();
        assert_eq!(&*fs.read(&path).unwrap(), "/* before */", "one text a run");
        fs.clear();
        assert_eq!(&*fs.read(&path).unwrap(), "/* after */");
        assert_eq!(fs.kept_bytes.load(Ordering::Relaxed), "/* after */".len());
    }

    #[test]
    fn a_failed_read_is_kept_with_its_kind() {
        let fs = fs();
        for _ in 0..3 {
            let err = fs.read(Path::new("/nope.i")).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::NotFound);
        }
        assert_eq!(fs.inner().calls("read"), 1);
    }

    /// Fails each read with the next of `errors`, then reads `inner`.
    struct Failing {
        inner: Counting,
        errors: Mutex<Vec<io::Error>>,
    }

    impl FileSystem for Failing {
        fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
            let read = self.inner.read(path);
            match self.errors.lock().unwrap().pop() {
                Some(error) => Err(error),
                None => read,
            }
        }

        fn exists(&self, path: &Path) -> bool {
            self.inner.exists(path)
        }
    }

    fn failing(errors: Vec<io::Error>) -> CachedFileSystem<Failing> {
        CachedFileSystem::new(Failing {
            inner: fs().inner,
            errors: Mutex::new(errors),
        })
    }

    #[test]
    fn a_transient_failure_is_not_kept() {
        let fs = failing(vec![
            io::ErrorKind::Interrupted.into(),
            io::ErrorKind::PermissionDenied.into(),
        ]);
        let path = Path::new("/a/x.i");
        let err = fs.read(path).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::PermissionDenied);
        assert_eq!(
            fs.read(path).unwrap_err().kind(),
            io::ErrorKind::Interrupted
        );
        assert_eq!(&*fs.read(path).unwrap(), "/* a */");
        assert_eq!(fs.inner().inner.calls("read"), 3);
    }

    #[test]
    fn a_kept_failure_keeps_its_os_code() {
        // Code 2 is "file not found" on both Unix and Windows.
        let fs = failing(vec![io::Error::from_raw_os_error(2)]);
        let path = Path::new("/a/x.i");
        for _ in 0..3 {
            let err = fs.read(path).unwrap_err();
            assert_eq!(err.kind(), io::ErrorKind::NotFound);
            assert_eq!(err.raw_os_error(), Some(2));
        }
        assert_eq!(fs.inner().inner.calls("read"), 1);
    }

    #[test]
    fn threads_sharing_one_cache_agree_and_keep_one_entry_per_question() {
        let fs = fs();
        let ab = [PathBuf::from("/a"), PathBuf::from("/b")];
        let barrier = std::sync::Barrier::new(16);
        std::thread::scope(|scope| {
            for _ in 0..16 {
                scope.spawn(|| {
                    barrier.wait();
                    for _ in 0..8 {
                        assert_eq!(&*fs.read(Path::new("/a/x.i")).unwrap(), "/* a */");
                        assert!(fs.read(Path::new("/nope.i")).is_err());
                        assert!(fs.exists(Path::new("/b/Y.i")));
                        assert_eq!(
                            fs.resolve_include(&ab, "x.i"),
                            Some(PathBuf::from("/a/x.i"))
                        );
                    }
                });
            }
        });
        let reads = fs.inner().calls("read");
        assert_eq!(reads, 2, "one read of each path for all the threads");
        assert_eq!(&*fs.read(Path::new("/a/x.i")).unwrap(), "/* a */");
        assert!(fs.read(Path::new("/nope.i")).is_err());
        assert_eq!(fs.inner().calls("read"), reads, "both answers are kept");
        let resolved: usize = fs
            .shards
            .iter()
            .map(|shard| {
                read_lock(shard)
                    .resolved
                    .values()
                    .map(Vec::len)
                    .sum::<usize>()
            })
            .sum();
        assert_eq!(resolved, 1);
    }

    #[test]
    fn a_resolution_is_kept_per_search_path_and_name() {
        let fs = fs();
        let ab = [PathBuf::from("/a"), PathBuf::from("/b")];
        let ba = [PathBuf::from("/b"), PathBuf::from("/a")];
        for _ in 0..3 {
            assert_eq!(
                fs.resolve_include(&ab, "x.i"),
                Some(PathBuf::from("/a/x.i"))
            );
            assert_eq!(
                fs.resolve_include(&ba, "x.i"),
                Some(PathBuf::from("/b/x.i"))
            );
            assert_eq!(fs.resolve_include(&ab, "z.i"), None);
        }
        // The default resolution asks `exists` once per directory it tries.
        assert_eq!(fs.inner().calls("exists"), 1 + 1 + 2);
    }

    #[test]
    fn existence_and_case_insensitive_matches_are_kept() {
        let fs = fs();
        for _ in 0..3 {
            assert!(fs.exists(Path::new("/b/Y.i")));
            assert_eq!(
                fs.find_ignoring_case(Path::new("/b"), Path::new("y.I")),
                [PathBuf::from("/b/Y.i")]
            );
        }
        assert_eq!(fs.inner().calls("exists"), 1);
        assert_eq!(fs.inner().calls("ignoring_case"), 1);
    }

    /// Answers a case-insensitive resolution with a path of its own and counts
    /// the calls that reach it.
    struct OnDiskCasing {
        found: PathBuf,
        calls: Mutex<usize>,
    }

    impl FileSystem for OnDiskCasing {
        fn read(&self, _: &Path) -> Result<Arc<str>, io::Error> {
            Err(io::ErrorKind::NotFound.into())
        }

        fn exists(&self, _: &Path) -> bool {
            true
        }

        fn resolve_existing_in(&self, _: &Path, _: &Path) -> Option<PathBuf> {
            *self.calls.lock().unwrap() += 1;
            Some(self.found.clone())
        }
    }

    #[test]
    fn a_resolved_path_is_forwarded_and_kept() {
        let found = PathBuf::from("/resolved/Pkg/Foo.cls");
        let fs = CachedFileSystem::new(OnDiskCasing {
            found: found.clone(),
            calls: Mutex::default(),
        });
        let dir = Path::new("/dir");
        let relative = Path::new("pkg/foo.cls");
        for _ in 0..3 {
            #[cfg(windows)]
            assert_eq!(fs.resolve_existing_in(dir, relative), Some(found.clone()));
            #[cfg(not(windows))]
            assert_eq!(
                fs.resolve_existing_in(dir, relative),
                Some(dir.join(relative))
            );
        }
        #[cfg(windows)]
        assert_eq!(
            *fs.inner().calls.lock().unwrap(),
            1,
            "the first resolution is kept"
        );
        #[cfg(not(windows))]
        assert_eq!(
            *fs.inner().calls.lock().unwrap(),
            0,
            "a case-sensitive filesystem answers from `exists` alone"
        );
    }

    #[test]
    fn a_boxed_cache_coerces_to_one_over_any_filesystem() {
        let boxed: Box<CachedFileSystem<dyn FileSystem>> = Box::new(fs());
        assert_eq!(&*boxed.read(Path::new("/a/x.i")).unwrap(), "/* a */");
        let erased: Box<dyn FileSystem> = Box::new(fs());
        assert!(erased.exists(Path::new("/b/Y.i")));
    }

    #[test]
    fn it_is_sync() {
        fn sync<T: Sync + Send>() {}
        sync::<CachedFileSystem<crate::RealFileSystem>>();
    }

    /// A file that is encrypted answers `InvalidData` with the encrypted error.
    struct Encrypted;

    impl FileSystem for Encrypted {
        fn read(&self, _: &Path) -> Result<Arc<str>, io::Error> {
            Err(crate::EncryptedSource.into())
        }

        fn exists(&self, _: &Path) -> bool {
            true
        }
    }

    #[test]
    fn a_kept_encrypted_failure_is_still_named_encrypted() {
        let cached = CachedFileSystem::new(Encrypted);
        for read in 0..4 {
            let error = cached.read(Path::new("/p/enc.i")).unwrap_err();
            assert!(crate::is_encrypted(&error), "read {read}: {error}");
        }
    }
}
