//! The PROPATH tree: every file that an include name can reach on the
//! workspace entries of a unit PROPATH, each with its hash.
//!
//! An encrypted file reads includes that the compiler does not report, so the
//! key of a unit that reaches one holds all of them. A scan walks each entry,
//! reuses the hash of a file whose stat did not change, and reads the others.
//! The hashes are kept in a file of the state directory, outside the store:
//! it is a cache, and any damage gives an empty one.

use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::Instant;

use rustc_hash::FxHashMap;

use super::compile_key::EntryDigest;
use crate::files::rename_replacing;
use crate::output::ignore;
use crate::paths::PathMap;
use crate::paths::propath::is_dlc;
use crate::refresh::{RACY_NS, Stat, is_rcode_name, is_temp_name, now_ns, parallel};

/// The file in the state directory.
pub const FILE: &str = "tree-hashes.bin";

/// The most files that one entry may hold. A scan of a bigger entry fails, and
/// the unit has no key.
pub const MAX_FILES: usize = 1_000_000;

/// The cache file is never bigger than this; a bigger one is not read.
const MAX_CACHE_BYTES: u64 = 1 << 30;

const MAGIC: &[u8; 8] = b"OXTREE02";
const CONTEXT: &str = "oxabl 2026-11 propath tree v1";

/// Directories that no include name is meant to reach: the metadata of a
/// version control system and the state of oxabl itself.
const SKIPPED_NAMES: [&str; 4] = [".git", ".hg", ".svn", ".oxabl"];

/// The site of the test hook that lowers [`MAX_FILES`].
const LIMIT_SITE: &str = "build.tree-files";

/// The most files that one walk may find below `root`.
pub fn file_limit(root: &Path) -> usize {
    oxabl_common::injected_bound(LIMIT_SITE, &root.to_string_lossy()).unwrap_or(MAX_FILES)
}

/// A hash with the stat it was taken at, and when.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Row {
    stat: Stat,
    observed_ns: i64,
    hash: [u8; 32],
}

impl Row {
    /// Whether the hash still stands for a file that stats as `stat`: the stat
    /// is equal, and the file was last changed 2 s or more before the row was
    /// taken, so a change in the same clock tick cannot hide.
    fn holds(&self, stat: &Stat) -> bool {
        self.stat == *stat && self.observed_ns - self.stat.mtime_ns >= RACY_NS
    }
}

/// The files of one PROPATH entry: canonical path and hash, sorted by path,
/// and one digest over them.
#[derive(Debug, PartialEq, Eq)]
pub struct Entry {
    pub entry: String,
    pub files: Vec<(String, [u8; 32])>,
    pub digest: [u8; 32],
}

impl Entry {
    pub(super) fn new(entry: &str, mut files: Vec<(String, [u8; 32])>) -> Entry {
        files.sort_unstable_by(|a, b| a.0.cmp(&b.0));
        let mut hasher = blake3::Hasher::new_derive_key(CONTEXT);
        hasher.update(&u64::try_from(files.len()).unwrap_or(u64::MAX).to_le_bytes());
        for (path, hash) in &files {
            hasher.update(&u64::try_from(path.len()).unwrap_or(u64::MAX).to_le_bytes());
            hasher.update(path.as_bytes());
            hasher.update(hash);
        }
        Entry {
            entry: entry.to_string(),
            files,
            digest: *hasher.finalize().as_bytes(),
        }
    }

    /// Whether the entry holds the file `canonical`.
    pub fn contains(&self, canonical: &str) -> bool {
        self.files
            .binary_search_by(|(path, _)| path.as_str().cmp(canonical))
            .is_ok()
    }
}

/// What a read set is made of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReadsKind {
    /// Every file below the workspace entries of the PROPATH.
    Tree,
    /// The files that `[build].encrypted_reads` names.
    Declared,
}

/// The files that the key of an encrypted unit holds in place of a closure.
#[derive(Debug)]
pub struct ReadSet {
    pub kind: ReadsKind,
    /// `Tree`: the entries that were scanned, in PROPATH order. `Declared`:
    /// one entry that holds the declared files.
    pub entries: Vec<Arc<Entry>>,
}

impl ReadSet {
    /// Whether the compiler may open `canonical` for a unit with this set.
    pub fn contains(&self, canonical: &str) -> bool {
        self.entries.iter().any(|entry| entry.contains(canonical))
    }

    /// The number of files below all entries.
    pub fn len(&self) -> usize {
        self.entries.iter().map(|entry| entry.files.len()).sum()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }
}

/// Where the cache of hashes lives, and what a scan skips.
#[derive(Debug, Clone)]
pub struct Places {
    pub root: PathBuf,
    pub dlc: Option<PathBuf>,
    /// Directories that the build writes: its state, store and outputs.
    pub skip: Vec<PathBuf>,
    /// The r-code that the build writes (root-relative): beside the sources,
    /// the r-code of each unit and what the manifest of installed files
    /// holds. Any other `.r` is a file that a compile can bind.
    pub owned: std::collections::BTreeSet<String>,
    pub cache: PathBuf,
}

/// Scans entries and keeps the hashes of what it saw.
#[derive(Debug)]
pub struct Scanner {
    places: Places,
    limit: usize,
    loaded: FxHashMap<String, Row>,
    seen: FxHashMap<String, Row>,
    rehashed: bool,
    scanned: FxHashMap<String, Result<Arc<Entry>, String>>,
}

/// One file the walk found.
struct Found {
    canonical: String,
    path: PathBuf,
    stat: Stat,
}

impl Scanner {
    pub fn new(places: Places) -> Scanner {
        let loaded = load(&places.cache);
        let limit = file_limit(&places.root);
        Scanner {
            places,
            limit,
            loaded,
            seen: FxHashMap::default(),
            rehashed: false,
            scanned: FxHashMap::default(),
        }
    }

    fn paths(&self) -> PathMap {
        PathMap::new(&self.places.root, self.places.dlc.as_deref())
    }

    fn skipped(&self, entry: &walkdir::DirEntry) -> bool {
        if entry.depth() == 0 || !entry.file_type().is_dir() {
            return false;
        }
        let named = entry
            .file_name()
            .to_str()
            .is_some_and(|name| SKIPPED_NAMES.contains(&name));
        named || self.places.skip.iter().any(|dir| dir == entry.path())
    }

    /// The files below the directory `entry`, each with its stat.
    fn walk(&self, entry: &str, paths: &PathMap) -> Result<Vec<Found>, String> {
        let label = if entry == ROOT {
            "the workspace"
        } else {
            entry
        };
        let directory = paths.absolute(entry);
        let mut found = Vec::new();
        let walk = walkdir::WalkDir::new(&directory)
            .follow_links(true)
            .into_iter()
            .filter_entry(|item| !self.skipped(item));
        for item in walk {
            let item = match item {
                Ok(item) => item,
                // A link to nothing, or a file that went while the walk ran,
                // is no file: an include of it fails, and a file that appears
                // there changes the digest.
                Err(error) if error.io_error().is_some_and(is_not_found) => continue,
                Err(error) => return Err(format!("cannot list {label}: {error}")),
            };
            let name = item.file_name().as_encoded_bytes();
            if !item.file_type().is_file() || is_temp_name(name) || is_written_ignore(&item) {
                continue;
            }
            if item.path().to_str().is_none() {
                return Err(format!("a file name below {label} is not UTF-8"));
            }
            let canonical = paths.canonical(item.path());
            if crate::paths::windows::is_library_or_absolute(&canonical) {
                return Err(format!("{canonical} has no canonical path"));
            }
            if is_rcode_name(name) && self.places.owned.contains(&canonical) {
                continue;
            }
            let stat = Stat::of_path(item.path())
                .map_err(|error| format!("cannot read {canonical}: {error}"))?;
            found.push(Found {
                canonical,
                path: item.into_path(),
                stat,
            });
            if found.len() > self.limit {
                return Err(format!("{label} holds more than {} files", self.limit));
            }
        }
        Ok(found)
    }

    /// The hash of every file of `found`, from the cache when its stat holds.
    /// `observed_ns` is the time before the first stat of `found`.
    fn hash_all(
        &mut self,
        found: &[Found],
        observed_ns: i64,
    ) -> Result<Vec<(String, [u8; 32])>, String> {
        let loaded = &self.loaded;
        let hashed = parallel::map(found, |file| -> Result<(Row, bool), String> {
            if let Some(row) = loaded
                .get(&file.canonical)
                .filter(|row| row.holds(&file.stat))
            {
                return Ok((*row, false));
            }
            let bytes = std::fs::read(&file.path)
                .map_err(|error| format!("cannot read {}: {error}", file.canonical))?;
            let row = Row {
                stat: file.stat,
                observed_ns,
                hash: *blake3::hash(&bytes).as_bytes(),
            };
            Ok((row, true))
        });
        let mut files = Vec::with_capacity(found.len());
        for (file, result) in found.iter().zip(hashed) {
            let (row, read) = result?;
            self.rehashed |= read;
            files.push((file.canonical.clone(), row.hash));
            self.seen.insert(file.canonical.clone(), row);
        }
        Ok(files)
    }

    /// A scan of the directory `entry` that ignores what an earlier scan said.
    fn scan(&mut self, entry: &str) -> Result<Arc<Entry>, String> {
        let paths = self.paths();
        let observed_ns = now_ns();
        let found = self.walk(entry, &paths)?;
        let files = self.hash_all(&found, observed_ns)?;
        Ok(Arc::new(Entry::new(entry, files)))
    }

    /// The tree of the directory `entry`; one scan for each entry and scanner.
    pub fn entry(&mut self, entry: &str) -> Result<Arc<Entry>, String> {
        if let Some(known) = self.scanned.get(entry) {
            return known.clone();
        }
        let scanned = self.scan(entry);
        self.scanned.insert(entry.to_string(), scanned.clone());
        scanned
    }

    /// Why the directory `entry` (root-relative) is not walked, when it is
    /// inside a directory that the walk skips.
    pub fn skipped_entry(&self, entry: &str) -> Option<String> {
        let root = lexical(&self.places.root);
        let at = lexical(&self.places.root.join(entry));
        let below = at.strip_prefix(&root).ok()?;
        if let Some(name) = below
            .components()
            .filter_map(|part| part.as_os_str().to_str())
            .find(|name| SKIPPED_NAMES.contains(name))
        {
            return Some(format!(
                "{entry} is inside {name}, which the key does not read"
            ));
        }
        self.places
            .skip
            .iter()
            .any(|dir| at.starts_with(lexical(dir)))
            .then(|| format!("{entry} is inside a directory that the build writes"))
    }

    /// The r-code that the build does not own below the directories
    /// `entries` (root-relative): any such file can be bound by a compile.
    pub fn rcode_files(&self, entries: &[&str]) -> Result<Vec<String>, String> {
        let paths = self.paths();
        let mut files: Vec<String> = Vec::new();
        for entry in entries {
            files.extend(
                self.walk(entry, &paths)?
                    .into_iter()
                    .map(|found| found.canonical)
                    .filter(|canonical| is_rcode_name(canonical.as_bytes())),
            );
        }
        files.sort_unstable();
        files.dedup();
        Ok(files)
    }

    /// The files `declared`, as one entry. A file that is not there, or cannot
    /// be read, is an error.
    pub fn files(&mut self, declared: &[String]) -> Result<Arc<Entry>, String> {
        let paths = self.paths();
        let observed_ns = now_ns();
        let mut found = Vec::with_capacity(declared.len());
        for canonical in declared {
            let path = paths.absolute(canonical);
            let metadata = std::fs::metadata(&path)
                .map_err(|error| format!("{canonical} cannot be read: {error}"))?;
            if !metadata.is_file() {
                return Err(format!("{canonical} is not a file"));
            }
            let stat = Stat::of_path(&path)
                .map_err(|error| format!("{canonical} cannot be read: {error}"))?;
            found.push(Found {
                canonical: canonical.clone(),
                path,
                stat,
            });
        }
        let files = self.hash_all(&found, observed_ns)?;
        Ok(Arc::new(Entry::new("declared", files)))
    }

    /// Starts the checks after a compile: the hashes of the cache file are
    /// dropped, so that the first check reads the bytes of every file and a
    /// damaged cache file cannot pass it.
    fn start_checks(&mut self) {
        self.loaded.clear();
        self.seen.clear();
    }

    /// Keeps what the scans since the last call saw, for the next check.
    fn keep_checked(&mut self) {
        self.loaded = self.seen.clone();
    }

    /// Writes the hashes that this scanner saw to the cache file, when they
    /// differ from the ones it loaded. A failure to write loses the cache only.
    pub fn save(&self) {
        let same = !self.rehashed && self.seen.len() == self.loaded.len();
        if self.seen.is_empty() || same {
            return;
        }
        write(&self.places.cache, &self.seen);
    }
}

/// The `.gitignore` that the build writes beside its directories: no include
/// name is meant to reach it, and it appears at the first build.
fn is_written_ignore(item: &walkdir::DirEntry) -> bool {
    item.file_name() == ignore::FILE
        && std::fs::read_to_string(item.path()).is_ok_and(|text| text == ignore::CONTENT)
}

/// `path` with `.` and `..` resolved by name, with no file system access.
fn lexical(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for part in path.components() {
        match part {
            std::path::Component::ParentDir => {
                out.pop();
            }
            std::path::Component::CurDir => {}
            other => out.push(other),
        }
    }
    out
}

fn is_not_found(error: &std::io::Error) -> bool {
    error.kind() == std::io::ErrorKind::NotFound
}

/// The bytes of a cache file; none when it is absent or too big.
pub(super) fn read_cache(path: &Path) -> Option<Vec<u8>> {
    let metadata = std::fs::metadata(path).ok()?;
    if metadata.len() > MAX_CACHE_BYTES {
        return None;
    }
    std::fs::read(path).ok()
}

/// The rows of the cache file; none when it is absent, too big, damaged or of
/// another format.
fn load(path: &Path) -> FxHashMap<String, Row> {
    read_cache(path)
        .and_then(|bytes| decode(&bytes))
        .unwrap_or_default()
}

/// A reader over bytes that gives `None` at the first byte it lacks.
pub(super) struct Cursor<'a>(&'a [u8]);

impl<'a> Cursor<'a> {
    pub(super) fn new(bytes: &'a [u8]) -> Self {
        Cursor(bytes)
    }

    pub(super) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub(super) fn take(&mut self, count: usize) -> Option<&'a [u8]> {
        let (head, rest) = self.0.split_at_checked(count)?;
        self.0 = rest;
        Some(head)
    }

    pub(super) fn array<const N: usize>(&mut self) -> Option<[u8; N]> {
        self.take(N)?.try_into().ok()
    }

    pub(super) fn u64(&mut self) -> Option<u64> {
        self.array().map(u64::from_le_bytes)
    }

    pub(super) fn i64(&mut self) -> Option<i64> {
        self.array().map(i64::from_le_bytes)
    }
}

fn decode(bytes: &[u8]) -> Option<FxHashMap<String, Row>> {
    let (body, sum) = bytes.split_at_checked(bytes.len().checked_sub(32)?)?;
    if blake3::hash(body).as_bytes() != sum {
        return None;
    }
    let mut cursor = Cursor::new(body);
    if cursor.take(MAGIC.len())? != MAGIC {
        return None;
    }
    let count = usize::try_from(cursor.u64()?).ok()?;
    let mut rows = FxHashMap::default();
    for _ in 0..count {
        let length = usize::try_from(u32::from_le_bytes(cursor.array()?)).ok()?;
        let path = String::from_utf8(cursor.take(length)?.to_vec()).ok()?;
        let stat = Stat {
            size: cursor.u64()?,
            mtime_ns: cursor.i64()?,
            ctime_ns: cursor.i64()?,
            ino: cursor.u64()?,
            ino_high: cursor.u64()?,
            dev: cursor.u64()?,
        };
        let observed_ns = cursor.i64()?;
        let hash = cursor.array()?;
        rows.insert(
            path,
            Row {
                stat,
                observed_ns,
                hash,
            },
        );
    }
    cursor.is_empty().then_some(rows)
}

fn encode(rows: &FxHashMap<String, Row>) -> Option<Vec<u8>> {
    let mut sorted: Vec<(&String, &Row)> = rows.iter().collect();
    sorted.sort_unstable_by(|a, b| a.0.cmp(b.0));
    let mut bytes = Vec::with_capacity(rows.len() * 128 + 64);
    bytes.extend_from_slice(MAGIC);
    bytes.extend_from_slice(&u64::try_from(rows.len()).ok()?.to_le_bytes());
    for (path, row) in sorted {
        bytes.extend_from_slice(&u32::try_from(path.len()).ok()?.to_le_bytes());
        bytes.extend_from_slice(path.as_bytes());
        bytes.extend_from_slice(&row.stat.size.to_le_bytes());
        bytes.extend_from_slice(&row.stat.mtime_ns.to_le_bytes());
        bytes.extend_from_slice(&row.stat.ctime_ns.to_le_bytes());
        bytes.extend_from_slice(&row.stat.ino.to_le_bytes());
        bytes.extend_from_slice(&row.stat.ino_high.to_le_bytes());
        bytes.extend_from_slice(&row.stat.dev.to_le_bytes());
        bytes.extend_from_slice(&row.observed_ns.to_le_bytes());
        bytes.extend_from_slice(&row.hash);
    }
    let sum = *blake3::hash(&bytes).as_bytes();
    bytes.extend_from_slice(&sum);
    Some(bytes)
}

/// Replaces the cache file by a temporary file and a rename.
fn write(path: &Path, rows: &FxHashMap<String, Row>) {
    let Some(bytes) = encode(rows) else { return };
    write_bytes(path, bytes);
}

/// Replaces the file `path` by `bytes`, through a temporary file and a
/// rename. A failure loses the cache only.
pub(super) fn write_bytes(path: &Path, bytes: Vec<u8>) {
    let temp = path.with_extension(format!("tmp-{}", std::process::id()));
    if let Some(parent) = path.parent()
        && std::fs::create_dir_all(parent).is_err()
    {
        return;
    }
    if std::fs::write(&temp, bytes).is_err() || rename_replacing(&temp, path).is_err() {
        // A leftover temporary file is harmless; the next write replaces it.
        std::fs::remove_file(&temp).ok();
    }
}

/// The root of the workspace, the one directory that a scan walks.
pub const ROOT: &str = ".";

/// What the key of a unit that reaches encrypted source holds for a PROPATH:
/// [`ROOT`] first, and each directory under `$DLC` that the workers hash.
///
/// Every directory of the PROPATH under the root is inside the walk of the
/// root, and so is every file that an include name with `..` reaches there. A
/// library is covered by its SHA-256 in the key. An entry that does not exist
/// has no files, and the key sees it appear. `$OUT` holds r-code, which no
/// include name reaches. An entry that is a directory elsewhere has no hash,
/// and an absolute entry is outside the workspace: both are errors.
pub fn walked_entries(propath: &[(String, EntryDigest)]) -> Result<Vec<String>, String> {
    let mut walked = vec![ROOT.to_string()];
    for (entry, digest) in propath {
        if crate::paths::windows::is_absolute(entry) {
            return Err(format!("{entry} is outside the workspace"));
        }
        match (entry.as_str(), digest) {
            ("$OUT", _) | (_, EntryDigest::Absent | EntryDigest::Library(_)) => {}
            (entry, EntryDigest::Dir) if is_dlc(entry) => walked.push(entry.to_string()),
            (entry, EntryDigest::Dir) if entry.starts_with('$') => {
                return Err(format!(
                    "{entry} is a directory that the build does not hash"
                ));
            }
            (_, EntryDigest::Dir) => {}
        }
    }
    Ok(walked)
}

/// When a set was last checked, and what the check found.
type Checked = (Instant, Result<(), String>);

/// The scan that checks a read set again after a compile: V1 for the files
/// the key holds in place of a closure.
#[derive(Debug)]
pub struct Verifier {
    scanner: Mutex<Scanner>,
    /// Whether the first check has not run.
    first: std::sync::atomic::AtomicBool,
    seen: Mutex<FxHashMap<usize, Checked>>,
}

impl Verifier {
    pub fn new(scanner: Scanner) -> Verifier {
        Verifier {
            scanner: Mutex::new(scanner),
            first: std::sync::atomic::AtomicBool::new(true),
            seen: Mutex::new(FxHashMap::default()),
        }
    }

    /// `Ok` when every file of `set` has the hash the key used, measured
    /// after `done_at`; a set that another unit checked after `done_at` is not
    /// scanned again. `index` names the set.
    pub fn check(&self, index: usize, set: &ReadSet, done_at: Instant) -> Result<(), String> {
        let known = self
            .seen
            .lock()
            .ok()
            .and_then(|seen| seen.get(&index).cloned());
        if let Some((at, result)) = known
            && at >= done_at
        {
            return result;
        }
        let at = Instant::now();
        let result = self.rescan(set);
        if let Ok(mut seen) = self.seen.lock() {
            seen.insert(index, (at, result.clone()));
        }
        result
    }

    fn rescan(&self, set: &ReadSet) -> Result<(), String> {
        let mut scanner = self
            .scanner
            .lock()
            .map_err(|_| "the scan of the PROPATH tree failed".to_string())?;
        if self.first.swap(false, std::sync::atomic::Ordering::SeqCst) {
            scanner.start_checks();
        }
        let checked = Self::compare(&mut scanner, set);
        scanner.keep_checked();
        checked
    }

    fn compare(scanner: &mut Scanner, set: &ReadSet) -> Result<(), String> {
        for entry in &set.entries {
            // The workers hashed a `$DLC` directory before the compile; the
            // installation does not change during a build.
            if entry.entry.starts_with('$') {
                continue;
            }
            let now = match set.kind {
                ReadsKind::Tree => scanner.scan(&entry.entry)?,
                ReadsKind::Declared => {
                    let paths: Vec<String> =
                        entry.files.iter().map(|(path, _)| path.clone()).collect();
                    scanner.files(&paths)?
                }
            };
            if now.digest != entry.digest {
                return Err(first_difference(entry, &now));
            }
        }
        Ok(())
    }
}

/// The first path that differs between two scans of one entry.
fn first_difference(before: &Entry, now: &Entry) -> String {
    let mut ours = before.files.iter().peekable();
    let mut theirs = now.files.iter().peekable();
    loop {
        match (ours.peek(), theirs.peek()) {
            (Some((a, ha)), Some((b, hb))) if a == b => {
                if ha != hb {
                    return a.clone();
                }
                ours.next();
                theirs.next();
            }
            (Some((a, _)), Some((b, _))) => return a.min(b).clone(),
            (Some((a, _)), None) | (None, Some((a, _))) => return a.clone(),
            (None, None) => return before.entry.clone(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn places(root: &Path) -> Places {
        Places {
            root: root.to_path_buf(),
            dlc: None,
            skip: vec![root.join("build/xref"), root.join(".oxabl/build")],
            owned: ["src/owned.r".to_string()].into(),
            cache: root.join(".oxabl/build").join(FILE),
        }
    }

    fn put(root: &Path, relative: &str, text: &str) {
        let path = root.join(relative);
        std::fs::create_dir_all(path.parent().expect("a parent")).expect("a directory");
        std::fs::write(path, text).expect("a file");
    }

    fn names(entry: &Entry) -> Vec<&str> {
        entry.files.iter().map(|(path, _)| path.as_str()).collect()
    }

    #[test]
    fn the_cache_file_keeps_both_halves_of_a_file_id() {
        let stat = Stat {
            size: 1,
            mtime_ns: 2,
            ctime_ns: 3,
            ino: 0x0123_4567_89AB_CDEF,
            ino_high: 0xFEDC_BA98_7654_3210,
            dev: 6,
        };
        let row = Row {
            stat,
            observed_ns: 7,
            hash: [8; 32],
        };
        let rows: FxHashMap<String, Row> = [("src/a.i".to_string(), row)].into_iter().collect();
        let decoded = decode(&encode(&rows).expect("bytes")).expect("rows");
        assert_eq!(decoded, rows);
        let other = Stat {
            ino_high: stat.ino_high + 1,
            ..stat
        };
        assert!(
            !Row {
                observed_ns: 10 * RACY_NS,
                ..row
            }
            .holds(&other)
        );
    }

    #[test]
    fn a_scan_holds_every_file_but_what_the_build_writes() {
        // `src/vendor/Bar.r` is r-code that the build does not own: a compile
        // binds it, so a change of it must change the digest.
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        put(root, "src/a.i", "a");
        put(root, "src/deep/b.txt", "b");
        put(root, "src/vendor/Bar.r", "vendor r-code");
        put(root, "src/owned.r", "r-code the build wrote");
        put(root, "src/c.p.oxabl-tmp-1", "staged");
        put(root, "build/xref/a.xml", "xref");
        put(root, "build/keep.dat", "kept");
        put(root, ".oxabl/build/state.db", "state");
        put(root, ".git/HEAD", "ref");
        let mut scanner = Scanner::new(places(root));
        let all = scanner.entry(".").expect("a scan");
        assert_eq!(
            names(&all),
            [
                "build/keep.dat",
                "src/a.i",
                "src/deep/b.txt",
                "src/vendor/Bar.r"
            ]
        );
    }

    #[cfg(unix)]
    #[test]
    fn a_link_to_nothing_is_no_file() {
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        put(root, "src/a.i", "a");
        std::os::unix::fs::symlink("missing", root.join("src/dangling")).expect("a link");
        let mut scanner = Scanner::new(places(root));
        let all = scanner.entry("src").expect("a scan");
        assert_eq!(names(&all), ["src/a.i"]);
    }

    #[cfg(unix)]
    #[test]
    fn a_link_loop_gives_no_scan() {
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        put(root, "src/a.i", "a");
        std::os::unix::fs::symlink("..", root.join("src/up")).expect("a link");
        let mut scanner = Scanner::new(places(root));
        let failure = scanner.entry("src").expect_err("a loop");
        assert!(failure.starts_with("cannot list src: "), "{failure}");
    }

    #[test]
    fn the_hashes_come_back_from_the_cache_file_only_when_nothing_is_damaged() {
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        put(root, "src/a.i", "a");
        let mut first = Scanner::new(places(root));
        let digest = first.entry("src").expect("a scan").digest;
        first.save();
        let cache = places(root).cache;
        let bytes = std::fs::read(&cache).expect("the cache");
        assert_eq!(decode(&bytes).expect("rows").len(), 1);

        let mut damaged = bytes.clone();
        damaged[10] ^= 1;
        assert!(decode(&damaged).is_none(), "a flipped byte");
        assert!(decode(&bytes[..bytes.len() - 1]).is_none(), "a short file");
        assert!(decode(b"").is_none());

        // A row that is not racy and whose stat holds is not read again: the
        // stale hash shows that the file was not.
        let mut rows = decode(&bytes).expect("rows");
        let row = rows.get_mut("src/a.i").expect("a row");
        row.observed_ns = row.stat.mtime_ns + 10 * RACY_NS;
        row.hash = [7; 32];
        write_rows(&cache, &rows);
        let mut second = Scanner::new(places(root));
        let held = second.entry("src").expect("a scan");
        assert_eq!(held.files[0].1, [7; 32]);
        assert_ne!(held.digest, digest);

        // The same row taken in the tick of the last change is racy.
        let mut rows = decode(&std::fs::read(&cache).expect("the cache")).expect("rows");
        let row = rows.get_mut("src/a.i").expect("a row");
        row.observed_ns = row.stat.mtime_ns;
        write_rows(&cache, &rows);
        let mut third = Scanner::new(places(root));
        assert_eq!(third.entry("src").expect("a scan").digest, digest);
    }

    fn write_rows(cache: &Path, rows: &FxHashMap<String, Row>) {
        super::write(cache, rows);
    }

    #[test]
    fn a_check_after_a_compile_reads_the_bytes_that_the_cache_file_vouched_for() {
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        put(root, "src/a.i", "a");
        let cache = places(root).cache;
        let mut first = Scanner::new(places(root));
        first.entry("src").expect("a scan");
        first.save();
        let honest = decode(&std::fs::read(&cache).expect("the cache")).expect("rows");

        // A row that holds, with a hash that the bytes do not give: the key
        // is made from it, and only a read of the bytes can see it.
        let mut rows = honest.clone();
        let row = rows.get_mut("src/a.i").expect("a row");
        row.observed_ns = row.stat.mtime_ns + 10 * RACY_NS;
        row.hash = [7; 32];
        write_rows(&cache, &rows);
        let mut planned = Scanner::new(places(root));
        let held = planned.entry("src").expect("a scan");
        assert_eq!(held.files[0].1, [7; 32]);
        let set = ReadSet {
            kind: ReadsKind::Tree,
            entries: vec![held],
        };
        let verifier = Verifier::new(planned);
        let failure = verifier
            .check(0, &set, Instant::now())
            .expect_err("the bytes differ from the vouched hash");
        assert_eq!(failure, "src/a.i");

        // With rows that are right, the same check passes.
        write_rows(&cache, &honest);
        let mut planned = Scanner::new(places(root));
        let held = planned.entry("src").expect("a scan");
        let set = ReadSet {
            kind: ReadsKind::Tree,
            entries: vec![held],
        };
        let verifier = Verifier::new(planned);
        assert_eq!(verifier.check(0, &set, Instant::now()), Ok(()));
    }

    #[test]
    fn a_walk_over_the_limit_fails() {
        let dir = tempfile::tempdir().expect("a directory");
        let root = dir.path();
        for name in ["a", "b", "c"] {
            put(root, &format!("src/{name}.i"), name);
        }
        let mut scanner = Scanner::new(places(root));
        scanner.limit = 2;
        let failure = scanner.entry("src").expect_err("a limit");
        assert_eq!(failure, "src holds more than 2 files");
    }

    #[test]
    fn the_entries_a_key_holds_are_the_root_and_the_directories_under_dlc() {
        let propath = vec![
            ("$OUT".to_string(), EntryDigest::Dir),
            ("src".to_string(), EntryDigest::Dir),
            ("lib".to_string(), EntryDigest::Absent),
            (
                "$LIB:acme".to_string(),
                EntryDigest::Library("00".to_string()),
            ),
            (
                "$DLC/tty/x.pl".to_string(),
                EntryDigest::Library("00".to_string()),
            ),
        ];
        assert_eq!(walked_entries(&propath), Ok(vec![".".to_string()]));
        let mut with_dir = propath.clone();
        with_dir.push(("$DLC/tty".to_string(), EntryDigest::Dir));
        with_dir.push(("$DLC".to_string(), EntryDigest::Dir));
        assert_eq!(
            walked_entries(&with_dir),
            Ok(vec![
                ".".to_string(),
                "$DLC/tty".to_string(),
                "$DLC".to_string()
            ])
        );
        let other = vec![("$LIB:acme".to_string(), EntryDigest::Dir)];
        assert_eq!(
            walked_entries(&other),
            Err("$LIB:acme is a directory that the build does not hash".to_string())
        );
    }

    #[test]
    fn an_absolute_entry_is_outside_the_workspace_whatever_its_digest() {
        for digest in [
            EntryDigest::Dir,
            EntryDigest::Absent,
            EntryDigest::Library("00".to_string()),
        ] {
            let outside = vec![("/abs".to_string(), digest)];
            assert_eq!(
                walked_entries(&outside),
                Err("/abs is outside the workspace".to_string())
            );
        }
    }
}
