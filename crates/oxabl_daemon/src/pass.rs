//! The parts of a workspace pass, kept so that the next pass analyses only the
//! files that changed.
//!
//! A pass analyses each file of the workspace once. The part of the reverse
//! graph that a file gives and its symbol rows depend only on the text of the
//! file and on the files that its analysis read or looked for: its include
//! files at any depth and the class and program files whose facts it took from
//! the index. The pass reads through an [`ObservingFileSystem`], so it knows
//! these files for each analysis, and through [`Stamping`], so it knows the
//! content of each file that it read.
//!
//! The next pass compares each of those files with what the pass read (the
//! content hash, after a `stat` that shows a change). It analyses again only a
//! file that is new or that read or looked for a file that changed, and joins
//! the kept parts of the other files into a new graph. The graph is the graph
//! of a full pass over the same text.
//!
//! An input whose text changed and whose token hash did not
//! ([`oxabl_pipeline::tokens`]) changes no part that read it, when every file
//! that part read has a token hash and none of its rows holds a place in the
//! changed file. The file itself is analysed again. So a save that only
//! touches the comments or the white space of an include does not analyse its
//! includers again.
//!
//! Two inputs of an analysis are not files, and a change of either makes a
//! full pass (fail closed):
//!
//! - the configuration and the schema (the session generations, and
//!   [`ConfigKey`], what the pass read of the configuration that it resolved);
//! - the map of `SHARED` producers, which every file can read. A pass builds it
//!   on the first question of any analysis, as a pass that scans every file up
//!   front would, and a pass in which no file asks never builds it. When the
//!   earlier pass built it, the next pass scans the changed files again, and
//!   when the map is not the same, the pass is full.
//!
//! # The table of paths
//!
//! Each input is a path with a record of what the pass read there. The records
//! are kept for the paths that a kept file reads, and no others: after each
//! pass the table is cut down to those paths. A record of a path that no kept
//! file reads would go stale, as nothing checks it, and a later file that read
//! the path again would trust it. The table is shared between passes while no
//! path comes or goes, and the records are shared one by one.

pub(crate) mod codec;
pub(crate) mod store;

use std::collections::{BTreeMap, HashMap, HashSet};
use std::ffi::OsString;
use std::io;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock};

use oxabl_common::LintSeverityMap;
use oxabl_common::test_tally;
use oxabl_daemon_protocol::SymbolRow;
use oxabl_index::search::normalize_lexically;
use oxabl_index::{DeferredProducers, SharedProducers};
use oxabl_pipeline::tokens::{
    TokenKey, environment_is_neutral, may_hide_text, path_is_neutral, token_hash,
};
use oxabl_pipeline::{
    Expansion, FilePart, LintPipeline, LintResult, PipelineConfig, ReverseGraph, SharedFacts,
    usage::FileUsage,
};
use oxabl_semantic::IndexName;
use oxabl_semantic::builtin::{BuiltinMemberId, BuiltinTypeId, Catalog};
use oxabl_workspace::{
    CachedFileSystem, DirEntry, EncodedFileSystem, FeaturesConfig, FileSystem, Observations,
    ObservingFileSystem, PreprocessorConfig, SourceDecoding,
};

use crate::session::{FileStamp, WorkspaceProgress};
use crate::watched::reporting_dir;

/// Open buffers by workspace path.
pub(crate) type Overlay = HashMap<PathBuf, Arc<str>>;

/// The content hash of each open buffer by workspace path.
pub(crate) type OverlayHashes = HashMap<PathBuf, blake3::Hash>;

/// The hashes of `overlay`.
pub(crate) fn overlay_hashes(overlay: &Overlay) -> OverlayHashes {
    overlay
        .iter()
        .map(|(path, text)| (path.clone(), blake3::hash(text.as_bytes())))
        .collect()
}

/// The open buffers over the disk. A case-insensitive lookup and a listing
/// read the disk, as `oxabl check` does.
pub(crate) struct OverlayFileSystem {
    pub overlay: Overlay,
    pub disk: EncodedFileSystem,
}

impl FileSystem for OverlayFileSystem {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        self.overlay
            .get(path)
            .cloned()
            .map(Ok)
            .unwrap_or_else(|| self.disk.read(path))
    }

    fn exists(&self, path: &Path) -> bool {
        self.overlay.contains_key(path) || self.disk.exists(path)
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        let candidate = dir.join(relative);
        if self.overlay.contains_key(&candidate) {
            return Some(candidate);
        }
        self.disk.resolve_existing_in(dir, relative)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.disk.find_ignoring_case(dir, relative)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        self.disk.find_ignoring_case_listing(dir, relative, listed)
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        self.disk.list_dir(dir)
    }
}

/// The key of the token hashes of the daemon. One binary makes every hash that
/// it compares (the store has the identity of the build in its key), and a
/// token hash depends only on the text it is made from: the decoding and the
/// rest of the configuration change the text or nothing. The key needs no part
/// of either.
static TOKEN_KEY: std::sync::LazyLock<TokenKey> =
    std::sync::LazyLock::new(|| TokenKey::new(blake3::hash(b"oxabl daemon pass").as_bytes()));

/// The token hash of a text that a pass read, or `None` when its analysis may
/// depend on more than its tokens.
fn tokens_of(text: &str) -> Option<[u8; 32]> {
    if may_hide_text(text.as_bytes()) {
        return None;
    }
    token_hash(&TOKEN_KEY, text)
}

/// What a pass read of one file: the hash of the text, its token hash, and
/// the disk stamp taken before the read (`None` when the text came from a
/// buffer).
#[derive(Clone)]
struct ReadStamp {
    /// `None` when the read failed for another reason than a missing file:
    /// such a file counts as changed at each pass, so the files that read it
    /// are analysed again until it reads.
    hash: Option<blake3::Hash>,
    /// The token hash of the text; `None` when the text has none.
    tokens: Option<[u8; 32]>,
    disk: Option<FileStamp>,
}

/// An [`OverlayFileSystem`] that keeps a [`ReadStamp`] of the first read of
/// each path, and the stamp of each directory when it is first listed.
pub(crate) struct Stamping {
    fs: OverlayFileSystem,
    seen: Mutex<HashMap<PathBuf, ReadStamp>>,
    listed: Mutex<HashMap<PathBuf, Listing>>,
    /// The pass before, whose records give the token hash of a text that it
    /// read too, so a pass lexes only the texts that are new to it.
    known: Option<Arc<KeptPass>>,
}

/// What a pass took from the file system, taken out of [`Stamping`].
struct Seen {
    read: HashMap<PathBuf, ReadStamp>,
    listed: HashMap<PathBuf, Listing>,
}

/// A directory as a pass listed it.
#[derive(Clone)]
struct Listing {
    /// Taken before the listing.
    stamp: FileStamp,
    /// [`store::listing_hash`] of what was there; `None` when it could not be
    /// listed.
    entries: Option<[u8; 32]>,
}

impl Stamping {
    pub fn new(fs: OverlayFileSystem, known: Option<Arc<KeptPass>>) -> Self {
        Stamping {
            fs,
            seen: Mutex::new(HashMap::new()),
            listed: Mutex::new(HashMap::new()),
            known,
        }
    }

    /// The token hash of `text`, read at `path` with the content hash `hash`:
    /// the one of the pass before when it read the same text there.
    fn tokens(&self, path: &Path, hash: blake3::Hash, text: &str) -> Option<[u8; 32]> {
        let known = self.known.as_ref().and_then(|kept| {
            let &id = kept.table.ids.get(path)?;
            match &kept.inputs[id as usize].read {
                Some(Some(stamp)) if stamp.hash == Some(hash) => Some(stamp.tokens),
                _ => None,
            }
        });
        known.unwrap_or_else(|| tokens_of(text))
    }

    fn take(&self) -> Seen {
        Seen {
            read: lock_take(&self.seen),
            listed: lock_take(&self.listed),
        }
    }

    fn seen(&self) -> std::sync::MutexGuard<'_, HashMap<PathBuf, ReadStamp>> {
        self.seen
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Keep the stamp and the entries of `dir` the first time it is listed.
    fn stamp_listed(&self, dir: &Path) {
        let listed = || {
            self.listed
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
        };
        let stamp = FileStamp::capture(dir.to_path_buf());
        // The stamp goes in before the entries are read, so the stamp that
        // stays is the oldest.
        match listed().entry(dir.to_path_buf()) {
            std::collections::hash_map::Entry::Occupied(_) => return,
            std::collections::hash_map::Entry::Vacant(vacant) => {
                vacant.insert(Listing {
                    stamp,
                    entries: None,
                });
            }
        }
        let entries = store::listing_hash(&self.fs.disk, dir);
        if let Some(listing) = listed().get_mut(dir) {
            listing.entries = entries;
        }
    }
}

fn lock_take<T: Default>(mutex: &Mutex<T>) -> T {
    std::mem::take(&mut *mutex.lock().unwrap_or_else(|p| p.into_inner()))
}

impl FileSystem for Stamping {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        if self.seen().contains_key(path) {
            return self.fs.read(path);
        }
        // The stamp before the read: a write after it changes the stamp, so
        // the next pass reads the file again.
        let disk = (!self.fs.overlay.contains_key(path)).then(|| FileStamp::capture(path.into()));
        let read = self.fs.read(path);
        let (hash, tokens) = match &read {
            Ok(text) => {
                let hash = blake3::hash(text.as_bytes());
                (Some(hash), self.tokens(path, hash, text))
            }
            Err(error)
                if matches!(
                    error.kind(),
                    io::ErrorKind::NotFound | io::ErrorKind::NotADirectory
                ) =>
            {
                return read;
            }
            Err(_) => (None, None),
        };
        self.seen()
            .entry(path.to_path_buf())
            .or_insert(ReadStamp { hash, tokens, disk });
        read
    }

    fn exists(&self, path: &Path) -> bool {
        self.fs.exists(path)
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        self.fs.resolve_existing_in(dir, relative)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.find_ignoring_case_listing(dir, relative, &mut Vec::new())
    }

    /// The stamp of `dir` is taken before the listing. A directory below it
    /// is stamped as soon as the listing returns, so a file that lands there
    /// in between is not seen.
    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        self.stamp_listed(dir);
        let start = listed.len();
        let found = self.fs.find_ignoring_case_listing(dir, relative, listed);
        for below in &listed[start..] {
            self.stamp_listed(below);
        }
        found
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        self.stamp_listed(dir);
        self.fs.list_dir(dir)
    }
}

/// The file system of a pass. The cache makes each include one read for the
/// pass, above [`Stamping`], so the stamp of a path is taken before the read
/// that every analysis gets. It is under the observer, so each analysis still
/// records the paths it asks for.
pub(crate) type PassFileSystem = ObservingFileSystem<CachedFileSystem<Stamping>>;

/// The file system a pass reads through. `known` is the pass before, if any.
pub(crate) fn pass_file_system(
    overlay: Overlay,
    disk: EncodedFileSystem,
    known: Option<Arc<KeptPass>>,
) -> PassFileSystem {
    let stamping = Stamping::new(OverlayFileSystem { overlay, disk }, known);
    ObservingFileSystem::new(CachedFileSystem::new(stamping))
}

/// What the analyses of a pass took from one path.
#[derive(Clone, Default)]
struct Input {
    /// `Some(Some(_))`: the text was read. `Some(None)`: only the existence
    /// of the file was used.
    read: Option<Option<ReadStamp>>,
    /// The path was looked for and was not there.
    absent: bool,
    /// The directory was listed. `Some(None)` when no stamp was taken: such a
    /// directory counts as changed at each pass.
    listed: Option<Option<Listing>>,
    /// What a watch of the files says of the path.
    watch: Watch,
}

/// How a pass can know that a path changed without a look at it.
#[derive(Clone, Default)]
enum Watch {
    /// No pass for a watching client has asked.
    #[default]
    Unknown,
    /// The watch does not report each change of the path.
    Unreported,
    /// The watch reports each change ([`reporting_dir`]). The stamp of this
    /// directory in [`KeptPass::dirs`] shows a path that came or went with no
    /// event.
    Reported(Arc<Path>),
}

/// What a pass that trusts the watch knows of the changes.
struct Quiet<'c> {
    /// The names of the files that changed since the pass before.
    names: &'c [OsString],
    /// The directories that lost or gained an entry.
    dirs: HashSet<Arc<Path>>,
}

impl Quiet<'_> {
    fn names(&self, path: &Path) -> bool {
        names_file(self.names, path)
    }
}

/// Whether one of `names` is the file name of `path`, in any case.
fn names_file(names: &[OsString], path: &Path) -> bool {
    path.file_name()
        .is_none_or(|name| names.iter().any(|at| at.eq_ignore_ascii_case(name)))
}

impl Input {
    /// Whether a pass can leave `path` on the disk unread.
    fn trusted(&self, path: &Path, quiet: &Quiet<'_>) -> bool {
        matches!(&self.watch, Watch::Reported(dir) if !quiet.dirs.contains(dir))
            && !quiet.names(path)
    }

    /// Whether the watch of `path` has to be asked again: a pass that does not
    /// trust the watch (`None`) asks for each path, and a quiet pass for a path
    /// that may be another file now.
    fn watch_is_old(&self, path: &Path, quiet: Option<&Quiet<'_>>) -> bool {
        match (&self.watch, quiet) {
            (Watch::Unknown, _) => false,
            (_, None) => true,
            (Watch::Unreported, Some(quiet)) => quiet.names(path),
            (Watch::Reported(_), Some(quiet)) => !self.trusted(path, quiet),
        }
    }
}

/// The watch of a path that a pass read as `input` says. A directory that no
/// record anchored before is stamped into `dirs`.
fn watch_of(
    root: &Path,
    path: &Path,
    input: &Input,
    dirs: &mut HashMap<Arc<Path>, FileStamp>,
) -> Watch {
    let Some(dir) = reporting_dir(root, path) else {
        return Watch::Unreported;
    };
    let dir = match dirs.get_key_value(dir.as_path()) {
        Some((known, _)) => Arc::clone(known),
        None => {
            test_tally::count(test_tally::PASS_DIR_STAMPED);
            let stamp = FileStamp::capture(dir.clone());
            let dir: Arc<Path> = dir.into();
            dirs.insert(Arc::clone(&dir), stamp);
            dir
        }
    };
    // Looked at after the stamp: a path that went or came since its read shows
    // here, and one that does so later moves the stamp.
    test_tally::count(test_tally::PASS_STAMPED);
    let as_read = match path.try_exists() {
        Ok(true) => !input.absent,
        Ok(false) => input.read.is_none(),
        Err(_) => false,
    };
    if as_read {
        Watch::Reported(dir)
    } else {
        Watch::Unknown
    }
}

/// How `path` is now, against what `input` says the pass before read. A
/// `trusted` path is compared with the buffers only, and not with the disk.
fn check_input(
    path: &Path,
    input: &Input,
    trusted: bool,
    overlay: &Overlay,
    disk: &EncodedFileSystem,
) -> ReadSince {
    let there = || {
        overlay.contains_key(path)
            || (!trusted && {
                test_tally::count(test_tally::PASS_STAMPED);
                disk.exists(path)
            })
    };
    let listing_moved = match &input.listed {
        Some(Some(listing)) => listing.stamp.changed(),
        Some(None) => true,
        None => false,
    };
    if listing_moved || (input.absent && there()) {
        return ReadSince::Moved;
    }
    match &input.read {
        // Read from the disk, and nothing says that it changed.
        Some(Some(stamp))
            if trusted
                && stamp.hash.is_some()
                && stamp.disk.is_some()
                && !overlay.contains_key(path) =>
        {
            ReadSince::Same
        }
        Some(Some(stamp)) => read_since(path, stamp, overlay, disk),
        Some(None) if !trusted && !there() => ReadSince::Moved,
        _ => ReadSince::Same,
    }
}

/// What one file gives to a pass.
pub(crate) struct KeptFile {
    part: FilePart,
    /// The row of the file itself, and the rows of what it declares.
    symbols: Box<[Arc<SymbolRow>]>,
    /// The built-in types and member rows that the analysis of the file used. `None` for a
    /// file that uses none, so such a file keeps nothing for it.
    builtin: Option<Box<BuiltinKept>>,
    /// The usage rows of the file, when the pass collected them and the
    /// analysis made them.
    usage: Option<Arc<FileUsage>>,
}

/// The built-in uses of one file, each list sorted by id (`Semantic::builtin_uses`).
pub(crate) struct BuiltinKept {
    types: Box<[BuiltinTypeId]>,
    members: Box<[BuiltinMemberId]>,
}

impl BuiltinKept {
    /// What `uses` holds, or `None` when it holds nothing.
    fn of(uses: &oxabl_semantic::BuiltinUses) -> Option<Box<BuiltinKept>> {
        (!uses.types.is_empty() || !uses.members.is_empty()).then(|| {
            Box::new(BuiltinKept {
                types: uses.types.as_slice().into(),
                members: uses.members.as_slice().into(),
            })
        })
    }

    /// The facts of one file that its analysis must give: a list is never empty for a file that
    /// keeps the fact, each list is strictly ascending (a search reads it with a binary search),
    /// and each id is a row of the shipped catalog.
    fn check(&self, file: &Path) -> Result<(), String> {
        let catalog = Catalog::shipped();
        if self.types.is_empty() && self.members.is_empty() {
            return Err(format!(
                "`{}` keeps a built-in fact with no type and no member",
                file.display()
            ));
        }
        let types = self.types.iter().map(|id| id.index());
        let members = self.members.iter().map(|id| id.index());
        Self::check_ids(file, "type", types, catalog.type_count())?;
        Self::check_ids(file, "member", members, catalog.member_count())
    }

    fn check_ids(
        file: &Path,
        what: &str,
        ids: impl Iterator<Item = u32>,
        count: u32,
    ) -> Result<(), String> {
        let mut previous = None;
        for id in ids {
            if id >= count {
                return Err(format!(
                    "`{}` keeps the built-in {what} {id}, past the {count} of the catalog",
                    file.display()
                ));
            }
            if previous.is_some_and(|before| before >= id) {
                return Err(format!(
                    "`{}` keeps its built-in {what} ids out of order or twice around {id}",
                    file.display()
                ));
            }
            previous = Some(id);
        }
        Ok(())
    }

    fn heap_bytes(&self) -> usize {
        std::mem::size_of::<BuiltinKept>()
            + self.types.len() * std::mem::size_of::<BuiltinTypeId>()
            + self.members.len() * std::mem::size_of::<BuiltinMemberId>()
    }
}

/// The pairs (id, file) of the built-in uses of a pass, each list sorted, so a search reads the
/// files of one id with a binary search. The file is the position in [`KeptPass::files`].
#[derive(Default)]
struct BuiltinIndex {
    types: Vec<(u32, u32)>,
    members: Vec<(u32, u32)>,
}

impl BuiltinIndex {
    /// The positions of the files that hold the id `at` in `pairs`.
    fn holders(pairs: &[(u32, u32)], at: u32) -> impl Iterator<Item = u32> + '_ {
        let from = pairs.partition_point(|(id, _)| *id < at);
        pairs[from..]
            .iter()
            .take_while(move |(id, _)| *id == at)
            .map(|(_, file)| *file)
    }
}

// The size of the row of a kept file is locked: a pass keeps one for each file of
// the workspace. Raise the bound only on purpose. The check runs on 64-bit Unix
// targets only: a Windows `PathBuf` is wider (it also keeps whether its text is
// known to be UTF-8), so the row is larger there, and the Unix bound catches a
// growth of the row on both.
#[cfg(all(unix, target_pointer_width = "64"))]
const _: () = assert!(std::mem::size_of::<KeptFile>() <= 320);

/// A kept file, and what it depends on. Cheap to clone.
#[derive(Clone)]
struct Entry {
    file: Arc<KeptFile>,
    /// The inputs of its analysis and of its `SHARED` scan, as ids of
    /// [`PathTable`].
    inputs: Arc<[u32]>,
    /// The `SHARED` names the file produces; `Some` when the pass scanned it.
    shared: Option<Arc<[IndexName]>>,
}

/// For each path id, the files whose entry reads it, as places in
/// [`KeptPass::files`].
#[derive(PartialEq, Eq)]
struct Readers {
    /// Where the places of each id start in `places`, and where the last ends.
    starts: Vec<usize>,
    places: Vec<u32>,
}

impl Readers {
    fn of(paths: usize, files: &[PathBuf], entries: &HashMap<PathBuf, Entry>) -> Self {
        let mut starts = vec![0; paths + 1];
        for path in files {
            for &id in entries[path].inputs.iter() {
                starts[id as usize + 1] += 1;
            }
        }
        for id in 0..paths {
            starts[id + 1] += starts[id];
        }
        let mut next = starts.clone();
        let mut places = vec![0; starts[paths]];
        // Each file is a path of the table, whose ids are `u32`.
        for (place, path) in (0_u32..).zip(files) {
            for &id in entries[path].inputs.iter() {
                places[next[id as usize]] = place;
                next[id as usize] += 1;
            }
        }
        Readers { starts, places }
    }

    fn places(&self, id: usize) -> &[u32] {
        &self.places[self.starts[id]..self.starts[id + 1]]
    }
}

/// Every path an analysis read or looked for, by id. Paths are kept as the
/// analysis spelled them, as the buffers are matched by that spelling.
#[derive(Clone, Default)]
struct PathTable {
    paths: Vec<PathBuf>,
    ids: HashMap<PathBuf, u32>,
}

impl PathTable {
    fn id(&mut self, path: &Path) -> (u32, bool) {
        if let Some(&id) = self.ids.get(path) {
            return (id, false);
        }
        let id = u32::try_from(self.paths.len()).expect("more than u32::MAX input paths");
        self.paths.push(path.to_path_buf());
        self.ids.insert(path.to_path_buf(), id);
        (id, true)
    }
}

/// The parts of a completed pass, and what each part depends on.
pub(crate) struct KeptPass {
    /// What the pass read of the configuration it resolved.
    config: ConfigKey,
    table: Arc<PathTable>,
    /// The record of each path of `table`, by id.
    inputs: Vec<Arc<Input>>,
    /// The discovered files, in the order of discovery. A pass that keeps the
    /// list of the one before shares it.
    files: Arc<Vec<PathBuf>>,
    /// Whether the walk that produced `files` met a symbolic link below the
    /// root. Watchers do not reliably report changes behind a symlinked
    /// directory, so a list with this set is not kept across passes.
    walk_met_link: bool,
    /// The stamps of the directories of [`Watch::Reported`] paths.
    dirs: HashMap<Arc<Path>, FileStamp>,
    entries: HashMap<PathBuf, Entry>,
    /// The entries by the paths they read. `None` after a change of the file
    /// list or of the inputs of an entry; [`files_to_analyse`](Self::files_to_analyse)
    /// then makes it again.
    readers: Option<Arc<Readers>>,
    /// Whether the `SHARED` producer map was built, and so each entry has its
    /// `shared` names. When it was not, no analysis read it.
    scanned: bool,
    /// The rows of the schema tables, which only the configuration changes.
    tables: Arc<[Arc<SymbolRow>]>,
    /// The graph that the entries were joined into; `None` until the pass
    /// that made this one has joined them. The next pass starts from it.
    graph: Option<Arc<ReverseGraph>>,
    /// The built-in uses of the files, sorted by id. Made by the first search for a built-in
    /// name after the pass, and never by a pass that no such search follows.
    builtin_index: OnceLock<BuiltinIndex>,
}

/// What a join of the parts of a pass starts from: the graph of the earlier
/// pass, and the parts that changed.
struct JoinBase<'b> {
    graph: &'b ReverseGraph,
    /// The parts of the earlier pass that this pass analysed again, and those
    /// of the files that are gone.
    removed: Vec<&'b FilePart>,
    /// The files that this pass analysed.
    again: &'b [PathBuf],
}

/// A completed pass: the graph and the symbol rows, and the parts to keep.
pub(crate) struct Built {
    pub graph: Arc<ReverseGraph>,
    pub symbols: Arc<Vec<Arc<SymbolRow>>>,
    pub kept: Arc<KeptPass>,
    /// How many files the pass analysed.
    pub analysed: usize,
}

/// Everything in a [`PipelineConfig`] that an analysis reads. Two
/// configurations with the same key give the same parts.
///
/// The fields are named one by one, so a new field of the configuration is a
/// decision here, and no text of a `Debug` impl stands for a field. The
/// formatter style is left out: only the formatter reads it.
#[derive(Clone, PartialEq, Hash)]
pub(crate) struct ConfigKey {
    include_paths: Vec<PathBuf>,
    root_relative_include_paths: Vec<PathBuf>,
    lint_severities: LintSeverityMap,
    preprocessor: PreprocessorConfig,
    run_extensions: Vec<String>,
    case_insensitive_lookup: bool,
    decoding: SourceDecoding,
    root_extensions: Vec<String>,
    features: FeaturesConfig,
    schema_loaded: bool,
    schema: blake3::Hash,
    /// The catalog of .NET types, which says what a type name is.
    dotnet: Option<blake3::Hash>,
    /// The pass keeps the usage rows of each file.
    usage: bool,
}

impl ConfigKey {
    pub(crate) fn of(config: &PipelineConfig, usage: bool) -> Self {
        Self::with_schema_hash(config, usage, schema_hash(config))
    }

    /// The key of `config` with a schema hash the caller already has, so no
    /// hash of the schema is computed.
    fn with_schema_hash(config: &PipelineConfig, usage: bool, schema: blake3::Hash) -> Self {
        ConfigKey {
            include_paths: config.include_paths.clone(),
            root_relative_include_paths: config.root_relative_include_paths.clone(),
            lint_severities: config.lint_severities.clone(),
            preprocessor: config.preprocessor.clone(),
            run_extensions: config.run_extensions.clone(),
            case_insensitive_lookup: config.case_insensitive_lookup,
            decoding: config.decoding,
            root_extensions: config.root_extensions.clone(),
            features: config.features,
            schema_loaded: config.schema_loaded,
            schema,
            dotnet: config.dotnet.as_ref().map(|types| types.content_hash()),
            usage,
        }
    }
}

/// A hash of the schema (`Schema::hash_content`). A schema
/// that was parsed and one that was read from the cache give the same hash.
fn schema_hash(config: &PipelineConfig) -> blake3::Hash {
    oxabl_common::test_tally::count("daemon.schema-hash");
    let mut hashing = BufferedBlake3::new();
    config.schema.hash_content(&mut hashing);
    hashing.digest()
}

/// A [`std::hash::Hasher`] that feeds BLAKE3 the bytes it is given.
///
/// `Hash` writes a field at a time. BLAKE3 takes a block at a time, and a write
/// of a few bytes to it costs more than the bytes do, so the writes wait in a
/// buffer and go in blocks. The digest is that of the bytes in one write.
struct BufferedBlake3 {
    hasher: blake3::Hasher,
    pending: Vec<u8>,
}

impl BufferedBlake3 {
    const BLOCK: usize = 16 * 1024;

    fn new() -> Self {
        BufferedBlake3 {
            hasher: blake3::Hasher::new(),
            pending: Vec::with_capacity(Self::BLOCK),
        }
    }

    fn digest(&self) -> blake3::Hash {
        let mut hasher = self.hasher.clone();
        hasher.update(&self.pending);
        hasher.finalize()
    }
}

impl std::hash::Hasher for BufferedBlake3 {
    fn write(&mut self, bytes: &[u8]) {
        if self.pending.len() + bytes.len() > Self::BLOCK {
            self.hasher.update(&self.pending);
            self.pending.clear();
        }
        if bytes.len() > Self::BLOCK {
            self.hasher.update(bytes);
        } else {
            self.pending.extend_from_slice(bytes);
        }
    }

    fn finish(&self) -> u64 {
        u64::from_le_bytes(self.digest().as_bytes()[..8].try_into().expect("32 bytes"))
    }
}

/// The usage rows of a pass, and the files that gave none with a reason.
pub(crate) type UsageInputs = (Vec<Arc<FileUsage>>, Vec<(PathBuf, String)>);

/// What the inspection of one analysis keeps: the symbol rows of the file, and
/// its usage rows when the pass collects them.
#[derive(Default)]
pub(crate) struct Inspected {
    pub symbols: Vec<SymbolRow>,
    pub usage: Option<Arc<FileUsage>>,
}

/// The inspection of each analysis.
pub(crate) type Collect<'c> =
    &'c (dyn Fn(&Path, &Expansion, &LintResult, &dyn FileSystem) -> Inspected + Sync);

/// What a pass needs besides its files.
pub(crate) struct PassContext<'c> {
    /// The workspace root, when a client watches its files.
    pub watched_root: Option<&'c Path>,
    /// The names of the files that changed since the pass before, when the
    /// pass can trust the watch for the others.
    pub quiet: Option<&'c [OsString]>,
    pub config: &'c PipelineConfig,
    pub fs: &'c PassFileSystem,
    pub jobs: usize,
    pub collect: Collect<'c>,
    /// Whether the analyses keep the usage rows of their files.
    pub usage: bool,
    pub progress: &'c WorkspaceProgress,
}

/// What each file's `SHARED` scan found and read, kept by the scan of a map
/// that an analysis asked for.
type ScanSink = Mutex<HashMap<PathBuf, (Vec<IndexName>, Observations)>>;

/// What the analysis of one file gives: its part, what the inspection keeps, its built-in uses
/// and what it observed.
type Analysed = (FilePart, Inspected, Option<Box<BuiltinKept>>, Observations);

/// The `SHARED` names each file of a list produces, with what each scan read.
type Scans = Vec<(Vec<IndexName>, Observations)>;

/// The `SHARED` producers an analysis reads.
enum Producers<'p> {
    /// A map that was built, from the kept scans.
    Known(&'p SharedProducers),
    /// A map built on the first question of any analysis, and never when none
    /// asks.
    Lazy(&'p DeferredProducers),
}

impl PassContext<'_> {
    /// The `SHARED` names each of `files` produces, with what each scan
    /// observed. The same answer as [`SharedProducers::build_parallel`].
    fn scan_shared(&self, files: &[PathBuf]) -> Scans {
        let run = LintPipeline::new(self.config, self.fs);
        let includes = run.index_includes();
        parallel(files, self.jobs, |path| scan_observed(path, &includes))
    }

    /// A map of the `SHARED` producers of `files` that its first question
    /// builds, and the sink that then holds what each scan read.
    fn lazy_producers(&self, files: &[PathBuf]) -> (DeferredProducers, Arc<ScanSink>) {
        let sink = Arc::new(ScanSink::default());
        let kept = Arc::clone(&sink);
        let producers = DeferredProducers::with_scan(files, self.jobs, move |path, includes| {
            let (names, observed) = scan_observed(path, includes);
            kept.lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .insert(path.to_path_buf(), (names.clone(), observed));
            names
        });
        (producers, sink)
    }

    /// Analyse `files` with the producers of `producers`.
    fn analyse(&self, files: &[PathBuf], producers: &Producers<'_>) -> Vec<Analysed> {
        let fs: &dyn FileSystem = self.fs;
        // One set of facts for the pass: a file that many analyses reach is
        // indexed once, by the first thread that reaches it, and not once for
        // each thread. The facts carry what their read observed, so each
        // analysis still lists the files it took them from.
        let facts = SharedFacts::default();
        ReverseGraph::analyse_parts(
            files,
            self.jobs,
            || {
                let run = LintPipeline::new(self.config, self.fs);
                let run = match producers {
                    Producers::Known(map) => run.with_shared_producers(map),
                    Producers::Lazy(map) => run.with_deferred_producers(map),
                };
                run.with_shared_facts(&facts).with_usage(self.usage)
            },
            |path, expansion, result| {
                let rows = (self.collect)(path, expansion, result, fs);
                if oxabl_common::INJECTION_ENABLED
                    && let Ok(text) = fs.read(path)
                {
                    oxabl_common::hold_if_injected_with(
                        oxabl_common::panic_sites::PASS_FILE,
                        &text,
                        || crate::stderr::log("oxabl-test: workspace pass held"),
                    );
                }
                self.progress.advance();
                let builtin = result
                    .semantic()
                    .and_then(|semantic| BuiltinKept::of(semantic.builtin_uses()));
                (rows, builtin)
            },
        )
        .into_iter()
        .map(|analysed| {
            let (inspected, builtin) = analysed.inspected.unwrap_or_default();
            (
                analysed.part,
                inspected,
                builtin,
                analysed
                    .observations
                    .map(Arc::unwrap_or_clone)
                    .unwrap_or_default(),
            )
        })
        .collect()
    }
}

/// The `SHARED` names of one file, with what the scan read.
fn scan_observed(
    path: &Path,
    includes: &oxabl_index::IncludeContext<'_>,
) -> (Vec<IndexName>, Observations) {
    let mut names = Vec::new();
    let observed = includes.fs.observe(&mut || {
        names = oxabl_index::definitions_in(path, includes);
    });
    (
        names,
        observed.map(Arc::unwrap_or_clone).unwrap_or_default(),
    )
}

/// Run `work` over `items` on `jobs` threads; the answers in `items` order.
fn parallel<I: Sync, T: Send>(items: &[I], jobs: usize, work: impl Fn(&I) -> T + Sync) -> Vec<T> {
    let jobs = jobs.clamp(1, items.len().max(1));
    if jobs == 1 {
        return items.iter().map(work).collect();
    }
    let next = AtomicUsize::new(0);
    let mut done: Vec<(usize, T)> = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..jobs)
            .map(|_| {
                let (next, work) = (&next, &work);
                oxabl_common::stack::builder()
                    .spawn_scoped(scope, move || {
                        let mut mine = Vec::new();
                        loop {
                            let at = next.fetch_add(1, Ordering::Relaxed);
                            let Some(item) = items.get(at) else { break };
                            mine.push((at, work(item)));
                        }
                        mine
                    })
                    .expect("failed to spawn an analysis thread")
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|worker| match worker.join() {
                Ok(mine) => mine,
                Err(panic) => std::panic::resume_unwind(panic),
            })
            .collect()
    });
    done.sort_unstable_by_key(|(at, _)| *at);
    done.into_iter().map(|(_, value)| value).collect()
}

/// Analyse every file of `files`.
/// The root file list handed to a pass, and whether the walk that produced it
/// met a symbolic link below the root.
#[derive(Clone)]
pub(crate) struct PassList {
    pub files: Arc<Vec<PathBuf>>,
    pub walk_met_link: bool,
}

pub(crate) fn full_pass(context: &PassContext<'_>, list: PassList) -> Built {
    let PassList {
        files,
        walk_met_link,
    } = list;
    context.progress.set_total(files.len());
    let (producers, sink) = context.lazy_producers(&files);
    let analysed = context.analyse(&files, &Producers::Lazy(&producers));
    let seen = context.fs.inner().inner().take();
    let mut kept = KeptPass::empty(ConfigKey::of(context.config, context.usage));
    kept.tables = table_symbols(context.config)
        .into_iter()
        .map(Arc::new)
        .collect();
    kept.install(&files, analysed, None, &seen);
    kept.files = files;
    kept.walk_met_link = walk_met_link;
    kept.take_lazy_scans(&sink, &seen);
    kept.mark_watched(context.watched_root);
    let analysed = kept.files.len();
    kept.finish(context.config, analysed, None)
}

impl KeptPass {
    fn empty(config: ConfigKey) -> Self {
        KeptPass {
            config,
            table: Arc::new(PathTable::default()),
            inputs: Vec::new(),
            files: Arc::new(Vec::new()),
            walk_met_link: false,
            dirs: HashMap::new(),
            entries: HashMap::new(),
            readers: None,
            scanned: false,
            tables: Arc::from([]),
            graph: None,
            builtin_index: OnceLock::new(),
        }
    }

    /// The files of the pass: the list that the next pass may keep.
    pub fn files(&self) -> &Arc<Vec<PathBuf>> {
        &self.files
    }

    /// Whether the walk that produced `files` met a symbolic link below the
    /// root.
    pub fn walk_met_link(&self) -> bool {
        self.walk_met_link
    }

    /// The files of the pass whose analysis used the built-in type `ty` or one of the member
    /// rows `members`, each once, in the order of the pass. The first call after a pass sorts the
    /// pairs of every file; a call reads only the files that hold one of the ids.
    pub fn builtin_holders(
        &self,
        ty: Option<BuiltinTypeId>,
        members: &[BuiltinMemberId],
    ) -> Vec<PathBuf> {
        let index = self.builtin_index.get_or_init(|| self.make_builtin_index());
        let mut at: Vec<u32> = ty
            .into_iter()
            .flat_map(|ty| BuiltinIndex::holders(&index.types, ty.index()))
            .collect();
        for row in members {
            at.extend(BuiltinIndex::holders(&index.members, row.index()));
        }
        at.sort_unstable();
        at.dedup();
        at.into_iter()
            .map(|file| self.files[file as usize].clone())
            .collect()
    }

    /// The pairs (id, file) of every kept file, sorted.
    fn make_builtin_index(&self) -> BuiltinIndex {
        let mut index = BuiltinIndex::default();
        for (at, path) in (0u32..).zip(self.files.iter()) {
            let kept = self
                .entries
                .get(path)
                .and_then(|entry| entry.file.builtin.as_deref());
            let Some(kept) = kept else {
                continue;
            };
            index
                .types
                .extend(kept.types.iter().map(|ty| (ty.index(), at)));
            index
                .members
                .extend(kept.members.iter().map(|row| (row.index(), at)));
        }
        index.types.sort_unstable();
        index.members.sort_unstable();
        index
    }

    /// Whether a pass over `config` can start from this one.
    pub fn same_config(&self, config: &PipelineConfig, usage: bool) -> bool {
        self.config == ConfigKey::of(config, usage)
    }

    /// [`same_config`](Self::same_config) for a configuration whose schema is
    /// known to be the one of this pass: every other field is compared and the
    /// schema is not hashed. For an assertion on the pass that reuses its
    /// configuration.
    pub fn same_config_but_schema(&self, config: &PipelineConfig, usage: bool) -> bool {
        self.config == ConfigKey::with_schema_hash(config, usage, self.config.schema)
    }

    /// Whether the pass kept the usage rows of its files.
    pub fn keeps_usage(&self) -> bool {
        self.config.usage
    }

    /// The usage rows of the files of the pass, in the order of its files, and
    /// the files that gave none with the reason. `None` when the pass kept no
    /// usage rows. A file with no rows is never counted as a file with no use.
    pub fn usage_inputs(&self) -> Option<UsageInputs> {
        if !self.config.usage {
            return None;
        }
        let mut parts = Vec::with_capacity(self.files.len());
        let mut missing = Vec::new();
        for path in self.files.iter() {
            match self
                .entries
                .get(path)
                .and_then(|entry| entry.file.usage.as_ref())
            {
                Some(usage) => parts.push(Arc::clone(usage)),
                None => missing.push((
                    path.clone(),
                    "the analysis kept no usage for this file".to_string(),
                )),
            }
        }
        Some((parts, missing))
    }

    /// Estimated heap bytes of the kept parts and inputs.
    pub fn estimated_heap_bytes(&self) -> usize {
        let path = |p: &PathBuf| std::mem::size_of::<PathBuf>() + p.as_os_str().len();
        self.table.paths.iter().map(path).sum::<usize>() * 2
            + self.inputs.len() * std::mem::size_of::<Input>()
            + self.files.iter().map(path).sum::<usize>()
            + self
                .entries
                .iter()
                .map(|(file, entry)| {
                    path(file)
                        + std::mem::size_of::<Entry>()
                        + entry.file.part.estimated_heap_bytes()
                        + entry
                            .file
                            .builtin
                            .as_ref()
                            .map_or(0, |kept| kept.heap_bytes())
                        + entry.inputs.len() * 4
                        + entry
                            .shared
                            .as_ref()
                            .map_or(0, |names| names.len() * std::mem::size_of::<IndexName>())
                        + entry
                            .file
                            .usage
                            .as_ref()
                            .map_or(0, |usage| usage.estimated_bytes())
                        + entry
                            .file
                            .symbols
                            .iter()
                            .map(|row| {
                                std::mem::size_of::<SymbolRow>()
                                    + row.id.len()
                                    + row.name.len()
                                    + row.file.as_ref().map_or(0, String::len) * 2
                            })
                            .sum::<usize>()
                })
                .sum::<usize>()
    }

    /// The tables agree, and every id of an entry is in them. Not a check of
    /// the cut: see [`compact`](Self::compact).
    fn assert_consistent(&self) {
        assert_eq!(self.table.paths.len(), self.table.ids.len());
        assert_eq!(self.table.paths.len(), self.inputs.len());
        assert!(self.scanned || self.entries.values().all(|e| e.shared.is_none()));
    }

    pub(crate) fn table_paths(&self) -> &[PathBuf] {
        &self.table.paths
    }

    pub(crate) fn has_entry(&self, path: &Path) -> bool {
        self.entries.contains_key(path)
    }

    pub(crate) fn is_scanned(&self) -> bool {
        self.scanned
    }

    pub(crate) fn entry_reads_path(&self, dependent: &Path, target: &Path) -> bool {
        let Some(&id) = self.table.ids.get(target) else {
            return false;
        };
        let Some(entry) = self.entries.get(dependent) else {
            return false;
        };
        entry.inputs.binary_search(&id).is_ok()
    }

    /// Verify kept-path table bounds, compaction (no unreferenced/leaked ids),
    /// file-list agreement, shared-scan consistency, and reverse-graph edges.
    pub(crate) fn check_invariants(
        &self,
        graph: Option<&ReverseGraph>,
    ) -> Result<(usize, usize), String> {
        self.check_path_table()?;
        self.check_entries_and_compaction()?;
        self.check_builtin_index()?;
        if let Some(readers) = &self.readers
            && **readers != Readers::of(self.table.paths.len(), &self.files, &self.entries)
        {
            return Err("the map of readers is not that of the entries".to_owned());
        }
        if let Some(graph) = graph {
            crate::invariants::check_graph_edges_match_reads(self, graph)?;
        }
        Ok((self.files.len(), self.table.paths.len()))
    }

    fn check_path_table(&self) -> Result<(), String> {
        let count = self.table.paths.len();
        if count != self.table.ids.len() || count != self.inputs.len() {
            return Err(format!(
                "path table length mismatch: paths={count}, ids={}, inputs={}",
                self.table.ids.len(),
                self.inputs.len()
            ));
        }
        for (idx, path) in self.table.paths.iter().enumerate() {
            let expected =
                u32::try_from(idx).map_err(|_| "path table index overflow".to_owned())?;
            if self.table.ids.get(path).copied() != Some(expected) {
                return Err(format!(
                    "path table reverse lookup mismatch for `{}` at index {idx}",
                    path.display()
                ));
            }
        }
        Ok(())
    }

    fn check_entries_and_compaction(&self) -> Result<(), String> {
        let count = self.table.paths.len();
        if self.entries.len() != self.files.len() {
            return Err(format!(
                "kept entries ({}) != kept files ({})",
                self.entries.len(),
                self.files.len()
            ));
        }
        let mut seen_files = HashSet::with_capacity(self.files.len());
        let mut referenced = vec![false; count];
        for file in self.files.iter() {
            if !seen_files.insert(file) {
                return Err(format!(
                    "duplicate file in kept.files: `{}`",
                    file.display()
                ));
            }
            let Some(entry) = self.entries.get(file) else {
                return Err(format!("missing kept entry for `{}`", file.display()));
            };
            self.check_entry(file, entry, &mut referenced)?;
        }
        if let Some(leaked) = referenced.iter().position(|used| !used) {
            return Err(format!(
                "unreferenced leaked path in kept path table: `{}` (id {leaked})",
                self.table.paths[leaked].display()
            ));
        }
        Ok(())
    }

    fn check_entry(
        &self,
        file: &Path,
        entry: &Entry,
        referenced: &mut [bool],
    ) -> Result<(), String> {
        if self.scanned && entry.shared.is_none() {
            return Err(format!(
                "kept.scanned is true but `{}` has no shared scan",
                file.display()
            ));
        }
        if !self.scanned && entry.shared.is_some() {
            return Err(format!(
                "kept.scanned is false but `{}` has a shared scan",
                file.display()
            ));
        }
        let mut prev: Option<u32> = None;
        for &id in entry.inputs.iter() {
            let idx = usize::try_from(id).map_err(|_| "input id overflow".to_owned())?;
            if idx >= referenced.len() {
                return Err(format!(
                    "entry `{}` references out-of-bounds path id {id} (len {})",
                    file.display(),
                    referenced.len()
                ));
            }
            if prev.is_some_and(|p| p >= id) {
                return Err(format!(
                    "entry `{}` inputs are not strictly sorted/deduped around id {id}",
                    file.display()
                ));
            }
            prev = Some(id);
            referenced[idx] = true;
        }
        if !self.entry_reads_path(file, file) {
            return Err(format!(
                "entry `{}` does not record itself as an input",
                file.display()
            ));
        }
        if let Some(builtin) = entry.file.builtin.as_deref() {
            builtin.check(file)?;
        }
        Ok(())
    }

    /// The pairs (id, file) of the built-in index that a search built, when one was built: each
    /// pair names a kept file that holds the id, and the pairs are the facts of the kept files
    /// and no others.
    fn check_builtin_index(&self) -> Result<(), String> {
        let Some(index) = self.builtin_index.get() else {
            return Ok(());
        };
        let mut types = 0;
        let mut members = 0;
        for path in self.files.iter() {
            if let Some(kept) = self
                .entries
                .get(path)
                .and_then(|e| e.file.builtin.as_deref())
            {
                types += kept.types.len();
                members += kept.members.len();
            }
        }
        if index.types.len() != types || index.members.len() != members {
            return Err(format!(
                "the built-in index holds {} type pairs and {} member pairs, the kept facts {types} and {members}",
                index.types.len(),
                index.members.len()
            ));
        }
        let holds = |at: u32, id: u32, member: bool| -> bool {
            let Some(kept) = self
                .files
                .get(at as usize)
                .and_then(|path| self.entries.get(path))
                .and_then(|entry| entry.file.builtin.as_deref())
            else {
                return false;
            };
            if member {
                kept.members.iter().any(|row| row.index() == id)
            } else {
                kept.types.iter().any(|ty| ty.index() == id)
            }
        };
        for (member, pairs) in [(false, &index.types), (true, &index.members)] {
            if !pairs.is_sorted() {
                return Err("the built-in index is not sorted".to_owned());
            }
            if let Some((id, at)) = pairs.iter().find(|(id, at)| !holds(*at, *id, member)) {
                return Err(format!(
                    "the built-in index pairs the id {id} with the file {at}, which does not keep it"
                ));
            }
        }
        Ok(())
    }

    /// The built-in facts of the kept files, in the order of the pass: the file, then the
    /// sorted type ids and the sorted member rows that its analysis used.
    pub(crate) fn builtin_facts(&self) -> Vec<(PathBuf, Vec<u32>, Vec<u32>)> {
        self.files
            .iter()
            .filter_map(|path| {
                let kept = self.entries.get(path)?.file.builtin.as_deref()?;
                Some((
                    path.clone(),
                    kept.types.iter().map(|ty| ty.index()).collect(),
                    kept.members.iter().map(|row| row.index()).collect(),
                ))
            })
            .collect()
    }

    /// The id of `path`, added when it is new.
    fn id(&mut self, path: &Path) -> u32 {
        if let Some(&id) = self.table.ids.get(path) {
            return id;
        }
        let (id, _) = Arc::make_mut(&mut self.table).id(path);
        self.inputs.push(Arc::new(Input::default()));
        id
    }

    /// The record of `id`, to change.
    fn input_mut(&mut self, id: u32) -> &mut Input {
        Arc::make_mut(&mut self.inputs[id as usize])
    }

    /// Record what the analysis of `file` observed, and give its input ids.
    ///
    /// A record that is kept stays: a path that two analyses read differently
    /// (a write during the pass) keeps the first hash, and the next pass
    /// analyses every file that read it again. The records of the paths that
    /// changed before this pass were cleared by the caller, and the records of
    /// the paths that no kept file reads were cut: see
    /// [`compact`](Self::compact).
    fn absorb<'o>(
        &mut self,
        file: &Path,
        observed: impl IntoIterator<Item = &'o Observations>,
        seen: &Seen,
    ) -> Vec<u32> {
        let mut ids = Vec::new();
        let read = |kept: &mut KeptPass, ids: &mut Vec<u32>, path: &Path| {
            let id = kept.id(path);
            ids.push(id);
            let record = match (&kept.inputs[id as usize].read, seen.read.get(path)) {
                (Some(Some(_)), _) | (Some(None), None) => return,
                (_, Some(stamp)) => Some(Some(stamp.clone())),
                (None, None) => Some(None),
            };
            kept.input_mut(id).read = record;
        };
        // The file itself, also when an analysis did not observe its read.
        read(self, &mut ids, file);
        for observations in observed {
            for path in observations.read() {
                read(self, &mut ids, path);
            }
            for path in observations.absent() {
                let id = self.id(path);
                ids.push(id);
                if !self.inputs[id as usize].absent {
                    self.input_mut(id).absent = true;
                }
            }
            for path in observations.listed() {
                let id = self.id(path);
                ids.push(id);
                if self.inputs[id as usize].listed.is_none() {
                    // The stamp from when the directory was listed.
                    self.input_mut(id).listed = Some(seen.listed.get(path).cloned());
                }
            }
        }
        ids.sort_unstable();
        ids.dedup();
        ids
    }

    /// Keep what the scan of the `SHARED` producers read, when an analysis
    /// built the map: the names of each file, and its scan inputs in the
    /// inputs of its entry.
    fn take_lazy_scans(&mut self, sink: &ScanSink, seen: &Seen) {
        let scans = std::mem::take(&mut *sink.lock().unwrap_or_else(|p| p.into_inner()));
        if scans.is_empty() {
            return;
        }
        self.scanned = true;
        self.readers = None;
        let files = Arc::clone(&self.files);
        for path in files.iter() {
            let (names, observed) = scans.get(path).expect("the scan covers every file");
            let scan_ids = self.absorb(path, [observed], seen);
            let entry = self.entries.get_mut(path).expect("every file has an entry");
            let mut ids = entry.inputs.to_vec();
            ids.extend(scan_ids);
            ids.sort_unstable();
            ids.dedup();
            entry.inputs = ids.into();
            entry.shared = Some(names.as_slice().into());
        }
    }

    /// Cut the table to the ids that an entry reads, and number them again.
    ///
    /// The records of the other paths are dropped: nothing checks them, so a
    /// later file that read such a path again would take the hash of text that
    /// is gone as the hash of what it read. Dropping them also bounds the
    /// table by the inputs of the kept files, and not by every path that an
    /// edit read in the whole session.
    fn compact(&mut self) {
        let count = self.table.paths.len();
        let mut live = vec![false; count];
        for entry in self.entries.values() {
            for &id in entry.inputs.iter() {
                assert!(
                    (id as usize) < count,
                    "an entry reads an id outside the table"
                );
                live[id as usize] = true;
            }
        }
        if live.iter().all(|&is_live| is_live) {
            self.assert_consistent();
            return;
        }
        let mut renumbered = vec![u32::MAX; count];
        let mut table = PathTable::default();
        let mut inputs = Vec::new();
        for (id, _) in live.iter().enumerate().filter(|(_, is_live)| **is_live) {
            let (new, _) = table.id(&self.table.paths[id]);
            renumbered[id] = new;
            inputs.push(Arc::clone(&self.inputs[id]));
        }
        for entry in self.entries.values_mut() {
            let ids: Vec<u32> = entry
                .inputs
                .iter()
                .map(|&id| renumbered[id as usize])
                .collect();
            entry.inputs = ids.into();
        }
        self.table = Arc::new(table);
        self.inputs = inputs;
        self.readers = None;
        self.assert_consistent();
    }

    /// A pass that starts from this one over `files`: the entries of the files
    /// that are still there, and a table cut to what they read.
    fn start(&self, files: &Arc<Vec<PathBuf>>) -> KeptPass {
        // The list of this pass: every file of it is still there.
        let current: Option<HashSet<&PathBuf>> =
            (!Arc::ptr_eq(files, &self.files)).then(|| files.iter().collect());
        debug_assert!(
            current.is_some() || self.entries.len() == files.len(),
            "a kept list has an entry for each of its files"
        );
        let mut kept = KeptPass {
            config: self.config.clone(),
            table: Arc::clone(&self.table),
            inputs: self.inputs.clone(),
            files: Arc::new(Vec::new()),
            walk_met_link: false,
            dirs: self.dirs.clone(),
            entries: self
                .entries
                .iter()
                .filter(|(path, _)| {
                    current
                        .as_ref()
                        .is_none_or(|current| current.contains(path))
                })
                .map(|(path, entry)| (path.clone(), entry.clone()))
                .collect(),
            readers: self.readers.clone().filter(|_| current.is_none()),
            scanned: self.scanned,
            tables: Arc::clone(&self.tables),
            graph: None,
            builtin_index: OnceLock::new(),
        };
        kept.compact();
        kept
    }

    /// Join the kept parts into the graph and the symbol rows.
    fn finish(
        mut self,
        config: &PipelineConfig,
        analysed: usize,
        base: Option<JoinBase<'_>>,
    ) -> Built {
        self.compact();
        let fs = config.file_system();
        let run = LintPipeline::new(config, &fs);
        let parts: Vec<&FilePart> = self
            .files
            .iter()
            .map(|path| &self.entries[path].file.part)
            .collect();
        let graph = match base {
            Some(base) => {
                let added: Vec<&FilePart> = base
                    .again
                    .iter()
                    .map(|path| &self.entries[path].file.part)
                    .collect();
                ReverseGraph::updated(base.graph, &run, &self.files, &parts, &base.removed, &added)
            }
            None => ReverseGraph::from_parts(&run, &self.files, parts.iter().copied()),
        };
        drop(parts);
        let graph = Arc::new(graph);
        self.graph = Some(Arc::clone(&graph));
        let mut symbols: Vec<Arc<SymbolRow>> = self
            .files
            .iter()
            .flat_map(|path| self.entries[path].file.symbols.iter().cloned())
            .chain(self.tables.iter().cloned())
            .collect();
        symbols.sort_by(|left, right| left.id.cmp(&right.id));
        symbols.dedup_by(|left, right| left.id == right.id);
        Built {
            graph,
            symbols: Arc::new(symbols),
            kept: Arc::new(self),
            analysed,
        }
    }

    /// Whether every path whose text or existence differs between the
    /// buffers `from`, which the pass read through, and the buffers `now`
    /// reads the same now as the pass read it. A path that the pass read from
    /// a buffer that is closed now counts as different, as its disk text is
    /// not read here.
    pub fn reads_same(&self, from: &OverlayHashes, now: &Overlay) -> bool {
        let moved = from
            .keys()
            .filter(|path| !now.contains_key(*path))
            .map(|path| (path, None))
            .chain(now.iter().filter_map(|(path, text)| {
                let hash = blake3::hash(text.as_bytes());
                (from.get(path) != Some(&hash)).then_some((path, Some(hash)))
            }));
        for (path, hash) in moved {
            let Some(&id) = self.table.ids.get(path) else {
                continue;
            };
            let input = &self.inputs[id as usize];
            let Some(hash) = hash else {
                return false;
            };
            let read_other = matches!(&input.read, Some(Some(stamp)) if stamp.hash != Some(hash));
            if read_other || input.absent {
                return false;
            }
        }
        true
    }

    /// The content hash of the text that the pass read at `path`, or `None`
    /// when no kept analysis read its text.
    pub fn read_hash(&self, path: &Path) -> Option<blake3::Hash> {
        let &id = self.table.ids.get(path)?;
        match &self.inputs[id as usize].read {
            Some(Some(stamp)) => stamp.hash,
            _ => None,
        }
    }

    /// How many paths that the pass looked for and did not find are on disk
    /// now.
    pub fn appeared_paths(&self) -> u32 {
        let appeared = self
            .inputs
            .iter()
            .zip(&self.table.paths)
            .filter(|(input, path)| input.absent && path.exists())
            .count();
        u32::try_from(appeared).unwrap_or(u32::MAX)
    }

    /// The ids whose file is not as the pass read it. The table holds only the
    /// ids that an entry reads. An id whose text changed and whose token hash
    /// did not is not changed: it is in [`Changes::token_equal`], and its
    /// record now holds the new text.
    fn changed_inputs(
        &mut self,
        overlay: &Overlay,
        disk: &EncodedFileSystem,
        quiet: Option<&[OsString]>,
        jobs: usize,
    ) -> Changes {
        let mut changed = vec![false; self.inputs.len()];
        let mut token_equal = vec![false; self.inputs.len()];
        let mut touched = Vec::new();
        let mut retokened = Vec::new();
        let quiet = self.begin_quiet(quiet);
        let mut unwatched = Vec::new();
        let ids: Vec<usize> = (0..self.inputs.len()).collect();
        let checked = parallel(&ids, jobs, |&id| {
            let path = &self.table.paths[id];
            let input = &self.inputs[id];
            let trusted = quiet
                .as_ref()
                .is_some_and(|quiet| input.trusted(path, quiet));
            let watch_is_old = input.watch_is_old(path, quiet.as_ref());
            (
                watch_is_old,
                check_input(path, input, trusted, overlay, disk),
            )
        });
        for ((id, moved), (watch_is_old, since)) in changed.iter_mut().enumerate().zip(checked) {
            if watch_is_old {
                unwatched.push(id);
            }
            match since {
                ReadSince::Same => {}
                ReadSince::Touched(now) => touched.push((id, now)),
                ReadSince::TokenEqual(now) => {
                    token_equal[id] = true;
                    retokened.push((id, now));
                }
                ReadSince::Moved => *moved = true,
            }
        }
        for id in unwatched {
            Arc::make_mut(&mut self.inputs[id]).watch = Watch::Unknown;
        }
        // A file that was written with the same text reads from its new stamp.
        for (id, now) in touched {
            if let Some(Some(stamp)) = &mut self.input_mut(id as u32).read {
                stamp.disk = Some(now);
            }
        }
        // A file with the same tokens reads from its new text: a part kept on
        // it holds for that text. One that also changed otherwise is cleared
        // after the analyses (`clear_moved`).
        for (id, now) in retokened {
            if let Some(Some(stamp)) = &mut Arc::make_mut(&mut self.inputs[id]).read {
                *stamp = now;
            }
        }
        for (moved, equal) in changed.iter().zip(token_equal.iter_mut()) {
            *equal &= !moved;
        }
        Changes {
            changed,
            token_equal,
        }
    }

    /// Stamp the directories of a pass that trusts the watch, and forget those
    /// that changed: [`mark_watched`](Self::mark_watched) stamps them again.
    fn begin_quiet<'c>(&mut self, names: Option<&'c [OsString]>) -> Option<Quiet<'c>> {
        let Some(names) = names else {
            self.dirs.clear();
            return None;
        };
        let dirs: HashSet<Arc<Path>> = self
            .dirs
            .iter()
            .filter(|(_, stamp)| {
                test_tally::count(test_tally::PASS_DIR_STAMPED);
                stamp.changed()
            })
            .map(|(dir, _)| Arc::clone(dir))
            .collect();
        self.dirs.retain(|dir, _| !dirs.contains(dir));
        Some(Quiet { names, dirs })
    }

    /// Ask the watch of `root` about each record that has no answer.
    fn mark_watched(&mut self, root: Option<&Path>) {
        let Some(root) = root else {
            return;
        };
        for (input, path) in self.inputs.iter_mut().zip(&self.table.paths) {
            if !matches!(input.watch, Watch::Unknown) {
                continue;
            }
            let watch = watch_of(root, path, input, &mut self.dirs);
            if !matches!(watch, Watch::Unknown) {
                Arc::make_mut(input).watch = watch;
            }
        }
    }

    /// The stamp that the pass before the read of `path` took, for a path that
    /// this pass did not have to look at.
    pub(crate) fn trusted_stamp(&self, path: &Path, changed: &[OsString]) -> Option<FileStamp> {
        let &id = self.table.ids.get(path)?;
        let input = &self.inputs[id as usize];
        let reported = matches!(input.watch, Watch::Reported(_)) && !names_file(changed, path);
        match &input.read {
            Some(Some(stamp)) if reported => stamp.disk.clone(),
            _ => None,
        }
    }

    /// Clear the record of each path that changed: the analyses of this pass
    /// record it again.
    fn clear_moved(&mut self, changed: &[bool]) {
        for (id, _) in changed.iter().enumerate().filter(|(_, moved)| **moved) {
            self.inputs[id] = Arc::new(Input::default());
        }
    }

    /// The files to analyse: the new ones, the ones that read a path that
    /// changed, and the ones that read a path whose tokens did not change when
    /// that path is the file itself or [`keeps`](Self::keeps) says no.
    ///
    /// With `same_files`, `files` is the list of the pass before, so no file is
    /// new and only the readers of a changed path are checked.
    fn files_to_analyse(
        &mut self,
        files: &[PathBuf],
        same_files: bool,
        changes: &Changes,
        preprocessor: &PreprocessorConfig,
    ) -> Vec<PathBuf> {
        let any_token_equal = changes.token_equal.contains(&true);
        let neutral = any_token_equal && environment_is_neutral(preprocessor);
        let candidates: Vec<&PathBuf> = if same_files {
            let (paths, entries) = (self.table.paths.len(), &self.entries);
            let readers = self
                .readers
                .get_or_insert_with(|| Arc::new(Readers::of(paths, files, entries)));
            let mut places: Vec<u32> = (0..paths)
                .filter(|&id| changes.changed[id] || changes.token_equal[id])
                .flat_map(|id| readers.places(id).iter().copied())
                .collect();
            places.sort_unstable();
            places.dedup();
            places.iter().map(|&at| &files[at as usize]).collect()
        } else {
            files.iter().collect()
        };
        candidates
            .into_iter()
            .filter(|path| {
                test_tally::count(test_tally::PASS_CHECKED);
                let Some(entry) = self.entries.get(*path) else {
                    return true;
                };
                if entry.inputs.iter().any(|&id| changes.changed[id as usize]) {
                    return true;
                }
                if !any_token_equal
                    || !entry
                        .inputs
                        .iter()
                        .any(|&id| changes.token_equal[id as usize])
                {
                    return false;
                }
                !neutral || !self.keeps(path, entry, &changes.token_equal)
            })
            .cloned()
            .collect()
    }

    /// Whether the part of `file`, which read a path whose text changed and
    /// whose token hash did not, holds for the new text:
    ///
    /// - `file` is not one of those paths: the edited file is analysed again;
    /// - every file it read has a token hash, as a file with none could make
    ///   the text around a dropped comment read differently (a define with an
    ///   open quote), and has a path that `{&FILE-NAME}` gives as neutral text;
    /// - none of its rows holds a place in such a path. The edges and the
    ///   symbol rows hold places in the bytes of `file` itself, and the usage
    ///   rows name the include of each place they hold.
    fn keeps(&self, file: &Path, entry: &Entry, token_equal: &[bool]) -> bool {
        let usage_files = entry.file.usage.as_ref().map_or(&[][..], |u| &u.files[..]);
        for &id in entry.inputs.iter() {
            let path = &self.table.paths[id as usize];
            if let Some(Some(stamp)) = &self.inputs[id as usize].read
                && (stamp.tokens.is_none() || !path.to_str().is_some_and(path_is_neutral))
            {
                return false;
            }
            if !token_equal[id as usize] {
                continue;
            }
            if path == file {
                return false;
            }
            if !usage_files.is_empty() && usage_files.contains(&normalize_lexically(path)) {
                return false;
            }
        }
        true
    }

    /// Keep the files of `again` that were analysed, with `scans` (the scan of
    /// each) when the `SHARED` producers were known.
    fn install(
        &mut self,
        again: &[PathBuf],
        analysed: Vec<Analysed>,
        scans: Option<Scans>,
        seen: &Seen,
    ) {
        let mut scans = scans.map(Vec::into_iter);
        for (path, (part, inspected, builtin, observed)) in again.iter().zip(analysed) {
            let Inspected { symbols, usage } = inspected;
            let scan = scans.as_mut().and_then(Iterator::next);
            let (ids, shared) = match &scan {
                Some((names, scan_observed)) => (
                    self.absorb(path, [&observed, scan_observed], seen),
                    Some(Arc::from(names.as_slice())),
                ),
                None => (self.absorb(path, [&observed], seen), None),
            };
            if self
                .entries
                .get(path)
                .is_none_or(|entry| *entry.inputs != *ids)
            {
                self.readers = None;
            }
            let symbols = file_symbols(std::slice::from_ref(path))
                .into_iter()
                .chain(symbols)
                .map(Arc::new)
                .collect();
            self.entries.insert(
                path.clone(),
                Entry {
                    file: Arc::new(KeptFile {
                        part,
                        symbols,
                        builtin,
                        usage,
                    }),
                    inputs: ids.into(),
                    shared,
                },
            );
        }
    }
}

/// Which inputs of the kept parts changed, by id of [`PathTable`].
struct Changes {
    /// The text, the existence or the listing is not what the pass read.
    changed: Vec<bool>,
    /// The text is other text with the same token hash, and nothing else
    /// changed.
    token_equal: Vec<bool>,
}

/// How the text at a path compares with what a pass read there.
enum ReadSince {
    Same,
    /// The same text, written since: the stamp to read from now on.
    Touched(FileStamp),
    /// Other text with the same token hash: the record to read from now on.
    TokenEqual(ReadStamp),
    Moved,
}

fn read_since(
    path: &Path,
    stamp: &ReadStamp,
    overlay: &Overlay,
    disk: &EncodedFileSystem,
) -> ReadSince {
    let moved = |text: &str| Some(blake3::hash(text.as_bytes())) != stamp.hash;
    // Other text: the record of it when its tokens are those of the text the
    // pass read.
    let retokened = |text: &str, disk: Option<FileStamp>| {
        let tokens = stamp.tokens.and_then(|_| tokens_of(text));
        if tokens.is_none() || tokens != stamp.tokens {
            return ReadSince::Moved;
        }
        ReadSince::TokenEqual(ReadStamp {
            hash: Some(blake3::hash(text.as_bytes())),
            tokens,
            disk,
        })
    };
    match overlay.get(path) {
        _ if stamp.hash.is_none() => ReadSince::Moved,
        Some(text) if moved(text) => retokened(text, None),
        Some(_) => ReadSince::Same,
        None if stamp.disk.as_ref().is_some_and(|disk| !disk.changed()) => ReadSince::Same,
        None => {
            let now = FileStamp::capture(path.to_path_buf());
            match disk.read(path) {
                Ok(text) if !moved(&text) => ReadSince::Touched(now),
                Ok(text) => retokened(&text, Some(now)),
                Err(_) => ReadSince::Moved,
            }
        }
    }
}

/// What [`incremental_pass`] gives.
pub(crate) enum Refreshed {
    /// No file changed: the graph and the symbol rows of the earlier pass
    /// stay right. The kept parts now hold the newer stamps and buffers.
    Same(Arc<KeptPass>),
    /// The changed files were analysed again.
    Built(Built),
    /// The `SHARED` producers are not the same: the pass must be full.
    Full,
}

/// Start from `previous` and analyse only what changed.
/// Drop any file from a kept list that moved and no longer exists in either
/// `overlay` or `disk`. When a watching client misses a delete, this heals
/// the list on the next pass instead of leaving a phantom symbol row and an
/// unanalysed count.
fn drop_missing_from_kept_list(
    files: &mut Arc<Vec<PathBuf>>,
    kept: &mut KeptPass,
    again: &mut Vec<PathBuf>,
    overlay: &Overlay,
    disk: &EncodedFileSystem,
) {
    let gone: HashSet<PathBuf> = again
        .iter()
        .filter(|path| !overlay.contains_key(*path) && !disk.exists(path))
        .cloned()
        .collect();
    if gone.is_empty() {
        return;
    }
    let remaining: Vec<PathBuf> = files
        .iter()
        .filter(|path| !gone.contains(*path))
        .cloned()
        .collect();
    *files = Arc::new(remaining);
    kept.readers = None;
    for path in &gone {
        kept.entries.remove(path);
    }
    again.retain(|path| !gone.contains(path));
}

pub(crate) fn incremental_pass(
    context: &PassContext<'_>,
    previous: &KeptPass,
    list: PassList,
    overlay: &Overlay,
    disk: &EncodedFileSystem,
) -> Refreshed {
    let PassList {
        mut files,
        walk_met_link,
    } = list;
    let mut kept = previous.start(&files);
    // A pass that was read from the store has no graph. Each of its inputs is
    // read and hashed, which is too slow for one thread.
    let loaded = previous.graph.is_none();
    let jobs = if loaded { context.jobs } else { 1 };
    let changes = kept.changed_inputs(overlay, disk, context.quiet, jobs);
    let same_files = Arc::ptr_eq(&files, &previous.files);
    let preprocessor = &context.config.preprocessor;
    let mut again = kept.files_to_analyse(&files, same_files, &changes, preprocessor);
    if same_files {
        drop_missing_from_kept_list(&mut files, &mut kept, &mut again, overlay, disk);
    }
    let same_list = Arc::ptr_eq(&files, &previous.files) || files == previous.files;
    if again.is_empty() && same_list && !loaded {
        kept.files = files;
        kept.walk_met_link = walk_met_link;
        kept.graph = previous.graph.clone();
        kept.mark_watched(context.watched_root);
        return Refreshed::Same(Arc::new(kept));
    }
    context.progress.set_total(again.len());
    let (analysed, scans, sink) = if previous.scanned {
        let Some((producers, scans)) = known_producers(context, previous, &files, &again) else {
            return Refreshed::Full;
        };
        let analysed = context.analyse(&again, &Producers::Known(&producers));
        (analysed, Some(scans), None)
    } else {
        // No analysis of the earlier pass read the map, so no kept part
        // depends on it.
        let (producers, sink) = context.lazy_producers(&files);
        let analysed = context.analyse(&again, &Producers::Lazy(&producers));
        (analysed, None, Some(sink))
    };
    kept.clear_moved(&changes.changed);
    let seen = context.fs.inner().inner().take();
    kept.install(&again, analysed, scans, &seen);
    kept.files = files;
    kept.walk_met_link = walk_met_link;
    if let Some(sink) = sink {
        kept.take_lazy_scans(&sink, &seen);
    }
    kept.mark_watched(context.watched_root);
    let analysed_again: HashSet<&PathBuf> = again.iter().collect();
    let removed: Vec<&FilePart> = previous
        .entries
        .iter()
        .filter(|(path, _)| !kept.entries.contains_key(*path) || analysed_again.contains(path))
        .map(|(_, entry)| &entry.file.part)
        .collect();
    let base = previous.graph.as_deref().map(|graph| JoinBase {
        graph,
        removed,
        again: &again,
    });
    Refreshed::Built(kept.finish(context.config, again.len(), base))
}

/// The map of `SHARED` producers over `files` after a scan of `again`, with
/// the scans; `None` when it is not the map of `previous`.
fn known_producers(
    context: &PassContext<'_>,
    previous: &KeptPass,
    files: &[PathBuf],
    again: &[PathBuf],
) -> Option<(SharedProducers, Scans)> {
    let scans = context.scan_shared(again);
    let mut names: HashMap<&PathBuf, &[IndexName]> = HashMap::new();
    for path in files {
        if let Some(shared) = previous.entries.get(path).and_then(|e| e.shared.as_deref()) {
            names.insert(path, shared);
        }
    }
    for (path, (scanned, _)) in again.iter().zip(&scans) {
        names.insert(path, scanned);
    }
    let shared_of = |path: &PathBuf| previous.entries[path].shared.as_deref().unwrap_or(&[]);
    let before = producer_map(previous.files.iter().map(|path| (path, shared_of(path))));
    let after = producer_map(files.iter().map(|path| (path, names[path])));
    if before != after {
        return None;
    }
    let producers = SharedProducers::from_definitions(
        files
            .iter()
            .map(|path| (path.clone(), names[path].to_vec())),
    );
    Some((producers, scans))
}

/// Each `SHARED` name with the files that produce it.
fn producer_map<'p>(
    files: impl Iterator<Item = (&'p PathBuf, &'p [IndexName])>,
) -> BTreeMap<String, Vec<&'p PathBuf>> {
    let mut map: BTreeMap<String, Vec<&PathBuf>> = BTreeMap::new();
    for (path, names) in files {
        for name in names {
            map.entry(name.as_str().to_string()).or_default().push(path);
        }
    }
    for paths in map.values_mut() {
        paths.sort();
        paths.dedup();
    }
    map
}

pub(crate) fn file_symbols(files: &[PathBuf]) -> Vec<SymbolRow> {
    use oxabl_daemon_protocol::{Subject, SymbolKind};
    files
        .iter()
        .map(|path| SymbolRow {
            id: format!("file:{}", path.display()),
            name: path
                .file_stem()
                .unwrap_or_default()
                .to_string_lossy()
                .into_owned(),
            kind: SymbolKind::File,
            file: Some(path.to_string_lossy().into_owned()),
            span: None,
            subject: Subject::File {
                path: path.to_string_lossy().into_owned(),
            },
        })
        .collect()
}

pub(crate) fn table_symbols(config: &PipelineConfig) -> Vec<SymbolRow> {
    use oxabl_daemon_protocol::{Subject, SymbolKind};
    let schema = &config.schema;
    schema
        .tables()
        .map(|(id, table)| {
            let bare = table.name.to_string();
            let (key, name, database) = if schema.is_multi() {
                let database = &schema.databases()[schema.database_of(id).index()];
                (
                    schema.qualified_key(id).to_string(),
                    schema.qualified_name(id).to_string(),
                    Some(database.display_name.clone()),
                )
            } else {
                (bare.clone(), bare.clone(), None)
            };
            SymbolRow {
                id: format!("table:{key}"),
                name,
                kind: SymbolKind::Table,
                file: None,
                span: None,
                subject: Subject::Table {
                    name: bare,
                    database,
                },
            }
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_semantic::BuiltinUses;
    use oxabl_semantic::builtin::Catalog;
    use std::hash::Hasher;

    // A file that uses no built-in type keeps nothing for it: no allocation, and one pointer
    // that is null.
    #[test]
    fn a_file_with_no_built_in_use_keeps_nothing() {
        assert!(BuiltinKept::of(&BuiltinUses::default()).is_none());
        assert_eq!(
            std::mem::size_of::<Option<Box<BuiltinKept>>>(),
            std::mem::size_of::<usize>()
        );
    }

    // A file that uses some keeps the ids, 4 bytes for each.
    #[test]
    fn a_file_with_built_in_uses_keeps_four_bytes_for_each_id() {
        let catalog = Catalog::shipped();
        let types: Vec<BuiltinTypeId> = catalog.types().take(3).collect();
        let members: Vec<BuiltinMemberId> = catalog.members().take(5).collect();
        let uses = BuiltinUses {
            types: types.clone(),
            members: members.clone(),
        };
        let kept = BuiltinKept::of(&uses).expect("a file with uses keeps them");
        assert_eq!(&*kept.types, types.as_slice());
        assert_eq!(&*kept.members, members.as_slice());
        assert_eq!(
            kept.heap_bytes() - std::mem::size_of::<BuiltinKept>(),
            4 * (types.len() + members.len())
        );
    }

    // The digest does not depend on how the bytes are cut into writes: small
    // writes, a write over a block, and a write that ends on a block edge.
    #[test]
    fn the_buffered_hash_is_the_hash_of_the_bytes() {
        let bytes: Vec<u8> = (0..200_000u32).map(|n| (n % 251) as u8).collect();
        let expected = blake3::hash(&bytes);
        let cuts: [&[usize]; 4] = [
            &[1],
            &[7, 100, 5_000],
            &[BufferedBlake3::BLOCK - 1, 1, BufferedBlake3::BLOCK, 60_000],
            &[BufferedBlake3::BLOCK + 1, 3],
        ];
        for sizes in cuts {
            let mut hashing = BufferedBlake3::new();
            let mut rest = bytes.as_slice();
            for &size in sizes.iter().cycle() {
                if rest.is_empty() {
                    break;
                }
                let (now, later) = rest.split_at(size.min(rest.len()));
                hashing.write(now);
                rest = later;
            }
            assert_eq!(hashing.digest(), expected, "cuts {sizes:?}");
        }
    }
}
