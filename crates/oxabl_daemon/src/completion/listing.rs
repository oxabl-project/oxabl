//! The class listing: the classes, interfaces and enums under each include
//! path entry, for type completion. See `docs/design/completion.md`, "Types".
//!
//! Each entry is walked on a worker thread, which the first type request that
//! needs the entry starts. A request never waits for the walk: it reads the
//! listing that exists, and says that it is incomplete. A created or deleted
//! class file or folder that a client reports drops the listings it is under.
//! A changed class file is read alone and its class is patched into them. More
//! than [`MAX_PATCHED`] such reads for one event make the listings stale
//! instead: the old list is served, marked incomplete, until a new walk ends.
//! An entry outside the folders the client
//! watches is walked again after [`RELIST`], because nothing tells the daemon
//! that it changed; one under them after [`WATCHED_RELIST`], as a backstop for
//! an event that never came, and after [`RELIST`] when its walk was not whole.
//! At most one walk runs for an entry, and at most [`MAX_ENTRIES`] entries are
//! kept. A question that names more distinct entries than that lists the first
//! [`MAX_ENTRIES`] of them and says that its answer is incomplete with nothing
//! awaiting: no walk is made for the rest, and a question never removes an
//! entry that it asked for itself.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Condvar, Mutex, MutexGuard};
use std::time::{Duration, Instant};

use oxabl_pipeline::completion::{ClassCatalog, ClassHeader, ListedClasses, class_header};
use oxabl_semantic::ClassListing;
use oxabl_workspace::{Excludes, FileSystem};

/// The most class files one walk reads. A walk that meets more stops and says
/// that its list is incomplete. A file that is read and not listed counts.
pub const MAX_FILES: usize = 50_000;

/// The `[workspace.sources].exclude` patterns of a session, and the directory
/// they are relative to. A listing walks the include paths of its entries, and
/// an entry can be above the workspace root, so the root travels with the
/// patterns.
#[derive(Debug, Clone, Default)]
struct ExcludedPaths {
    root: Option<PathBuf>,
    excludes: Excludes,
}

impl ExcludedPaths {
    /// Whether the walk must not read `path`.
    fn excludes(&self, path: &Path) -> bool {
        self.root
            .as_deref()
            .is_some_and(|root| self.excludes.excludes_path(root, path))
    }
}

/// The most directories one walk reads.
const MAX_DIRECTORIES: usize = 50_000;

/// The deepest package a walk reads.
const MAX_DEPTH: usize = 32;

/// The most bytes of a class file that the header scan lexes: the header is
/// among the first statements. The whole file is read from the disk first.
const HEAD_BYTES: usize = 64 * 1024;

/// The most entries the session keeps. An entry per directory of the open
/// files (`root_relative_include_paths`) would otherwise grow without a bound.
pub const MAX_ENTRIES: usize = 64;

/// The most class files that one event of changed files reads into the
/// listings. A larger one, such as a branch switch, makes them stale, and one
/// walk on a worker thread reads the files.
pub const MAX_PATCHED: usize = 16;

/// How long the listing of an entry that no file event covers is kept.
pub const RELIST: Duration = Duration::from_secs(60);

/// How long the listing of an entry that file events cover is kept, as a
/// backstop for an event that a client never sent.
pub const WATCHED_RELIST: Duration = Duration::from_secs(600);

/// The listings of the include path entries of one session.
#[derive(Default)]
pub struct ClassListings {
    state: Arc<Mutex<State>>,
    /// Wakes the callers of [`wait_change`](ClassListings::wait_change) when a
    /// walk ends.
    changed: Arc<Condvar>,
    /// The `[workspace.sources].exclude` patterns of the session's
    /// configuration, replaced when a configuration is installed.
    exclusions: Mutex<Arc<ExcludedPaths>>,
    /// Held through a [`refresh`](ClassListings::refresh).
    refreshing: Mutex<()>,
    /// [`RELIST`] and [`WATCHED_RELIST`], unless a test sets another.
    relist: Option<(Duration, Duration)>,
}

#[derive(Default)]
struct State {
    /// Counts the walks that ended. A waiter that saw a number sleeps until it
    /// moves, so a walk that ends between a look and the wait is not missed.
    walks_ended: u64,
    /// Orders the entries by their last use.
    tick: u64,
    entries: HashMap<PathBuf, Slot>,
}

struct Slot {
    /// Where the walk and the reads of changed files read the entry.
    fs: Arc<dyn FileSystem>,
    /// Counts the events that made the listing wrong: a walk that started
    /// before the last one keeps nothing.
    generation: u64,
    used: u64,
    built: Option<Built>,
    /// A walk of this entry runs now. It lives as long as the slot does, so a
    /// drop never makes a second walk of the same entry.
    walking: bool,
}

/// The holds that a test build takes from the path of `entry` before its walk.
fn hold_walk(state: &Mutex<State>, entry: &Path) {
    let held = entry.to_string_lossy();
    oxabl_common::hold_if_injected_with(
        oxabl_common::panic_sites::DAEMON_CLASS_LISTING_WALK,
        &held,
        || crate::stderr::log(&format!("oxabl-test: class listing walk held {held}")),
    );
    if oxabl_common::INJECTION_ENABLED
        && lock(state)
            .entries
            .get(entry)
            .is_some_and(|slot| slot.built.is_some())
    {
        oxabl_common::hold_if_injected(
            oxabl_common::panic_sites::DAEMON_CLASS_LISTING_REWALK,
            &held,
        );
    }
}

struct Built {
    at: Instant,
    /// The walk saw r-code. No file event covers r-code (a build writes
    /// thousands of files), so such a listing is walked again after [`RELIST`]
    /// also under the watched folder.
    has_rcode: bool,
    classes: Arc<[ClassListing]>,
    complete: bool,
    /// A class file changed since the walk: the list is served as incomplete
    /// until a new walk ends.
    stale: bool,
}

impl Built {
    /// Put what `changed` says of its one file in the place of what the list
    /// held of it.
    fn patch(&mut self, changed: Changed) {
        self.complete &= changed.whole;
        let mut found = self
            .classes
            .iter()
            .enumerate()
            .filter(|(_, class)| class.name.eq_ignore_ascii_case(&changed.name));
        let at = found.next().map(|(at, _)| at);
        if found.next().is_some() {
            // Two files whose names differ only in case: a walk tells which.
            self.stale = true;
            return;
        }
        if at.map(|at| &self.classes[at]) == changed.class.as_ref() {
            return;
        }
        let mut classes = self.classes.to_vec();
        match (at, changed.class) {
            (Some(at), Some(class)) => classes[at] = class,
            (Some(at), None) => drop(classes.remove(at)),
            (None, class) => classes.extend(class),
        }
        self.classes = classes.into();
    }
}

/// What one changed class file says now.
struct Changed {
    /// The name the compiler loads the file by.
    name: String,
    class: Option<ClassListing>,
    /// False when the file cannot be read, or is cut before its header.
    whole: bool,
}

/// Read the class file `path` as a walk of `entry` does. `None` when the walk
/// does not read it.
fn read_changed(
    fs: &dyn FileSystem,
    entry: &Path,
    path: &Path,
    exclusions: &ExcludedPaths,
) -> Option<Changed> {
    let name = walked_name(entry, path, exclusions)?;
    let mut walked = Walked {
        classes: Vec::new(),
        complete: true,
        has_rcode: false,
    };
    list_class(fs, path, &name, &mut walked);
    Some(Changed {
        name,
        class: walked.classes.pop(),
        whole: walked.complete,
    })
}

/// The name under which a walk of `entry` lists the class file `path`. `None`
/// when the walk does not read the file.
fn walked_name(entry: &Path, path: &Path, exclusions: &ExcludedPaths) -> Option<String> {
    let mut parts = path.strip_prefix(entry).ok()?.iter();
    let file = parts.next_back()?.to_str()?;
    let stem = class_stem(file)?;
    if file.starts_with('.') || exclusions.excludes(path) {
        return None;
    }
    let mut directory = entry.to_path_buf();
    let mut name = String::new();
    for (depth, part) in parts.enumerate() {
        let part = part.to_str()?;
        directory.push(part);
        if depth == MAX_DEPTH || part.starts_with('.') || part.contains(['.', ' ']) {
            return None;
        }
        if exclusions.excludes(&directory) {
            return None;
        }
        name.push_str(part);
        name.push('.');
    }
    name.push_str(stem);
    Some(name)
}

/// What the entries of a question still wait for.
#[derive(Clone, Copy, Default, PartialEq, Eq, Debug)]
pub struct Awaiting {
    /// An entry has no list yet.
    pub no_list: bool,
    /// An entry has a list that a changed class file made stale.
    pub stale: bool,
}

impl Awaiting {
    /// Whether any entry waits for a walk.
    pub fn any(self) -> bool {
        self.no_list || self.stale
    }
}

/// What a walk found under one entry.
struct Walked {
    classes: Vec<ClassListing>,
    complete: bool,
    has_rcode: bool,
}

fn lock(state: &Mutex<State>) -> MutexGuard<'_, State> {
    state.lock().unwrap_or_else(|e| e.into_inner())
}

impl ClassListings {
    #[cfg(test)]
    fn with_relist(relist: Duration, watched: Duration) -> ClassListings {
        ClassListings {
            relist: Some((relist, watched)),
            ..ClassListings::default()
        }
    }

    /// Set the `[workspace.sources].exclude` patterns that every walk started
    /// from now on applies. The walks of an installed configuration that is
    /// replaced are discarded by their generation, as for any other change.
    pub fn set_excludes(&self, root: Option<PathBuf>, excludes: Excludes) {
        let mut held = self
            .exclusions
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        *held = Arc::new(ExcludedPaths { root, excludes });
    }

    fn exclusions(&self) -> Arc<ExcludedPaths> {
        Arc::clone(
            &self
                .exclusions
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner()),
        )
    }

    /// The classes of `entries`. An entry with no listing starts its walk, and
    /// so does one that went stale. `watched` is the folder whose file events
    /// the client reports.
    pub fn classes(
        &self,
        fs: &Arc<dyn FileSystem>,
        entries: &[PathBuf],
        watched: Option<&Path>,
    ) -> ListedClasses {
        self.ask(fs, entries, watched).0
    }

    /// As [`classes`](Self::classes), and which entries a walk is still making
    /// the list of ([`Awaiting`]). Such an answer is incomplete because it is
    /// not ready, and a later one may be whole. An answer that is incomplete
    /// with nothing awaiting met its bounds, and the same walk gives the same
    /// answer. A question with more than [`MAX_ENTRIES`] distinct entries is
    /// such an answer: only its first [`MAX_ENTRIES`] are listed.
    pub fn ask(
        &self,
        fs: &Arc<dyn FileSystem>,
        entries: &[PathBuf],
        watched: Option<&Path>,
    ) -> (ListedClasses, Awaiting) {
        let mut awaiting = Awaiting::default();
        let mut answer = ListedClasses {
            lists: Vec::with_capacity(entries.len()),
            complete: true,
        };
        let (relist, watched_relist) = self.relist.unwrap_or((RELIST, WATCHED_RELIST));
        let mut guard = lock(&self.state);
        let State {
            tick,
            entries: slots,
            ..
        } = &mut *guard;
        let first = *tick + 1;
        let mut distinct = 0;
        for entry in entries {
            // An entry that this question touched has `used >= first`.
            let repeated = slots.get(entry).is_some_and(|slot| slot.used >= first);
            if !repeated {
                if distinct == MAX_ENTRIES {
                    // More entries than the table keeps: a wait could never end.
                    answer.complete = false;
                    continue;
                }
                distinct += 1;
            }
            *tick += 1;
            if !slots.contains_key(entry) && !make_room(slots, first) {
                // Every kept entry has a walk running: nothing is listed for
                // this one yet.
                answer.complete = false;
                awaiting.no_list = true;
                continue;
            }
            let slot = slots.entry(entry.clone()).or_insert_with(|| Slot {
                fs: Arc::clone(fs),
                generation: 0,
                used: *tick,
                built: None,
                walking: false,
            });
            slot.used = *tick;
            let covered = watched.is_some_and(|root| entry.starts_with(root));
            let fresh = slot.built.as_ref().is_some_and(|built| {
                let limit = if covered && built.complete && !built.has_rcode {
                    watched_relist
                } else {
                    relist
                };
                !built.stale && built.at.elapsed() < limit
            });
            match &slot.built {
                Some(built) => {
                    answer.lists.push(Arc::clone(&built.classes));
                    answer.complete &= built.complete && !built.stale;
                    awaiting.stale |= built.stale;
                }
                None => {
                    answer.complete = false;
                    awaiting.no_list = true;
                }
            }
            if !fresh && !slot.walking {
                slot.walking = true;
                if !self.start(Arc::clone(fs), entry.clone(), slot.generation) {
                    slot.walking = false;
                }
            }
        }
        (answer, awaiting)
    }

    /// How many walks have ended. See [`wait_change`](Self::wait_change).
    pub fn walks_ended(&self) -> u64 {
        lock(&self.state).walks_ended
    }

    /// Block until the number of ended walks is not `seen`, or `limit` has
    /// passed. Returns the number then. Read [`walks_ended`](Self::walks_ended)
    /// before the question whose answer is waited for: a walk that ends in
    /// between makes the wait return at once.
    pub fn wait_change(&self, seen: u64, limit: Duration) -> u64 {
        let end = Instant::now() + limit;
        let mut guard = lock(&self.state);
        while guard.walks_ended == seen {
            let left = end.saturating_duration_since(Instant::now());
            if left.is_zero() {
                break;
            }
            guard = self
                .changed
                .wait_timeout(guard, left)
                .unwrap_or_else(|e| e.into_inner())
                .0;
        }
        guard.walks_ended
    }

    /// Whether a walk runs for some entry of `entries`. An entry that is not
    /// kept has none: a new question starts it again.
    pub fn walking(&self, entries: &[PathBuf]) -> bool {
        let guard = lock(&self.state);
        entries
            .iter()
            .any(|entry| guard.entries.get(entry).is_some_and(|slot| slot.walking))
    }

    /// Start the walk of `entry`. It walks again while an event made its
    /// result wrong, so the entry has one walk at a time.
    fn start(&self, fs: Arc<dyn FileSystem>, entry: PathBuf, mut generation: u64) -> bool {
        let state = Arc::clone(&self.state);
        let changed = Arc::clone(&self.changed);
        let exclusions = self.exclusions();
        oxabl_common::stack::builder()
            .name("oxabl-class-listing".to_string())
            .spawn(move || {
                loop {
                    let max_files = max_files_for(&entry);
                    hold_walk(&state, &entry);
                    let walked =
                        oxabl_common::catch_panic(|| walk(&*fs, &entry, max_files, &exclusions));
                    let mut state = lock(&state);
                    let State {
                        walks_ended,
                        entries,
                        ..
                    } = &mut *state;
                    let Some(slot) = entries.get_mut(&entry) else {
                        *walks_ended += 1;
                        changed.notify_all();
                        return;
                    };
                    if slot.generation != generation {
                        generation = slot.generation;
                        continue;
                    }
                    slot.walking = false;
                    slot.built = Some(match walked {
                        Ok(walked) => Built {
                            at: Instant::now(),
                            has_rcode: walked.has_rcode,
                            classes: walked.classes.into(),
                            complete: walked.complete,
                            stale: false,
                        },
                        // The old classes stay, marked incomplete. A request
                        // after the relist time walks again.
                        Err(_) => Built {
                            at: Instant::now(),
                            has_rcode: false,
                            classes: slot.built.as_ref().map_or_else(
                                || Arc::from(Vec::new()),
                                |built| built.classes.clone(),
                            ),
                            complete: false,
                            stale: false,
                        },
                    });
                    *walks_ended += 1;
                    changed.notify_all();
                    return;
                }
            })
            .is_ok()
    }

    /// Drop the listings that a class file or folder at one of `paths`,
    /// created or deleted, makes wrong: those of the entries the path is under,
    /// and those of the entries under it, which a moved or deleted folder takes
    /// with it.
    pub fn forget(&self, paths: &[PathBuf]) {
        for (entry, slot) in &mut lock(&self.state).entries {
            if paths
                .iter()
                .any(|path| path.starts_with(entry) || entry.starts_with(path))
            {
                slot.generation += 1;
                slot.built = None;
            }
        }
    }

    /// Bring the listings up to date with the class files at `paths` that
    /// changed. Each file is read and patched in, so a save walks nothing. More
    /// than [`MAX_PATCHED`] reads make the listings stale instead. A walk that
    /// runs may have read an old file, so it walks again.
    pub fn refresh(&self, paths: &[PathBuf]) {
        // Two saves of one file reach the list in the order of their reads.
        let _in_order = self.refreshing.lock().unwrap_or_else(|e| e.into_inner());
        let above: Vec<(PathBuf, &Path, Arc<dyn FileSystem>)> = lock(&self.state)
            .entries
            .iter()
            .flat_map(|(entry, slot)| {
                paths
                    .iter()
                    .filter(move |path| path.starts_with(entry))
                    .map(move |path| (entry.clone(), path.as_path(), Arc::clone(&slot.fs)))
            })
            .collect();
        if above.len() > MAX_PATCHED {
            self.make_stale(above.iter().map(|(entry, ..)| entry));
            return;
        }
        let exclusions = self.exclusions();
        for (entry, path, fs) in above {
            if !fs.exists(path) {
                // R-code of the class may stay, which only a walk sees.
                self.forget(&[path.to_path_buf()]);
                continue;
            }
            // Read with the state unlocked: a request does not wait for the disk.
            let Some(changed) = read_changed(&*fs, &entry, path, &exclusions) else {
                continue;
            };
            if let Some(slot) = lock(&self.state).entries.get_mut(&entry) {
                if slot.walking {
                    slot.generation += 1;
                }
                if let Some(built) = &mut slot.built {
                    built.patch(changed);
                }
            }
        }
    }

    fn make_stale<'a>(&self, stale: impl Iterator<Item = &'a PathBuf>) {
        let mut state = lock(&self.state);
        for entry in stale {
            if let Some(slot) = state.entries.get_mut(entry) {
                slot.generation += 1;
                if let Some(built) = &mut slot.built {
                    built.stale = true;
                }
            }
        }
    }

    /// Drop every listing: the configuration changed.
    pub fn clear(&self) {
        for slot in lock(&self.state).entries.values_mut() {
            slot.generation += 1;
            slot.built = None;
        }
    }
}

/// Make room for one more entry: drop the entry used longest ago that has no
/// walk and that the question since `first` did not touch. `false` when every
/// entry has a walk or was touched.
fn make_room(slots: &mut HashMap<PathBuf, Slot>, first: u64) -> bool {
    if slots.len() < MAX_ENTRIES {
        return true;
    }
    let oldest = slots
        .iter()
        .filter(|(_, slot)| !slot.walking && slot.used < first)
        .min_by_key(|(_, slot)| slot.used)
        .map(|(entry, _)| entry.clone());
    oldest.is_some_and(|entry| slots.remove(&entry).is_some())
}

/// The listings of a session, as the engine asks for them.
pub(super) struct Catalog<'a> {
    pub listings: &'a ClassListings,
    pub fs: &'a Arc<dyn FileSystem>,
    pub watched: Option<&'a Path>,
}

impl ClassCatalog for Catalog<'_> {
    fn classes(&self, entries: &[PathBuf]) -> ListedClasses {
        self.listings.classes(self.fs, entries, self.watched)
    }
}

/// A catalog for a command that runs once: each entry is walked on the calling
/// thread when it is first asked for, and the walk is kept for the run. Nothing
/// is ever incomplete because a walk is still running, only because it met its
/// bounds.
pub struct WalkedCatalog<'f> {
    fs: WalkedFs<'f>,
    walked: Mutex<HashMap<PathBuf, WalkedEntry>>,
    /// Ends a walk early, with an incomplete list, when it is set.
    cancel: Option<&'f AtomicBool>,
    /// `[workspace.sources].exclude`, empty when the caller has no
    /// configuration.
    exclusions: Arc<ExcludedPaths>,
}

/// The file system of a [`WalkedCatalog`]: borrowed for one command, shared for
/// a catalog that a call of a tool keeps.
enum WalkedFs<'f> {
    Borrowed(&'f dyn FileSystem),
    Shared(Arc<dyn FileSystem>),
}

impl WalkedFs<'_> {
    fn get(&self) -> &dyn FileSystem {
        match self {
            WalkedFs::Borrowed(fs) => *fs,
            WalkedFs::Shared(fs) => &**fs,
        }
    }
}

/// The classes of one walked entry, and whether the walk was whole.
type WalkedEntry = (Arc<[ClassListing]>, bool);

impl<'f> WalkedCatalog<'f> {
    pub fn new(fs: &'f dyn FileSystem) -> Self {
        WalkedCatalog {
            fs: WalkedFs::Borrowed(fs),
            walked: Mutex::default(),
            cancel: None,
            exclusions: Arc::new(ExcludedPaths::default()),
        }
    }

    /// A catalog that owns a share of `fs`, for a caller that keeps it with
    /// other state.
    pub fn shared(fs: Arc<dyn FileSystem>) -> WalkedCatalog<'static> {
        WalkedCatalog {
            fs: WalkedFs::Shared(fs),
            walked: Mutex::default(),
            cancel: None,
            exclusions: Arc::new(ExcludedPaths::default()),
        }
    }

    /// Stop each walk that has not ended when `flag` is set. Its list is then
    /// incomplete, so the findings that need a whole listing are dropped.
    pub fn cancelled_by<'g>(self, flag: &'g AtomicBool) -> WalkedCatalog<'g>
    where
        'f: 'g,
    {
        WalkedCatalog {
            fs: self.fs,
            walked: self.walked,
            cancel: Some(flag),
            exclusions: self.exclusions,
        }
    }

    /// Apply the `[workspace.sources].exclude` patterns of a configuration,
    /// relative to `root`, to every walk of this catalog.
    pub fn with_excludes(mut self, root: Option<PathBuf>, excludes: Excludes) -> Self {
        self.exclusions = Arc::new(ExcludedPaths { root, excludes });
        self
    }
}

impl ClassCatalog for WalkedCatalog<'_> {
    fn classes(&self, entries: &[PathBuf]) -> ListedClasses {
        let mut answer = ListedClasses {
            lists: Vec::with_capacity(entries.len()),
            complete: true,
        };
        let mut walked = self.walked.lock().unwrap_or_else(|e| e.into_inner());
        for entry in entries {
            let (classes, complete) = walked.entry(entry.clone()).or_insert_with(|| {
                let cancelled = || self.cancel.is_some_and(|flag| flag.load(Ordering::Relaxed));
                let found = walk_until(
                    self.fs.get(),
                    entry,
                    max_files_for(entry),
                    &cancelled,
                    &self.exclusions,
                );
                (found.classes.into(), found.complete)
            });
            answer.lists.push(Arc::clone(classes));
            answer.complete &= *complete;
        }
        answer
    }
}

/// The file limit of one walk of `entry`, lowered by the test hook in test
/// builds only.
fn max_files_for(entry: &Path) -> usize {
    oxabl_common::injected_bound(
        oxabl_common::panic_sites::DAEMON_CLASS_LISTING_FILES,
        &entry.to_string_lossy(),
    )
    .unwrap_or(MAX_FILES)
}

/// The classes under `entry`. The walk is bounded: by the files it reads
/// (`max_files`), the directories and the depth.
fn walk(fs: &dyn FileSystem, entry: &Path, max_files: usize, exclusions: &ExcludedPaths) -> Walked {
    walk_until(fs, entry, max_files, &|| false, exclusions)
}

/// How many class files a walk reads between two looks at its cancel flag.
const CANCEL_EVERY: usize = 64;

/// [`walk`] that stops, with an incomplete list, once `cancelled` says so. It
/// asks at each directory and after each [`CANCEL_EVERY`] class files, so the
/// cost of a stop is a directory listing or 64 header reads.
fn walk_until(
    fs: &dyn FileSystem,
    entry: &Path,
    max_files: usize,
    cancelled: &dyn Fn() -> bool,
    exclusions: &ExcludedPaths,
) -> Walked {
    let mut walked = Walked {
        classes: Vec::new(),
        complete: true,
        has_rcode: false,
    };
    let mut directories = 0usize;
    let mut files = 0usize;
    // The directory, its package with a `.` after it, and its depth.
    let mut stack = vec![(entry.to_path_buf(), String::new(), 0usize)];
    while let Some((dir, package, depth)) = stack.pop() {
        directories += 1;
        if cancelled() {
            walked.complete = false;
            break;
        }
        if directories > MAX_DIRECTORIES {
            walked.complete = false;
            break;
        }
        let Some(mut listing) = fs.list_dir(&dir) else {
            // A directory that does not exist has no classes. One that exists
            // and cannot be listed (a procedure library, no permission) can
            // hold some.
            walked.complete &= !fs.exists(&dir);
            continue;
        };
        listing.sort_by(|a, b| a.name.cmp(&b.name));
        // An excluded file is not listed and not read, so it cannot make the
        // walk incomplete: a `.cls` template that does not parse, or an
        // r-code file with no source beside it, says nothing about the classes
        // the compiler loads.
        listing.retain(|found| !exclusions.excludes(&dir.join(&found.name)));
        if has_orphan_rcode(&listing) {
            walked.complete = false;
        }
        walked.has_rcode |= listing.iter().any(is_rcode);
        for found in listing {
            if found.name.starts_with('.') || found.name.contains(['.', ' ']) && found.is_dir {
                continue;
            }
            if found.is_dir {
                if depth < MAX_DEPTH {
                    stack.push((
                        dir.join(&found.name),
                        format!("{package}{}.", found.name),
                        depth + 1,
                    ));
                } else {
                    walked.complete = false;
                }
            } else if let Some(stem) = class_stem(&found.name) {
                if files >= max_files {
                    walked.complete = false;
                    return walked;
                }
                files += 1;
                if files.is_multiple_of(CANCEL_EVERY) && cancelled() {
                    walked.complete = false;
                    return walked;
                }
                list_class(
                    fs,
                    &dir.join(&found.name),
                    &format!("{package}{stem}"),
                    &mut walked,
                );
            }
        }
    }
    walked
}

/// Whether the directory holds r-code with no source of the same name beside
/// it. The compiler loads a class from r-code alone, and oxabl reads class
/// files only, so such a file can be a class that the listing does not show.
/// An r-code file whose source is beside it is that source's compile.
///
/// One pass over the listing collects the case-folded stems of the source
/// files, and a second tests each r-code stem once. The cost is two passes and
/// one stem allocation for each source file, in the size of the directory, which
/// the listing already holds: the file limit of a walk counts class files only,
/// so a flat directory of 20,000 sources and as many r-code files costs 40,000
/// hash probes and no more.
fn has_orphan_rcode(listing: &[oxabl_workspace::DirEntry]) -> bool {
    fn split(found: &oxabl_workspace::DirEntry) -> Option<(&str, &str)> {
        if found.is_dir {
            return None;
        }
        found.name.rsplit_once('.')
    }
    let sources: std::collections::HashSet<String> = listing
        .iter()
        .filter_map(|found| {
            let (stem, ext) = split(found)?;
            oxabl_workspace::ROOT_EXTENSIONS
                .iter()
                .any(|source| ext.eq_ignore_ascii_case(source))
                .then(|| stem.to_ascii_lowercase())
        })
        .collect();
    listing.iter().any(|found| {
        split(found).is_some_and(|(stem, ext)| {
            ext.eq_ignore_ascii_case("r") && !sources.contains(&stem.to_ascii_lowercase())
        })
    })
}

/// Whether the entry is an r-code file.
fn is_rcode(found: &oxabl_workspace::DirEntry) -> bool {
    !found.is_dir
        && found
            .name
            .rsplit_once('.')
            .is_some_and(|(_, ext)| ext.eq_ignore_ascii_case("r"))
}

/// The name of a class file without `.cls`, when it can be a class name.
fn class_stem(file: &str) -> Option<&str> {
    let stem = file.get(..file.len().checked_sub(4)?)?;
    (file[stem.len()..].eq_ignore_ascii_case(".cls")
        && !stem.is_empty()
        && !stem.contains(['.', ' ']))
    .then_some(stem)
}

/// Add the class file `path`, which the compiler loads as `qualified`.
fn list_class(fs: &dyn FileSystem, path: &Path, qualified: &str, walked: &mut Walked) {
    let Ok(text) = fs.read(path) else {
        walked.complete = false;
        return;
    };
    let (head, cut) = head(&text);
    let listing = match class_header(head) {
        // The compiler cannot load a file by a name other than its path.
        ClassHeader::Known {
            name,
            kind,
            is_abstract,
            is_final,
        } if name.eq_ignore_ascii_case(qualified) => ClassListing {
            name,
            kind: Some(kind),
            is_abstract,
            is_final,
        },
        // A file that is cut may have its header after the cut.
        ClassHeader::NotAClass if cut => {
            walked.complete = false;
            return;
        }
        ClassHeader::Known { .. } | ClassHeader::NotAClass => return,
        ClassHeader::Unknown => ClassListing {
            name: qualified.to_string(),
            kind: None,
            is_abstract: false,
            is_final: false,
        },
    };
    walked.classes.push(listing);
}

/// The first [`HEAD_BYTES`] of `text`, cut at a character, and whether it is
/// cut.
fn head(text: &str) -> (&str, bool) {
    let mut end = text.len().min(HEAD_BYTES);
    while !text.is_char_boundary(end) {
        end -= 1;
    }
    (&text[..end], end < text.len())
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_semantic::ClassKind;
    use oxabl_workspace::InMemoryFileSystem;

    fn fs(files: &[(&str, &str)]) -> InMemoryFileSystem {
        let mut fs = InMemoryFileSystem::new();
        for (path, text) in files {
            fs.insert(PathBuf::from(path), *text);
        }
        fs
    }

    fn names(walked: &Walked) -> Vec<(String, Option<ClassKind>, bool)> {
        let mut names: Vec<_> = walked
            .classes
            .iter()
            .map(|c| (c.name.clone(), c.kind, c.is_abstract))
            .collect();
        names.sort_by(|a, b| a.0.cmp(&b.0));
        names
    }

    #[test]
    fn the_walk_lists_the_classes_by_path_with_their_kind() {
        let fs = fs(&[
            ("/w/app/Util.cls", "CLASS app.Util:\nEND CLASS.\n"),
            (
                "/w/app/shapes/Shape.cls",
                "CLASS app.shapes.Shape ABSTRACT:\n",
            ),
            ("/w/app/shapes/IDraw.cls", "INTERFACE app.shapes.IDraw:\n"),
            ("/w/app/Color.cls", "ENUM app.Color:\n"),
            ("/w/Root.cls", "CLASS Root:\n"),
        ]);
        let walked = walk(&fs, Path::new("/w"), MAX_FILES, &ExcludedPaths::default());
        assert!(walked.complete);
        assert_eq!(
            names(&walked),
            vec![
                ("Root".to_string(), Some(ClassKind::Class), false),
                ("app.Color".to_string(), Some(ClassKind::Enum), false),
                ("app.Util".to_string(), Some(ClassKind::Class), false),
                (
                    "app.shapes.IDraw".to_string(),
                    Some(ClassKind::Interface),
                    false
                ),
                ("app.shapes.Shape".to_string(), Some(ClassKind::Class), true),
            ]
        );
    }

    #[test]
    fn a_file_whose_declared_name_is_not_its_path_is_not_listed() {
        let fs = fs(&[
            ("/w/lib/app/Circle.cls", "CLASS app.Circle:\n"),
            ("/w/app/Square.cls", "CLASS other.Square:\n"),
            ("/w/app/Plain.cls", "x = 1.\n"),
        ]);
        let walked = walk(&fs, Path::new("/w"), MAX_FILES, &ExcludedPaths::default());
        assert!(names(&walked).is_empty(), "{:?}", names(&walked));
    }

    #[test]
    fn a_file_with_an_include_before_its_header_has_no_known_kind() {
        let fs = fs(&[("/w/app/Odd.cls", "{inc.i}\nCLASS app.Odd:\n")]);
        let walked = walk(&fs, Path::new("/w"), MAX_FILES, &ExcludedPaths::default());
        assert_eq!(names(&walked), vec![("app.Odd".to_string(), None, false)]);
    }

    /// Ask until the listing of `entry` holds `count` classes.
    fn listed(
        listings: &ClassListings,
        fs: &Arc<dyn FileSystem>,
        watched: Option<&Path>,
        count: usize,
    ) -> ListedClasses {
        let entries = [PathBuf::from("/w")];
        let limit = Instant::now() + Duration::from_secs(20);
        loop {
            let answer = listings.classes(fs, &entries, watched);
            let have: usize = answer.lists.iter().map(|list| list.len()).sum();
            if have == count || Instant::now() > limit {
                return answer;
            }
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    /// Wait until no walk runs.
    fn settle(listings: &ClassListings) {
        let limit = Instant::now() + Duration::from_secs(20);
        while lock(&listings.state)
            .entries
            .values()
            .any(|slot| slot.walking)
        {
            assert!(Instant::now() < limit, "a walk does not end");
            std::thread::sleep(Duration::from_millis(2));
        }
    }

    fn shared(files: &[(&str, &str)]) -> Arc<dyn FileSystem> {
        Arc::new(fs(files))
    }

    /// A file system that tests change and watch: its files, a gate that holds
    /// the listing of `/w`, the number of those listings, and a switch that
    /// fails every read.
    #[derive(Default)]
    struct Probe {
        files: Mutex<InMemoryFileSystem>,
        /// While true, the listing of `held`, or of `/w`, waits.
        gate: Mutex<bool>,
        held: Mutex<Option<PathBuf>>,
        lists_of_root: std::sync::atomic::AtomicUsize,
        fail_reads: std::sync::atomic::AtomicBool,
    }

    impl Probe {
        fn with(files: &[(&str, &str)]) -> Arc<Probe> {
            let probe = Probe::default();
            for (path, text) in files {
                probe
                    .files
                    .lock()
                    .unwrap()
                    .insert(PathBuf::from(path), *text);
            }
            Arc::new(probe)
        }

        fn put(&self, path: &str, text: &str) {
            self.files.lock().unwrap().insert(PathBuf::from(path), text);
        }

        fn lists(&self) -> usize {
            self.lists_of_root.load(std::sync::atomic::Ordering::SeqCst)
        }
    }

    impl FileSystem for Probe {
        fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
            if self.fail_reads.load(std::sync::atomic::Ordering::SeqCst) {
                return Err(std::io::ErrorKind::PermissionDenied.into());
            }
            self.files.lock().unwrap().read(path)
        }
        fn exists(&self, path: &Path) -> bool {
            self.files.lock().unwrap().exists(path)
        }
        fn list_dir(&self, dir: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
            if dir == Path::new("/w") {
                self.lists_of_root
                    .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            }
            let held = self.held.lock().unwrap().clone();
            if dir == held.as_deref().unwrap_or(Path::new("/w")) {
                while *self.gate.lock().unwrap() {
                    std::thread::sleep(Duration::from_millis(2));
                }
            }
            self.files.lock().unwrap().list_dir(dir)
        }
    }

    /// Waits for a walk to end while the walk of `probe` is held, and releases
    /// it. The limit of the waiter is longer than the wait of the test for it,
    /// so only the end of the walk wakes it in time.
    fn woken_by_the_walk(listings: &Arc<ClassListings>, probe: &Probe, seen: u64) -> u64 {
        let (woke, waited) = std::sync::mpsc::channel();
        let waiter = Arc::clone(listings);
        std::thread::spawn(move || {
            let _ = woke.send(waiter.wait_change(seen, Duration::from_secs(3600)));
        });
        // Lets the waiter park, so that the end of the walk has to wake it.
        std::thread::sleep(Duration::from_millis(50));
        *probe.gate.lock().unwrap() = false;
        waited
            .recv_timeout(Duration::from_secs(60))
            .expect("the walk ended and the waiter did not wake")
    }

    fn count(answer: &ListedClasses) -> usize {
        answer.lists.iter().map(|list| list.len()).sum()
    }

    #[test]
    fn a_request_does_not_wait_for_the_walk_and_a_forget_makes_a_new_one() {
        let fs = shared(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        let listings = ClassListings::default();
        let entries = [PathBuf::from("/w")];
        // The first request starts the walk and sees nothing.
        let first = listings.classes(&fs, &entries, None);
        assert!(first.lists.is_empty() && !first.complete);
        let ready = listed(&listings, &fs, None, 1);
        assert!(ready.complete);
        settle(&listings);
        // A drop of a path under the entry makes the next request walk again.
        listings.forget(&[PathBuf::from("/w/app/Other.cls")]);
        let again = listings.classes(&fs, &entries, None);
        assert!(again.lists.is_empty() && !again.complete);
        // A path elsewhere drops nothing.
        listed(&listings, &fs, None, 1);
        settle(&listings);
        listings.forget(&[PathBuf::from("/elsewhere/X.cls")]);
        assert_eq!(listings.classes(&fs, &entries, None).lists.len(), 1);
        listings.clear();
        assert!(listings.classes(&fs, &entries, None).lists.is_empty());
    }

    #[test]
    fn a_stale_entry_is_walked_again_and_a_covered_one_only_after_the_backstop() {
        for (watched, expected) in [(None, 2), (Some(Path::new("/w")), 1)] {
            let probe = Probe::with(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
            let fs: Arc<dyn FileSystem> = probe.clone();
            let listings = ClassListings::with_relist(Duration::ZERO, Duration::from_secs(3600));
            listed(&listings, &fs, watched, 1);
            settle(&listings);
            probe.put("/w/app/Part.cls", "CLASS app.Part:\n");
            // Each request of a stale entry starts a walk.
            let entries = [PathBuf::from("/w")];
            listings.classes(&fs, &entries, watched);
            settle(&listings);
            let answer = listings.classes(&fs, &entries, watched);
            assert_eq!(count(&answer), expected, "watched: {watched:?}");
            settle(&listings);
        }
    }

    #[test]
    fn a_listing_that_saw_r_code_is_walked_again_after_the_short_time_also_under_the_watched_folder()
     {
        for (files, expected) in [
            // Beside its source, the r-code is no orphan, and the listing is whole.
            (
                [
                    ("/w/app/Util.cls", "CLASS app.Util:\n"),
                    ("/w/app/x.p", ""),
                    ("/w/app/x.r", ""),
                ],
                2,
            ),
            // With no r-code, only the backstop walks again.
            (
                [
                    ("/w/app/Util.cls", "CLASS app.Util:\n"),
                    ("/w/app/x.p", ""),
                    ("/w/app/y.p", ""),
                ],
                1,
            ),
        ] {
            let probe = Probe::with(&files);
            let fs: Arc<dyn FileSystem> = probe.clone();
            let listings = ClassListings::with_relist(Duration::ZERO, Duration::from_secs(3600));
            let watched = Some(Path::new("/w"));
            let entries = [PathBuf::from("/w")];
            listed(&listings, &fs, watched, 1);
            settle(&listings);
            assert!(listings.classes(&fs, &entries, watched).complete);
            settle(&listings);
            probe.put("/w/app/Part.cls", "CLASS app.Part:\n");
            // The request after the change starts a walk if the entry is due.
            listings.classes(&fs, &entries, watched);
            settle(&listings);
            let answer = listings.classes(&fs, &entries, watched);
            assert_eq!(count(&answer), expected, "{files:?}");
            settle(&listings);
        }
    }

    #[test]
    fn a_walk_that_was_not_whole_is_walked_again_also_under_the_watched_folder() {
        let probe = Probe::with(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        probe
            .fail_reads
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::with_relist(Duration::ZERO, Duration::from_secs(3600));
        let watched = Some(Path::new("/w"));
        let entries = [PathBuf::from("/w")];
        listings.classes(&fs, &entries, watched);
        settle(&listings);
        let failed = listings.classes(&fs, &entries, watched);
        assert!(!failed.complete);
        settle(&listings);
        probe
            .fail_reads
            .store(false, std::sync::atomic::Ordering::SeqCst);
        listings.classes(&fs, &entries, watched);
        settle(&listings);
        let healed = listings.classes(&fs, &entries, watched);
        assert!(healed.complete);
        assert_eq!(count(&healed), 1);
    }

    #[test]
    fn a_forget_during_a_walk_makes_no_second_walk_and_the_result_is_new() {
        let probe = Probe::with(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        *probe.gate.lock().unwrap() = true;
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::default();
        let entries = [PathBuf::from("/w")];
        listings.classes(&fs, &entries, None);
        while probe.lists() == 0 {
            std::thread::sleep(Duration::from_millis(2));
        }
        probe.put("/w/app/Part.cls", "CLASS app.Part:\n");
        listings.forget(&[PathBuf::from("/w/app/Part.cls")]);
        // The next requests find the walk that runs and start none.
        for _ in 0..3 {
            listings.classes(&fs, &entries, None);
        }
        std::thread::sleep(Duration::from_millis(50));
        assert_eq!(probe.lists(), 1, "a second walk of the entry started");
        *probe.gate.lock().unwrap() = false;
        let answer = listed(&listings, &fs, None, 2);
        assert_eq!(
            count(&answer),
            2,
            "the walk that the event overtook was kept"
        );
        settle(&listings);
        assert_eq!(probe.lists(), 2, "one walk for the event");
    }

    /// More changed class files under `/w` than one event reads.
    fn many_changed() -> Vec<PathBuf> {
        (0..=MAX_PATCHED)
            .map(|k| PathBuf::from(format!("/w/app/Changed{k}.cls")))
            .collect()
    }

    fn sorted(answer: &ListedClasses) -> Vec<(&str, bool)> {
        let mut classes: Vec<_> = answer
            .lists
            .iter()
            .flat_map(|list| list.iter())
            .map(|class| (class.name.as_str(), class.is_abstract))
            .collect();
        classes.sort_unstable();
        classes
    }

    #[test]
    fn a_changed_file_is_patched_into_the_list_and_the_entry_is_not_walked() {
        let probe = Probe::with(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::default();
        let excludes = Excludes::new(&["gen/**".to_string()]).unwrap();
        listings.set_excludes(Some(PathBuf::from("/w")), excludes);
        let entries = [PathBuf::from("/w")];
        let watched = Some(Path::new("/w"));
        listed(&listings, &fs, watched, 1);
        settle(&listings);
        let changed = |path: &str, text: &str| {
            probe.put(path, text);
            listings.refresh(&[PathBuf::from(path)]);
            listings.classes(&fs, &entries, watched)
        };
        let added = changed("/w/app/Part.cls", "CLASS app.Part ABSTRACT:\n");
        assert!(added.complete);
        assert_eq!(sorted(&added), [("app.Part", true), ("app.Util", false)]);
        // Files that a walk does not read.
        for path in [
            "/w/gen/Made.cls",
            "/w/.hidden/X.cls",
            "/w/a b/Y.cls",
            "/w/app/.Z.cls",
        ] {
            assert_eq!(
                sorted(&changed(path, "CLASS Other:\n")),
                sorted(&added),
                "{path}"
            );
        }
        let gone = changed("/w/app/Part.cls", "x = 1.\n");
        assert!(gone.complete);
        assert_eq!(sorted(&gone), [("app.Util", false)]);
        probe
            .fail_reads
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let unread = changed("/w/app/Util.cls", "CLASS app.Util:\n");
        assert!(!unread.complete && sorted(&unread).is_empty());
        assert_eq!(probe.lists(), 1, "the entry was walked again");
    }

    /// Its r-code can still be there, which only a walk sees.
    #[test]
    fn a_change_of_a_file_that_is_gone_walks_the_entry_again() {
        let probe = Probe::with(&[("/w/app/Part.cls", "CLASS app.Part:\n")]);
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::default();
        let watched = Some(Path::new("/w"));
        listed(&listings, &fs, watched, 1);
        settle(&listings);
        *probe.files.lock().unwrap() = InMemoryFileSystem::default();
        probe.put("/w/app/Part.r", "r");
        listings.refresh(&[PathBuf::from("/w/app/Part.cls")]);
        listed(&listings, &fs, watched, 0);
        settle(&listings);
        assert_eq!(probe.lists(), 2, "the entry was not walked again");
    }

    #[test]
    fn a_change_during_a_walk_is_read_by_a_second_walk() {
        let probe = Probe::with(&[("/w/A.cls", "CLASS A:\n"), ("/w/z/B.cls", "CLASS z.B:\n")]);
        // The walk has read `A.cls` when it lists `z`.
        *probe.held.lock().unwrap() = Some(PathBuf::from("/w/z"));
        *probe.gate.lock().unwrap() = true;
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::default();
        let entries = [PathBuf::from("/w")];
        listings.classes(&fs, &entries, None);
        while probe.lists() == 0 {
            std::thread::sleep(Duration::from_millis(2));
        }
        std::thread::sleep(Duration::from_millis(50));
        probe.put("/w/A.cls", "CLASS A ABSTRACT:\n");
        listings.refresh(&[PathBuf::from("/w/A.cls")]);
        *probe.gate.lock().unwrap() = false;
        let answer = listed(&listings, &fs, None, 2);
        assert_eq!(sorted(&answer), [("A", true), ("z.B", false)]);
    }

    #[test]
    fn many_changed_files_serve_the_old_list_as_incomplete_until_a_new_walk_ends() {
        let probe = Probe::with(&[("/w/app/Fresh.cls", "")]);
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = ClassListings::default();
        let entries = [PathBuf::from("/w")];
        listed(&listings, &fs, Some(Path::new("/w")), 0);
        settle(&listings);
        assert!(
            listings
                .classes(&fs, &entries, Some(Path::new("/w")))
                .complete
        );
        probe.put("/w/app/Fresh.cls", "CLASS app.Fresh:\n");
        probe.put("/w/app/Other.cls", "CLASS app.Other:\n");
        listings.classes(&fs, &entries, Some(Path::new("/w")));
        settle(&listings);
        // The first list stays until the event: the file has an empty header.
        assert_eq!(
            count(&listings.classes(&fs, &entries, Some(Path::new("/w")))),
            0
        );
        *probe.gate.lock().unwrap() = true;
        listings.refresh(&many_changed());
        let during = listings.classes(&fs, &entries, Some(Path::new("/w")));
        assert!(!during.complete, "a stale list is incomplete");
        *probe.gate.lock().unwrap() = false;
        let after = listed(&listings, &fs, Some(Path::new("/w")), 2);
        assert_eq!(count(&after), 2);
        settle(&listings);
        assert!(
            listings
                .classes(&fs, &entries, Some(Path::new("/w")))
                .complete
        );
    }

    #[test]
    fn an_entry_with_no_list_or_a_stale_list_awaits_its_walk_and_a_waiter_wakes_when_it_ends() {
        let probe = Probe::with(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        let fs: Arc<dyn FileSystem> = probe.clone();
        let listings = Arc::new(ClassListings::default());
        let entries = [PathBuf::from("/w")];
        let watched = Some(Path::new("/w"));
        *probe.gate.lock().unwrap() = true;
        // No list yet: awaiting, and the walk is running.
        let seen = listings.walks_ended();
        let (first, awaiting) = listings.ask(&fs, &entries, watched);
        assert!(
            !first.complete
                && awaiting
                    == Awaiting {
                        no_list: true,
                        stale: false
                    }
        );
        assert!(listings.walking(&entries));
        // A waiter wakes when the walk ends, not when its limit passes.
        assert_ne!(woken_by_the_walk(&listings, &probe, seen), seen);
        assert!(!listings.walking(&entries));
        let (whole, awaiting) = listings.ask(&fs, &entries, watched);
        assert!(whole.complete && !awaiting.any());
        settle(&listings);
        // Many changed class files: the old list is served, incomplete and
        // awaiting, and a held walk keeps a waiter until it ends.
        *probe.gate.lock().unwrap() = true;
        listings.refresh(&many_changed());
        let seen = listings.walks_ended();
        let (stale, awaiting) = listings.ask(&fs, &entries, watched);
        assert!(
            !stale.complete
                && awaiting
                    == Awaiting {
                        no_list: false,
                        stale: true
                    }
        );
        assert_eq!(count(&stale), 1);
        assert_eq!(listings.wait_change(seen, Duration::from_millis(100)), seen);
        assert_ne!(woken_by_the_walk(&listings, &probe, seen), seen);
        let (after, awaiting) = listings.ask(&fs, &entries, watched);
        assert!(after.complete && !awaiting.any());
        settle(&listings);
    }

    #[test]
    fn the_session_keeps_a_bounded_number_of_entries_and_the_newest() {
        let fs = shared(&[("/w/app/Util.cls", "CLASS app.Util:\n")]);
        let listings = ClassListings::default();
        for k in 0..MAX_ENTRIES * 2 {
            listings.classes(&fs, &[PathBuf::from(format!("/d{k}"))], None);
            settle(&listings);
        }
        let state = lock(&listings.state);
        assert!(
            state.entries.len() <= MAX_ENTRIES,
            "{}",
            state.entries.len()
        );
        assert!(
            state
                .entries
                .contains_key(Path::new(&format!("/d{}", MAX_ENTRIES * 2 - 1))),
            "the newest entry is kept"
        );
        assert!(!state.entries.contains_key(Path::new("/d0")));
    }

    /// A file system that counts the directory listings of the walks.
    struct Counting(std::sync::atomic::AtomicUsize);

    impl FileSystem for Counting {
        fn read(&self, _: &Path) -> Result<Arc<str>, std::io::Error> {
            Err(std::io::ErrorKind::NotFound.into())
        }
        fn exists(&self, _: &Path) -> bool {
            false
        }
        fn list_dir(&self, _: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
            self.0.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            Some(Vec::new())
        }
    }

    fn many_entries(count: usize) -> Vec<PathBuf> {
        (0..count)
            .map(|k| PathBuf::from(format!("/d{k}")))
            .collect()
    }

    // A question that names more entries than the table keeps used to remove its
    // own entries and walk them again, for ever.
    #[test]
    fn a_question_of_more_entries_than_the_table_keeps_walks_a_bounded_number() {
        let counting = Arc::new(Counting(std::sync::atomic::AtomicUsize::new(0)));
        let fs: Arc<dyn FileSystem> = counting.clone();
        let listings = ClassListings::default();
        let entries = many_entries(MAX_ENTRIES + 6);
        for round in 0..4 {
            let (answer, awaiting) = listings.ask(&fs, &entries, None);
            assert!(!answer.complete, "round {round}");
            assert!(answer.lists.len() <= MAX_ENTRIES, "round {round}");
            // The first answer awaits its walks. Later ones await nothing.
            assert_eq!(awaiting.no_list, round == 0, "round {round}");
            settle(&listings);
        }
        let walks = counting.0.load(std::sync::atomic::Ordering::SeqCst);
        assert_eq!(walks, MAX_ENTRIES, "one walk for each kept entry, no more");
        assert!(lock(&listings.state).entries.len() <= MAX_ENTRIES);
    }

    // A question of exactly the number of entries the table keeps, on a full
    // table, is never undone by its own room making.
    #[test]
    fn a_question_of_as_many_entries_as_the_table_keeps_ends_whole() {
        let counting = Arc::new(Counting(std::sync::atomic::AtomicUsize::new(0)));
        let fs: Arc<dyn FileSystem> = counting.clone();
        let listings = ClassListings::default();
        let old: Vec<PathBuf> = (0..MAX_ENTRIES)
            .map(|k| PathBuf::from(format!("/old{k}")))
            .collect();
        listings.ask(&fs, &old, None);
        settle(&listings);
        // Each entry appears twice: a repeat is no new entry.
        let mut entries = many_entries(MAX_ENTRIES);
        entries.extend(many_entries(MAX_ENTRIES));
        listings.ask(&fs, &entries, None);
        settle(&listings);
        let (answer, awaiting) = listings.ask(&fs, &entries, None);
        assert!(answer.complete && !awaiting.any());
        let walks = counting.0.load(std::sync::atomic::Ordering::SeqCst);
        assert_eq!(walks, 2 * MAX_ENTRIES, "no entry was walked twice");
    }

    #[test]
    fn a_walk_counts_the_files_it_reads_also_when_it_lists_none() {
        let files: Vec<(String, String)> = (0..10)
            .map(|k| (format!("/w/a/F{k}.cls"), "CLASS other.Name:\n".to_string()))
            .collect();
        let files: Vec<(&str, &str)> = files
            .iter()
            .map(|(a, b)| (a.as_str(), b.as_str()))
            .collect();
        let fs = fs(&files);
        let walked = walk(&fs, Path::new("/w"), 4, &ExcludedPaths::default());
        assert!(!walked.complete, "10 files were read against a limit of 4");
        assert!(walk(&fs, Path::new("/w"), 10, &ExcludedPaths::default()).complete);
    }

    #[test]
    fn a_class_file_is_read_by_its_head_and_a_cut_one_with_no_header_is_not_whole() {
        let mut long = "/* x */\n".repeat(HEAD_BYTES / 8 + 10);
        long.push_str("CLASS app.Late:\n");
        let fs = fs(&[
            ("/w/app/Late.cls", &long),
            ("/w/app/Util.cls", "CLASS app.Util:\n"),
        ]);
        let walked = walk(&fs, Path::new("/w"), MAX_FILES, &ExcludedPaths::default());
        assert!(!walked.complete, "the header is after the head");
        assert_eq!(names(&walked).len(), 1);
    }

    #[test]
    fn a_walk_that_is_cancelled_stops_and_is_not_whole() {
        let files: Vec<(String, String)> = (0..200)
            .map(|k| (format!("/w/a/F{k}.cls"), format!("CLASS a.F{k}:\n")))
            .collect();
        let files: Vec<(&str, &str)> = files
            .iter()
            .map(|(a, b)| (a.as_str(), b.as_str()))
            .collect();
        let fs = fs(&files);
        let cancel = AtomicBool::new(true);
        let walked = walk_until(
            &fs,
            Path::new("/w"),
            MAX_FILES,
            &|| cancel.load(Ordering::Relaxed),
            &ExcludedPaths::default(),
        );
        assert!(!walked.complete);
        assert!(walked.classes.is_empty(), "a cancelled walk reads on");
        cancel.store(false, Ordering::Relaxed);
        let walked = walk_until(
            &fs,
            Path::new("/w"),
            MAX_FILES,
            &|| cancel.load(Ordering::Relaxed),
            &ExcludedPaths::default(),
        );
        assert!(walked.complete);
        assert_eq!(walked.classes.len(), 200);
        // A flag that is set while it reads stops it after 64 files at most.
        let reads = std::sync::atomic::AtomicUsize::new(0);
        let walked = walk_until(
            &fs,
            Path::new("/w"),
            MAX_FILES,
            &|| reads.fetch_add(1, Ordering::Relaxed) >= 2,
            &ExcludedPaths::default(),
        );
        assert!(!walked.complete);
        assert!(walked.classes.len() <= 2 * CANCEL_EVERY);
    }

    #[test]
    fn an_excluded_directory_is_not_read_and_does_not_make_the_walk_incomplete() {
        let probe = Probe::with(&[("/w/templates/Broken.cls", "CLASS templates.Broken:\n")]);
        probe
            .fail_reads
            .store(true, std::sync::atomic::Ordering::SeqCst);
        let fs: Arc<dyn FileSystem> = probe;
        let exclusions = ExcludedPaths {
            root: Some(PathBuf::from("/w")),
            excludes: Excludes::new(&["**/templates".to_string()]).unwrap(),
        };
        let walked = walk(&*fs, Path::new("/w"), MAX_FILES, &exclusions);
        assert!(walked.complete, "the excluded file was read");
        assert!(walked.classes.is_empty(), "{:?}", names(&walked));

        // Without the patterns the same file is read, and its failure makes the
        // listing incomplete: the control that makes the check meaningful.
        let walked = walk(&*fs, Path::new("/w"), MAX_FILES, &ExcludedPaths::default());
        assert!(!walked.complete);
    }

    #[test]
    fn a_walked_catalog_stops_when_its_flag_is_set() {
        let fs = fs(&[("/w/a/F.cls", "CLASS a.F:\n")]);
        let flag = AtomicBool::new(false);
        let entries = [PathBuf::from("/w")];
        let open = WalkedCatalog::new(&fs).cancelled_by(&flag);
        assert!(open.classes(&entries).complete);
        flag.store(true, Ordering::Relaxed);
        let stopped = WalkedCatalog::new(&fs).cancelled_by(&flag);
        assert!(!stopped.classes(&entries).complete);
    }

    #[test]
    fn r_code_with_no_source_of_its_name_beside_it_is_an_orphan() {
        let listing = |names: &[(&str, bool)]| -> Vec<oxabl_workspace::DirEntry> {
            names
                .iter()
                .map(|(name, is_dir)| oxabl_workspace::DirEntry {
                    name: (*name).to_string(),
                    is_dir: *is_dir,
                })
                .collect()
        };
        assert!(has_orphan_rcode(&listing(&[("Foo.r", false)])));
        assert!(has_orphan_rcode(&listing(&[
            ("Foo.r", false),
            ("Bar.p", false)
        ])));
        // Beside its source, in any case, and for each source extension.
        assert!(!has_orphan_rcode(&listing(&[
            ("Foo.r", false),
            ("foo.CLS", false)
        ])));
        assert!(!has_orphan_rcode(&listing(&[
            ("Foo.R", false),
            ("Foo.w", false)
        ])));
        // Another kind of file, or a directory, is no source.
        assert!(has_orphan_rcode(&listing(&[
            ("Foo.r", false),
            ("Foo.i", false)
        ])));
        assert!(has_orphan_rcode(&listing(&[
            ("Foo.r", false),
            ("Foo.p", true)
        ])));
        assert!(!has_orphan_rcode(&listing(&[("Foo.r", true)])));
        assert!(!has_orphan_rcode(&listing(&[])));
    }

    #[test]
    fn a_missing_entry_lists_nothing_and_is_complete() {
        let walked = walk(
            &fs(&[]),
            Path::new("/nowhere"),
            MAX_FILES,
            &ExcludedPaths::default(),
        );
        assert!(walked.classes.is_empty());
        assert!(walked.complete);
    }
}
