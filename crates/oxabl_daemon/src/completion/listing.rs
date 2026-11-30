//! The class listing: the classes, interfaces and enums under each include
//! path entry, for type completion. See `docs/design/completion.md`, "Types".
//!
//! Each entry is walked once on a worker thread, which the first type request
//! that needs the entry starts. A request never waits for the walk: it reads
//! the listing that exists, and says that it is incomplete. A created or
//! deleted class file that a client reports drops the listings it is under.
//! An entry outside the folders the client watches is walked again after
//! [`RELIST`], because nothing tells the daemon that it changed.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, MutexGuard};
use std::time::{Duration, Instant};

use oxabl_pipeline::completion::{ClassCatalog, ClassHeader, ListedClasses, class_header};
use oxabl_semantic::ClassListing;
use oxabl_workspace::FileSystem;

/// The most class files one entry lists. A walk that meets more stops and says
/// that its list is incomplete.
pub const MAX_CLASSES: usize = 50_000;

/// The most directories one walk reads.
const MAX_DIRECTORIES: usize = 50_000;

/// The deepest package a walk reads.
const MAX_DEPTH: usize = 32;

/// How long the listing of an entry that no file event covers is kept.
pub const RELIST: Duration = Duration::from_secs(60);

/// The listings of the include path entries of one session.
#[derive(Default)]
pub struct ClassListings {
    state: Arc<Mutex<State>>,
    /// [`RELIST`], unless a test sets another.
    relist: Option<Duration>,
}

#[derive(Default)]
struct State {
    /// Numbers the slots, so a walk that a drop overtook keeps nothing.
    next_token: u64,
    entries: HashMap<PathBuf, Slot>,
}

struct Slot {
    token: u64,
    built: Option<Built>,
    /// A walk of this entry runs now.
    walking: bool,
}

struct Built {
    at: Instant,
    classes: Arc<[ClassListing]>,
    complete: bool,
}

/// What a walk found under one entry.
struct Walked {
    classes: Vec<ClassListing>,
    complete: bool,
}

fn lock(state: &Mutex<State>) -> MutexGuard<'_, State> {
    state.lock().unwrap_or_else(|e| e.into_inner())
}

impl ClassListings {
    #[cfg(test)]
    fn with_relist(relist: Duration) -> ClassListings {
        ClassListings {
            relist: Some(relist),
            ..ClassListings::default()
        }
    }

    /// The classes of `entries`. An entry with no listing starts its walk, and
    /// so does one that went stale. `watched` is the folder whose file events
    /// the client reports: an entry under it is never stale.
    pub fn classes(
        &self,
        fs: &Arc<dyn FileSystem>,
        entries: &[PathBuf],
        watched: Option<&Path>,
    ) -> ListedClasses {
        let mut answer = ListedClasses {
            lists: Vec::with_capacity(entries.len()),
            complete: true,
        };
        let relist = self.relist.unwrap_or(RELIST);
        let mut guard = lock(&self.state);
        let State {
            next_token,
            entries: slots,
        } = &mut *guard;
        for entry in entries {
            let token = *next_token + 1;
            let slot = slots.entry(entry.clone()).or_insert(Slot {
                token,
                built: None,
                walking: false,
            });
            if slot.token == token {
                *next_token = token;
            }
            let kept = watched.is_some_and(|root| entry.starts_with(root));
            let fresh = slot
                .built
                .as_ref()
                .is_some_and(|built| kept || built.at.elapsed() < relist);
            match &slot.built {
                Some(built) => {
                    answer.lists.push(Arc::clone(&built.classes));
                    answer.complete &= built.complete;
                }
                None => answer.complete = false,
            }
            if !fresh && !slot.walking {
                slot.walking = true;
                let started = self.start(Arc::clone(fs), entry.clone(), slot.token);
                if !started {
                    slot.walking = false;
                }
            }
        }
        answer
    }

    fn start(&self, fs: Arc<dyn FileSystem>, entry: PathBuf, token: u64) -> bool {
        let state = Arc::clone(&self.state);
        oxabl_common::stack::builder()
            .name("oxabl-class-listing".to_string())
            .spawn(move || {
                let walked = oxabl_common::catch_panic(|| walk(&*fs, &entry));
                let mut state = lock(&state);
                let Some(slot) = state.entries.get_mut(&entry) else {
                    return;
                };
                if slot.token != token {
                    return;
                }
                slot.walking = false;
                slot.built = Some(match walked {
                    Ok(walked) => Built {
                        at: Instant::now(),
                        classes: walked.classes.into(),
                        complete: walked.complete,
                    },
                    // The next request after `RELIST` walks again.
                    Err(_) => Built {
                        at: Instant::now(),
                        classes: slot
                            .built
                            .as_ref()
                            .map_or_else(|| Arc::from(Vec::new()), |built| built.classes.clone()),
                        complete: false,
                    },
                });
            })
            .is_ok()
    }

    /// Drop the listings that a class file at one of `paths`, created or
    /// deleted, makes wrong: those of the entries the path is under.
    pub fn forget(&self, paths: &[PathBuf]) {
        lock(&self.state)
            .entries
            .retain(|entry, _| !paths.iter().any(|path| path.starts_with(entry)));
    }

    /// Drop every listing: the configuration changed.
    pub fn clear(&self) {
        lock(&self.state).entries.clear();
    }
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

/// The classes under `entry`. The walk is bounded: by files, directories and
/// depth.
fn walk(fs: &dyn FileSystem, entry: &Path) -> Walked {
    let mut walked = Walked {
        classes: Vec::new(),
        complete: true,
    };
    let mut directories = 0usize;
    // The directory, its package with a `.` after it, and its depth.
    let mut stack = vec![(entry.to_path_buf(), String::new(), 0usize)];
    while let Some((dir, package, depth)) = stack.pop() {
        directories += 1;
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
                if walked.classes.len() >= MAX_CLASSES {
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
    let listing = match class_header(&text) {
        // The compiler cannot load a file by a name other than its path.
        ClassHeader::Known {
            name,
            kind,
            is_abstract,
        } if name.eq_ignore_ascii_case(qualified) => ClassListing {
            name,
            kind: Some(kind),
            is_abstract,
        },
        ClassHeader::Known { .. } | ClassHeader::NotAClass => return,
        ClassHeader::Unknown => ClassListing {
            name: qualified.to_string(),
            kind: None,
            is_abstract: false,
        },
    };
    walked.classes.push(listing);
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
        let walked = walk(&fs, Path::new("/w"));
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
        let walked = walk(&fs, Path::new("/w"));
        assert!(names(&walked).is_empty(), "{:?}", names(&walked));
    }

    #[test]
    fn a_file_with_an_include_before_its_header_has_no_known_kind() {
        let fs = fs(&[("/w/app/Odd.cls", "{inc.i}\nCLASS app.Odd:\n")]);
        let walked = walk(&fs, Path::new("/w"));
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

    fn shared(files: &[(&str, &str)]) -> Arc<dyn FileSystem> {
        Arc::new(fs(files))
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
        // A drop of a path under the entry makes the next request walk again.
        listings.forget(&[PathBuf::from("/w/app/Other.cls")]);
        let again = listings.classes(&fs, &entries, None);
        assert!(again.lists.is_empty() && !again.complete);
        // A path elsewhere drops nothing.
        listed(&listings, &fs, None, 1);
        listings.forget(&[PathBuf::from("/elsewhere/X.cls")]);
        assert_eq!(listings.classes(&fs, &entries, None).lists.len(), 1);
        listings.clear();
        assert!(listings.classes(&fs, &entries, None).lists.is_empty());
    }

    #[test]
    fn an_entry_outside_the_watched_folder_is_walked_again_when_stale() {
        let mut memory = InMemoryFileSystem::new();
        memory.insert(PathBuf::from("/w/app/Util.cls"), "CLASS app.Util:\n");
        let memory = Arc::new(std::sync::Mutex::new(memory));
        struct Shared(Arc<std::sync::Mutex<InMemoryFileSystem>>);
        impl FileSystem for Shared {
            fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
                self.0.lock().unwrap().read(path)
            }
            fn exists(&self, path: &Path) -> bool {
                self.0.lock().unwrap().exists(path)
            }
            fn list_dir(&self, dir: &Path) -> Option<Vec<oxabl_workspace::DirEntry>> {
                self.0.lock().unwrap().list_dir(dir)
            }
        }
        let fs: Arc<dyn FileSystem> = Arc::new(Shared(Arc::clone(&memory)));
        for (watched, expected) in [(None, 2), (Some(Path::new("/w")), 1)] {
            let listings = ClassListings::with_relist(Duration::ZERO);
            listed(&listings, &fs, watched, 1);
            memory
                .lock()
                .unwrap()
                .insert(PathBuf::from("/w/app/Part.cls"), "CLASS app.Part:\n");
            // Stale at once: each request starts a walk, and the next sees it.
            let limit = Instant::now() + Duration::from_secs(5);
            let mut count = 0;
            while Instant::now() < limit && count < expected {
                count = listed(&listings, &fs, watched, expected)
                    .lists
                    .iter()
                    .map(|list| list.len())
                    .sum();
                std::thread::sleep(Duration::from_millis(5));
            }
            assert_eq!(count, expected, "watched: {watched:?}");
            memory.lock().unwrap().remove(Path::new("/w/app/Part.cls"));
        }
    }

    #[test]
    fn a_missing_entry_lists_nothing_and_is_complete() {
        let walked = walk(&fs(&[]), Path::new("/nowhere"));
        assert!(walked.classes.is_empty());
        assert!(walked.complete);
    }
}
