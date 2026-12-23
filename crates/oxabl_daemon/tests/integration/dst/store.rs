//! The store of the workspace index of the simulation, in memory.
//!
//! The store is one for the process, so it keeps nothing for a root that no
//! simulation asked for: the other tests of this binary have no store.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, MutexGuard, Once};

use oxabl_daemon::{IndexStore, flush_index_store, set_index_store};

/// The key and the facts of one root.
type Facts = Option<(String, Vec<u8>)>;

struct Root {
    paused: bool,
    facts: Facts,
}

static ROOTS: Mutex<Option<HashMap<PathBuf, Root>>> = Mutex::new(None);
static LOADS: AtomicUsize = AtomicUsize::new(0);

fn with_root<T>(root: &Path, act: impl FnOnce(&mut Root) -> T) -> Option<T> {
    let mut roots: MutexGuard<'_, _> = ROOTS
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    roots.as_mut()?.get_mut(root).map(act)
}

struct MemoryStore;

impl IndexStore for MemoryStore {
    fn load(&self, root: &Path, key: &str) -> Option<Vec<u8>> {
        let facts = with_root(root, |root| {
            let (stored, facts) = root.facts.as_ref()?;
            (!root.paused && stored == key).then(|| facts.clone())
        })??;
        LOADS.fetch_add(1, Ordering::Relaxed);
        Some(facts)
    }

    fn store(&self, root: &Path, key: &str, facts: &[u8]) {
        with_root(root, |root| {
            if !root.paused {
                root.facts = Some((key.to_owned(), facts.to_vec()));
            }
        });
    }
}

/// Keep the facts of `root`, a directory as the daemon names it.
pub(super) fn keep(root: &Path) {
    static INSTALL: Once = Once::new();
    INSTALL.call_once(|| set_index_store(Box::new(MemoryStore)));
    let root = oxabl_common::canonical_path(root).expect("canonicalize root");
    let mut roots = ROOTS
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    roots.get_or_insert_default().insert(
        root,
        Root {
            paused: false,
            facts: None,
        },
    );
}

/// While this lives, the store neither gives nor takes the facts of `root`.
pub(super) struct Paused(PathBuf);

pub(super) fn pause(root: &Path) -> Paused {
    let root = oxabl_common::canonical_path(root).expect("canonicalize root");
    // What the daemon under test stored comes first.
    flush_index_store();
    with_root(&root, |root| root.paused = true);
    Paused(root)
}

impl Drop for Paused {
    fn drop(&mut self) {
        // What the cold daemon stores is ignored before the pause ends.
        flush_index_store();
        with_root(&self.0, |root| root.paused = false);
    }
}

/// How many times a daemon read facts.
pub(super) fn loads() -> usize {
    LOADS.load(Ordering::Relaxed)
}
