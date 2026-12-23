//! The disk side of the store of the workspace index
//! (`docs/design/workspace-index-store.md`): one directory for each workspace
//! root below the cache directory, and one file in it for each build.

mod old;

use std::path::{Path, PathBuf};

use crate::cache_dir::{self, Build};

/// Facts larger than this are not written and not read.
const FACTS_BYTES_MAX: u64 = 256 << 20;

/// The store is not written with less than this free on its file system.
const FREE_BYTES_MIN: u64 = 1 << 30;

/// Let the daemon of this process keep its workspace index on disk, unless the
/// environment turns it off.
pub fn install() {
    if let Some(store) = DiskStore::from_environment() {
        oxabl_daemon::set_index_store(Box::new(store));
    }
}

struct DiskStore {
    directory: PathBuf,
    build: Build,
}

impl DiskStore {
    /// `None` under the rules of the schema cache: `OXABL_INDEX_STORE=off`, a
    /// cache mode other than `developer`, or no known directory. A test build
    /// uses only the directory that `OXABL_INDEX_STORE_DIR` names.
    fn from_environment() -> Option<Self> {
        if !cache_dir::enabled("OXABL_INDEX_STORE") {
            return None;
        }
        Some(DiskStore {
            directory: cache_dir::directory("OXABL_INDEX_STORE_DIR", "index")?,
            build: Build::of_running_executable(),
        })
    }

    /// The file of this build for `root`, and the key of the entry in it.
    /// `None` when the build or the root is not known.
    fn entry(&self, root: &Path, key: &str) -> Option<(PathBuf, String)> {
        let build = blake3::Hash::from_bytes(*self.build.identity()?).to_hex();
        let root = std::fs::canonicalize(root).ok()?;
        let root = blake3::hash(root.as_os_str().as_encoded_bytes()).to_hex();
        let file = self
            .directory
            .join(root.as_str())
            .join(format!("{build}.facts"));
        Some((file, format!("{build}{root}{key}")))
    }
}

impl oxabl_daemon::IndexStore for DiskStore {
    fn load(&self, root: &Path, key: &str) -> Option<Vec<u8>> {
        let (file, key) = self.entry(root, key)?;
        cache_dir::read_entry(&file, &key, FACTS_BYTES_MAX)
    }

    fn store(&self, root: &Path, key: &str, facts: &[u8]) {
        if facts.len() as u64 >= FACTS_BYTES_MAX {
            return;
        }
        let Some((file, key)) = self.entry(root, key) else {
            return;
        };
        if free_bytes(&self.directory).is_none_or(|free| free >= FREE_BYTES_MIN) {
            // A store that cannot be written costs the next start a full pass.
            if let Err(error) = cache_dir::write_entry(&file, &key, facts) {
                oxabl_daemon::stderr::log(&format!(
                    "oxabl: the workspace index is not stored: {error}"
                ));
            }
        }
        old::remove(&self.directory, &file);
    }
}

/// [`cache_dir::free_bytes`], or in a test build what the test says is free.
fn free_bytes(directory: &Path) -> Option<u64> {
    if oxabl_common::INJECTION_ENABLED
        && let Some(free) = std::env::var_os("OXABL_TEST_INDEX_STORE_FREE_BYTES")
    {
        return free.to_str()?.parse().ok();
    }
    cache_dir::free_bytes(directory)
}
