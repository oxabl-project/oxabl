//! The store of the workspace index (`docs/design/workspace-index-store.md`):
//! the facts of a kept pass, which the first pass of the next process starts
//! from.
//!
//! The store is not a second source of answers. [`load`] makes a [`KeptPass`]
//! of the stored facts, and the incremental pass finds what changed since then,
//! as it does after any pass.

use std::hash::Hash;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Condvar, Mutex, MutexGuard, OnceLock};
use std::time::{Duration, Instant};

use oxabl_pipeline::PipelineConfig;
use oxabl_workspace::{DirEntry, EncodedFileSystem, FileSystem};

use super::codec::{self, Read, Record, Stored, StoredFile};
use super::{
    BufferedBlake3, ConfigKey, Entry, Input, KeptPass, Listing, PathTable, ReadStamp, Watch,
    parallel, table_symbols,
};
use crate::session::FileStamp;

/// Where the bytes of the store are. The daemon owns their format.
pub trait IndexStore: Send + Sync {
    /// The bytes that [`store`](Self::store) last took for `root` with `key`
    /// from this build.
    fn load(&self, root: &Path, key: &str) -> Option<Vec<u8>>;
    fn store(&self, root: &Path, key: &str, facts: &[u8]);
}

/// How long the facts of an incremental pass wait for a newer pass, so that a
/// series of edits gives one write.
const WRITE_DELAY: Duration = Duration::from_secs(30);

/// How long the end of a process waits for the writes. A slow disk loses them.
const FLUSH_WAIT_MAX: Duration = Duration::from_secs(10);

static STORE: OnceLock<Box<dyn IndexStore>> = OnceLock::new();

/// Keep the workspace index in `store` for the rest of the process. A process
/// that installs none has no store.
pub fn set_index_store(store: Box<dyn IndexStore>) {
    STORE.get_or_init(move || store);
}

/// The pass that the store holds for `root` with `config`, with no graph. Its
/// records are what a pass saw then: the incremental pass compares each one
/// with the file system.
pub(crate) fn load(root: &Path, config: &PipelineConfig, jobs: usize) -> Option<Arc<KeptPass>> {
    let bytes = STORE.get()?.load(root, &key(config))?;
    let stored = codec::decode(&bytes)?;
    KeptPass::from_stored(stored, config, jobs).map(Arc::new)
}

/// A pass whose facts wait for the writer.
struct Write {
    root: PathBuf,
    config: Arc<PipelineConfig>,
    kept: Arc<KeptPass>,
    due: Instant,
}

struct Writes {
    /// At most one for each root: a newer pass replaces one that waits.
    waiting: Vec<Write>,
    /// The writer has taken a pass and has not ended it.
    writing: bool,
    started: bool,
    /// Callers of [`flush_index_store`]: while there is one, nothing waits for
    /// its time.
    flushing: u32,
}

static WRITES: Mutex<Writes> = Mutex::new(Writes {
    waiting: Vec::new(),
    writing: false,
    started: false,
    flushing: 0,
});
static WRITES_MOVED: Condvar = Condvar::new();

fn writes() -> MutexGuard<'static, Writes> {
    WRITES
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

/// Write the facts of `kept`, which `analysed` files of its pass changed, on a
/// thread that no request waits for. A pass that analysed every file is written
/// at once, and another one after [`WRITE_DELAY`].
pub(crate) fn write_behind(
    root: PathBuf,
    config: Arc<PipelineConfig>,
    kept: Arc<KeptPass>,
    analysed: usize,
) {
    // A pass that analysed nothing left the facts as they were.
    if STORE.get().is_none() || analysed == 0 {
        return;
    }
    let delay = if analysed >= kept.files.len() {
        Duration::ZERO
    } else {
        write_delay()
    };
    let mut writes = writes();
    if !writes.started {
        let spawned = std::thread::Builder::new()
            .name("oxabl-index-store".to_owned())
            .spawn(write_waiting);
        if let Err(error) = spawned {
            crate::stderr::log(&format!(
                "oxabl: the workspace index is not stored: {error}"
            ));
            return;
        }
        writes.started = true;
    }
    writes.waiting.retain(|waiting| waiting.root != root);
    writes.waiting.push(Write {
        root,
        config,
        kept,
        due: Instant::now() + delay,
    });
    WRITES_MOVED.notify_all();
}

/// [`WRITE_DELAY`], or in a test build what the test asks for.
fn write_delay() -> Duration {
    if oxabl_common::INJECTION_ENABLED
        && let Some(millis) = std::env::var_os("OXABL_TEST_INDEX_STORE_DELAY_MS")
        && let Some(millis) = millis.to_str().and_then(|millis| millis.parse().ok())
    {
        return Duration::from_millis(millis);
    }
    WRITE_DELAY
}

/// The writer: one pass at a time, so an older pass never replaces a newer one.
fn write_waiting() {
    let mut writes = writes();
    loop {
        let now = Instant::now();
        let flushing = writes.flushing > 0;
        let due = writes
            .waiting
            .iter()
            .position(|write| flushing || write.due <= now);
        let Some(at) = due else {
            let next = writes.waiting.iter().map(|write| write.due).min();
            writes = match next {
                Some(next) => wait_at_most(writes, next.saturating_duration_since(now)),
                None => WRITES_MOVED
                    .wait(writes)
                    .unwrap_or_else(|poisoned| poisoned.into_inner()),
            };
            continue;
        };
        let write = writes.waiting.swap_remove(at);
        writes.writing = true;
        drop(writes);
        // A panic costs this write, not the writer.
        if std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| write_one(&write))).is_err() {
            crate::stderr::log("oxabl: the workspace index is not stored: the writer panicked");
        }
        drop(write);
        writes = self::writes();
        writes.writing = false;
        WRITES_MOVED.notify_all();
    }
}

/// Wait until the writes move, for `limit` at most.
fn wait_at_most(
    writes: MutexGuard<'static, Writes>,
    limit: Duration,
) -> MutexGuard<'static, Writes> {
    WRITES_MOVED
        .wait_timeout(writes, limit)
        .unwrap_or_else(|poisoned| poisoned.into_inner())
        .0
}

fn write_one(write: &Write) {
    let Some(store) = STORE.get() else {
        return;
    };
    let stored = write.kept.to_stored();
    if let Some(facts) = stored.and_then(|stored| codec::encode(&stored)) {
        store.store(&write.root, &key(&write.config), &facts);
    }
}

/// Write every pass that waits for the store now, and wait for the writes, for
/// [`FLUSH_WAIT_MAX`] at most.
pub fn flush_index_store() {
    let deadline = Instant::now() + FLUSH_WAIT_MAX;
    let mut writes = writes();
    writes.flushing += 1;
    WRITES_MOVED.notify_all();
    while writes.writing || !writes.waiting.is_empty() {
        let left = deadline.saturating_duration_since(Instant::now());
        if left.is_zero() {
            break;
        }
        writes = wait_at_most(writes, left);
    }
    writes.flushing -= 1;
}

/// A hash of everything of `config` that an analysis can read. Across two
/// processes nothing else says that the configuration changed.
fn key(config: &PipelineConfig) -> String {
    let mut hashing = BufferedBlake3::new();
    ConfigKey::of(config, false).hash(&mut hashing);
    // Every field is named, so a new one is a decision here.
    let PipelineConfig {
        // In `ConfigKey`.
        include_paths: _,
        root_relative_include_paths: _,
        lint_severities: _,
        schema: _,
        schema_loaded: _,
        preprocessor: _,
        run_extensions: _,
        case_insensitive_lookup: _,
        decoding: _,
        root_extensions: _,
        features: _,
        dotnet: _,
        // No analysis reads these.
        style: _,
        baseline: _,
        unused: _,
        routes: _,
        dlc_include_paths,
        dlc_sources,
        schema_files,
        schema_layout,
        source_excludes,
        config_root,
        has_assemblies,
        has_unlisted_include_paths,
        external_packages,
        entry_classes,
    } = config;
    (dlc_include_paths, dlc_sources, schema_files, schema_layout).hash(&mut hashing);
    (
        source_excludes,
        config_root,
        external_packages,
        entry_classes,
    )
        .hash(&mut hashing);
    (has_assemblies, has_unlisted_include_paths).hash(&mut hashing);
    hashing.digest().to_hex().to_string()
}

/// The hash of the names and kinds of the entries of a directory.
pub(super) fn listing_hash(disk: &dyn FileSystem, dir: &Path) -> Option<[u8; 32]> {
    let mut entries = disk.list_dir(dir)?;
    entries.sort_unstable_by(|left, right| left.name.cmp(&right.name));
    let mut hasher = blake3::Hasher::new();
    for DirEntry { name, is_dir } in &entries {
        hasher.update(&(name.len() as u64).to_le_bytes());
        hasher.update(name.as_bytes());
        hasher.update(&[u8::from(*is_dir)]);
    }
    Some(*hasher.finalize().as_bytes())
}

/// What the store keeps of `input`, or `None` when a later process could not
/// see whether it changed.
fn record_of(input: &Input) -> Option<Record> {
    let read = match &input.read {
        None => Read::No,
        Some(None) => Read::Exists,
        Some(Some(stamp)) => Read::Text {
            hash: *stamp.hash?.as_bytes(),
            tokens: stamp.tokens,
        },
    };
    let listed = match &input.listed {
        None => None,
        Some(listing) => Some(listing.as_ref()?.entries?),
    };
    Some(Record {
        read,
        absent: input.absent,
        listed,
    })
}

/// The record that a pass keeps of `path`, from what the store holds of it.
fn input_of(path: &Path, record: &Record, disk: &EncodedFileSystem) -> Input {
    let read = match record.read {
        Read::No => None,
        Read::Exists => Some(None),
        Read::Text { hash, tokens } => Some(Some(ReadStamp {
            hash: Some(blake3::Hash::from_bytes(hash)),
            tokens,
            // No stamp says that the file is as it was: the pass reads it.
            disk: None,
        })),
    };
    let listed = record.listed.map(|stored| {
        let stamp = FileStamp::capture(path.to_path_buf());
        // A directory with other entries gets no stamp: it counts as changed.
        (listing_hash(disk, path) == Some(stored)).then_some(Listing {
            stamp,
            entries: Some(stored),
        })
    });
    Input {
        read,
        absent: record.absent,
        listed,
        watch: Watch::Unknown,
    }
}

impl KeptPass {
    /// The facts of the pass that a later process can check. A file whose part
    /// or one of whose inputs cannot be stored is left out: that process
    /// analyses it again.
    fn to_stored(&self) -> Option<Stored> {
        let checkable: Vec<Option<Record>> =
            self.inputs.iter().map(|input| record_of(input)).collect();
        let mut renumbered: Vec<Option<u32>> = vec![None; self.inputs.len()];
        let (mut paths, mut records, mut files) = (Vec::new(), Vec::new(), Vec::new());
        for path in self.files.iter() {
            let entry = self.entries.get(path)?;
            let all_checkable = entry
                .inputs
                .iter()
                .all(|&id| checkable[id as usize].is_some());
            if entry.file.part.view().is_none() || !all_checkable {
                continue;
            }
            let mut inputs = Vec::with_capacity(entry.inputs.len());
            for &id in entry.inputs.iter() {
                let at = id as usize;
                let new = match renumbered[at] {
                    Some(new) => new,
                    None => {
                        let new = u32::try_from(paths.len()).ok()?;
                        paths.push(self.table.paths[at].clone());
                        records.push(checkable[at]?);
                        renumbered[at] = Some(new);
                        new
                    }
                };
                inputs.push(new);
            }
            inputs.sort_unstable();
            let own = *self.table.ids.get(path)?;
            files.push(StoredFile {
                id: renumbered[own as usize]?,
                file: Arc::clone(&entry.file),
                inputs: inputs.into(),
                shared: entry.shared.clone(),
            });
        }
        Some(Stored {
            paths,
            records,
            files,
            scanned: self.scanned,
        })
    }

    /// `None` when two stored paths are one path.
    fn from_stored(stored: Stored, config: &PipelineConfig, jobs: usize) -> Option<KeptPass> {
        let Stored {
            paths,
            records,
            files,
            scanned,
        } = stored;
        let disk = config.file_system();
        let read: Vec<(&PathBuf, &Record)> = paths.iter().zip(&records).collect();
        let inputs = parallel(&read, jobs, |(path, record)| {
            Arc::new(input_of(path, record, &disk))
        });
        let mut table = PathTable::default();
        for path in &paths {
            table.id(path);
        }
        // The codec compares the spellings, the table the paths.
        if table.paths.len() != inputs.len() {
            return None;
        }
        let mut kept = KeptPass::empty(ConfigKey::of(config, false));
        kept.files = Arc::new(
            files
                .iter()
                .map(|file| paths[file.id as usize].clone())
                .collect(),
        );
        kept.entries = files
            .into_iter()
            .map(|file| {
                let entry = Entry {
                    file: file.file,
                    inputs: file.inputs,
                    shared: file.shared,
                };
                (paths[file.id as usize].clone(), entry)
            })
            .collect();
        kept.table = Arc::new(table);
        kept.inputs = inputs;
        kept.scanned = scanned;
        kept.tables = table_symbols(config).into_iter().map(Arc::new).collect();
        Some(kept)
    }
}
