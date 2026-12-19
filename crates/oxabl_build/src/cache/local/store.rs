//! Writing entries: each is built in `tmp/` and renamed into place whole.

use std::fs::{self, OpenOptions};
use std::path::{Path, PathBuf};

use super::accounting;
use super::hashing::{CopyError, copy_and_hash};
use super::layout::{FILES, LAST_USED, Layout, MANIFEST};
use super::manifest::{Manifest, ManifestFile};
use super::place::{open_no_follow, place};
use crate::cache::seam::{
    ArtifactSetRef, ArtifactUploader, CompileKey, NotStoredReason, RemoteOrigin, StoreOutcome,
};
use crate::files::{flush_batch, rename_replacing};
use crate::refresh::parallel;
use crate::worker::random;

/// Sets are built, on several threads, and installed in batches of this size.
const BATCH: usize = 500;

/// An entry that is complete in `tmp/`.
struct Built {
    key: CompileKey,
    directory: PathBuf,
    bytes: u64,
}

/// Builds the entry of `set` in a new directory of `tmp/`, from the files at
/// their output paths. Every file must still have the size and hash that the
/// build verified.
fn build(
    layout: &Layout,
    set: &ArtifactSetRef,
    remote: Option<&RemoteOrigin>,
) -> Result<Built, NotStoredReason> {
    let directory = layout.tmp().join(format!("entry-{}", random::token()));
    let result = fill(&directory, set, remote);
    if result.is_err() {
        let _ = fs::remove_dir_all(&directory);
    }
    result.map(|bytes| Built {
        key: set.key,
        directory,
        bytes,
    })
}

fn fill(
    directory: &Path,
    set: &ArtifactSetRef,
    remote: Option<&RemoteOrigin>,
) -> Result<u64, NotStoredReason> {
    let files_dir = directory.join(FILES);
    fs::create_dir_all(&files_dir).map_err(|_| NotStoredReason::Unavailable)?;
    let mut recorded = Vec::with_capacity(set.files.len());
    for file in &set.files {
        if !file.path.is_valid() {
            return Err(NotStoredReason::Rejected);
        }
        let target = files_dir.join(&file.path.0);
        if let Some(parent) = target.parent() {
            fs::create_dir_all(parent).map_err(|_| NotStoredReason::Unavailable)?;
        }
        place(&file.disk_path, &target).map_err(|_| NotStoredReason::Unreadable)?;
        let mut placed = open_no_follow(&target).map_err(|_| NotStoredReason::Unreadable)?;
        let digest = match copy_and_hash(&mut placed, None) {
            Ok(digest) => digest,
            Err(CopyError::Read | CopyError::Write) => {
                return Err(NotStoredReason::Unreadable);
            }
        };
        if digest.size != file.size || digest.blake3 != file.blake3 {
            return Err(NotStoredReason::ChangedOnDisk);
        }
        recorded.push(ManifestFile {
            size: digest.size,
            blake3: digest.blake3,
            path: file.path.clone(),
        });
    }
    let manifest = Manifest {
        key: set.key,
        remote: remote.cloned(),
        files: recorded,
    };
    fs::write(directory.join(MANIFEST), manifest.render())
        .map_err(|_| NotStoredReason::Unavailable)?;
    OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(true)
        .open(directory.join(LAST_USED))
        .map_err(|_| NotStoredReason::Unavailable)?;
    Ok(manifest.bytes())
}

/// Renames the built entries into `entries/` after one flush of their bytes (`syncfs` on
/// Unix, a flush of each file on Windows). An entry that another process installed first
/// is dropped.
fn install(layout: &Layout, built: Vec<Built>) -> Vec<(CompileKey, StoreOutcome, u64)> {
    if built.is_empty() {
        return Vec::new();
    }
    let _ = flush_batch(
        layout.base(),
        built.iter().map(|entry| entry.directory.clone()),
    );
    built
        .into_iter()
        .map(|entry| {
            let target = layout.entry(&entry.key);
            let outcome = match target.parent().map(fs::create_dir_all) {
                Some(Err(_)) | None => StoreOutcome::NotStored(NotStoredReason::Unavailable),
                Some(Ok(())) => match rename_replacing(&entry.directory, &target) {
                    Ok(()) => StoreOutcome::Stored,
                    Err(_) if target.join(MANIFEST).is_file() => StoreOutcome::AlreadyPresent,
                    Err(_) => StoreOutcome::NotStored(NotStoredReason::Unavailable),
                },
            };
            if outcome != StoreOutcome::Stored {
                let _ = fs::remove_dir_all(&entry.directory);
            }
            (entry.key, outcome, entry.bytes)
        })
        .collect()
}

/// Records the entries of `installed` that this process renamed into place, in the index and
/// in the size, after the rename: a row for an entry that is not there yet could be dropped by
/// an eviction in another process, and the entry would then never be evicted. Returns the
/// recorded size of the cache, or 0 when nothing was stored.
fn record(layout: &Layout, installed: &[(CompileKey, StoreOutcome, u64)]) -> u64 {
    let stored: Vec<(CompileKey, u64)> = installed
        .iter()
        .filter(|(_, outcome, _)| *outcome == StoreOutcome::Stored)
        .map(|&(key, _, bytes)| (key, bytes))
        .collect();
    match stored.is_empty() {
        true => 0,
        false => accounting::record_stored(layout, &stored),
    }
}

/// Takes the sets of one build and installs them in batches.
pub struct Uploader {
    layout: Layout,
    limit: u64,
    pending: Vec<ArtifactSetRef>,
    done: Vec<(CompileKey, StoreOutcome)>,
}

impl Uploader {
    pub fn new(layout: Layout, limit: u64) -> Uploader {
        Uploader {
            layout,
            limit,
            pending: Vec::new(),
            done: Vec::new(),
        }
    }

    fn flush(&mut self) {
        let sets = std::mem::take(&mut self.pending);
        let layout = &self.layout;
        let mut built = Vec::with_capacity(sets.len());
        for (set, result) in sets.iter().zip(parallel::map(&sets, |set| {
            match layout.entry(&set.key).join(MANIFEST).is_file() {
                true => Err(StoreOutcome::AlreadyPresent),
                false => build(layout, set, None).map_err(StoreOutcome::NotStored),
            }
        })) {
            match result {
                Ok(entry) => built.push(entry),
                Err(outcome) => self.done.push((set.key, outcome)),
            }
        }
        let installed = install(&self.layout, built);
        record(&self.layout, &installed);
        self.done.extend(
            installed
                .into_iter()
                .map(|(key, outcome, _)| (key, outcome)),
        );
    }
}

impl ArtifactUploader for Uploader {
    fn push(&mut self, set: ArtifactSetRef) {
        self.pending.push(set);
        if self.pending.len() >= BATCH {
            self.flush();
        }
    }

    fn finish(mut self: Box<Self>) -> Vec<(CompileKey, StoreOutcome)> {
        self.flush();
        accounting::evict(&self.layout, self.limit);
        self.done
    }
}

/// Stores the sets of a remote tier, with their origin, after one flush of their bytes.
/// The entries are built on several threads.
pub fn store_remote(layout: &Layout, sets: Vec<(ArtifactSetRef, RemoteOrigin)>, limit: u64) {
    let built: Vec<Built> = parallel::map(&sets, |(set, remote)| {
        match layout.entry(&set.key).join(MANIFEST).is_file() {
            true => None,
            false => build(layout, set, Some(remote)).ok(),
        }
    })
    .into_iter()
    .flatten()
    .collect();
    if built.is_empty() {
        return;
    }
    let installed = install(layout, built);
    if record(layout, &installed) > limit {
        accounting::evict(layout, limit);
    }
}
