//! The directories under `$DLC` on a PROPATH: what an include name can reach
//! there, as the workers see it.
//!
//! A worker lists each directory with sizes and modification times. The
//! workers of the `$DLC` hash phase hash each file that the cache file does
//! not know under the same size and time, with SHA-256. The cache file is in
//! the state directory, outside the store: it holds only files that were at
//! least 2 s old when they were listed, and any damage gives an empty one.

use std::path::Path;
use std::sync::Arc;

use rustc_hash::FxHashMap;

use super::digest::sha256_bytes;
use super::tree::{Cursor, Entry, read_cache, write_bytes};
use super::{FileDigest, TreeAnswer};
use crate::worker::{Pool, PoolError};

/// The file in the state directory.
pub const FILE: &str = "dlc-tree-hashes.bin";

const MAGIC: &[u8; 8] = b"OXDLC001";

/// A file this young, in the worker's own clock, may change again in the
/// same tick and is hashed at each build.
const SETTLED_SECONDS: i64 = 2;

/// Files that one hash round takes: a worker that checks the share of the
/// others hashes every path of a round.
const ROUND: usize = 2_000;

/// A hash with the size and time it was taken at.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Row {
    size: u64,
    modified: i64,
    hash: [u8; 32],
}

/// The tree of each directory that was asked for, or why it has none.
pub type Trees = FxHashMap<String, Result<Arc<Entry>, String>>;

/// One file of a listing, with the path it has on a PROPATH.
struct Listed {
    canonical: String,
    size: u64,
    modified: i64,
    /// Old enough, in the worker's clock, that a later change shows in
    /// `modified`.
    settled: bool,
}

type Listings<'a> = Vec<(&'a String, Result<Vec<Listed>, String>)>;

/// The listing of each directory of `entries`.
fn list_all<'a>(
    pool: &mut Pool,
    entries: &'a [String],
    limit: usize,
) -> Result<Listings<'a>, PoolError> {
    let mut listings: Listings<'a> = Vec::new();
    for entry in entries {
        let listing = match pool.list_dlc_tree(entry, u64::try_from(limit).unwrap_or(u64::MAX))? {
            TreeAnswer::Absent => Err(format!("{entry} is not a directory")),
            TreeAnswer::Limit => Err(format!("{entry} holds more than {limit} files")),
            TreeAnswer::Files { files, now } => Ok(files
                .into_iter()
                .map(|file| Listed {
                    canonical: format!("{entry}/{}", file.path),
                    size: file.size,
                    modified: file.modified,
                    settled: now.saturating_sub(file.modified) >= SETTLED_SECONDS,
                })
                .collect()),
        };
        listings.push((entry, listing));
    }
    Ok(listings)
}

/// What the hash rounds found: the SHA-256 of each file, and the files that
/// could not be hashed with the reason.
struct Hashes {
    sha: FxHashMap<String, [u8; 32]>,
    failures: FxHashMap<String, &'static str>,
}

/// The hash of each of `files`: from `loaded` when the file is settled and has
/// the size and time of the row, else from the workers, in rounds.
fn hash_files(
    pool: &mut Pool,
    files: &[&Listed],
    loaded: &FxHashMap<String, Row>,
) -> Result<Hashes, PoolError> {
    let mut hashes = Hashes {
        sha: FxHashMap::default(),
        failures: FxHashMap::default(),
    };
    let mut missing: Vec<String> = Vec::new();
    for file in files {
        let held = loaded
            .get(&file.canonical)
            .filter(|row| file.settled && row.size == file.size && row.modified == file.modified);
        match held {
            Some(row) => {
                hashes.sha.insert(file.canonical.clone(), row.hash);
            }
            None => missing.push(file.canonical.clone()),
        }
    }
    missing.sort_unstable();
    missing.dedup();
    let sizes: FxHashMap<&str, u64> = files
        .iter()
        .map(|file| (file.canonical.as_str(), file.size))
        .collect();
    for round in missing.chunks(ROUND) {
        for (path, digest) in pool.hash_dlc_files(round)? {
            let sha = match (&digest, sizes.get(path.as_str())) {
                (FileDigest::File { size, sha256 }, Some(listed)) if size == listed => {
                    sha256_bytes(sha256)
                }
                _ => None,
            };
            match sha {
                Some(sha) => {
                    hashes.sha.insert(path, sha);
                }
                None => {
                    hashes
                        .failures
                        .insert(path, "it changed while the build hashed it");
                }
            }
        }
    }
    Ok(hashes)
}

/// Lists and hashes the directories `entries` (`$DLC` or `$DLC/...`), at most
/// `limit` files each. A directory that cannot be listed, or holds more
/// files, gives a reason and no tree; a worker that fails is an error.
pub fn trees(
    pool: &mut Pool,
    cache: &Path,
    entries: &[String],
    limit: usize,
) -> Result<Trees, PoolError> {
    let loaded = load(cache);
    let listings = list_all(pool, entries, limit)?;
    let files: Vec<&Listed> = listings
        .iter()
        .filter_map(|(_, listing)| listing.as_ref().ok())
        .flatten()
        .collect();
    let hashes = hash_files(pool, &files, &loaded)?;
    let rows: FxHashMap<String, Row> = files
        .iter()
        .filter(|file| file.settled)
        .filter_map(|file| {
            let hash = *hashes.sha.get(&file.canonical)?;
            let row = Row {
                size: file.size,
                modified: file.modified,
                hash,
            };
            Some((file.canonical.clone(), row))
        })
        .collect();
    if rows != loaded
        && let Some(bytes) = encode(&rows)
    {
        write_bytes(cache, bytes);
    }
    Ok(listings
        .into_iter()
        .map(|(entry, listing)| (entry.clone(), entry_of(entry, listing, &hashes)))
        .collect())
}

fn entry_of(
    entry: &str,
    listing: Result<Vec<Listed>, String>,
    hashes: &Hashes,
) -> Result<Arc<Entry>, String> {
    let mut files = Vec::new();
    for file in listing? {
        if let Some(why) = hashes.failures.get(&file.canonical) {
            return Err(format!("{}: {why}", file.canonical));
        }
        let Some(hash) = hashes.sha.get(&file.canonical) else {
            return Err(format!("{} has no hash", file.canonical));
        };
        files.push((file.canonical, *hash));
    }
    Ok(Arc::new(Entry::new(entry, files)))
}

fn load(path: &Path) -> FxHashMap<String, Row> {
    read_cache(path)
        .and_then(|bytes| decode(&bytes))
        .unwrap_or_default()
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
        let row = Row {
            size: cursor.u64()?,
            modified: cursor.i64()?,
            hash: cursor.array()?,
        };
        rows.insert(path, row);
    }
    cursor.is_empty().then_some(rows)
}

fn encode(rows: &FxHashMap<String, Row>) -> Option<Vec<u8>> {
    let mut sorted: Vec<(&String, &Row)> = rows.iter().collect();
    sorted.sort_unstable_by(|a, b| a.0.cmp(b.0));
    let mut bytes = Vec::with_capacity(rows.len() * 80 + 64);
    bytes.extend_from_slice(MAGIC);
    bytes.extend_from_slice(&u64::try_from(rows.len()).ok()?.to_le_bytes());
    for (path, row) in sorted {
        bytes.extend_from_slice(&u32::try_from(path.len()).ok()?.to_le_bytes());
        bytes.extend_from_slice(path.as_bytes());
        bytes.extend_from_slice(&row.size.to_le_bytes());
        bytes.extend_from_slice(&row.modified.to_le_bytes());
        bytes.extend_from_slice(&row.hash);
    }
    let sum = *blake3::hash(&bytes).as_bytes();
    bytes.extend_from_slice(&sum);
    Some(bytes)
}
