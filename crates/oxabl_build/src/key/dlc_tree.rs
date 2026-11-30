//! The directories under `$DLC` on a PROPATH: what an include name can reach
//! there, as the workers see it.
//!
//! A worker lists each directory with sizes and modification times (local
//! time less today's offset, so a daylight-saving change misses each row). The
//! workers of the `$DLC` hash phase hash each file that the cache file does
//! not know under the same size and time, with SHA-256. The cache file is
//! one for each installation, in the user cache directory, so that every
//! workspace and every new state directory shares it. It holds only files
//! that were 2 s old when they were listed, names the installation (its real
//! path and version) in its header, and any damage or difference gives an
//! empty one.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use rustc_hash::FxHashMap;

use super::digest::sha256_bytes;
use super::tree::{Cursor, Entry, read_cache, write_bytes};
use super::{FileDigest, TreeAnswer};
use crate::worker::{Pool, PoolError};

const MAGIC: &[u8; 8] = b"OXDLC002";

/// The directory of the cache files. A test build uses only a directory that
/// this variable names, so that a test never reads or writes the cache of the
/// user.
pub const DIRECTORY_VARIABLE: &str = "OXABL_DLC_CACHE_DIR";

/// The installation the workers see: where `$DLC` is, and which version.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Installation {
    pub dlc: String,
    pub version: String,
}

impl Installation {
    fn file_name(&self) -> String {
        let mut hasher = blake3::Hasher::new_derive_key("oxabl 2026-11 dlc tree cache v2");
        for part in [&self.dlc, &self.version] {
            hasher.update(&u64::try_from(part.len()).unwrap_or(u64::MAX).to_le_bytes());
            hasher.update(part.as_bytes());
        }
        format!("dlc-{}.bin", &hasher.finalize().to_hex()[..32])
    }
}

/// The cache file of `installation`, or `None` when no cache is used. The
/// directory is [`DIRECTORY_VARIABLE`], or the user cache directory when the
/// mode is `developer` (the file is trusted as the local build cache is).
/// Otherwise (`ci`, `read-only`, a test build, or no home directory) it is
/// `state_dir`, so a job that keeps its state directory keeps the hashes.
pub fn cache_file(installation: &Installation, state_dir: &Path) -> Option<PathBuf> {
    let directory = match var(DIRECTORY_VARIABLE) {
        Some(directory) => PathBuf::from(directory),
        None => user_directory().unwrap_or_else(|| state_dir.to_path_buf()),
    };
    Some(directory.join(installation.file_name()))
}

fn var(name: &str) -> Option<std::ffi::OsString> {
    std::env::var_os(name).filter(|value| !value.is_empty())
}

/// The user cache directory for the `$DLC` hashes, in `developer` mode only.
fn user_directory() -> Option<PathBuf> {
    if oxabl_common::schema_files_parsed().is_some() {
        return None;
    }
    let developer = match var("OXABL_CACHE_MODE") {
        Some(mode) => mode == "developer",
        None => var("CI").is_none(),
    };
    if !developer {
        return None;
    }
    if cfg!(target_os = "macos") {
        Some(PathBuf::from(var("HOME")?).join("Library/Caches/oxabl/dlc"))
    } else {
        match var("XDG_CACHE_HOME") {
            Some(cache) => Some(PathBuf::from(cache).join("oxabl/dlc")),
            None => Some(PathBuf::from(var("HOME")?).join(".cache/oxabl/dlc")),
        }
    }
}

/// The levels of directories that a worker reads below a `$DLC` entry. A link
/// back to a directory has a new path name at each level (the worker's
/// `FULL-PATHNAME` does not resolve links), so the depth bounds a loop. It is
/// below the 40 links that one path may cross, so a loop ends here and not
/// in a silent error of the file system.
pub const DEPTH_LIMIT: u64 = 32;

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
        let asked = u64::try_from(limit).unwrap_or(u64::MAX);
        let listing = match pool.list_dlc_tree(entry, asked, DEPTH_LIMIT)? {
            TreeAnswer::Absent => Err(format!("{entry} is not a directory")),
            TreeAnswer::Limit => Err(format!("{entry} holds more than {limit} files")),
            TreeAnswer::Deep => Err(format!(
                "{entry} has a directory more than {DEPTH_LIMIT} levels down (a link loop?)"
            )),
            TreeAnswer::Failed(why) => Err(format!("{entry}: {why}")),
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
                    sha256_bytes(sha256).ok_or("the worker gave no digest")
                }
                (FileDigest::Unreadable, _) => Err("the worker cannot read it"),
                _ => Err("it changed while the build hashed it"),
            };
            match sha {
                Ok(sha) => {
                    hashes.sha.insert(path, sha);
                }
                Err(why) => {
                    hashes.failures.insert(path, why);
                }
            }
        }
    }
    Ok(hashes)
}

/// Lists and hashes the directories `entries` (`$DLC` or `$DLC/...`), at most
/// `limit` files each. A directory that cannot be listed, or holds more
/// files, gives a reason and no tree; a worker that fails is an error. The
/// rows of the cache file for the other directories stay.
pub fn trees(
    pool: &mut Pool,
    cache: Option<(&Path, &Installation)>,
    entries: &[String],
    limit: usize,
) -> Result<Trees, PoolError> {
    let loaded = cache
        .map(|(path, installation)| load(path, installation))
        .unwrap_or_default();
    let listings = list_all(pool, entries, limit)?;
    let files: Vec<&Listed> = listings
        .iter()
        .filter_map(|(_, listing)| listing.as_ref().ok())
        .flatten()
        .collect();
    let hashes = hash_files(pool, &files, &loaded)?;
    let mut rows: FxHashMap<String, Row> = loaded
        .iter()
        .filter(|(path, _)| !entries.iter().any(|entry| in_directory(path, entry)))
        .map(|(path, row)| (path.clone(), *row))
        .collect();
    rows.extend(files.iter().filter(|file| file.settled).filter_map(|file| {
        let hash = *hashes.sha.get(&file.canonical)?;
        let row = Row {
            size: file.size,
            modified: file.modified,
            hash,
        };
        Some((file.canonical.clone(), row))
    }));
    if let Some((path, installation)) = cache
        && rows != loaded
        && let Some(bytes) = encode(&rows, installation)
    {
        write_bytes(path, bytes);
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

/// Whether the file `path` is below the directory `entry`.
fn in_directory(path: &str, entry: &str) -> bool {
    path.strip_prefix(entry)
        .is_some_and(|rest| rest.starts_with('/'))
}

fn load(path: &Path, installation: &Installation) -> FxHashMap<String, Row> {
    read_cache(path)
        .and_then(|bytes| decode(&bytes, installation))
        .unwrap_or_default()
}

fn text(cursor: &mut Cursor<'_>) -> Option<String> {
    let length = usize::try_from(u32::from_le_bytes(cursor.array()?)).ok()?;
    String::from_utf8(cursor.take(length)?.to_vec()).ok()
}

fn put_text(bytes: &mut Vec<u8>, text: &str) -> Option<()> {
    bytes.extend_from_slice(&u32::try_from(text.len()).ok()?.to_le_bytes());
    bytes.extend_from_slice(text.as_bytes());
    Some(())
}

fn decode(bytes: &[u8], installation: &Installation) -> Option<FxHashMap<String, Row>> {
    let (body, sum) = bytes.split_at_checked(bytes.len().checked_sub(32)?)?;
    if blake3::hash(body).as_bytes() != sum {
        return None;
    }
    let mut cursor = Cursor::new(body);
    if cursor.take(MAGIC.len())? != MAGIC {
        return None;
    }
    let held = Installation {
        dlc: text(&mut cursor)?,
        version: text(&mut cursor)?,
    };
    if held != *installation {
        return None;
    }
    let count = usize::try_from(cursor.u64()?).ok()?;
    let mut rows = FxHashMap::default();
    for _ in 0..count {
        let path = text(&mut cursor)?;
        let row = Row {
            size: cursor.u64()?,
            modified: cursor.i64()?,
            hash: cursor.array()?,
        };
        rows.insert(path, row);
    }
    cursor.is_empty().then_some(rows)
}

fn encode(rows: &FxHashMap<String, Row>, installation: &Installation) -> Option<Vec<u8>> {
    let mut sorted: Vec<(&String, &Row)> = rows.iter().collect();
    sorted.sort_unstable_by(|a, b| a.0.cmp(b.0));
    let mut bytes = Vec::with_capacity(rows.len() * 80 + 64);
    bytes.extend_from_slice(MAGIC);
    put_text(&mut bytes, &installation.dlc)?;
    put_text(&mut bytes, &installation.version)?;
    bytes.extend_from_slice(&u64::try_from(rows.len()).ok()?.to_le_bytes());
    for (path, row) in sorted {
        put_text(&mut bytes, path)?;
        bytes.extend_from_slice(&row.size.to_le_bytes());
        bytes.extend_from_slice(&row.modified.to_le_bytes());
        bytes.extend_from_slice(&row.hash);
    }
    let sum = *blake3::hash(&bytes).as_bytes();
    bytes.extend_from_slice(&sum);
    Some(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn installation(dlc: &str, version: &str) -> Installation {
        Installation {
            dlc: dlc.to_string(),
            version: version.to_string(),
        }
    }

    fn rows() -> FxHashMap<String, Row> {
        let row = Row {
            size: 7,
            modified: 1_700_000_000,
            hash: [9; 32],
        };
        FxHashMap::from_iter([("$DLC/tty/readme".to_string(), row)])
    }

    #[test]
    fn a_cache_file_belongs_to_the_installation_in_its_header() {
        let ours = installation("/usr/dlc", "12.8.9 12.8");
        let bytes = encode(&rows(), &ours).unwrap();
        assert_eq!(decode(&bytes, &ours), Some(rows()));
        assert_eq!(
            decode(&bytes, &installation("/usr/other", "12.8.9 12.8")),
            None
        );
        assert_eq!(
            decode(&bytes, &installation("/usr/dlc", "12.8.10 12.8")),
            None
        );
    }

    #[test]
    fn two_installations_have_two_cache_files() {
        let names = [
            installation("/usr/dlc", "12.8.9").file_name(),
            installation("/usr/other", "12.8.9").file_name(),
            installation("/usr/dlc", "12.8.10").file_name(),
        ];
        assert_eq!(
            names
                .iter()
                .collect::<std::collections::BTreeSet<_>>()
                .len(),
            3
        );
    }

    #[test]
    fn a_row_belongs_to_a_directory_only_below_it() {
        assert!(in_directory("$DLC/tty/readme", "$DLC/tty"));
        assert!(in_directory("$DLC/tty/readme", "$DLC"));
        assert!(!in_directory("$DLC/ttyx/readme", "$DLC/tty"));
        assert!(!in_directory("$DLC/tty", "$DLC/tty"));
    }
}
