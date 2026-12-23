//! The schema cache: where `oxabl` keeps the loaded form of the `.df` files so
//! that the next process does not parse them again.
//!
//! An entry is one file below the user cache directory, named by a hash of the
//! build of this program and of every path and byte of the `.df` files it was
//! made from (see `docs/overview.md`, "The schema cache"). It starts with a hash
//! of its key and of the bytes after it, so an entry that changed on disk is
//! not read. Any problem with the cache is a miss: the files are parsed and the
//! run goes on.

use std::ffi::OsStr;
use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use oxabl_schema::{SchemaCache, SchemaLayoutKey, SchemaSource};

use crate::cache_dir::{self, Build};

/// Entries kept in the directory. The oldest go first.
const MAX_ENTRIES: usize = 16;
/// An entry larger than this is not read.
const MAX_ENTRY_BYTES: u64 = 256 << 20;
/// A temporary file older than this is a write that did not finish.
const STALE_TEMPORARY: Duration = Duration::from_secs(3600);

/// Route the schema loads of this process through the cache, unless the
/// environment turns it off.
pub fn install() {
    if let Some(cache) = DiskCache::from_environment() {
        oxabl_pipeline::set_schema_cache(Box::new(cache));
    }
}

struct DiskCache {
    directory: PathBuf,
    /// What identifies the running build, so a new build never reads an entry
    /// of an old one.
    build: Build,
}

impl DiskCache {
    /// `None` when the cache is off: `OXABL_SCHEMA_CACHE=off`, a cache mode
    /// other than `developer` (the cache trusts every process of the user, as
    /// the local build cache does), or no known directory. With no known build (the
    /// executable cannot be read) every key is empty and no entry is read or written.
    /// It finds the build now, at the start of the process, before an update can
    /// put another executable at its path. A
    /// test build uses only a directory that `OXABL_SCHEMA_CACHE_DIR` names, so
    /// a test never reads or writes the cache of the user.
    fn from_environment() -> Option<Self> {
        if !cache_dir::enabled("OXABL_SCHEMA_CACHE") {
            return None;
        }
        Some(DiskCache {
            directory: cache_dir::directory("OXABL_SCHEMA_CACHE_DIR", "schema")?,
            build: Build::of_running_executable(),
        })
    }

    fn entry(&self, key: &str) -> PathBuf {
        self.directory.join(format!("{key}.bin"))
    }
}

impl SchemaCache for DiskCache {
    fn key(&self, files: &[SchemaSource<'_>], layout: &SchemaLayoutKey) -> String {
        let Some(build) = self.build.identity() else {
            return String::new();
        };
        let mut hasher = blake3::Hasher::new();
        hasher.update(build);
        hasher.update(&(files.len() as u64).to_le_bytes());
        for file in files {
            let path = file.path.as_os_str().as_encoded_bytes();
            hasher.update(&(path.len() as u64).to_le_bytes());
            hasher.update(path);
            hasher.update(&(file.text.len() as u64).to_le_bytes());
            hasher.update(file.text.as_bytes());
        }
        // Empty for one database, so that its key is that of its files.
        hasher.update(&layout.bytes());
        hasher.finalize().to_hex().to_string()
    }

    fn fetch(&self, key: &str) -> Option<Vec<u8>> {
        if key.is_empty() {
            return None;
        }
        cache_dir::read_entry(&self.entry(key), key, MAX_ENTRY_BYTES)
    }

    fn store(&self, key: &str, entry: &[u8]) {
        if !key.is_empty() && cache_dir::write_entry(&self.entry(key), key, entry).is_ok() {
            prune(&self.directory);
        }
    }
}

/// Whether `name` is an entry (`<64 hex digits>.bin`) or a temporary file of
/// ours (`<64 hex digits>.<pid>-<number>-<16 hex digits>.tmp`): nothing else in
/// the directory is touched.
fn kind_of(name: &OsStr) -> Option<bool> {
    let name = name.to_str()?;
    let (stem, rest) = name.split_once('.')?;
    if stem.len() != 64 || !stem.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    if rest == "bin" {
        return Some(true);
    }
    let mut parts = rest.strip_suffix(".tmp")?.split('-');
    let (pid, number, random) = (parts.next()?, parts.next()?, parts.next()?);
    let digits = |part: &str| !part.is_empty() && part.bytes().all(|b| b.is_ascii_digit());
    let random = random.len() == 16 && random.bytes().all(|b| b.is_ascii_hexdigit());
    (parts.next().is_none() && digits(pid) && digits(number) && random).then_some(false)
}

/// Removes the entries beyond `MAX_ENTRIES`, the longest unused first (a read
/// sets the time of an entry), and the temporary
/// files of writes that did not finish.
fn prune(directory: &Path) {
    let Ok(listing) = fs::read_dir(directory) else {
        return;
    };
    let now = SystemTime::now();
    let mut entries = Vec::new();
    for item in listing.flatten() {
        let Some(is_entry) = kind_of(&item.file_name()) else {
            continue;
        };
        let modified = item
            .metadata()
            .and_then(|meta| meta.modified())
            .unwrap_or(SystemTime::UNIX_EPOCH);
        if is_entry {
            entries.push((modified, item.path()));
        } else if now.duration_since(modified).unwrap_or_default() > STALE_TEMPORARY {
            let _ = fs::remove_file(item.path());
        }
    }
    entries.sort();
    let excess = entries.len().saturating_sub(MAX_ENTRIES);
    for (_, path) in entries.into_iter().take(excess) {
        let _ = fs::remove_file(path);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const KEY: &str = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";

    /// The random part of a temporary name: the pid and the number are the same
    /// in two processes with the same pid in two PID namespaces.
    fn random_part(extension: &str) -> &str {
        extension
            .strip_suffix(".tmp")
            .unwrap()
            .rsplit('-')
            .next()
            .unwrap()
    }

    #[test]
    fn two_writers_with_one_pid_and_number_get_two_temporary_names() {
        let first = cache_dir::temporary_extension();
        let second = cache_dir::temporary_extension();
        for extension in [&first, &second] {
            let name = format!("{KEY}.{extension}");
            assert_eq!(
                kind_of(OsStr::new(&name)),
                Some(false),
                "{name} is not a temporary file of ours"
            );
        }
        assert_ne!(
            random_part(&first),
            random_part(&second),
            "the random part of {first} and {second} is the same"
        );
    }
}
