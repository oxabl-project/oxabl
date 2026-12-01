use std::path::Path;

use rustc_hash::FxHashMap;

use super::parallel;
use super::probe::{Probe, Stat, is_racy, probe};
use crate::output::promote::TEMP_INFIX;
use crate::store::ListingRow;

/// The digest of a directory that does not exist.
fn absent_digest() -> [u8; 32] {
    *blake3::hash(b"\0absent directory").as_bytes()
}

/// Whether a name of a directory is something a build writes there: r-code
/// (`.r`, ASCII case ignored) or a temporary file of an install. The analysis
/// never resolves a name to either, so they do not count in a listing.
pub(crate) fn is_build_output(name: &[u8]) -> bool {
    let rcode = name.len() > 2 && name[name.len() - 2..].eq_ignore_ascii_case(b".r");
    let infix = TEMP_INFIX.as_bytes();
    rcode || name.windows(infix.len()).any(|window| window == infix)
}

/// Whether a name is r-code (`.r`, ASCII case ignored).
pub(crate) fn is_rcode_name(name: &[u8]) -> bool {
    name.len() > 2 && name[name.len() - 2..].eq_ignore_ascii_case(b".r")
}

/// Whether a name is a temporary file of an install.
pub(crate) fn is_temp_name(name: &[u8]) -> bool {
    let infix = TEMP_INFIX.as_bytes();
    name.windows(infix.len()).any(|window| window == infix)
}

/// The BLAKE3 hash of the sorted entry names of `path`, each followed by a NUL
/// byte, without the names a build writes; the digest of a missing directory
/// when it cannot be listed.
fn digest_directory(path: &Path) -> [u8; 32] {
    let Ok(entries) = std::fs::read_dir(path) else {
        return absent_digest();
    };
    let mut names: Vec<Vec<u8>> = entries
        .filter_map(Result::ok)
        .map(|entry| entry.file_name().as_encoded_bytes().to_vec())
        .filter(|name| !is_build_output(name))
        .collect();
    names.sort_unstable();
    let mut hasher = blake3::Hasher::new();
    for name in names {
        hasher.update(&name);
        hasher.update(&[0]);
    }
    *hasher.finalize().as_bytes()
}

/// The current row of the listing of `path`, and whether its entries differ
/// from the stored row `old`. The stored digest stands when the directory's
/// stat is equal and was not racy.
fn current(
    path: &Path,
    old: Option<&ListingRow>,
    observed_ns: i64,
    generation: u64,
) -> (ListingRow, bool) {
    let (stat, present) = match probe(path) {
        Probe::Present { stat, .. } => (stat, true),
        Probe::Absent => (Stat::ABSENT, false),
    };
    let holds = old.is_some_and(|row| {
        present
            && row.mtime_ns == stat.mtime_ns
            && row.ctime_ns == stat.ctime_ns
            && row.ino == stat.ino
            && row.ino_high == stat.ino_high
            && !is_racy(row.observed_ns, row.mtime_ns)
    });
    if let (true, Some(row)) = (holds, old) {
        return (row.clone(), false);
    }
    let digest = if present {
        digest_directory(path)
    } else {
        absent_digest()
    };
    let changed = old.is_none_or(|row| row.digest != digest);
    let changed_gen = match old {
        Some(row) if !changed => row.changed_gen,
        _ => generation,
    };
    (
        ListingRow {
            mtime_ns: stat.mtime_ns,
            ctime_ns: stat.ctime_ns,
            ino: stat.ino,
            ino_high: stat.ino_high,
            observed_ns,
            digest,
            changed_gen,
        },
        changed,
    )
}

/// The listings of one refresh.
pub struct Listings {
    pub rows: FxHashMap<u32, ListingRow>,
    stored: FxHashMap<u32, ListingRow>,
    /// The listings whose entries changed since the store saw them.
    pub changed: Vec<u32>,
    observed_ns: i64,
    generation: u64,
}

impl Listings {
    /// Check each stored listing against its directory.
    pub fn check(
        stored: Vec<(u32, ListingRow)>,
        path_of: impl Fn(u32) -> std::path::PathBuf + Sync,
        observed_ns: i64,
        generation: u64,
    ) -> Self {
        let results = parallel::map(&stored, |(id, old)| {
            current(&path_of(*id), Some(old), observed_ns, generation)
        });
        let mut rows = FxHashMap::default();
        let mut changed = Vec::new();
        for ((id, _), (row, differs)) in stored.iter().zip(results) {
            if differs {
                changed.push(*id);
            }
            rows.insert(*id, row);
        }
        Listings {
            rows,
            stored: stored.into_iter().collect(),
            changed,
            observed_ns,
            generation,
        }
    }

    /// Start tracking a directory an analysis listed that the store did not.
    pub fn discover(&mut self, id: u32, path: &Path) {
        if !self.rows.contains_key(&id) {
            let (row, _) = current(path, None, self.observed_ns, self.generation);
            self.rows.insert(id, row);
        }
    }

    /// The rows to write for the listings in `keep`, and the ids to delete.
    pub fn rows_for(
        &self,
        keep: &rustc_hash::FxHashSet<u32>,
    ) -> (Vec<(u32, ListingRow)>, Vec<u32>) {
        let mut upsert = Vec::new();
        for (id, row) in &self.rows {
            if !keep.contains(id) {
                continue;
            }
            if self.stored.get(id) != Some(row) {
                upsert.push((*id, row.clone()));
            }
        }
        let deleted = self
            .stored
            .keys()
            .filter(|id| !keep.contains(id))
            .copied()
            .collect();
        (upsert, deleted)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A stored row of a directory whose stat is equal stands for the directory. One whose
    /// file id differs in the high half only does not: the directory was replaced.
    #[test]
    fn a_listing_with_another_high_half_of_the_file_id_is_read_again() {
        let dir = tempfile::TempDir::new().unwrap();
        std::fs::write(dir.path().join("a.p"), "x").unwrap();
        let (first, _) = current(dir.path(), None, 0, 1);
        let later = first.mtime_ns.max(first.ctime_ns) + 10 * super::super::probe::RACY_NS;
        let mut stored = first.clone();
        stored.observed_ns = later;

        let (kept, changed) = current(dir.path(), Some(&stored), later + 1, 2);
        assert!(!changed);
        assert_eq!(kept.observed_ns, later, "the stored row was not trusted");

        stored.ino_high ^= 1;
        let (read, changed) = current(dir.path(), Some(&stored), later + 1, 2);
        assert!(!changed, "the entries are the same");
        assert_eq!(
            read.observed_ns,
            later + 1,
            "the directory was not read again"
        );
        assert_eq!(read.ino_high, first.ino_high);
    }
}
