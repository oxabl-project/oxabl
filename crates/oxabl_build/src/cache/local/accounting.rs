//! The size of the cache and eviction, under the cache lock.

use std::ffi::OsStr;
use std::fs;
use std::io::ErrorKind;
use std::path::Path;
use std::time::{SystemTime, UNIX_EPOCH};

use super::super::seam::CompileKey;
use super::index::{self, Appended, Row};
use super::layout::{LAST_USED, Layout, MANIFEST};
use super::lock::Guard;
use super::manifest::Manifest;
use super::replace::replace;
use crate::files::rename_replacing;
use crate::worker::random;

/// Eviction stops at this share of the limit.
const TARGET_PERCENT: u64 = 90;

/// Every this many evictions the index is built again from the manifests, which corrects an
/// entry that the index lost (a crash between the rename of an entry and the row of it, an
/// entry of an older oxabl) or still holds (a deleted directory).
const REBUILD_EVERY: u64 = 100;

fn read_size(layout: &Layout) -> Option<u64> {
    fs::read_to_string(layout.size()).ok()?.trim().parse().ok()
}

fn write_size(layout: &Layout, size: u64) {
    replace(layout, &layout.size(), "size", |temp| {
        fs::write(temp, size.to_string())
    });
}

fn nanos(time: SystemTime) -> u64 {
    let since = time.duration_since(UNIX_EPOCH).unwrap_or_default();
    u64::try_from(since.as_nanos()).unwrap_or(u64::MAX)
}

/// Writes the index whole when an append says it has grown too long.
fn compact(guard: &Guard, layout: &Layout) {
    if let Some(loaded) = index::load(guard, layout) {
        index::write(guard, layout, &loaded.rows, loaded.since_rebuild);
    }
}

/// Makes the index of a cache that holds no entry. A cache that holds entries gets its index
/// at its first eviction, which reads the manifests: an index made here would be empty and
/// read as complete.
pub fn start_index(layout: &Layout) {
    if layout.index().exists() {
        return;
    }
    let Some(guard) = Guard::exclusive(layout) else {
        return;
    };
    if !layout.index().exists() && !holds_entries(layout) {
        index::write(&guard, layout, &[], 0);
    }
}

fn holds_entries(layout: &Layout) -> bool {
    let Ok(groups) = fs::read_dir(layout.entries()) else {
        return false;
    };
    groups
        .flatten()
        .any(|group| fs::read_dir(group.path()).is_ok_and(|mut inside| inside.next().is_some()))
}

/// Records the entries that a batch renamed into place, in the index and in the size, and
/// returns the new size, or 0 when the lock failed. An entry that the index does not know is
/// never evicted before the next rebuild of the index from the manifests. The size is a
/// hint: eviction measures the entries again.
pub fn record_stored(layout: &Layout, entries: &[(CompileKey, u64)]) -> u64 {
    let Some(guard) = Guard::exclusive(layout) else {
        return 0;
    };
    let added = entries
        .iter()
        .fold(0u64, |sum, (_, bytes)| sum.saturating_add(*bytes));
    let total = read_size(layout).unwrap_or(0).saturating_add(added);
    write_size(layout, total);
    let now = nanos(SystemTime::now());
    let rows: Vec<Row> = entries
        .iter()
        .map(|&(key, bytes)| Row {
            key,
            bytes,
            used: now,
        })
        .collect();
    append(&guard, layout, &rows);
    total
}

/// Records one batch of reads: the entries a fetch installed, and the entries it set aside
/// that are still absent.
pub fn record_used(layout: &Layout, used: &[(CompileKey, u64)], gone: &[CompileKey]) {
    if used.is_empty() && gone.is_empty() {
        return;
    }
    if !layout.index().exists() {
        return;
    }
    let Some(guard) = Guard::exclusive(layout) else {
        return;
    };
    let now = nanos(SystemTime::now());
    let mut rows: Vec<Row> = used
        .iter()
        .map(|&(key, bytes)| Row {
            key,
            bytes,
            used: now,
        })
        .collect();
    // Another process may have stored the key again since this fetch set the entry aside.
    let gone = gone.iter().filter(|key| !layout.entry(key).exists());
    rows.extend(gone.map(|&key| Row::gone(key)));
    append(&guard, layout, &rows);
}

fn append(guard: &Guard, layout: &Layout, rows: &[Row]) {
    if index::append(guard, layout, rows) == (Appended::Done { compact: true }) {
        compact(guard, layout);
    }
}

/// The key that names an entry directory, or `None` for any other name.
fn key_of(name: &OsStr) -> Option<CompileKey> {
    let text = name.to_str()?;
    let hash = blake3::Hash::from_hex(text).ok()?;
    (hash.to_hex().as_str() == text).then_some(CompileKey(*hash.as_bytes()))
}

/// Every entry of `entries/`, with its bytes from its manifest and its last use from the
/// mtime of `last-used`. This is the walk that the index saves.
fn walk(layout: &Layout) -> Vec<Row> {
    let mut rows = Vec::new();
    let Ok(groups) = fs::read_dir(layout.entries()) else {
        return rows;
    };
    for group in groups.flatten() {
        let Ok(inside) = fs::read_dir(group.path()) else {
            continue;
        };
        for entry in inside.flatten() {
            let Some(key) = key_of(&entry.file_name()) else {
                continue;
            };
            let path = entry.path();
            let bytes = fs::read_to_string(path.join(MANIFEST))
                .ok()
                .and_then(|text| Manifest::parse(&text))
                .map_or(0, |manifest| manifest.bytes());
            let used = fs::metadata(path.join(LAST_USED))
                .or_else(|_| fs::metadata(&path))
                .and_then(|meta| meta.modified())
                .map_or(0, nanos);
            rows.push(Row {
                key,
                bytes: bytes.min(u64::MAX - 1),
                used,
            });
        }
    }
    rows
}

/// What became of an entry that eviction tried to remove.
enum Removal {
    Removed,
    /// Another process, or the user, had removed it.
    Gone,
    /// It is still there.
    Failed,
}

fn remove(layout: &Layout, path: &Path) -> Removal {
    let away = layout.tmp().join(format!("gone-{}", random::token()));
    match rename_replacing(path, &away) {
        Ok(()) => {
            let _ = fs::remove_dir_all(&away);
            Removal::Removed
        }
        Err(error) if error.kind() == ErrorKind::NotFound => Removal::Gone,
        Err(_) => Removal::Failed,
    }
}

fn clear_quarantine(layout: &Layout) {
    if let Ok(held) = fs::read_dir(layout.quarantine()) {
        for item in held.flatten() {
            remove(layout, &item.path());
        }
    }
}

/// Removes the oldest of `rows`, which are sorted by last use, until `total` is at `target`.
/// Returns the rows that stay, the new total and the number of entries removed.
fn remove_oldest(
    layout: &Layout,
    rows: Vec<Row>,
    mut total: u64,
    target: u64,
) -> (Vec<Row>, u64, usize) {
    let mut kept = Vec::with_capacity(rows.len());
    let mut removed = 0;
    let mut rest = rows.into_iter();
    for row in rest.by_ref() {
        if total <= target {
            kept.push(row);
            break;
        }
        match remove(layout, &layout.entry(&row.key)) {
            Removal::Removed => {
                removed += 1;
                total = total.saturating_sub(row.bytes);
            }
            Removal::Gone => total = total.saturating_sub(row.bytes),
            Removal::Failed => kept.push(row),
        }
    }
    kept.extend(rest);
    (kept, total, removed)
}

/// Deletes the quarantine and, when the recorded size is over `limit`, the entries with the
/// oldest last use until the total is under 90 % of it. Returns the number of entries
/// removed.
///
/// It reads the index, not the entries. It builds the index from the manifests when the
/// index is missing or does not check, and every [`REBUILD_EVERY`] evictions.
pub fn evict(layout: &Layout, limit: u64) -> usize {
    let Some(guard) = Guard::exclusive(layout) else {
        return 0;
    };
    if read_size(layout).is_some_and(|size| size <= limit) {
        return 0;
    }
    clear_quarantine(layout);
    let (mut rows, since_rebuild) = match index::load(&guard, layout) {
        Some(loaded) if loaded.since_rebuild < REBUILD_EVERY => {
            (loaded.rows, loaded.since_rebuild + 1)
        }
        _ => (walk(layout), 0),
    };
    let mut total = rows
        .iter()
        .fold(0u64, |sum, row| sum.saturating_add(row.bytes));
    let mut removed = 0;
    if total > limit {
        rows.sort_unstable_by(|a, b| a.used.cmp(&b.used).then_with(|| a.key.0.cmp(&b.key.0)));
        (rows, total, removed) = remove_oldest(layout, rows, total, limit / 100 * TARGET_PERCENT);
    }
    index::write(&guard, layout, &rows, since_rebuild);
    write_size(layout, total);
    removed
}
