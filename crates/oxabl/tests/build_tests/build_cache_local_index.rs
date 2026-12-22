//! Eviction of the local cache reads its index, and builds the index again from the entries
//! when it cannot trust it.

use crate::common;

use std::fs;
use std::path::{Path, PathBuf};
use std::time::{Duration, UNIX_EPOCH};

use common::cache::{entries, flip_a_byte, quarantined};
use oxabl::build::cache::{
    ArtifactCache, ArtifactSetRef, FetchOutcome, FetchRequest, LocalCache, MissReason, StoreOutcome,
};
use tempfile::TempDir;

use super::build_cache_local_api::{expect, fetch, file, key, reference, store};

/// Bytes in the one file of each set. The limits below count in these.
const SIZE: usize = 1000;

/// The last use of two sets must differ on a file system that rounds a time to a few
/// milliseconds.
const PAUSE: Duration = Duration::from_millis(30);

fn bytes(n: u8) -> Vec<u8> {
    vec![n; SIZE]
}

fn set(source: &Path, n: u8) -> ArtifactSetRef {
    let path = file(source, &format!("n{n}.r"), &bytes(n));
    ArtifactSetRef {
        key: key(n),
        files: vec![reference(&format!("r/n{n}.r"), &path, &bytes(n))],
    }
}

/// A cache with the sets `order`, stored one at a time with a pause before each.
fn filled(order: &[u8]) -> (TempDir, TempDir) {
    let (cache_dir, source) = (TempDir::new().unwrap(), TempDir::new().unwrap());
    let cache = LocalCache::open(cache_dir.path(), 1 << 30).unwrap();
    for &n in order {
        std::thread::sleep(PAUSE);
        assert_eq!(store(&cache, set(source.path(), n)), StoreOutcome::Stored);
    }
    (cache_dir, source)
}

/// Fetches set `n` and says whether it was installed.
fn hit(cache_dir: &Path, n: u8) -> bool {
    let stage = TempDir::new().unwrap();
    let cache = LocalCache::open(cache_dir, 1 << 30).unwrap();
    let request = FetchRequest {
        key: key(n),
        expect: expect(&[&format!("r/n{n}.r")]),
    };
    matches!(
        fetch(&cache, request, stage.path()),
        FetchOutcome::Installed { .. }
    )
}

/// One eviction with `limit`: a build that stores nothing ends in it.
fn evict(cache_dir: &Path, limit: u64) {
    let cache = LocalCache::open(cache_dir, limit).unwrap();
    assert!(cache.uploader().finish().is_empty());
}

fn entry_of(cache_dir: &Path, n: u8) -> PathBuf {
    let hex = key(n).hex();
    cache_dir.join("v1/entries").join(&hex[..2]).join(hex)
}

/// The numbers of the sets that are in `entries/`.
fn held(cache_dir: &Path, among: &[u8]) -> Vec<u8> {
    let mut held: Vec<u8> = among
        .iter()
        .copied()
        .filter(|&n| entry_of(cache_dir, n).is_dir())
        .collect();
    held.sort();
    held
}

fn index_of(cache_dir: &Path) -> PathBuf {
    cache_dir.join("v1/index")
}

fn set_last_use(cache_dir: &Path, n: u8, time: std::time::SystemTime) {
    fs::File::options()
        .write(true)
        .open(entry_of(cache_dir, n).join("last-used"))
        .unwrap()
        .set_modified(time)
        .unwrap();
}

#[test]
fn eviction_removes_the_entries_that_were_used_longest_ago_and_not_the_lowest_keys() {
    let (cache_dir, _source) = filled(&[5, 2, 6, 1, 4, 3]);

    evict(cache_dir.path(), 4000);

    assert_eq!(held(cache_dir.path(), &[1, 2, 3, 4, 5, 6]), [1, 3, 4]);
}

#[test]
fn a_hit_makes_an_entry_newer_than_the_entries_stored_after_it() {
    let (cache_dir, _source) = filled(&[1, 2, 3]);
    std::thread::sleep(PAUSE);
    assert!(hit(cache_dir.path(), 1));

    evict(cache_dir.path(), 2400);

    assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [1, 3]);
}

#[test]
fn eviction_goes_by_the_index_and_does_not_read_the_files_of_the_entries() {
    let (cache_dir, _source) = filled(&[1, 2, 3]);
    set_last_use(cache_dir.path(), 3, UNIX_EPOCH);

    evict(cache_dir.path(), 2400);

    assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [2, 3]);
}

/// What a test does to the index file.
type Damage = fn(&Path);

#[test]
fn an_index_that_is_missing_or_damaged_is_built_again_and_gives_the_eviction_of_the_files() {
    let kinds: [(&str, Damage); 7] = [
        ("missing", |index| fs::remove_file(index).unwrap()),
        ("empty", |index| fs::write(index, b"").unwrap()),
        ("text", |index| fs::write(index, b"not an index\n").unwrap()),
        ("truncated inside a row", |index| {
            let length = fs::metadata(index).unwrap().len();
            fs::File::options()
                .write(true)
                .open(index)
                .unwrap()
                .set_len(length - 20)
                .unwrap();
        }),
        ("truncated at the end of a row", |index| {
            let length = fs::metadata(index).unwrap().len();
            fs::File::options()
                .write(true)
                .open(index)
                .unwrap()
                .set_len(length - 56)
                .unwrap();
        }),
        // The file holds a header and four rows of 56 bytes: the stores of 1, 2 and 3 and
        // the hit of 1. This is the highest byte of the last use in the second row, which
        // would make entry 2 the newest.
        ("a flipped byte", |index| {
            let length = usize::try_from(fs::metadata(index).unwrap().len()).unwrap();
            let mut bytes = fs::read(index).unwrap();
            bytes[length - 3 * 56 + 47] ^= 0x40;
            fs::write(index, bytes).unwrap();
        }),
        ("a tail of garbage", |index| {
            let mut bytes = fs::read(index).unwrap();
            bytes.extend_from_slice(b"garbage");
            fs::write(index, bytes).unwrap();
        }),
    ];
    for (kind, damage) in kinds {
        let (cache_dir, _source) = filled(&[1, 2, 3]);
        std::thread::sleep(PAUSE);
        assert!(hit(cache_dir.path(), 1));
        damage(&index_of(cache_dir.path()));

        evict(cache_dir.path(), 2400);

        assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [1, 3], "{kind}");
        // The new index is the truth now: it says that entry 1 is the newest, whatever the
        // file of entry 1 says.
        set_last_use(cache_dir.path(), 1, UNIX_EPOCH);
        evict(cache_dir.path(), 1200);
        assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [1], "{kind}: after");
    }
}

#[test]
fn a_cache_that_has_entries_and_no_index_gets_one_from_its_first_eviction_and_not_from_a_store() {
    let (cache_dir, source) = filled(&[1, 2, 3]);
    fs::remove_file(index_of(cache_dir.path())).unwrap();
    std::thread::sleep(PAUSE);
    let cache = LocalCache::open(cache_dir.path(), 1 << 30).unwrap();
    assert_eq!(store(&cache, set(source.path(), 4)), StoreOutcome::Stored);
    assert!(
        !index_of(cache_dir.path()).exists(),
        "an index of one entry would read as the index of the cache"
    );

    evict(cache_dir.path(), 3000);

    assert_eq!(held(cache_dir.path(), &[1, 2, 3, 4]), [3, 4]);
    assert!(index_of(cache_dir.path()).is_file());
}

#[test]
fn a_new_cache_has_an_index_before_its_first_store() {
    let cache_dir = TempDir::new().unwrap();

    LocalCache::open(cache_dir.path(), 1 << 30).unwrap();

    assert!(index_of(cache_dir.path()).is_file());
}

#[test]
fn an_entry_that_a_fetch_set_aside_is_not_counted_against_the_limit() {
    let (cache_dir, _source) = filled(&[1, 2, 3]);
    flip_a_byte(&entry_of(cache_dir.path(), 2).join("files/r/n2.r"));
    let stage = TempDir::new().unwrap();
    let cache = LocalCache::open(cache_dir.path(), 1 << 30).unwrap();
    let outcome = fetch(
        &cache,
        FetchRequest {
            key: key(2),
            expect: expect(&["r/n2.r"]),
        },
        stage.path(),
    );
    assert_eq!(
        outcome,
        FetchOutcome::Miss {
            key: key(2),
            reason: MissReason::Corrupt
        }
    );
    assert_eq!(quarantined(cache_dir.path()), 1);

    evict(cache_dir.path(), 2400);

    assert_eq!(
        held(cache_dir.path(), &[1, 2, 3]),
        [1, 3],
        "two entries of 1000 bytes are under 2400"
    );
}

#[test]
fn an_entry_that_was_deleted_behind_the_cache_is_skipped_and_is_not_counted_in_the_size() {
    let (cache_dir, _source) = filled(&[1, 2, 3, 4]);
    fs::remove_dir_all(entry_of(cache_dir.path(), 1)).unwrap();

    evict(cache_dir.path(), 2500);

    assert_eq!(held(cache_dir.path(), &[1, 2, 3, 4]), [3, 4]);
    let size = fs::read_to_string(cache_dir.path().join("v1/size")).unwrap();
    assert_eq!(size.trim(), "2000");
}

#[test]
fn every_hundred_evictions_the_index_is_built_again_and_finds_an_entry_it_had_lost() {
    let (cache_dir, source) = filled(&[1, 2]);
    let index = index_of(cache_dir.path());
    let saved = cache_dir.path().join("index-before-3");
    fs::copy(&index, &saved).unwrap();
    let cache = LocalCache::open(cache_dir.path(), 1 << 30).unwrap();
    assert_eq!(store(&cache, set(source.path(), 3)), StoreOutcome::Stored);
    // As after a crash between the rename of entry 3 and its row.
    fs::copy(&saved, &index).unwrap();
    let evict_once = || {
        // A size that is over the limit makes the eviction read the index. It finds 2000
        // bytes in it, which is under the limit, and removes nothing.
        fs::write(cache_dir.path().join("v1/size"), "3000").unwrap();
        evict(cache_dir.path(), 2400);
    };

    for _ in 0..100 {
        evict_once();
    }
    assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [1, 2, 3]);

    evict_once();
    assert_eq!(held(cache_dir.path(), &[1, 2, 3]), [2, 3]);
}

/// Runs `operation` on another thread while this one holds the lock of the cache, and checks
/// that the operation waits for the lock and then completes.
fn waits_for_the_lock(cache_dir: &Path, operation: impl FnOnce() + Send) {
    let lock = fs::File::options()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(cache_dir.join("v1/lock"))
        .unwrap();
    lock.lock().unwrap();
    let finished = std::sync::atomic::AtomicBool::new(false);
    std::thread::scope(|scope| {
        let worker = scope.spawn(|| {
            operation();
            finished.store(true, std::sync::atomic::Ordering::SeqCst);
        });
        std::thread::sleep(Duration::from_millis(300));
        let early = finished.load(std::sync::atomic::Ordering::SeqCst);
        lock.unlock().unwrap();
        worker.join().unwrap();
        assert!(!early, "the operation did not wait for the lock");
    });
}

#[test]
fn eviction_a_store_and_a_batch_of_hits_wait_for_the_cache_lock() {
    let (cache_dir, source) = filled(&[1, 2, 3]);
    let dir = cache_dir.path();

    waits_for_the_lock(dir, || evict(dir, 2400));
    assert_eq!(held(dir, &[1, 2, 3]), [2, 3]);

    waits_for_the_lock(dir, || assert!(hit(dir, 2)));

    waits_for_the_lock(dir, || {
        let cache = LocalCache::open(dir, 1 << 30).unwrap();
        assert_eq!(store(&cache, set(source.path(), 4)), StoreOutcome::Stored);
    });
}

#[test]
fn the_index_does_not_grow_without_bound_when_one_entry_is_used_again_and_again() {
    let (cache_dir, _source) = filled(&[1]);
    let cache = LocalCache::open(cache_dir.path(), 1 << 30).unwrap();
    let stage = TempDir::new().unwrap();
    let request = || FetchRequest {
        key: key(1),
        expect: expect(&["r/n1.r"]),
    };

    let mut installed = 0;
    cache.fetch(
        (0..9000).map(|_| request()).collect(),
        stage.path(),
        &mut |outcome| installed += usize::from(matches!(outcome, FetchOutcome::Installed { .. })),
    );

    assert_eq!(installed, 9000);
    let length = fs::metadata(index_of(cache_dir.path())).unwrap().len();
    assert!(
        length < 10_000,
        "9,000 uses of one entry gave {length} bytes"
    );
    assert!(hit(cache_dir.path(), 1));
}

/// Counts a thread as ended when it drops, also when the thread panics: the other
/// threads wait for the count, and a panic that is not counted hangs the test.
struct Ended<'a>(&'a std::sync::atomic::AtomicUsize);

impl Drop for Ended<'_> {
    fn drop(&mut self) {
        self.0.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    }
}

#[test]
fn stores_hits_and_evictions_at_the_same_time_leave_no_entry_that_eviction_cannot_find() {
    const WRITERS: u8 = 4;
    const SETS: u8 = 30;
    let cache_dir = TempDir::new().unwrap();
    let source = TempDir::new().unwrap();
    let limit = 20 * SIZE as u64;
    let cache = LocalCache::open(cache_dir.path(), limit).unwrap();
    let done = std::sync::atomic::AtomicUsize::new(0);

    std::thread::scope(|scope| {
        for writer in 0..WRITERS {
            let (cache, done, source) = (&cache, &done, source.path());
            scope.spawn(move || {
                let _ended = Ended(done);
                for at in 0..SETS {
                    let n = writer * SETS + at;
                    let outcome = store(cache, set(source, n));
                    assert!(matches!(outcome, StoreOutcome::Stored), "{n}: {outcome:?}");
                }
            });
        }
        for reader in 0..2u8 {
            let (cache, done) = (&cache, &done);
            scope.spawn(move || {
                let stage = TempDir::new().unwrap();
                let mut round = 0u8;
                while done.load(std::sync::atomic::Ordering::SeqCst) < usize::from(WRITERS) {
                    let n = round.wrapping_mul(37).wrapping_add(reader) % (WRITERS * SETS);
                    round = round.wrapping_add(1);
                    let outcome = fetch(
                        cache,
                        FetchRequest {
                            key: key(n),
                            expect: expect(&[&format!("r/n{n}.r")]),
                        },
                        stage.path(),
                    );
                    assert!(matches!(
                        outcome,
                        FetchOutcome::Installed { .. } | FetchOutcome::Miss { .. }
                    ));
                }
            });
        }
        let (cache, done) = (&cache, &done);
        scope.spawn(move || {
            while done.load(std::sync::atomic::Ordering::SeqCst) < usize::from(WRITERS) {
                assert!(cache.uploader().finish().is_empty());
            }
        });
    });

    // Every entry that is on disk must be in the index: this eviction removes them all.
    evict(cache_dir.path(), 1);
    let left: Vec<PathBuf> = entries(cache_dir.path());
    assert!(left.is_empty(), "entries the index did not know: {left:?}");
}
