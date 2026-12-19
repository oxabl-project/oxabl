use std::fs::File;
use std::io::{self, Read};
use std::path::Path;
use std::time::{SystemTime, UNIX_EPOCH};

use crate::store::FileRow;

/// A stat younger than this when taken is racy: the file can change again
/// without a new mtime, so its hash is not trusted at the next refresh.
pub const RACY_NS: i64 = 2_000_000_000;

/// What the file system says about a file: its size, its two stamps and its identity.
///
/// `ino_high`, `ino` and `dev` name the file. On Unix `ino_high` is 0 and `ino` is the
/// inode. On Windows the 128-bit file id is `ino_high` and `ino`, and `dev` is the volume
/// serial number. `ctime_ns` is the change time of the file system (`ctime`; NTFS
/// `ChangeTime`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Stat {
    pub size: u64,
    pub mtime_ns: i64,
    pub ctime_ns: i64,
    pub ino: u64,
    pub ino_high: u64,
    pub dev: u64,
}

impl Stat {
    /// The stat that stands for a path that is not there.
    pub const ABSENT: Stat = Stat {
        size: 0,
        mtime_ns: 0,
        ctime_ns: 0,
        ino: 0,
        ino_high: 0,
        dev: 0,
    };

    pub fn of_facts(facts: &oxabl_sys::FileFacts) -> Self {
        Stat {
            size: facts.len,
            mtime_ns: clamp_ns(facts.modified_time_ns),
            ctime_ns: clamp_ns(facts.change_time_ns),
            ino: facts.file_id_low,
            ino_high: facts.file_id_high,
            dev: facts.volume,
        }
    }

    /// The stat of the file at `path`, following links.
    pub fn of_path(path: &Path) -> io::Result<Self> {
        oxabl_sys::file_facts_at(path).map(|facts| Self::of_facts(&facts))
    }

    /// The stat of an open file.
    pub fn of_file(file: &File) -> io::Result<Self> {
        oxabl_sys::file_facts(file).map(|facts| Self::of_facts(&facts))
    }

    pub fn of_row(row: &FileRow) -> Self {
        Stat {
            size: row.size,
            mtime_ns: row.mtime_ns,
            ctime_ns: row.ctime_ns,
            ino: row.ino,
            ino_high: row.ino_high,
            dev: row.dev,
        }
    }
}

/// A time in nanoseconds from the epoch as the `i64` that the store keeps. A time past
/// the year 2262 or before 1677 is clamped, never wrapped.
pub fn clamp_ns(nanoseconds: i128) -> i64 {
    i64::try_from(nanoseconds).unwrap_or(if nanoseconds < 0 { i64::MIN } else { i64::MAX })
}

/// The wall clock, in nanoseconds since the Unix epoch.
pub fn now_ns() -> i64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| d.as_nanos() as i64)
}

/// The BLAKE3 hash that stands for a file whose bytes cannot be read, so that
/// it differs from the hash of any readable file.
pub fn unreadable_hash() -> [u8; 32] {
    *blake3::hash(b"\0unreadable").as_bytes()
}

/// The BLAKE3 hash that stands for a directory found where a file was looked
/// for.
pub fn directory_hash() -> [u8; 32] {
    *blake3::hash(b"\0directory").as_bytes()
}

/// The hash of the raw bytes at `path`. A directory and an unreadable file
/// have their own marker hashes.
pub fn hash_file(path: &Path, is_dir: bool) -> [u8; 32] {
    if is_dir {
        return directory_hash();
    }
    let mut bytes = Vec::new();
    match std::fs::File::open(path).and_then(|mut f| f.read_to_end(&mut bytes)) {
        Ok(_) => *blake3::hash(&bytes).as_bytes(),
        Err(_) => unreadable_hash(),
    }
}

/// What the file system says about `path` now.
#[derive(Debug, Clone, Copy)]
pub enum Probe {
    Absent,
    Present { stat: Stat, is_dir: bool },
}

/// Stat `path`, following links. Anything that stops the stat counts as absent.
pub fn probe(path: &Path) -> Probe {
    let Ok(metadata) = std::fs::metadata(path) else {
        return Probe::Absent;
    };
    match Stat::of_path(path) {
        Ok(stat) => Probe::Present {
            stat,
            is_dir: metadata.is_dir(),
        },
        Err(_) => Probe::Absent,
    }
}

/// Whether the stored hash of `old` still holds for a file that stats as
/// `stat`: the stat is equal and was not racy when it was taken.
pub fn hash_holds(old: &FileRow, stat: &Stat) -> bool {
    old.present
        && old.hash.is_some()
        && Stat::of_row(old) == *stat
        && old.observed_ns - old.mtime_ns >= RACY_NS
}

/// Whether a row taken at `observed_ns` for a file last modified at `mtime_ns`
/// is racy.
pub fn is_racy(observed_ns: i64, mtime_ns: i64) -> bool {
    observed_ns - mtime_ns < RACY_NS
}

#[cfg(test)]
mod tests {
    use super::*;

    fn facts() -> oxabl_sys::FileFacts {
        oxabl_sys::FileFacts {
            volume: 0xAAAA_0000_0000_0001,
            file_id_high: 0xBBBB_0000_0000_0002,
            file_id_low: 0xCCCC_0000_0000_0003,
            change_time_ns: 4_000_000_000,
            modified_time_ns: 5_000_000_000,
            len: 6,
        }
    }

    #[test]
    fn each_fact_of_a_file_lands_in_its_own_field() {
        let stat = Stat::of_facts(&facts());
        assert_eq!(
            stat,
            Stat {
                size: 6,
                mtime_ns: 5_000_000_000,
                ctime_ns: 4_000_000_000,
                ino: 0xCCCC_0000_0000_0003,
                ino_high: 0xBBBB_0000_0000_0002,
                dev: 0xAAAA_0000_0000_0001,
            }
        );
    }

    #[test]
    fn the_stat_of_a_file_is_what_the_system_says_of_it() {
        let dir = tempfile::TempDir::new().unwrap();
        let path = dir.path().join("a");
        std::fs::write(&path, "abc").unwrap();
        let stat = Stat::of_path(&path).unwrap();
        let facts = oxabl_sys::file_facts_at(&path).unwrap();
        assert_eq!(stat.size, 3);
        assert_ne!(stat.ino, 0, "the file id is not read");
        assert_eq!(stat.ino, facts.file_id_low);
        assert_eq!(stat.ino_high, facts.file_id_high);
        assert_eq!(stat.dev, facts.volume);
        assert_eq!(
            Stat::of_file(&std::fs::File::open(&path).unwrap()).unwrap(),
            stat
        );
    }

    #[test]
    fn two_files_never_have_one_stat() {
        let dir = tempfile::TempDir::new().unwrap();
        let (a, b) = (dir.path().join("a"), dir.path().join("b"));
        std::fs::write(&a, "x").unwrap();
        std::fs::write(&b, "x").unwrap();
        let (a, b) = (Stat::of_path(&a).unwrap(), Stat::of_path(&b).unwrap());
        assert_ne!((a.dev, a.ino_high, a.ino), (b.dev, b.ino_high, b.ino));
    }

    #[test]
    fn a_file_id_that_differs_in_its_high_half_only_is_another_file() {
        let stat = Stat::of_facts(&facts());
        let row = FileRow {
            present: true,
            size: stat.size,
            mtime_ns: stat.mtime_ns,
            ctime_ns: stat.ctime_ns,
            ino: stat.ino,
            ino_high: stat.ino_high,
            dev: stat.dev,
            hash: Some([1; 32]),
            tokens: None,
            observed_ns: stat.mtime_ns + 10 * RACY_NS,
            changed_gen: 1,
            tracked_by: 1,
        };
        assert!(hash_holds(&row, &stat));
        let other = Stat {
            ino_high: stat.ino_high + 1,
            ..stat
        };
        assert!(!hash_holds(&row, &other));
    }

    #[test]
    fn a_time_out_of_range_is_clamped_and_never_wrapped() {
        assert_eq!(clamp_ns(7), 7);
        assert_eq!(clamp_ns(-7), -7);
        assert_eq!(clamp_ns(i128::from(i64::MAX) + 1), i64::MAX);
        assert_eq!(clamp_ns(i128::from(i64::MIN) - 1), i64::MIN);
    }
}
