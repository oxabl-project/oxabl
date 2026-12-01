//! The identity and the change stamps of a file, from one call on its handle.

use std::fs::File;
use std::io;
use std::path::Path;

/// What the platform says about a file now.
///
/// `volume`, `file_id_high` and `file_id_low` name the file itself: a rename keeps them
/// and a replacement by another file changes them. `change_time_ns` moves on any change
/// to the file or its metadata, `modified_time_ns` on a write. Both count nanoseconds
/// from the Unix epoch, and an unset time is whatever the platform stores for it.
///
/// On Unix `file_id_high` is 0, and `file_id_low` is the inode. On Windows the
/// 128-bit file id is split in two halves. A file system with no 128-bit ids (FAT32)
/// gives its 64-bit file index in `file_id_low` and 0 in `file_id_high`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileFacts {
    pub volume: u64,
    pub file_id_high: u64,
    pub file_id_low: u64,
    pub change_time_ns: i128,
    pub modified_time_ns: i128,
    pub len: u64,
}

/// The facts of an open file, read from its handle.
///
/// # Errors
///
/// Returns the operating system's error when the platform cannot answer.
pub fn file_facts(file: &File) -> io::Result<FileFacts> {
    imp::file_facts(file)
}

/// The facts of the file at `path`, following links as `stat` does.
///
/// On Windows the file opens for attribute reads only, with every share mode, so this
/// call never blocks a delete or a rename by another process.
///
/// # Errors
///
/// Returns the operating system's error when the file cannot be opened or read.
pub fn file_facts_at(path: &Path) -> io::Result<FileFacts> {
    imp::file_facts_at(path)
}

#[cfg(any(unix, test))]
const NANOSECONDS_PER_SECOND: i128 = 1_000_000_000;

/// Seconds and nanoseconds to nanoseconds from the epoch. The kernel never gives a
/// nanosecond part of a second or more, so such a value is an error, not a time.
#[cfg(any(unix, test))]
fn seconds_to_ns(seconds: i64, nanoseconds: u64) -> io::Result<i128> {
    if nanoseconds >= 1_000_000_000 {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "a nanosecond part of one second or more",
        ));
    }
    Ok(i128::from(seconds) * NANOSECONDS_PER_SECOND + i128::from(nanoseconds))
}

/// Windows ticks (100 ns since 1601-01-01) to nanoseconds from the Unix epoch.
#[cfg(any(windows, test))]
fn ticks_to_unix_ns(ticks: i64) -> i128 {
    const TICKS_BETWEEN_1601_AND_1970: i128 = 116_444_736_000_000_000;
    const NANOSECONDS_PER_TICK: i128 = 100;
    (i128::from(ticks) - TICKS_BETWEEN_1601_AND_1970) * NANOSECONDS_PER_TICK
}

/// The two halves of a 128-bit file id, as (high, low). The id is little-endian.
#[cfg(any(windows, test))]
fn split_file_id(identifier: [u8; 16]) -> (u64, u64) {
    let mut low = [0_u8; 8];
    let mut high = [0_u8; 8];
    low.copy_from_slice(&identifier[..8]);
    high.copy_from_slice(&identifier[8..]);
    (u64::from_le_bytes(high), u64::from_le_bytes(low))
}

#[cfg(unix)]
mod imp {
    use super::{FileFacts, seconds_to_ns};
    use rustix::fs::{Stat, fstat, stat};
    use std::fs::File;
    use std::io;
    use std::path::Path;

    pub(super) fn file_facts(file: &File) -> io::Result<FileFacts> {
        from_stat(&fstat(file)?)
    }

    pub(super) fn file_facts_at(path: &Path) -> io::Result<FileFacts> {
        from_stat(&stat(path)?)
    }

    /// The `stat` fields have other widths and signs on other Unix systems, so the
    /// conversion is one that checks.
    fn to_u64(value: impl TryInto<u64>) -> io::Result<u64> {
        value
            .try_into()
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidData, "a stat field out of range"))
    }

    fn from_stat(raw: &Stat) -> io::Result<FileFacts> {
        let len = u64::try_from(raw.st_size)
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidData, "a negative file size"))?;
        let facts = FileFacts {
            volume: to_u64(raw.st_dev)?,
            file_id_high: 0,
            file_id_low: to_u64(raw.st_ino)?,
            change_time_ns: seconds_to_ns(raw.st_ctime, to_u64(raw.st_ctime_nsec)?)?,
            modified_time_ns: seconds_to_ns(raw.st_mtime, to_u64(raw.st_mtime_nsec)?)?,
            len,
        };
        assert!(facts.file_id_high == 0);
        Ok(facts)
    }
}

#[cfg(windows)]
mod imp {
    use super::{FileFacts, split_file_id, ticks_to_unix_ns};
    use std::fs::{File, OpenOptions};
    use std::io;
    use std::mem::size_of;
    use std::os::windows::fs::OpenOptionsExt;
    use std::os::windows::io::AsRawHandle;
    use std::path::Path;
    use windows_sys::Win32::Foundation::{
        ERROR_INVALID_FUNCTION, ERROR_INVALID_PARAMETER, ERROR_NOT_SUPPORTED, HANDLE,
    };
    use windows_sys::Win32::Storage::FileSystem::{
        BY_HANDLE_FILE_INFORMATION, FILE_BASIC_INFO, FILE_FLAG_BACKUP_SEMANTICS, FILE_ID_INFO,
        FILE_INFO_BY_HANDLE_CLASS, FILE_READ_ATTRIBUTES, FILE_SHARE_DELETE, FILE_SHARE_READ,
        FILE_SHARE_WRITE, FileBasicInfo, FileIdInfo, GetFileInformationByHandle,
        GetFileInformationByHandleEx, GetFileSizeEx,
    };

    pub(super) fn file_facts(file: &File) -> io::Result<FileFacts> {
        let handle: HANDLE = file.as_raw_handle();
        assert!(!handle.is_null());
        let (volume, file_id_high, file_id_low) = file_identity(handle)?;
        let basic: FILE_BASIC_INFO = query(handle, FileBasicInfo)?;
        let len = file_size(handle)?;
        Ok(FileFacts {
            volume,
            file_id_high,
            file_id_low,
            change_time_ns: ticks_to_unix_ns(basic.ChangeTime),
            modified_time_ns: ticks_to_unix_ns(basic.LastWriteTime),
            len,
        })
    }

    pub(super) fn file_facts_at(path: &Path) -> io::Result<FileFacts> {
        // Attribute access and every share mode: the open never conflicts with a
        // writer, and never keeps a delete or a rename from another process waiting.
        let file = OpenOptions::new()
            .access_mode(FILE_READ_ATTRIBUTES)
            .share_mode(FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE)
            .custom_flags(FILE_FLAG_BACKUP_SEMANTICS)
            .open(path)?;
        file_facts(&file)
    }

    /// The volume serial number and the file id halves. A file system that has no
    /// `FileIdInfo` answers with the 64-bit file index of the older call.
    fn file_identity(handle: HANDLE) -> io::Result<(u64, u64, u64)> {
        match query::<FILE_ID_INFO>(handle, FileIdInfo) {
            Ok(info) => {
                let (high, low) = split_file_id(info.FileId.Identifier);
                Ok((info.VolumeSerialNumber, high, low))
            }
            Err(error) if is_unsupported(&error) => legacy_identity(handle),
            Err(error) => Err(error),
        }
    }

    fn is_unsupported(error: &io::Error) -> bool {
        let code = error.raw_os_error().and_then(|raw| u32::try_from(raw).ok());
        code == Some(ERROR_INVALID_PARAMETER)
            || code == Some(ERROR_NOT_SUPPORTED)
            || code == Some(ERROR_INVALID_FUNCTION)
    }

    fn legacy_identity(handle: HANDLE) -> io::Result<(u64, u64, u64)> {
        let mut info = BY_HANDLE_FILE_INFORMATION::default();
        // SAFETY: `handle` is a live handle that the caller's `File` owns for this
        // call, and `info` is a valid, writable `BY_HANDLE_FILE_INFORMATION`.
        let ok = unsafe { GetFileInformationByHandle(handle, &raw mut info) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        let index = (u64::from(info.nFileIndexHigh) << 32) | u64::from(info.nFileIndexLow);
        Ok((u64::from(info.dwVolumeSerialNumber), 0, index))
    }

    /// One `GetFileInformationByHandleEx` class into a value of its own struct.
    fn query<T: Default>(handle: HANDLE, class: FILE_INFO_BY_HANDLE_CLASS) -> io::Result<T> {
        let mut value = T::default();
        let size = u32::try_from(size_of::<T>()).map_err(|_| io::ErrorKind::InvalidInput)?;
        assert!(size > 0);
        // SAFETY: `handle` is a live handle for the whole call. `value` is a valid,
        // writable `T` of exactly `size` bytes, and the caller picks the `T` that the
        // `class` writes (`FILE_BASIC_INFO` for `FileBasicInfo`, `FILE_ID_INFO` for
        // `FileIdInfo`).
        let ok =
            unsafe { GetFileInformationByHandleEx(handle, class, (&raw mut value).cast(), size) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(value)
    }

    fn file_size(handle: HANDLE) -> io::Result<u64> {
        let mut size: i64 = 0;
        // SAFETY: `handle` is a live handle for the call and `size` is a writable `i64`.
        let ok = unsafe { GetFileSizeEx(handle, &raw mut size) };
        if ok == 0 {
            return Err(io::Error::last_os_error());
        }
        u64::try_from(size)
            .map_err(|_| io::Error::new(io::ErrorKind::InvalidData, "a negative file size"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn a_written_file_has_its_length_and_a_time() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.txt");
        std::fs::write(&path, b"hello").unwrap();
        let facts = file_facts_at(&path).unwrap();
        assert_eq!(facts.len, 5);
        assert!(facts.modified_time_ns > 0);
        assert!(facts.change_time_ns > 0);
        assert_ne!(facts.file_id_low | facts.file_id_high, 0);
    }

    #[test]
    fn the_handle_and_the_path_agree() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.txt");
        std::fs::write(&path, b"hello").unwrap();
        let file = File::open(&path).unwrap();
        assert_eq!(file_facts(&file).unwrap(), file_facts_at(&path).unwrap());
    }

    #[test]
    fn a_rename_keeps_identity() {
        let directory = tempfile::tempdir().unwrap();
        let before = directory.path().join("before.txt");
        let after = directory.path().join("after.txt");
        std::fs::write(&before, b"hello").unwrap();
        let original = file_facts_at(&before).unwrap();
        std::fs::rename(&before, &after).unwrap();
        let renamed = file_facts_at(&after).unwrap();
        assert_eq!(
            (original.volume, original.file_id_high, original.file_id_low),
            (renamed.volume, renamed.file_id_high, renamed.file_id_low)
        );
    }

    #[test]
    fn a_replacement_by_another_file_changes_identity() {
        let directory = tempfile::tempdir().unwrap();
        let target = directory.path().join("target.txt");
        let other = directory.path().join("other.txt");
        std::fs::write(&target, b"first").unwrap();
        std::fs::write(&other, b"second").unwrap();
        let original = file_facts_at(&target).unwrap();
        let other_facts = file_facts_at(&other).unwrap();
        assert_ne!(
            (original.file_id_high, original.file_id_low),
            (other_facts.file_id_high, other_facts.file_id_low),
            "two live files never share an id"
        );
        std::fs::rename(&other, &target).unwrap();
        let replaced = file_facts_at(&target).unwrap();
        assert_eq!(
            (replaced.file_id_high, replaced.file_id_low),
            (other_facts.file_id_high, other_facts.file_id_low),
            "the path now names the replacement"
        );
    }

    #[test]
    fn a_write_moves_the_length_and_the_change_time() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a.txt");
        std::fs::write(&path, b"one").unwrap();
        let before = file_facts_at(&path).unwrap();
        // Give a coarse file system clock time to tick.
        std::thread::sleep(std::time::Duration::from_millis(50));
        let mut file = std::fs::OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap();
        file.write_all(b"two").unwrap();
        file.sync_all().unwrap();
        let after = file_facts(&file).unwrap();
        assert_eq!(after.len, 6);
        assert!(after.change_time_ns > before.change_time_ns);
        assert!(after.modified_time_ns > before.modified_time_ns);
        assert_eq!(
            (before.volume, before.file_id_low),
            (after.volume, after.file_id_low)
        );
    }

    #[test]
    fn a_missing_file_is_an_error() {
        let directory = tempfile::tempdir().unwrap();
        let error = file_facts_at(&directory.path().join("missing")).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::NotFound);
    }

    #[test]
    fn a_directory_has_facts_too() {
        let directory = tempfile::tempdir().unwrap();
        let facts = file_facts_at(directory.path()).unwrap();
        assert_ne!(facts.file_id_low | facts.file_id_high, 0);
    }

    #[test]
    fn ticks_count_from_1601_and_the_epoch_is_zero() {
        assert_eq!(ticks_to_unix_ns(116_444_736_000_000_000), 0);
        assert_eq!(ticks_to_unix_ns(116_444_736_000_000_001), 100);
        assert_eq!(ticks_to_unix_ns(116_444_736_010_000_000), 1_000_000_000);
        assert!(ticks_to_unix_ns(0) < 0);
    }

    #[test]
    fn a_file_id_splits_little_endian() {
        let mut identifier = [0_u8; 16];
        identifier[0] = 1;
        identifier[8] = 2;
        assert_eq!(split_file_id(identifier), (2, 1));
    }

    #[test]
    fn a_nanosecond_part_of_a_second_is_refused() {
        assert_eq!(seconds_to_ns(2, 5).unwrap(), 2_000_000_005);
        assert_eq!(seconds_to_ns(-1, 0).unwrap(), -1_000_000_000);
        assert!(seconds_to_ns(0, 1_000_000_000).is_err());
    }
}
