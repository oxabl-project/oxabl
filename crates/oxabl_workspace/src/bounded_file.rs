//! Reads a file that a configuration names, with a bound: a regular file (no link, no FIFO, no
//! device) of at most the size that the caller gives.

use std::fs::File;
use std::io::{self, Read};
use std::path::Path;

/// Opens the file at `path` for one read, with no link followed. `NONBLOCK` keeps a FIFO from
/// holding the open.
///
/// # Errors
///
/// The error of the operating system, which includes the refusal of a link.
#[cfg(unix)]
pub fn open_for_check(path: &Path) -> io::Result<File> {
    use std::os::unix::fs::OpenOptionsExt;
    let flags = rustix::fs::OFlags::NOFOLLOW | rustix::fs::OFlags::NONBLOCK;
    std::fs::OpenOptions::new()
        .read(true)
        .custom_flags(flags.bits().cast_signed())
        .open(path)
}

/// Opens the file at `path` for one read. A link or reparse point is refused. A FIFO does not
/// exist on Windows.
///
/// # Errors
///
/// The error of the operating system, or the refusal of a link.
#[cfg(windows)]
pub fn open_for_check(path: &Path) -> io::Result<File> {
    oxabl_sys::security::open_no_reparse(path)
}

/// Opens the file at `path` for one read. A link is refused.
///
/// # Errors
///
/// The error of the file system, or the refusal of a link.
#[cfg(not(any(unix, windows)))]
pub fn open_for_check(path: &Path) -> io::Result<File> {
    if std::fs::symlink_metadata(path)?.file_type().is_symlink() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            "the path is a link",
        ));
    }
    File::open(path)
}

/// The bytes of the file, read once.
///
/// # Errors
///
/// The text that says why the file was not read: it is not there, it is not a regular file, or it
/// is longer than `bytes_max`.
pub fn read_bytes(path: &Path, bytes_max: u64) -> Result<Vec<u8>, String> {
    let file = open_for_check(path).map_err(|error| format!("cannot open it: {error}"))?;
    let is_regular = file.metadata().is_ok_and(|meta| meta.is_file());
    if !is_regular {
        return Err("it is not a regular file".to_string());
    }
    let mut bytes = Vec::new();
    file.take(bytes_max.saturating_add(1))
        .read_to_end(&mut bytes)
        .map_err(|error| format!("cannot read it: {error}"))?;
    if u64::try_from(bytes.len()).map_or(true, |length| length > bytes_max) {
        return Err(format!("it is longer than {bytes_max} bytes"));
    }
    Ok(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_regular_file_is_read_and_the_other_cases_say_why() {
        let held = tempfile::tempdir().unwrap();
        let dir = held.path();
        let file = dir.join("a.txt");
        std::fs::write(&file, "héllo").unwrap();
        // Six bytes: the limit itself is read and one byte over it is not.
        assert_eq!(read_bytes(&file, 6).unwrap(), "héllo".as_bytes());
        assert!(read_bytes(&file, 5).unwrap_err().contains("longer"));
        // A directory is refused on every system. Unix opens it and finds it is not a regular
        // file; Windows does not open a directory as a file at all.
        let why = read_bytes(dir, 100).unwrap_err();
        assert!(
            why.contains(if cfg!(windows) {
                "cannot open"
            } else {
                "regular"
            }),
            "{why}"
        );
        assert!(
            read_bytes(&dir.join("none"), 100)
                .unwrap_err()
                .contains("cannot open")
        );
        #[cfg(unix)]
        {
            let link = dir.join("link");
            std::os::unix::fs::symlink(&file, &link).unwrap();
            assert!(read_bytes(&link, 100).is_err());
        }
    }

    #[cfg(unix)]
    #[test]
    fn the_open_refuses_a_link() {
        let held = tempfile::tempdir().unwrap();
        let file = held.path().join("a.txt");
        let link = held.path().join("link");
        std::fs::write(&file, "x").unwrap();
        std::os::unix::fs::symlink(&file, &link).unwrap();
        assert!(open_for_check(&file).is_ok());
        assert!(open_for_check(&link).is_err());
    }

    // A FIFO does not exist on Windows.
    #[cfg(unix)]
    #[test]
    fn a_pipe_with_no_writer_is_refused_and_not_waited_for() {
        let held = tempfile::tempdir().unwrap();
        let fifo = held.path().join("pipe");
        let made = std::process::Command::new("mkfifo").arg(&fifo).status();
        assert!(made.unwrap().success());
        // An open that waits for a writer never returns, so the read runs on a thread that is
        // left behind when it fails.
        let (sender, receiver) = std::sync::mpsc::sync_channel(1);
        let asked = fifo.clone();
        std::thread::spawn(move || {
            let _sent = sender.send(read_bytes(&asked, 100));
        });
        let answer = receiver.recv_timeout(std::time::Duration::from_secs(60));
        let why = answer.expect("the open waited for a writer").unwrap_err();
        assert!(why.contains("not a regular file"), "{why}");
    }
}
