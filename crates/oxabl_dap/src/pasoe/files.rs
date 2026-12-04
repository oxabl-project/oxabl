//! Reads a text file that a launch configuration names, with a bound: a regular file (no link,
//! no FIFO, no device) of at most the size that the caller gives.

use std::io::Read;
use std::path::Path;

use crate::debuggee::open_for_check;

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
    file.take(bytes_max + 1)
        .read_to_end(&mut bytes)
        .map_err(|error| format!("cannot read it: {error}"))?;
    if u64::try_from(bytes.len()).map_or(true, |length| length > bytes_max) {
        return Err(format!("it is longer than {bytes_max} bytes"));
    }
    Ok(bytes)
}

/// The SHA-256 of `bytes` as 64 lower case hex digits.
#[must_use]
pub fn sha256_hex(bytes: &[u8]) -> String {
    use sha2::{Digest, Sha256};
    const DIGITS: &[u8; 16] = b"0123456789abcdef";
    let mut text = String::with_capacity(64);
    for byte in Sha256::digest(bytes) {
        text.push(char::from(DIGITS[usize::from(byte >> 4)]));
        text.push(char::from(DIGITS[usize::from(byte & 15)]));
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_regular_file_is_read_and_the_other_cases_say_why() {
        let dir = std::env::temp_dir().join(format!("oxabl-pasoe-files-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("a.txt");
        std::fs::write(&file, "héllo").unwrap();
        assert_eq!(read_bytes(&file, 100).unwrap(), "héllo".as_bytes());
        assert!(read_bytes(&file, 3).unwrap_err().contains("longer"));
        // A directory is refused on every system. Unix opens it and finds it is not a regular
        // file; Windows does not open a directory as a file at all.
        let why = read_bytes(&dir, 100).unwrap_err();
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
        std::fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn the_hash_is_sha256_in_hex() {
        assert_eq!(
            sha256_hex(b"abc"),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        );
    }
}
