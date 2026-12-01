//! Reads a text file that a launch configuration names, with a bound: a regular file (no link,
//! no FIFO, no device) of at most the size that the caller gives, in UTF-8.

use std::io::Read;
use std::path::Path;

use crate::debuggee::open_for_check;

/// The text of the file.
///
/// # Errors
///
/// The text that says why the file was not read: it is not there, it is not a regular file, it is
/// longer than `bytes_max`, or it is not UTF-8.
pub fn read_text(path: &Path, bytes_max: u64) -> Result<String, String> {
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
    String::from_utf8(bytes).map_err(|_| "it is not UTF-8 text".to_string())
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
        assert_eq!(read_text(&file, 100).unwrap(), "héllo");
        assert!(read_text(&file, 3).unwrap_err().contains("longer"));
        std::fs::write(&file, [0xff, 0xfe]).unwrap();
        assert!(read_text(&file, 100).unwrap_err().contains("UTF-8"));
        assert!(read_text(&dir, 100).unwrap_err().contains("regular"));
        assert!(
            read_text(&dir.join("none"), 100)
                .unwrap_err()
                .contains("cannot open")
        );
        #[cfg(unix)]
        {
            let link = dir.join("link");
            std::os::unix::fs::symlink(&file, &link).unwrap();
            assert!(read_text(&link, 100).is_err());
        }
        std::fs::remove_dir_all(&dir).unwrap();
    }
}
