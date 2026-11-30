//! Answers to `HASH` and `HASHSET`.

use std::os::unix::ffi::OsStrExt;
use std::path::{Path, PathBuf};

use sha2::{Digest, Sha256};

/// What the worker finds at one path.
pub enum Hashed {
    File {
        size: u64,
        sha256: String,
    },
    Dir,
    None,
    /// A file that exists and cannot be read.
    Unreadable,
}

impl Hashed {
    /// The digest word of a `HASHSET` list line.
    fn digest_word(&self) -> String {
        match self {
            Hashed::File { sha256, .. } => sha256.clone(),
            Hashed::Dir => "dir".to_string(),
            Hashed::None => "none".to_string(),
            Hashed::Unreadable => "unreadable".to_string(),
        }
    }
}

fn resolve(path: &str, dlc: &Path) -> PathBuf {
    if path == "$DLC" {
        dlc.to_path_buf()
    } else if let Some(rest) = path.strip_prefix("$DLC/") {
        dlc.join(rest)
    } else {
        PathBuf::from(path)
    }
}

pub fn hash(path: &str, dlc: &Path) -> Hashed {
    let resolved = resolve(path, dlc);
    match std::fs::metadata(&resolved) {
        Ok(meta) if meta.is_dir() => Hashed::Dir,
        Ok(_) => match std::fs::read(&resolved) {
            Ok(bytes) => Hashed::File {
                size: bytes.len() as u64,
                sha256: hex(&Sha256::digest(&bytes)),
            },
            Err(_) => Hashed::Unreadable,
        },
        Err(_) => Hashed::None,
    }
}

/// One regular file below a listed directory.
pub struct TreeFile {
    /// The bytes of the path, as the file system gives them.
    pub path: Vec<u8>,
    pub size: u64,
    pub modified: i64,
}

/// What a `HASHTREE` finds.
pub enum Listed {
    Files {
        files: Vec<TreeFile>,
        now: i64,
    },
    None,
    Limit,
    /// A directory lies deeper than the depth limit of the request.
    Deep,
}

fn seconds(time: std::time::SystemTime) -> i64 {
    time.duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |since| i64::try_from(since.as_secs()).unwrap_or(0))
}

/// Lists the regular files below the directory `path`, links followed, as the
/// real worker does. The worker's `FULL-PATHNAME` does not resolve a link, so
/// it cannot tell that a link leads back to a directory it read: `depth`
/// levels and `limit` directories and files bound the walk, as in the driver.
pub fn list_tree(path: &str, limit: usize, depth: usize, dlc: &Path) -> Listed {
    let root = resolve(path, dlc);
    if !root.is_dir() {
        return Listed::None;
    }
    let mut files = Vec::new();
    let mut directories = 1;
    // Breadth first, as the driver reads its queue of directories.
    let mut pending = std::collections::VecDeque::from([(root, Vec::new(), 0)]);
    while let Some((directory, prefix, level)) = pending.pop_front() {
        let Ok(read) = std::fs::read_dir(&directory) else {
            continue;
        };
        for item in read.flatten() {
            let mut name = prefix.clone();
            name.extend_from_slice(item.file_name().as_bytes());
            let Ok(meta) = std::fs::metadata(item.path()) else {
                continue;
            };
            if meta.is_dir() {
                if level + 1 > depth {
                    return Listed::Deep;
                }
                directories += 1;
                if directories > limit {
                    return Listed::Limit;
                }
                name.push(b'/');
                pending.push_back((item.path(), name, level + 1));
            } else if meta.is_file() {
                if files.len() >= limit {
                    return Listed::Limit;
                }
                files.push(TreeFile {
                    path: name,
                    size: meta.len(),
                    modified: meta.modified().map_or(0, seconds),
                });
            }
        }
    }
    Listed::Files {
        files,
        now: seconds(std::time::SystemTime::now()),
    }
}

/// The SHA-256 of the lines `<path> TAB <digest> LF` of a sorted path list.
pub fn hash_set(paths: &[String], dlc: &Path) -> String {
    let mut text = String::new();
    for path in paths {
        text.push_str(path);
        text.push('\t');
        text.push_str(&hash(path, dlc).digest_word());
        text.push('\n');
    }
    hex(&Sha256::digest(text.as_bytes()))
}

fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|byte| format!("{byte:02x}")).collect()
}
