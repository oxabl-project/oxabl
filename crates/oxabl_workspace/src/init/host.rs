//! File system seam for `oxabl init`. Every read and directory listing carries
//! an explicit upper bound so a malformed tree or huge file cannot exhaust
//! memory.

use std::fs::File;
use std::io::Read;
use std::path::{Path, PathBuf};

/// Failure when reading a file through [`Host::read`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ReadError {
    /// The file does not exist.
    Missing,
    /// The file exceeds `bytes_max`.
    TooLarge { bytes_max: u64 },
    /// Any other I/O failure.
    Failed(String),
}

/// What exists at a path, following symbolic links.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    Missing,
    File,
    Directory,
    Other,
}

/// One entry from [`Host::list`]. Symbolic links are not followed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Listed {
    pub name: String,
    pub kind: ListedKind,
}

/// Entry kind returned by [`Host::list`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ListedKind {
    File,
    Directory,
    Link,
    Other,
}

/// Result of listing one directory through [`Host::list`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Listing {
    pub entries: Vec<Listed>,
    pub truncated: bool,
}

/// Read-only file system view used by `oxabl init`.
pub trait Host {
    /// Read the bytes of `path`, failing with [`ReadError::TooLarge`] when its
    /// size exceeds `bytes_max`.
    fn read(&self, path: &Path, bytes_max: u64) -> Result<Vec<u8>, ReadError>;

    /// Classify `path`, following symbolic links.
    fn kind(&self, path: &Path) -> Kind;

    /// List at most `entries_max` UTF-8 entries of `directory`, sorted by name.
    fn list(&self, directory: &Path, entries_max: u32) -> Result<Listing, String>;

    /// Return the canonical form of `path`, or `None` when it cannot be resolved.
    fn canonical(&self, path: &Path) -> Option<PathBuf>;
}

/// [`Host`] backed by `std::fs`.
pub struct RealHost;

impl Host for RealHost {
    fn read(&self, path: &Path, bytes_max: u64) -> Result<Vec<u8>, ReadError> {
        let file = match File::open(path) {
            Ok(file) => file,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                return Err(ReadError::Missing);
            }
            Err(error) => return Err(ReadError::Failed(error.to_string())),
        };
        let metadata = file
            .metadata()
            .map_err(|error| ReadError::Failed(error.to_string()))?;
        if metadata.len() > bytes_max {
            return Err(ReadError::TooLarge { bytes_max });
        }
        let capacity = usize::try_from(metadata.len()).unwrap_or(0);
        let mut bytes = Vec::with_capacity(capacity);
        let limit = bytes_max.saturating_add(1);
        file.take(limit)
            .read_to_end(&mut bytes)
            .map_err(|error| ReadError::Failed(error.to_string()))?;
        if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > bytes_max {
            return Err(ReadError::TooLarge { bytes_max });
        }
        Ok(bytes)
    }

    fn kind(&self, path: &Path) -> Kind {
        match std::fs::metadata(path) {
            Ok(metadata) if metadata.is_file() => Kind::File,
            Ok(metadata) if metadata.is_dir() => Kind::Directory,
            Ok(_) => Kind::Other,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Kind::Missing,
            Err(_) => Kind::Other,
        }
    }

    fn list(&self, directory: &Path, entries_max: u32) -> Result<Listing, String> {
        let reader = std::fs::read_dir(directory).map_err(|error| error.to_string())?;
        let max_count = usize::try_from(entries_max).unwrap_or(usize::MAX);
        let mut entries = Vec::new();
        let mut truncated = false;
        for (seen, entry_result) in reader.enumerate() {
            let entry = entry_result.map_err(|error| error.to_string())?;
            if seen >= max_count {
                truncated = true;
                break;
            }
            let Ok(name) = entry.file_name().into_string() else {
                // Skipping a non-UTF-8 entry makes the listing incomplete.
                truncated = true;
                continue;
            };
            let kind = match entry.file_type() {
                Ok(ft) if ft.is_symlink() => ListedKind::Link,
                Ok(ft) if ft.is_dir() => ListedKind::Directory,
                Ok(ft) if ft.is_file() => ListedKind::File,
                Ok(_) | Err(_) => ListedKind::Other,
            };
            entries.push(Listed { name, kind });
        }
        entries.sort_by(|left, right| left.name.cmp(&right.name));
        Ok(Listing { entries, truncated })
    }

    fn canonical(&self, path: &Path) -> Option<PathBuf> {
        oxabl_common::canonical_path(path).ok()
    }
}

#[cfg(test)]
pub(crate) mod test_host {
    use std::collections::{BTreeMap, BTreeSet};
    use std::path::{Component, Path, PathBuf};

    use super::{Host, Kind, Listed, ListedKind, Listing, ReadError};

    /// In-memory [`Host`] for unit tests.
    #[derive(Default)]
    pub(crate) struct MemoryHost {
        files: BTreeMap<PathBuf, Vec<u8>>,
        dirs: BTreeSet<PathBuf>,
        links: BTreeMap<PathBuf, PathBuf>,
        unreadable_dirs: BTreeSet<PathBuf>,
    }

    impl MemoryHost {
        pub(crate) fn new() -> Self {
            Self::default()
        }

        pub(crate) fn add_dir(&mut self, path: impl AsRef<Path>) {
            let normalized = normalize_path(path.as_ref());
            let mut current = PathBuf::new();
            for component in normalized.components() {
                current.push(component);
                self.dirs.insert(current.clone());
            }
        }

        pub(crate) fn add_file(&mut self, path: impl AsRef<Path>, bytes: impl Into<Vec<u8>>) {
            let normalized = normalize_path(path.as_ref());
            if let Some(parent) = normalized.parent() {
                self.add_dir(parent);
            }
            self.files.insert(normalized, bytes.into());
        }

        pub(crate) fn add_link(&mut self, path: impl AsRef<Path>, target: impl AsRef<Path>) {
            let normalized = normalize_path(path.as_ref());
            if let Some(parent) = normalized.parent() {
                self.add_dir(parent);
            }
            self.links
                .insert(normalized, normalize_path(target.as_ref()));
        }

        pub(crate) fn fail_dir(&mut self, path: impl AsRef<Path>) {
            let normalized = normalize_path(path.as_ref());
            self.add_dir(&normalized);
            self.unreadable_dirs.insert(normalized);
        }

        fn resolve_link(&self, path: &Path) -> PathBuf {
            let mut current = normalize_path(path);
            for _ in 0..8 {
                match self.links.get(&current) {
                    Some(target) => current = target.clone(),
                    None => break,
                }
            }
            current
        }
    }

    impl Host for MemoryHost {
        fn read(&self, path: &Path, bytes_max: u64) -> Result<Vec<u8>, ReadError> {
            let resolved = self.resolve_link(path);
            let Some(bytes) = self.files.get(&resolved) else {
                return Err(ReadError::Missing);
            };
            if u64::try_from(bytes.len()).unwrap_or(u64::MAX) > bytes_max {
                return Err(ReadError::TooLarge { bytes_max });
            }
            Ok(bytes.clone())
        }

        fn kind(&self, path: &Path) -> Kind {
            let resolved = self.resolve_link(path);
            if self.files.contains_key(&resolved) {
                Kind::File
            } else if self.dirs.contains(&resolved) {
                Kind::Directory
            } else {
                Kind::Missing
            }
        }

        fn list(&self, directory: &Path, entries_max: u32) -> Result<Listing, String> {
            let resolved = self.resolve_link(directory);
            if self.unreadable_dirs.contains(&resolved) {
                return Err("permission denied".to_string());
            }
            if !self.dirs.contains(&resolved) {
                return Err("not a directory".to_string());
            }
            let mut map: BTreeMap<String, ListedKind> = BTreeMap::new();
            for path in self.dirs.iter().chain(self.files.keys()) {
                if path.parent() == Some(resolved.as_path())
                    && let Some(name) = path.file_name().and_then(|n| n.to_str())
                {
                    let kind = if self.files.contains_key(path) {
                        ListedKind::File
                    } else {
                        ListedKind::Directory
                    };
                    map.insert(name.to_string(), kind);
                }
            }
            for path in self.links.keys() {
                if path.parent() == Some(resolved.as_path())
                    && let Some(name) = path.file_name().and_then(|n| n.to_str())
                {
                    map.insert(name.to_string(), ListedKind::Link);
                }
            }
            let max_count = usize::try_from(entries_max).unwrap_or(usize::MAX);
            let truncated = map.len() > max_count;
            let entries = map
                .into_iter()
                .take(max_count)
                .map(|(name, kind)| Listed { name, kind })
                .collect();
            Ok(Listing { entries, truncated })
        }

        fn canonical(&self, path: &Path) -> Option<PathBuf> {
            let resolved = self.resolve_link(path);
            if self.files.contains_key(&resolved) || self.dirs.contains(&resolved) {
                Some(resolved)
            } else {
                None
            }
        }
    }

    fn normalize_path(path: &Path) -> PathBuf {
        let mut out = PathBuf::new();
        for component in path.components() {
            match component {
                Component::CurDir => {}
                Component::ParentDir => {
                    out.pop();
                }
                other => out.push(other),
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    #[test]
    fn real_host_enforces_read_and_list_bounds() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        fs::write(root.join("small.txt"), b"hello").unwrap();
        fs::write(root.join("big.txt"), vec![b'x'; 20]).unwrap();
        fs::create_dir(root.join("sub")).unwrap();

        assert_eq!(
            RealHost.read(&root.join("small.txt"), 5),
            Ok(b"hello".to_vec())
        );
        assert_eq!(
            RealHost.read(&root.join("big.txt"), 10),
            Err(ReadError::TooLarge { bytes_max: 10 })
        );
        assert_eq!(
            RealHost.read(&root.join("absent.txt"), 10),
            Err(ReadError::Missing)
        );

        assert_eq!(RealHost.kind(&root.join("small.txt")), Kind::File);
        assert_eq!(RealHost.kind(&root.join("sub")), Kind::Directory);
        assert_eq!(RealHost.kind(&root.join("absent")), Kind::Missing);

        let full = RealHost.list(root, 10).unwrap();
        assert!(!full.truncated);
        let names: Vec<&str> = full.entries.iter().map(|e| e.name.as_str()).collect();
        assert_eq!(names, ["big.txt", "small.txt", "sub"]);

        let capped = RealHost.list(root, 2).unwrap();
        assert!(capped.truncated);
        assert_eq!(capped.entries.len(), 2);
    }
}
