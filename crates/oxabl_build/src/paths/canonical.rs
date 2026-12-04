use std::path::{Path, PathBuf};

use oxabl_index::search::normalize_lexically;

use super::windows;

const DLC_PREFIX: &str = "$DLC";

/// Converts between host paths and canonical paths: UTF-8, `/`-separated and
/// without `.` or `..`, relative to the workspace root, or `$DLC/` plus a path
/// under the DLC source directory. A path under both is a DLC path.
///
/// A path under neither has no portable form. It keeps its absolute spelling,
/// which starts with `/` (on Windows with a drive or a share, written with
/// forward slashes) and so cannot equal a canonical path, so a change to it
/// is still seen.
///
/// On Windows a path is under a directory when it matches ignoring case, as
/// the file system does, so `c:\work\a.p` is below `C:\Work`.
#[derive(Debug, Clone)]
pub struct PathMap {
    root: PathBuf,
    dlc: Option<PathBuf>,
}

impl PathMap {
    /// `root` and `dlc` must be absolute.
    pub fn new(root: &Path, dlc: Option<&Path>) -> Self {
        PathMap {
            root: normalize_lexically(root),
            dlc: dlc.map(normalize_lexically),
        }
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    pub fn dlc(&self) -> Option<&Path> {
        self.dlc.as_deref()
    }

    /// The canonical form of the absolute host path `path`.
    pub fn canonical(&self, path: &Path) -> String {
        let path = normalize_lexically(path);
        if let Some(below) = self.dlc.as_deref().and_then(|d| strip_prefix(&path, d)) {
            return join_components(Some(DLC_PREFIX), &below);
        }
        if let Some(below) = strip_prefix(&path, &self.root) {
            return join_components(None, &below);
        }
        match cfg!(windows) {
            true => windows::forward(&path.to_string_lossy()).into_owned(),
            false => path.to_string_lossy().into_owned(),
        }
    }

    /// The host path of the canonical path `canonical`.
    pub fn absolute(&self, canonical: &str) -> PathBuf {
        if windows::is_absolute(canonical) {
            return PathBuf::from(canonical);
        }
        match canonical.strip_prefix(DLC_PREFIX) {
            Some(rest) => match &self.dlc {
                Some(dlc) => dlc.join(rest.trim_start_matches('/')),
                None => PathBuf::from(canonical),
            },
            None => self.root.join(canonical),
        }
    }
}

/// The part of `path` below `base`: by components, and on Windows ignoring
/// ASCII case, as the file system does.
fn strip_prefix(path: &Path, base: &Path) -> Option<PathBuf> {
    #[cfg(windows)]
    if let (Some(path), Some(base)) = (path.to_str(), base.to_str()) {
        return oxabl_common::strip_prefix_windows_str(path, base).map(PathBuf::from);
    }
    path.strip_prefix(base).ok().map(Path::to_path_buf)
}

fn join_components(prefix: Option<&str>, below: &Path) -> String {
    let mut out = String::from(prefix.unwrap_or(""));
    for part in below.components() {
        if !out.is_empty() {
            out.push('/');
        }
        out.push_str(&part.as_os_str().to_string_lossy());
    }
    if out.is_empty() {
        out.push('.');
    }
    out
}
