//! The paths that the model writes: relative, with `/` on every system.

use std::path::{Component, Path, PathBuf};

#[derive(Debug, Clone)]
pub(crate) struct Paths {
    pub root: PathBuf,
    pub include_paths: Vec<PathBuf>,
}

impl Paths {
    /// `path` below the root, or below the first include path that holds it,
    /// or its file name.
    pub fn relative(&self, path: &Path) -> String {
        let below = std::iter::once(&self.root)
            .chain(&self.include_paths)
            .find_map(|base| path.strip_prefix(base).ok())
            .or_else(|| path.file_name().map(Path::new))
            .unwrap_or(path);
        slashed(below)
    }

    /// The position of the first include path that holds `path` and the name of `path` below
    /// it. A file that no include path holds comes last, with its name below the root.
    pub fn on_propath(&self, path: &Path) -> (usize, String) {
        let held = self
            .include_paths
            .iter()
            .enumerate()
            .find_map(|(at, base)| Some((at, path.strip_prefix(base).ok()?)));
        match held {
            Some((at, below)) => (at, slashed(below)),
            None => (self.include_paths.len(), self.relative(path)),
        }
    }
}

fn slashed(path: &Path) -> String {
    let parts: Vec<_> = path
        .components()
        .filter(|c| !matches!(c, Component::CurDir))
        .map(|c| c.as_os_str().to_string_lossy())
        .collect();
    parts.join("/")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_path_is_relative_and_slashed() {
        let paths = Paths {
            root: PathBuf::from("/w"),
            include_paths: vec![PathBuf::from("/lib")],
        };
        assert_eq!(paths.relative(Path::new("/w/a/b.cls")), "a/b.cls");
        assert_eq!(paths.relative(Path::new("/lib/x/y.i")), "x/y.i");
        assert_eq!(paths.relative(Path::new("/other/z.i")), "z.i");
    }
}
