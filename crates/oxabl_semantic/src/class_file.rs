//! Where a class file sits on the include paths, which the name of its `CLASS`,
//! `INTERFACE` or `ENUM` statement must fit.

use std::path::{Component, Path, PathBuf};

/// The place of a class file under the include paths that hold it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassFile {
    /// The components of the path as written, the last without `.cls`.
    components: Vec<String>,
    /// For each include path that holds the file, in search order, the number
    /// of components it covers. Never empty, and each is below the file.
    held_at: Vec<usize>,
    /// See [`ClassFile::as_entry_class`].
    entry_class: bool,
}

/// How a class name fits the path of its file. `expected` is the name that the
/// first include path which holds the file gives it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NameFit {
    /// An include path holds the file at the path of the name. Also a name
    /// with a package that the path ends with: its package root is a PROPATH
    /// directory that the include paths do not list.
    Fits,
    /// The file is below a directory of each include path that holds it, and
    /// the name has no package: the compiler accepts it only when the file's
    /// own directory is on the PROPATH. Never for an entry class.
    NoPackage { expected: String },
    /// The path does not end with the path of the name.
    Differs { expected: String },
}

impl ClassFile {
    /// `None` when `file` is no `.cls` file or no include path holds it. All
    /// paths must be absolute, with no `.` or `..` component. Letter case is
    /// ignored, as the compiler ignores it in a class name.
    pub fn new(file: &Path, include_paths: &[PathBuf]) -> Option<Self> {
        if !file.extension()?.eq_ignore_ascii_case("cls") {
            return None;
        }
        let components = components_of(&file.with_extension(""))?;
        let held_at: Vec<usize> = include_paths
            .iter()
            .filter_map(|entry| {
                let entry = components_of(entry)?;
                let holds = entry.len() < components.len() && same_names(&components, &entry);
                holds.then_some(entry.len())
            })
            .collect();
        (!held_at.is_empty()).then_some(ClassFile {
            components,
            held_at,
            entry_class: false,
        })
    }

    /// The file of a `[build].entry_classes` class: the build compiles it with
    /// its own directory first on the PROPATH, so it needs no package.
    pub fn as_entry_class(mut self) -> Self {
        self.entry_class = true;
        self
    }

    pub fn fit(&self, name: &str) -> NameFit {
        let parts: Vec<&str> = name.split('.').collect();
        let len = self.components.len();
        let ends_with_name =
            parts.len() <= len && same_names(&self.components[len - parts.len()..], &parts);
        let expected = || self.components[self.held_at[0]..].join(".");
        if !ends_with_name {
            return NameFit::Differs {
                expected: expected(),
            };
        }
        if parts.len() > 1 || self.entry_class || self.held_at.contains(&(len - 1)) {
            return NameFit::Fits;
        }
        NameFit::NoPackage {
            expected: expected(),
        }
    }
}

fn components_of(path: &Path) -> Option<Vec<String>> {
    path.components()
        .filter(|component| !matches!(component, Component::RootDir))
        .map(|component| component.as_os_str().to_str().map(str::to_string))
        .collect()
}

/// Whether `names` starts with `prefix`, ignoring letter case.
fn same_names(names: &[String], prefix: &[impl AsRef<str>]) -> bool {
    names.len() >= prefix.len()
        && names
            .iter()
            .zip(prefix)
            .all(|(name, other)| name.to_lowercase() == other.as_ref().to_lowercase())
}
