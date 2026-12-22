//! The files of the project and the PROPATH names that reach them.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::{Component, Path, PathBuf};

use oxabl_index::search::normalize_lexically;
use oxabl_pipeline::PipelineConfig;

use crate::config::BuildSettings;
use crate::output::ownership::MARKER;
use crate::paths::PathMap;

/// What a file is, by its extension.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Kind {
    Rcode,
    Source,
    Include,
    /// An extension that says nothing about a source: `.df`, or none.
    Other,
    /// An extension oxabl does not know, which can be that of a source.
    Unknown,
}

/// The place of an entry on the PROPATH.
#[derive(Debug, Clone, Copy, Default)]
struct Entry {
    /// The position of an entry of `include_paths`.
    shared: Option<usize>,
}

/// A PROPATH name of a file: the entry that holds it and its path below that
/// entry, without its extension and in lower case.
#[derive(Debug)]
pub(super) struct Name {
    pub shared: Option<usize>,
    pub stem: String,
}

/// A file that has a name below an entry.
#[derive(Debug)]
pub(super) struct Named {
    pub path: PathBuf,
    pub shared: Option<usize>,
}

pub(super) struct Project<'a> {
    pub root: &'a Path,
    pub paths: PathMap,
    pub settings: &'a BuildSettings,
    pub case_insensitive: bool,
    root_extensions: &'a [String],
    /// The entries of `include_paths`, in order.
    pub shared: Vec<PathBuf>,
    /// Those and the entries of `root_relative_include_paths`.
    entries: BTreeMap<PathBuf, Entry>,
    /// The delivered directories and the installed r-code, [`folded`].
    delivered: Vec<PathBuf>,
    installed: BTreeSet<PathBuf>,
    /// Every file found, and whether it is a link.
    pub files: BTreeMap<PathBuf, bool>,
    /// What the walk could not list or follow.
    unreadable: Vec<PathBuf>,
    /// Whether an entry of `include_paths` is not there or holds no file, as a
    /// share that is not mounted: any r-code can have its source in it.
    pub entry_is_empty: bool,
    /// The stems of all sources, in lower case.
    source_stems: HashSet<String>,
    /// The files with a name below an entry, by that name.
    pub by_stem: HashMap<String, Vec<Named>>,
    /// The files of each directory, by their stem in lower case.
    by_directory: HashMap<PathBuf, HashMap<String, Vec<PathBuf>>>,
}

/// `path` in lower case. What keeps r-code from removal ignores case on every
/// host: keeping one file too many is the safe side.
pub(super) fn folded(path: &Path) -> PathBuf {
    PathBuf::from(path.to_string_lossy().to_lowercase())
}

pub(super) fn real_path(path: &Path) -> PathBuf {
    oxabl_common::canonical_path(path).unwrap_or_else(|_| path.to_path_buf())
}

pub(super) fn lower_extension(path: &Path) -> String {
    path.extension()
        .map(|extension| extension.to_string_lossy().to_lowercase())
        .unwrap_or_default()
}

fn lower_stem(path: &Path) -> String {
    path.file_stem()
        .map(|stem| stem.to_string_lossy().to_lowercase())
        .unwrap_or_default()
}

/// Whether the file `wanted`, given with no extension, can be `unreadable` or
/// below it. Compared as paths: on Windows `wanted` has `/` where the walk has `\`.
fn hides(unreadable: &Path, wanted: &Path) -> bool {
    let wanted = folded(wanted);
    wanted.starts_with(folded(unreadable)) || folded(&unreadable.with_extension("")) == wanted
}

/// `path` below `entry`, with `/` between its parts.
pub(super) fn relative(entry: &Path, path: &Path) -> Option<String> {
    let below = path.strip_prefix(entry).ok()?;
    let parts: Vec<_> = below
        .components()
        .filter_map(|part| match part {
            Component::Normal(part) => Some(part.to_string_lossy()),
            _ => None,
        })
        .collect();
    Some(parts.join("/"))
}

fn stem_below(entry: &Path, path: &Path) -> Option<String> {
    Some(relative(entry, &path.with_extension(""))?.to_lowercase())
}

impl<'a> Project<'a> {
    /// Walk the root, the entries and the root-relative entries.
    pub fn walk<'i>(
        settings: &'a BuildSettings,
        pipeline: &'a PipelineConfig,
        entries: &[PathBuf],
        delivered: &[PathBuf],
        installed: impl Iterator<Item = &'i str>,
    ) -> Self {
        let root = settings.root.as_path();
        let normal = |path: &PathBuf| normalize_lexically(path);
        let mut shared: Vec<PathBuf> = Vec::new();
        for entry in entries.iter().map(normal) {
            if !shared.contains(&entry) {
                shared.push(entry);
            }
        }
        let mut project = Project {
            root,
            paths: PathMap::new(root, settings.dlc.as_deref()),
            settings,
            case_insensitive: pipeline.case_insensitive_lookup || cfg!(windows),
            root_extensions: &pipeline.root_extensions,
            entries: shared
                .iter()
                .enumerate()
                .map(|(at, entry)| (entry.clone(), Entry { shared: Some(at) }))
                .collect(),
            shared,
            delivered: delivered
                .iter()
                .map(normal)
                .flat_map(|directory| [folded(&real_path(&directory)), folded(&directory)])
                .collect(),
            installed: installed.map(|path| folded(&root.join(path))).collect(),
            files: BTreeMap::new(),
            unreadable: Vec::new(),
            entry_is_empty: false,
            source_stems: HashSet::new(),
            by_stem: HashMap::new(),
            by_directory: HashMap::new(),
        };
        let mut walked = vec![root.to_path_buf()];
        walked.extend(project.shared.clone());
        for directory in &walked {
            project.walk_one(directory);
        }
        project.entry_is_empty = project.shared.iter().any(|entry| {
            let next = project.files.range(entry.clone()..).next();
            !next.is_some_and(|(path, _)| path.starts_with(entry))
        });
        project.add_own_entries(&pipeline.root_relative_include_paths, &walked);
        project.index();
        project
    }

    fn walk_one(&mut self, directory: &Path) {
        let skipped = [&self.settings.state_dir, &self.settings.store_dir];
        let walk = walkdir::WalkDir::new(directory)
            .follow_links(true)
            .into_iter()
            .filter_entry(|entry| {
                let directory = entry.depth() > 0 && entry.file_type().is_dir();
                !directory
                    || !(entry.file_name().to_string_lossy().starts_with('.')
                        || skipped.iter().any(|skip| entry.path() == skip.as_path()))
            });
        for entry in walk {
            match entry {
                Ok(entry) if entry.file_type().is_dir() => {}
                Ok(entry) => {
                    let link = entry.path_is_symlink();
                    self.files.insert(entry.into_path(), link);
                }
                // `entry_is_empty` tells of an entry that does not exist.
                Err(error) => {
                    let missing = error.depth() == 0
                        && error
                            .io_error()
                            .is_some_and(|e| e.kind() == std::io::ErrorKind::NotFound);
                    if let Some(path) = error.path().filter(|_| !missing) {
                        self.unreadable.push(path.to_path_buf());
                    }
                }
            }
        }
    }

    /// The root-relative entries of every directory that holds a source or
    /// r-code. A class searches from its package root, which is its directory
    /// or one above it.
    fn add_own_entries(&mut self, own: &[PathBuf], walked: &[PathBuf]) {
        if own.is_empty() {
            return;
        }
        let mut bases: BTreeSet<PathBuf> = BTreeSet::new();
        for path in self.files.keys() {
            if !matches!(self.kind(path), Kind::Source | Kind::Rcode) {
                continue;
            }
            let class = lower_extension(path) == "cls";
            let above = if class { usize::MAX } else { 1 };
            let directories = path.ancestors().skip(1).take(above);
            bases.extend(
                directories
                    .take_while(|d| d.starts_with(self.root))
                    .map(Path::to_path_buf),
            );
        }
        let mut outside: BTreeSet<PathBuf> = BTreeSet::new();
        for base in &bases {
            for relative in own {
                let entry = normalize_lexically(&base.join(relative));
                if !walked.iter().any(|w| entry.starts_with(w)) {
                    outside.insert(entry.clone());
                }
                self.entries.entry(entry).or_default();
            }
        }
        for directory in &outside {
            self.walk_one(directory);
        }
    }

    fn index(&mut self) {
        let mut by_stem: HashMap<String, Vec<Named>> = HashMap::new();
        let mut by_directory: HashMap<PathBuf, HashMap<String, Vec<PathBuf>>> = HashMap::new();
        let mut source_stems = HashSet::new();
        for path in self.files.keys() {
            if self.kind(path) == Kind::Source {
                source_stems.insert(lower_stem(path));
            }
            for name in self.names(path) {
                by_stem.entry(name.stem).or_default().push(Named {
                    path: path.clone(),
                    shared: name.shared,
                });
            }
            if let Some(directory) = path.parent() {
                let stems = by_directory.entry(directory.to_path_buf()).or_default();
                stems
                    .entry(lower_stem(path))
                    .or_default()
                    .push(path.clone());
            }
        }
        self.by_stem = by_stem;
        self.by_directory = by_directory;
        self.source_stems = source_stems;
    }

    /// The names of `path`, one for each entry that holds it.
    pub fn names(&self, path: &Path) -> Vec<Name> {
        path.ancestors()
            .skip(1)
            .filter_map(|directory| self.entries.get_key_value(directory))
            .filter_map(|(entry, place)| {
                Some(Name {
                    shared: place.shared,
                    stem: stem_below(entry, path)?,
                })
            })
            .collect()
    }

    /// The files beside `path` with its stem, in any case.
    pub fn beside(&self, path: &Path) -> &[PathBuf] {
        path.parent()
            .and_then(|directory| self.by_directory.get(directory))
            .and_then(|stems| stems.get(&lower_stem(path)))
            .map_or(&[], Vec::as_slice)
    }

    /// Whether `path` can be the output of a compile into another directory:
    /// a source of its file name is somewhere in the project, and none of any
    /// name is beside it. R-code that stays where its source was has other
    /// sources beside it.
    pub fn may_come_from_elsewhere(&self, path: &Path) -> bool {
        let stems = path.parent().and_then(|d| self.by_directory.get(d));
        let mut beside = stems.into_iter().flat_map(HashMap::values).flatten();
        self.source_stems.contains(&lower_stem(path))
            && !beside.any(|file| self.kind(file) == Kind::Source)
    }

    pub fn kind(&self, path: &Path) -> Kind {
        let extension = lower_extension(path);
        let configured = |known: &String| known.to_lowercase() == extension;
        match extension.as_str() {
            "r" => Kind::Rcode,
            "p" | "w" | "cls" => Kind::Source,
            _ if self.root_extensions.iter().any(configured) => Kind::Source,
            "i" => Kind::Include,
            "df" | "" => Kind::Other,
            _ => Kind::Unknown,
        }
    }

    /// Whether something that could not be listed or followed can be a source
    /// with the stem `stem` below an entry.
    pub fn may_hide_a_source(&self, stem: &str) -> bool {
        self.unreadable.iter().any(|unreadable| {
            self.entries
                .keys()
                .any(|entry| hides(unreadable, &entry.join(stem)))
        })
    }

    /// Whether something beside `path` with its stem could not be followed,
    /// such as a link to a source that is gone.
    pub fn may_hide_a_source_beside(&self, path: &Path) -> bool {
        self.unreadable.iter().any(|unreadable| {
            unreadable.parent() == path.parent() && lower_stem(unreadable) == lower_stem(path)
        })
    }

    /// Whether `path` is r-code that the project delivers with no source.
    pub fn is_delivered(&self, path: &Path) -> bool {
        let path = folded(path);
        self.delivered.iter().any(|d| path.starts_with(d))
    }

    /// Whether `oxabl build` owns `path`.
    pub fn is_owned(&self, path: &Path) -> bool {
        self.installed.contains(&folded(path))
            || path.ancestors().skip(1).any(|d| d.join(MARKER).is_file())
    }

    pub fn is_excluded(&self, path: &Path) -> bool {
        let canonical = self.paths.canonical(path);
        self.settings.source_excludes.excludes(&canonical)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The name below an entry has `/` between its parts on every host, and the
    /// walk gives the separator of the host.
    #[test]
    fn a_path_that_cannot_be_read_hides_a_source_with_any_separator() {
        let entry = Path::new("project");
        let wanted = entry.join("sub/deep/a");
        let below = |parts: [&str; 3]| entry.join(parts[0]).join(parts[1]).join(parts[2]);
        assert!(hides(&below(["sub", "deep", "a.p"]), &wanted));
        assert!(hides(&below(["Sub", "Deep", "A.P"]), &wanted));
        assert!(hides(&entry.join("sub").join("deep"), &wanted));
        assert!(!hides(&below(["sub", "deep", "b.p"]), &wanted));
        assert!(!hides(&entry.join("sub").join("de"), &wanted));
    }
}
