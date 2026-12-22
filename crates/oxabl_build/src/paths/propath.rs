//! The unit PROPATH, the compile name and the places a unit cannot compile at.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_index::search::normalize_lexically;

use super::PathMap;

/// The output directory, as a PROPATH entry.
pub const OUT: &str = "$OUT";
const DLC: &str = "$DLC";
const LIBRARY_PREFIX: &str = "$LIB:";

/// The `$LIB:<name>` of a PROPATH entry, if it is one.
pub fn library_name(entry: &str) -> Option<&str> {
    entry.strip_prefix(LIBRARY_PREFIX)
}

/// Whether the canonical `entry` is a directory under the DLC source
/// directory or the DLC directory itself.
pub fn is_dlc(entry: &str) -> bool {
    entry == DLC || entry.starts_with("$DLC/")
}

/// The canonical form of one `include_paths` entry: root-relative, `$DLC/...`
/// or `$LIB:<name>`. An entry with no portable form is an error.
pub fn canonical_entry(
    paths: &PathMap,
    libraries: &BTreeMap<String, String>,
    entry: &Path,
) -> Result<String, String> {
    let text = entry.to_string_lossy();
    if let Some(name) = text.strip_prefix(LIBRARY_PREFIX) {
        return match libraries.contains_key(name) {
            true => Ok(text.into_owned()),
            false => Err(format!("`{text}` names no [build.libraries] entry")),
        };
    }
    if let Some(rest) = text.strip_prefix(DLC)
        && (rest.is_empty() || rest.starts_with('/'))
    {
        let below = normalize_lexically(Path::new(rest.trim_start_matches('/')));
        if below.starts_with("..") {
            return Err(format!("`{text}` leaves $DLC"));
        }
        let below = below.to_string_lossy();
        return Ok(match below.is_empty() {
            true => DLC.to_string(),
            false => format!("{DLC}/{below}"),
        });
    }
    let canonical = paths.canonical(&paths.root().join(entry));
    match super::windows::is_absolute(&canonical) {
        true => Err(format!(
            "`{text}` is not under the workspace root or the DLC sources, so it has no portable form"
        )),
        false => Ok(canonical),
    }
}

/// The PROPATH entries that do not depend on the unit, in search order.
pub struct Search {
    root_relative: Vec<PathBuf>,
    shared: Vec<String>,
    /// The r-code goes beside the source: no `$OUT` entry.
    beside_source: bool,
}

impl Search {
    /// `include_paths` and `defaults` are canonical already; `root_relative`
    /// are the `root_relative_include_paths` as written.
    pub fn new(
        root_relative: Vec<PathBuf>,
        include_paths: Vec<String>,
        defaults: Vec<String>,
        beside_source: bool,
    ) -> Self {
        Search {
            root_relative,
            shared: include_paths.into_iter().chain(defaults).collect(),
            beside_source,
        }
    }

    /// Whether the r-code goes beside the source.
    pub fn beside_source(&self) -> bool {
        self.beside_source
    }

    /// Whether `root_relative_include_paths` is non-empty.
    pub fn has_root_relative(&self) -> bool {
        !self.root_relative.is_empty()
    }

    /// The root-relative entries joined to the base directory `base`, as
    /// canonical paths. An entry that leaves the root keeps its absolute
    /// spelling.
    pub fn own_entries(&self, paths: &PathMap, base: &str) -> Vec<String> {
        let base = paths.absolute(base);
        self.root_relative
            .iter()
            .map(|entry| paths.canonical(&base.join(entry)))
            .collect()
    }

    /// The unit PROPATH of a unit whose base directory is `base`: `$OUT`
    /// unless the r-code goes beside the source, the root-relative entries
    /// joined to `base`, the include paths and the DLC default entries, with
    /// later duplicates removed.
    pub fn propath(&self, paths: &PathMap, base: &str) -> Vec<String> {
        let joined = self.own_entries(paths, base);
        let mut propath: Vec<String> = match self.beside_source {
            true => Vec::new(),
            false => vec![OUT.to_string()],
        };
        for entry in joined.into_iter().chain(self.shared.iter().cloned()) {
            if !propath.contains(&entry) {
                propath.push(entry);
            }
        }
        propath
    }
}

impl Search {
    /// The PROPATH of a unit that compiles from its own directory `base`
    /// ([`CompileMode::OwnDirectory`]): [`Search::propath`] with `base` moved to
    /// the first workspace entry, after `$OUT`.
    pub fn own_directory_propath(&self, paths: &PathMap, base: &str) -> Vec<String> {
        let mut propath = self.propath(paths, base);
        propath.retain(|entry| entry != base);
        let first = usize::from(!self.beside_source);
        propath.insert(first, base.to_string());
        propath
    }
}

pub(crate) fn directory_of(unit: &str) -> &str {
    unit.rsplit_once('/')
        .map_or(".", |(directory, _)| directory)
}

/// The base directory of a unit: its own directory, or for a class unit its
/// package root. A class that declares a package its directory does not end
/// with cannot compile.
pub fn base_directory(unit: &str, declared: Option<&str>) -> Result<String, String> {
    let directory = directory_of(unit);
    let Some(name) = declared.filter(|_| is_class_unit(unit)) else {
        return Ok(directory.to_string());
    };
    let packages: Vec<&str> = name.split('.').collect();
    let packages = &packages[..packages.len() - 1];
    let components: Vec<&str> = match directory {
        "." => Vec::new(),
        directory => directory.split('/').collect(),
    };
    let ends_with_package = components.len() >= packages.len()
        && components[components.len() - packages.len()..]
            .iter()
            .zip(packages)
            .all(|(component, package)| component.eq_ignore_ascii_case(package));
    if !ends_with_package {
        return Err(format!("package-mismatch: {name}"));
    }
    let root = &components[..components.len() - packages.len()];
    Ok(match root.is_empty() {
        true => ".".to_string(),
        false => root.join("/"),
    })
}

/// The package root and the class name of a class unit whose own text does
/// not give its name, when exactly one directory can be the package root:
/// the unit's directory or an ancestor of it that is on the unit PROPATH
/// built for it. The compiler checks the `CLASS` name against the compile
/// name, so that is the only name the unit can compile with. A unit whose
/// real name differs fails with error 12629, and a failed unit is never
/// cached.
pub fn derive_base(search: &Search, paths: &PathMap, unit: &str) -> Option<(String, String)> {
    let mut found: Option<(String, String)> = None;
    let mut directory = Some(directory_of(unit).to_string());
    while let Some(base) = directory {
        let on_propath = || {
            let propath = search.propath(paths, &base);
            propath.contains(&base)
        };
        if let Some(name) = class_name_below(&base, unit)
            && on_propath()
        {
            if found.is_some() {
                return None;
            }
            found = Some((base.clone(), name));
        }
        directory = match base.rsplit_once('/') {
            Some((parent, _)) if !parent.is_empty() => Some(parent.to_string()),
            _ if base != "." => Some(".".to_string()),
            _ => None,
        };
    }
    found
}

/// The class name of `unit` when its package root is `base`: the path below
/// `base` without its extension, with `/` as `.`. A name with a `.` in a
/// component cannot be read back from the path.
fn class_name_below(base: &str, unit: &str) -> Option<String> {
    let name = below(base, unit)?;
    let stem = name.rsplit_once('.')?.0;
    (!stem.is_empty() && !stem.contains('.') && !stem.split('/').any(str::is_empty))
        .then(|| stem.replace('/', "."))
}

/// Whether the unit is a class source.
pub fn is_class_unit(unit: &str) -> bool {
    Path::new(unit)
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("cls"))
}

/// The part of `unit` below the directory `entry`, when the entry holds it.
pub(crate) fn below<'a>(entry: &str, unit: &'a str) -> Option<&'a str> {
    if entry == "." {
        return (!crate::paths::windows::is_library_or_absolute(unit)).then_some(unit);
    }
    unit.strip_prefix(entry)?.strip_prefix('/')
}

/// How a compiling unit is found on its PROPATH. It is part of the compile
/// key, because the same compile name and PROPATH give different outputs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CompileMode {
    /// The compile name is the unit's path below the PROPATH entry that holds
    /// it.
    #[default]
    Propath,
    /// A class with no package outside its package root: the compile name is
    /// its file name, and its own directory is the first workspace entry of
    /// its PROPATH.
    OwnDirectory,
}

impl CompileMode {
    /// The name the plan and the report show.
    pub fn as_str(self) -> &'static str {
        match self {
            CompileMode::Propath => "propath",
            CompileMode::OwnDirectory => "own-directory",
        }
    }
}

/// The start of the reason for a class whose package root is not where its
/// PROPATH finds it.
pub const ROOT_OFF_PROPATH: &str = "package-root-not-on-propath: ";

/// Where a unit compiles from, or why it cannot.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Placement {
    /// `output` names the unit's output files: the compile name, or the unit
    /// path for a procedure that a root-relative entry holds, so procedures
    /// of one name in different directories keep their own outputs.
    Compiles {
        name: String,
        output: String,
        mode: CompileMode,
    },
    Skipped(String),
}

impl Placement {
    /// Whether the unit is a class that its PROPATH finds outside its package
    /// root.
    pub fn is_root_off_propath(&self) -> bool {
        matches!(self, Placement::Skipped(reason) if reason.starts_with(ROOT_OFF_PROPATH))
    }
}

/// The file of the first of the `earlier` entries that holds `name` in place
/// of `unit`, as `is_file` answers: the file that hides `unit`.
pub fn first_holder<'a>(
    earlier: impl Iterator<Item = &'a str>,
    name: &str,
    unit: &str,
    is_file: impl Fn(&str) -> bool,
) -> Option<String> {
    earlier
        .map(|entry| match entry {
            "." => name.to_string(),
            entry => format!("{entry}/{name}"),
        })
        .find(|candidate| candidate != unit && is_file(candidate))
}

/// The compile name of `unit` on `propath`: its path below the first entry
/// other than `$OUT` that holds it. `base` is the unit's base directory, `own` its
/// root-relative entries ([`Search::own_entries`]), and `class` says whether
/// its name must be the package path. `is_file` tells whether a canonical path
/// names a file, for the entries before the holder.
pub fn place(
    unit: &str,
    base: &str,
    own: &[String],
    class: bool,
    propath: &[String],
    is_file: impl Fn(&str) -> bool,
) -> Placement {
    let entries = propath.iter().filter(|entry| *entry != OUT);
    let holder = entries
        .clone()
        .enumerate()
        .find_map(|(at, entry)| below(entry, unit).map(|name| (at, entry, name)));
    let Some((at, entry, name)) = holder else {
        return Placement::Skipped(match class {
            true => format!("{ROOT_OFF_PROPATH}{base}"),
            false => "not-on-propath".to_string(),
        });
    };
    if class && entry != base {
        return Placement::Skipped(format!("{ROOT_OFF_PROPATH}{base}"));
    }
    let earlier = entries
        .take(at)
        .filter(|e| *e == "." || !e.starts_with('$') || is_dlc(e));
    if let Some(candidate) = first_holder(earlier.map(String::as_str), name, unit, is_file) {
        return Placement::Skipped(format!("shadowed-by: {candidate}"));
    }
    let output = match !class && own.contains(entry) {
        true => unit,
        false => name,
    };
    Placement::Compiles {
        name: name.to_string(),
        output: output.to_string(),
        mode: CompileMode::Propath,
    }
}
