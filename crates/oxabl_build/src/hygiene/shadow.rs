//! The files that the PROPATH hides.

use std::path::{Path, PathBuf};

use super::Hidden;
use super::tree::{Kind, Project, lower_extension, relative};
use crate::paths::propath::first_holder;

/// Every source and include file that a file of an earlier entry hides. A file
/// is reached by its name below the first entry that holds it, as the build
/// places a unit.
pub(super) fn hidden(project: &Project<'_>) -> Vec<Hidden> {
    let entries: Vec<String> = project
        .shared
        .iter()
        .map(|entry| project.paths.canonical(entry))
        .collect();
    let mut found = Vec::new();
    for path in project.files.keys() {
        let kind = project.kind(path);
        if !matches!(kind, Kind::Source | Kind::Include) || project.is_excluded(path) {
            continue;
        }
        let holder = project
            .shared
            .iter()
            .enumerate()
            .find_map(|(at, entry)| Some((at, relative(entry, path)?)));
        let Some((at, name)) = holder else {
            continue;
        };
        if let Some(by) = hider(project, &entries[..at], &name, path, kind)
            && !same_bytes(&by, path)
        {
            found.push(Hidden {
                path: path.clone(),
                by,
            });
        }
    }
    found
}

/// The file of the first of the `earlier` entries that the PROPATH finds in
/// place of `path`: the r-code of a source, else the file of the same name.
fn hider(
    project: &Project<'_>,
    earlier: &[String],
    name: &str,
    path: &Path,
    kind: Kind,
) -> Option<PathBuf> {
    let unit = project.paths.canonical(path);
    let found = |candidate: &str| {
        let candidate = project.paths.absolute(candidate);
        let file = file_named(project, &candidate, &lower_extension(path));
        let rcode = (kind == Kind::Source)
            .then(|| file_named(project, &candidate, "r"))
            .flatten()
            // The r-code that the build installed is this project's own output.
            .filter(|rcode| !project.is_owned(rcode));
        (file, rcode)
    };
    let holds = |candidate: &str| {
        let (file, rcode) = found(candidate);
        file.is_some() || rcode.is_some()
    };
    let holder = first_holder(earlier.iter().map(String::as_str), name, &unit, holds)?;
    let (file, rcode) = found(&holder);
    match file {
        // A copy with the same bytes changes nothing, with its r-code or not.
        Some(file) if same_bytes(&file, path) => Some(file),
        file => rcode.or(file),
    }
}

/// The file beside `candidate` with its name and the extension `extension`,
/// as the project finds files.
fn file_named(project: &Project<'_>, candidate: &Path, extension: &str) -> Option<PathBuf> {
    let wanted = candidate.with_extension("");
    let wanted = wanted.to_string_lossy();
    let matches = |path: &&PathBuf| {
        let stem = path.with_extension("");
        let stem = stem.to_string_lossy();
        lower_extension(path) == extension
            && match project.case_insensitive {
                true => stem.to_lowercase() == wanted.to_lowercase(),
                false => stem == wanted,
            }
    };
    if !project.case_insensitive {
        return project.beside(candidate).iter().find(matches).cloned();
    }
    // The case of a directory can differ too, so look up by the PROPATH name.
    let names = project.names(candidate);
    let name = names.iter().find(|name| name.shared.is_some())?;
    project
        .by_stem
        .get(&name.stem)?
        .iter()
        .filter(|named| named.shared == name.shared)
        .map(|named| &named.path)
        .find(matches)
        .cloned()
}

fn same_bytes(a: &Path, b: &Path) -> bool {
    let length = |path: &Path| std::fs::metadata(path).map(|m| m.len()).ok();
    length(a) == length(b)
        && match (std::fs::read(a), std::fs::read(b)) {
            (Ok(a), Ok(b)) => a == b,
            _ => false,
        }
}
