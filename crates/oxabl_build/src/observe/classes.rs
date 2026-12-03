//! The class sources a compile of a unit that oxabl cannot read could use.

use oxabl_workspace::Excludes;

use crate::paths::PathMap;
use crate::paths::propath::{OUT, is_class_unit};
use crate::paths::windows::is_absolute;

/// Every class source (`.cls`) below the workspace entries of `propath`, and
/// every class unit of the workspace, whose r-code lands in `$OUT`: sorted
/// canonical paths. Entries under `$DLC` and `$LIB:` entries are not listed;
/// their classes have the trust of the PROPATH digests, as in a parsed
/// closure. A source that `[workspace.sources].exclude` (`excluded`) matches
/// is not listed: the configuration says it is no source of the workspace. A
/// directory that cannot be read, or a name that is not UTF-8, is an error:
/// nothing is guessed.
pub fn class_listing<'a>(
    paths: &PathMap,
    propath: &[String],
    class_units: impl Iterator<Item = &'a str>,
    excluded: &Excludes,
) -> Result<Vec<String>, String> {
    let mut found: Vec<String> = class_units.map(str::to_string).collect();
    let mut entries: Vec<&str> = propath
        .iter()
        .map(String::as_str)
        .filter(|entry| *entry != OUT && !entry.starts_with('$') && !is_absolute(entry))
        .collect();
    entries.sort_unstable();
    entries.dedup();
    for entry in entries {
        let directory = paths.absolute(entry);
        if !directory.is_dir() {
            continue;
        }
        for item in walkdir::WalkDir::new(&directory).follow_links(true) {
            let item = match item {
                Ok(item) => item,
                // A link to nothing is no class source.
                Err(error)
                    if error
                        .io_error()
                        .is_some_and(|e| e.kind() == std::io::ErrorKind::NotFound) =>
                {
                    continue;
                }
                Err(error) => return Err(format!("cannot list {entry}: {error}")),
            };
            if !item.file_type().is_file() {
                continue;
            }
            let Some(name) = item.path().to_str() else {
                return Err(format!("a file name below {entry} is not UTF-8"));
            };
            if !is_class_unit(name) {
                continue;
            }
            let canonical = paths.canonical(item.path());
            if is_absolute(&canonical) || canonical.starts_with('$') {
                return Err(format!("{name} has no canonical path"));
            }
            if excluded.excludes(&canonical) {
                continue;
            }
            found.push(canonical);
        }
    }
    found.sort_unstable();
    found.dedup();
    Ok(found)
}
