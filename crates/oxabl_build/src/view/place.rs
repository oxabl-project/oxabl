//! Where the file of a view compiles from: its compile name and its PROPATH.

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::key::layout::search;
use crate::paths::propath::{OUT, Placement, base_directory, derive_base, is_class_unit, place};
use crate::paths::{Declared, PathMap, declared_name};

/// The compile name and the PROPATH of a file, with a note when the file is
/// not on its PROPATH.
pub(super) struct Placed {
    pub name: String,
    /// The canonical entries; `$OUT` is first when the build has one.
    pub propath: Vec<String>,
    pub note: Option<String>,
}

/// Places the root-relative `unit`. `text` is the text the compile reads, the
/// file's own or an unsaved buffer. `defaults` are the library entries of the
/// worker's own PROPATH. A file that no PROPATH entry holds, or that another
/// file shadows, compiles by its path and the note says why.
pub(super) fn place_unit(
    workspace: &BuildWorkspace,
    paths: &PathMap,
    unit: &str,
    text: &str,
    defaults: Vec<String>,
) -> Result<Placed, BuildError> {
    let search = search(workspace, paths, defaults)
        .map_err(|message| BuildError::Usage(format!("cannot place {unit}: {message}")))?;
    let class = is_class_unit(unit);
    let declared = match class {
        true => declared_name(text),
        false => Declared::Absent,
    };
    let derived = match class && declared.name().is_none() {
        true => derive_base(&search, paths, unit),
        false => None,
    };
    let base = match (&declared, derived) {
        (Declared::Name(_), _) | (_, None) => base_directory(unit, declared.name()),
        (_, Some((base, _))) => Ok(base),
    }
    .map_err(|reason| BuildError::Usage(format!("{unit} cannot compile where it is: {reason}")))?;
    let propath = search.propath(paths, &base);
    let is_file = |canonical: &str| paths.absolute(canonical).is_file();
    let placement = place(
        unit,
        &base,
        &search.own_entries(paths, &base),
        class,
        &propath,
        is_file,
    );
    Ok(match placement {
        Placement::Compiles { name, .. } => Placed {
            name,
            propath,
            note: None,
        },
        Placement::Skipped(reason) => Placed {
            name: unit.to_string(),
            // The working directory is the root: the path resolves from there.
            propath: propath.into_iter().chain([".".to_string()]).collect(),
            note: Some(format!(
                "{unit} is not where a build compiles it ({reason}), so it compiles by its path"
            )),
        },
    })
}

/// The PROPATH entries as the worker sees them, with `$OUT` dropped when the
/// build has no directory for r-code.
pub(super) fn worker_entries(
    workspace: &BuildWorkspace,
    propath: &[String],
    rcode_directory: Option<&str>,
) -> Vec<String> {
    propath
        .iter()
        .filter(|entry| *entry != OUT || rcode_directory.is_some())
        .map(|entry| {
            crate::run::worker_entry(entry, rcode_directory, &workspace.config.build.libraries)
        })
        .collect()
}
