use std::collections::BTreeMap;
use std::path::{Component, Path, PathBuf};

use oxabl_workspace::{BuildConfig, RcodePlace, WorkspaceConfig, dlc_sources};

use super::Excludes;
use crate::error::BuildError;
use crate::paths::windows::is_library_or_absolute;

/// The settings of `oxabl build` that the store and the planner use, lowered
/// from the `[build]` and `[workspace.sources]` tables.
#[derive(Debug)]
pub struct BuildSettings {
    pub root: PathBuf,
    /// `<state>`: the lock, stages and logs.
    pub state_dir: PathBuf,
    /// The directory that holds `state.db`.
    pub store_dir: PathBuf,
    /// The host directory of the OpenEdge include sources.
    pub dlc: Option<PathBuf>,
    /// The directories walked for compile units, absolute.
    pub unit_directories: Vec<PathBuf>,
    pub excludes: Excludes,
    /// `[workspace.sources].exclude` alone: the files that are no source of
    /// the workspace, which no class listing of a key holds.
    pub source_excludes: Excludes,
    /// The `[build.workers].command`, empty when unset.
    pub worker_command: Vec<String>,
    /// `[build].entry_classes`, checked for form: unit paths as the graph
    /// names them.
    pub entry_classes: Vec<String>,
    /// `[build].encrypted_reads` with every path in its canonical form.
    pub encrypted_reads: BTreeMap<String, Vec<String>>,
}

impl BuildSettings {
    /// Lower `config` for the workspace at the absolute path `root`.
    /// `dlc_from_environment` is the value of `OXABL_DLC_SOURCES`, which wins over
    /// `[workspace.sources].dlc`; this function reads no environment.
    pub fn lower(
        config: &WorkspaceConfig,
        root: &Path,
        dlc_from_environment: Option<&Path>,
    ) -> Result<Self, BuildError> {
        let build = &config.build;
        let state_dir = under_root(root, "[build].state", &build.state)?;
        let store_dir = match BuildConfig::directory(&build.store) {
            Some(store) if store.is_absolute() => store.to_path_buf(),
            Some(store) => root.join(store),
            None => state_dir.clone(),
        };
        if build.rcode == RcodePlace::BesideSource
            && BuildConfig::directory(&build.output).is_some()
        {
            return Err(BuildError::Usage(
                "[build].output and [build].rcode = \"beside-source\" are both set; the r-code goes to one place, so set one of them".to_string(),
            ));
        }
        for (key, directory) in [
            ("[build].output", &build.output),
            ("[build.outputs].xref", &build.outputs.xref),
            ("[build.outputs].debug_list", &build.outputs.debug_list),
            ("[build.outputs].listing", &build.outputs.listing),
        ] {
            if let Some(directory) = BuildConfig::directory(directory) {
                under_root(root, key, directory)?;
            }
        }
        if !config.run.command.is_empty() {
            crate::worker::command::validate_names(
                &config.run.command,
                &crate::launch::RUN_PLACEHOLDERS,
            )
            .map_err(|error| BuildError::Usage(format!("[run].command {error}")))?;
        }
        lower_scratch(&build.scratch, &config.workspace.preprocessor)?;
        let sources = &config.workspace.sources;
        let source_excludes = Excludes::new(&sources.exclude).map_err(BuildError::Usage)?;
        let build_excludes =
            Excludes::new_for("[build].exclude", &build.exclude).map_err(BuildError::Usage)?;
        let excludes = source_excludes.merged(&build_excludes);
        let unit_directories = if sources.directories.is_empty() {
            vec![root.to_path_buf()]
        } else {
            sources.directories.iter().map(|d| root.join(d)).collect()
        };
        Ok(BuildSettings {
            root: root.to_path_buf(),
            state_dir,
            store_dir,
            dlc: dlc_sources(dlc_from_environment, sources.dlc.as_deref(), root),
            unit_directories,
            excludes,
            source_excludes,
            worker_command: build.workers.command.clone(),
            entry_classes: entry_classes(&build.entry_classes)?,
            encrypted_reads: declared_reads(&build.encrypted_reads)?,
        })
    }
}

/// Checks the placeholders of `[build.scratch]`. An unset key is not an
/// error here: the commands that need a scratch database say so when they run.
/// A project that lists several databases may have a scratch database for each
/// one, which `create` knows as `{ldb}` and `command` as `{db:<name>}`.
fn lower_scratch(
    scratch: &oxabl_workspace::BuildScratch,
    preprocessor: &oxabl_workspace::PreprocessorConfig,
) -> Result<(), BuildError> {
    let databases = oxabl_pipeline::database_names(preprocessor);
    let mut create = vec!["db".to_string()];
    let mut command = vec!["db".to_string()];
    if databases.len() > 1 {
        create.push("ldb".to_string());
        command.extend(databases.iter().map(|name| format!("db:{name}")));
    }
    command.extend(["root".to_string(), "program".to_string()]);
    for (key, argv, names) in [
        ("[build.scratch].create", &scratch.create, create),
        ("[build.scratch].command", &scratch.command, command),
    ] {
        if !argv.is_empty() {
            let names: Vec<&str> = names.iter().map(String::as_str).collect();
            crate::worker::command::validate_names(argv, &names)
                .map_err(|error| BuildError::Usage(format!("{key} {error}")))?;
        }
    }
    Ok(())
}

/// `path` as a directory under `root`: relative and never leaving it.
fn under_root(root: &Path, key: &str, path: &Path) -> Result<PathBuf, BuildError> {
    let relative = if path.is_absolute() {
        path.strip_prefix(root).map_err(|_| outside(key, path))?
    } else {
        path
    };
    let mut resolved = root.to_path_buf();
    for component in relative.components() {
        match component {
            Component::Normal(part) => resolved.push(part),
            Component::CurDir => {}
            _ => return Err(outside(key, path)),
        }
    }
    Ok(resolved)
}

fn outside(key: &str, path: &Path) -> BuildError {
    BuildError::Usage(format!(
        "{key} = \"{}\" must be a directory under the workspace root",
        path.display()
    ))
}

/// The canonical form of a root-relative file path in `[build].encrypted_reads`:
/// `/` as the separator, no `.` component, nothing absolute, no drive (`:`) and no `..`.
fn declared_path(key: &str, path: &str) -> Result<String, BuildError> {
    let parts: Vec<&str> = path
        .split('/')
        .filter(|part| !matches!(*part, "" | "."))
        .collect();
    let plain = !is_library_or_absolute(path) && !path.contains(['\\', ':']);
    match plain && !parts.is_empty() && !parts.contains(&"..") {
        true => Ok(parts.join("/")),
        false => Err(BuildError::Usage(format!(
            "[build.encrypted_reads] {key}: `{path}` must be a file path below the workspace root, written with `/`"
        ))),
    }
}

/// Lowers `[build].encrypted_reads`: each key is the file that is encrypted,
/// each value the files it reads, all root-relative.
fn declared_reads(
    declared: &BTreeMap<String, Vec<String>>,
) -> Result<BTreeMap<String, Vec<String>>, BuildError> {
    let mut lowered = BTreeMap::new();
    for (file, reads) in declared {
        let mut paths = reads
            .iter()
            .map(|path| declared_path(file, path))
            .collect::<Result<Vec<_>, _>>()?;
        paths.sort();
        paths.dedup();
        lowered.insert(declared_path(file, file)?, paths);
    }
    Ok(lowered)
}

/// Checks `[build].entry_classes` for form. A path is exact: relative to the
/// root, written with `/`, ending in `.cls`, with no glob and no repeat.
fn entry_classes(listed: &[String]) -> Result<Vec<String>, BuildError> {
    let mut seen = std::collections::BTreeSet::new();
    for entry in listed {
        let refuse =
            |reason: &str| BuildError::Usage(format!("[build].entry_classes: `{entry}` {reason}"));
        let parts: Vec<&str> = entry.split('/').collect();
        if entry.starts_with(['/', '$']) || entry.contains(':') || entry.contains('\\') {
            return Err(refuse(
                "must be a path below the workspace root, relative and written with `/`",
            ));
        }
        if parts.iter().any(|part| matches!(*part, "" | "." | "..")) {
            return Err(refuse(
                "must be the exact path of the file below the workspace root, with no `.`, `..` or empty part",
            ));
        }
        if entry.contains(['*', '?', '[', '{']) {
            return Err(refuse(
                "must be a path and not a glob; list each class by its path",
            ));
        }
        if !entry.ends_with(".cls") {
            return Err(refuse("is not a class file: the path must end in `.cls`"));
        }
        if !seen.insert(entry.as_str()) {
            return Err(refuse("is listed twice"));
        }
    }
    Ok(listed.to_vec())
}
