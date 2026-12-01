//! The startup program of `[build.workers].startup`, as a worker is asked to
//! run it.

use std::path::Path;

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::key::layout::search;
use crate::paths::PathMap;
use crate::paths::propath::{OUT, base_directory};
use crate::run::worker_entry;

/// What `HELLO` carries for the startup program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StartupSpec {
    /// The path as configured. ASCII.
    pub path: String,
    /// The PROPATH the program runs on, as the worker spells it, ASCII: the
    /// entries the plan resolves the includes of the program with, which are
    /// the PROPATH of a unit in the directory of the program less `$OUT`.
    /// Empty when no file of that path is below the root: the plan then gives
    /// no key, and the program runs on the session's own PROPATH.
    pub propath: Vec<String>,
}

fn usage(message: impl std::fmt::Display) -> BuildError {
    BuildError::Usage(format!("[build.workers].startup {message}"))
}

/// The ASCII rule: the worker's code page is not known before it answers
/// `HELLO`, and only ASCII is the same in every code page.
fn ascii(what: &str, text: &str) -> Result<(), BuildError> {
    match text.is_ascii() {
        true => Ok(()),
        false => Err(usage(format!(
            "must be ASCII (the worker's code page is not known yet): {what} `{text}`"
        ))),
    }
}

impl StartupSpec {
    /// Checks `path` and works out the PROPATH of the run.
    pub fn from_config(workspace: &BuildWorkspace, path: &str) -> Result<StartupSpec, BuildError> {
        if path.trim().is_empty() || path.chars().any(char::is_control) {
            return Err(usage("must name a program file"));
        }
        ascii("the path", path)?;
        let paths = PathMap::new(&workspace.settings.root, workspace.settings.dlc.as_deref());
        let canonical = paths.canonical(&paths.root().join(Path::new(path)));
        if canonical.starts_with(['/', '$']) || !paths.absolute(&canonical).is_file() {
            return Ok(StartupSpec {
                path: path.to_string(),
                propath: Vec::new(),
            });
        }
        let search = search(workspace, &paths, Vec::new()).map_err(usage)?;
        let base = base_directory(&canonical, None).map_err(usage)?;
        let libraries = &workspace.config.build.libraries;
        let propath: Vec<String> = search
            .propath(&paths, &base)
            .iter()
            .filter(|entry| *entry != OUT)
            .map(|entry| worker_entry(entry, None, libraries))
            .collect();
        for entry in &propath {
            ascii("the PROPATH entry", entry)?;
        }
        Ok(StartupSpec {
            path: path.to_string(),
            propath,
        })
    }
}
