//! The check that OpenEdge is there to start.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use super::Environment;
use crate::error::BuildError;

/// The program of a session with no command in the configuration: `_progres`
/// of the installation, or the one on the PATH.
pub fn default_program(environment: &Environment) -> String {
    match &environment.dlc {
        Some(dlc) if dlc.join("bin/_progres").is_file() => {
            dlc.join("bin/_progres").to_string_lossy().into_owned()
        }
        _ => "_progres".to_string(),
    }
}

fn is_executable(path: &Path) -> bool {
    use std::os::unix::fs::PermissionsExt;
    std::fs::metadata(path)
        .is_ok_and(|meta| meta.is_file() && meta.permissions().mode() & 0o111 != 0)
}

/// The directories to search for a bare program name: the PATH of the
/// session, then the `bin` of the installation.
fn search_dirs(env: &BTreeMap<String, String>, environment: &Environment) -> Vec<PathBuf> {
    let mut dirs: Vec<PathBuf> = match env.get("PATH") {
        Some(path) => std::env::split_paths(path).collect(),
        None => environment.path.clone(),
    };
    if let Some(dlc) = &environment.dlc {
        dirs.push(dlc.join("bin"));
    }
    dirs
}

/// Whether `program` can be started: a path that is an executable file, or a
/// name that one of `dirs` holds.
fn found(program: &str, dirs: &[PathBuf], root: &Path) -> bool {
    match program.contains('/') {
        true => is_executable(&root.join(program)),
        false => dirs.iter().any(|dir| is_executable(&dir.join(program))),
    }
}

/// One clear error when the program of `command` is not there.
pub fn check(
    command: &[String],
    env: &BTreeMap<String, String>,
    environment: &Environment,
    root: &Path,
) -> Result<(), BuildError> {
    let program = command.first().map(String::as_str).unwrap_or_default();
    let dirs = search_dirs(env, environment);
    if found(program, &dirs, root) {
        return Ok(());
    }
    let place = match &environment.dlc {
        Some(dlc) => format!(
            "is not on the PATH or in {} (DLC)",
            dlc.join("bin").display()
        ),
        None => "is not on the PATH, and DLC is not set".to_string(),
    };
    Err(BuildError::Infrastructure(format!(
        "OpenEdge was not found: `{program}` {place}. Install OpenEdge and set DLC to its directory, or name the command in [build.workers].command or [run].command."
    )))
}
