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

/// The directories of the `PATH` that the session has.
fn path_dirs(env: &BTreeMap<String, String>, environment: &Environment) -> Vec<PathBuf> {
    match env.get("PATH") {
        Some(path) => std::env::split_paths(path).collect(),
        None => environment.path.clone(),
    }
}

/// Where `program` is, for a start that looks in the `PATH` only: `None` when
/// the `PATH` finds it (or the program is a path that is there); else the
/// absolute path in `$DLC/bin` when that holds it. `Err` when it is nowhere.
fn locate(
    program: &str,
    env: &BTreeMap<String, String>,
    environment: &Environment,
    root: &Path,
) -> Result<Option<PathBuf>, ()> {
    if program.contains('/') {
        return is_executable(&root.join(program)).then_some(None).ok_or(());
    }
    if path_dirs(env, environment)
        .iter()
        .any(|dir| is_executable(&dir.join(program)))
    {
        return Ok(None);
    }
    environment
        .dlc
        .iter()
        .map(|dlc| dlc.join("bin").join(program))
        .find(|candidate| is_executable(candidate))
        .map(Some)
        .ok_or(())
}

/// One clear error when the program of `command` is not there. A bare name
/// that only `$DLC/bin` holds becomes its absolute path, so the command that
/// is shown is the command that starts.
pub fn check(
    command: &mut [String],
    env: &BTreeMap<String, String>,
    environment: &Environment,
    root: &Path,
) -> Result<(), BuildError> {
    let program = command.first().map(String::as_str).unwrap_or_default();
    if let Ok(found) = locate(program, env, environment, root) {
        if let Some(path) = found {
            command[0] = path.to_string_lossy().into_owned();
        }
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
