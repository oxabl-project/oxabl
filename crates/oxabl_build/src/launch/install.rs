//! The check that OpenEdge is there to start.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use oxabl_workspace::RunMode;

use super::Environment;
use super::platform::Platform;
use crate::error::BuildError;

/// The clients of `$DLC/bin` on Windows that a session of `mode` may start,
/// best first. `prowin32.exe` is the client of a 32-bit installation.
fn windows_clients(mode: RunMode) -> &'static [&'static str] {
    match mode {
        RunMode::Gui => &["prowin.exe", "prowin32.exe"],
        RunMode::Batch | RunMode::Character => &["_progres.exe"],
    }
}

/// The program of a session with no command in the configuration: the client
/// of the installation, or the one on the PATH. On Unix that is `_progres`. On
/// Windows it is `prowin.exe` for the graphical client and `_progres.exe`
/// for the others.
pub fn default_program(environment: &Environment, mode: RunMode) -> String {
    let (bin_names, bare): (&[&str], &str) = match environment.platform {
        Platform::Unix => (&["_progres"], "_progres"),
        Platform::Windows => (windows_clients(mode), windows_clients(mode)[0]),
    };
    environment
        .dlc
        .iter()
        .flat_map(|dlc| bin_names.iter().map(|name| dlc.join("bin").join(name)))
        .find(|candidate| candidate.is_file())
        .map_or_else(
            || bare.to_string(),
            |found| found.to_string_lossy().into_owned(),
        )
}

/// Whether `path` is a program that can start. Unix wants an execute bit.
/// Windows has none: a program is a file of a kind that `CreateProcess` or
/// `cmd.exe` starts.
fn is_executable(path: &Path, platform: Platform) -> bool {
    let Ok(meta) = std::fs::metadata(path) else {
        return false;
    };
    match platform {
        Platform::Unix => unix_executable(&meta),
        Platform::Windows => meta.is_file() && has_program_extension(path),
    }
}

#[cfg(unix)]
fn unix_executable(meta: &std::fs::Metadata) -> bool {
    use std::os::unix::fs::PermissionsExt;
    meta.is_file() && meta.permissions().mode() & 0o111 != 0
}

#[cfg(not(unix))]
fn unix_executable(meta: &std::fs::Metadata) -> bool {
    meta.is_file()
}

/// The extensions that Windows starts as a program.
const PROGRAM_EXTENSIONS: [&str; 3] = ["exe", "bat", "cmd"];

fn has_program_extension(path: &Path) -> bool {
    path.extension().is_some_and(|extension| {
        PROGRAM_EXTENSIONS
            .iter()
            .any(|known| extension.eq_ignore_ascii_case(known))
    })
}

/// The file names that `program` may be in a directory: itself, and on Windows
/// also with each extension that Windows starts when `program` has none.
fn candidate_names(program: &str, platform: Platform) -> Vec<String> {
    if platform == Platform::Unix || has_program_extension(Path::new(program)) {
        return vec![program.to_string()];
    }
    PROGRAM_EXTENSIONS
        .iter()
        .map(|extension| format!("{program}.{extension}"))
        .collect()
}

/// The program file `program` is in `dir`, if it is.
fn find_in(dir: &Path, program: &str, platform: Platform) -> Option<PathBuf> {
    candidate_names(program, platform)
        .into_iter()
        .map(|name| dir.join(name))
        .find(|candidate| is_executable(candidate, platform))
}

/// The directories of the `PATH` that the session has.
fn path_dirs(env: &BTreeMap<String, String>, environment: &Environment) -> Vec<PathBuf> {
    match env.get("PATH") {
        Some(path) if environment.platform == Platform::HOST => {
            std::env::split_paths(path).collect()
        }
        Some(path) => {
            let separator = if environment.platform.is_windows() {
                ';'
            } else {
                ':'
            };
            path.split(separator).map(PathBuf::from).collect()
        }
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
    let platform = environment.platform;
    if platform.has_directory(program) {
        let path = root.join(program);
        let found = path
            .parent()
            .zip(path.file_name())
            .and_then(|(dir, name)| find_in(dir, &name.to_string_lossy(), platform));
        return found.map(|_| None).ok_or(());
    }
    if path_dirs(env, environment)
        .iter()
        .any(|dir| find_in(dir, program, platform).is_some())
    {
        return Ok(None);
    }
    environment
        .dlc
        .iter()
        .find_map(|dlc| find_in(&dlc.join("bin"), program, platform))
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
    check_word(command, 0, env, environment, root)
}

/// Like [`check`] for the word `at` of the command, which is the program or
/// the file that a program such as `cmd.exe` is asked to run.
pub fn check_word(
    command: &mut [String],
    at: usize,
    env: &BTreeMap<String, String>,
    environment: &Environment,
    root: &Path,
) -> Result<(), BuildError> {
    let program = command.get(at).map(String::as_str).unwrap_or_default();
    if let Ok(found) = locate(program, env, environment, root) {
        if let Some(path) = found {
            command[at] = path.to_string_lossy().into_owned();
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
