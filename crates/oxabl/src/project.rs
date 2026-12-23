//! Which `oxabl.toml` a command uses: with a path, the nearest one at or above
//! the path; with none, the nearest one at or above the current directory.

use std::path::{Path, PathBuf};

use oxabl_pipeline::ConfigInputs;

use crate::display_path::normalize;

/// The directory where the search for the `oxabl.toml` of `path` starts.
pub(crate) fn search_start(path: &Path) -> PathBuf {
    let mut start = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
    if !start.is_dir() {
        start.pop();
    }
    normalize(&start)
}

/// The workspace root of `path`, by the rule of `check <path>`.
pub(crate) fn root_of(path: &Path) -> Option<PathBuf> {
    ConfigInputs::discover_root(path).map(|root| normalize(&root))
}

/// What `check` and `format` work on: `path`, or the whole current project.
///
/// A run that would rewrite source files takes no project on its own:
/// `write_command` is the command that the person types to say that they mean
/// it.
pub(crate) fn path_or_current(
    path: Option<PathBuf>,
    write_command: Option<&str>,
) -> Result<PathBuf, String> {
    if let Some(path) = path {
        return Ok(path);
    }
    if let Some(command) = write_command {
        return Err(format!(
            "with no path, no file is written; run `{command}` to write the files of this \
             directory"
        ));
    }
    let here = search_start(Path::new("."));
    let Some(root) = root_of(&here) else {
        return Err(format!(
            "no oxabl.toml was found at or above `{}`; pass a path, or run `oxabl init`",
            here.display()
        ));
    };
    // `.` at the root, so the report spells the files as for `check .`.
    Ok(if root == here {
        PathBuf::from(".")
    } else {
        root
    })
}

/// `path` as a person types it after a command: quoted when it holds a space.
pub(crate) fn command_argument(path: &Path) -> String {
    let path = path.display().to_string();
    if path.contains(char::is_whitespace) {
        format!("\"{path}\"")
    } else {
        path
    }
}
