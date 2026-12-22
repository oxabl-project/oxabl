//! The startup program of `[build.workers].startup`, as a worker is asked to
//! run it.

use std::fs;
#[cfg(unix)]
use std::os::unix::fs::{DirBuilderExt, PermissionsExt};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::key::layout::search;
use crate::paths::PathMap;
use crate::paths::propath::{OUT, base_directory};
use crate::paths::windows::{is_library_or_absolute, worker_text};
use crate::run::worker_entry;

/// What `HELLO` carries for the startup program.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StartupSpec {
    /// The path as configured. ASCII.
    pub path: String,
    /// The private directory of the worker's copy of the program, as the
    /// worker spells it, ASCII: `<state>/startup`.
    pub dir: String,
    /// The same directory on the host.
    pub host_dir: PathBuf,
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
    pub fn from_config(
        workspace: &BuildWorkspace,
        path: &str,
        worker_root: &str,
    ) -> Result<StartupSpec, BuildError> {
        if path.trim().is_empty() || path.chars().any(char::is_control) {
            return Err(usage("must name a program file"));
        }
        ascii("the path", path)?;
        let host_dir = workspace.settings.state_dir.join(DIRECTORY);
        let dir = worker_directory(&workspace.settings, worker_root);
        ascii("the state directory", &dir)?;
        let paths = PathMap::new(&workspace.settings.root, workspace.settings.dlc.as_deref());
        let canonical = paths.canonical(&paths.root().join(Path::new(path)));
        if is_library_or_absolute(&canonical) || !paths.absolute(&canonical).is_file() {
            return Ok(StartupSpec {
                path: path.to_string(),
                dir,
                host_dir,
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
            dir,
            host_dir,
            propath,
        })
    }

    /// Makes the private directory (mode 0700, whatever the umask and an
    /// earlier mode; on Windows a DACL that gives the current user alone
    /// access, and an error for an existing directory that is not so) and removes what an earlier run left in it: a `QUIT`, a
    /// timeout or an interrupt leaves the copy of the program there. Only a
    /// file older than [`STALE_AFTER`] and `start_timeout` goes, because a
    /// view and a build of one workspace each have their own pool, and a
    /// copy that a worker runs now is younger than its start timeout.
    pub fn prepare_directory(&self, start_timeout: Duration) -> std::io::Result<()> {
        make_private(&self.host_dir)?;
        let limit = STALE_AFTER + start_timeout;
        let now = SystemTime::now();
        for entry in fs::read_dir(&self.host_dir)?.flatten() {
            let stale = entry.file_name().to_string_lossy().starts_with(PREFIX)
                && entry
                    .metadata()
                    .and_then(|meta| meta.modified())
                    .is_ok_and(|time| now.duration_since(time).is_ok_and(|age| age > limit));
            if stale && let Err(error) = fs::remove_file(entry.path()) {
                {
                    use std::io::Write as _;
                    let _ = writeln!(
                        std::io::stderr(),
                        "warning: cannot remove {}: {error}",
                        entry.path().display()
                    );
                };
            }
        }
        Ok(())
    }
}

/// The directory below the state directory that holds the copies.
pub const DIRECTORY: &str = "startup";

/// The start of the name of each file the worker makes there.
pub const PREFIX: &str = "oxstartup";

/// A copy older than this and the start timeout is a leftover.
pub const STALE_AFTER: Duration = Duration::from_secs(3600);

#[cfg(unix)]
const PRIVATE: u32 = 0o700;

#[cfg(unix)]
fn make_private(directory: &Path) -> std::io::Result<()> {
    fs::DirBuilder::new()
        .recursive(true)
        .mode(PRIVATE)
        .create(directory)?;
    fs::set_permissions(directory, fs::Permissions::from_mode(PRIVATE))
}

/// The parents are made as usual. The directory itself is made private, or is
/// checked to be private when it exists: a directory that another user may
/// write could swap the copy of the program that a worker is about to run.
#[cfg(windows)]
fn make_private(directory: &Path) -> std::io::Result<()> {
    use oxabl_sys::security::{create_private_dir, is_private_dir_owned_by_current_user};
    if let Some(parent) = directory.parent() {
        fs::create_dir_all(parent)?;
    }
    match create_private_dir(directory) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {
            match is_private_dir_owned_by_current_user(directory)? {
                true => Ok(()),
                false => Err(std::io::Error::new(
                    std::io::ErrorKind::PermissionDenied,
                    format!("{} is not private to the current user", directory.display()),
                )),
            }
        }
        Err(error) => Err(error),
    }
}

/// `<state>/startup` as the worker names it: below its root when the state
/// directory is, and absolute otherwise.
fn worker_directory(settings: &crate::config::BuildSettings, worker_root: &str) -> String {
    let relative = settings.state_dir.strip_prefix(&settings.root);
    match relative {
        Ok(relative) => format!(
            "{}/{}/{DIRECTORY}",
            worker_root.trim_end_matches('/'),
            worker_text(relative)
        ),
        Err(_) => format!("{}/{DIRECTORY}", worker_text(&settings.state_dir)),
    }
}
