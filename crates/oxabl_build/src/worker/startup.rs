//! The startup program of `[build.workers].startup`, as a worker is asked to
//! run it.

use std::fs;
use std::os::unix::fs::{DirBuilderExt, PermissionsExt};
use std::path::{Path, PathBuf};
use std::time::{Duration, SystemTime};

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
        if canonical.starts_with(['/', '$']) || !paths.absolute(&canonical).is_file() {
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
    /// earlier mode) and removes what an earlier run left in it: a `QUIT`, a
    /// timeout or an interrupt leaves the copy of the program there. Only a
    /// file older than [`STALE_AFTER`] and `start_timeout` goes, because a
    /// view and a build of one workspace each have their own pool, and a
    /// copy that a worker runs now is younger than its start timeout.
    pub fn prepare_directory(&self, start_timeout: Duration) -> std::io::Result<()> {
        fs::DirBuilder::new()
            .recursive(true)
            .mode(PRIVATE)
            .create(&self.host_dir)?;
        fs::set_permissions(&self.host_dir, fs::Permissions::from_mode(PRIVATE))?;
        let limit = STALE_AFTER + start_timeout;
        let now = SystemTime::now();
        for entry in fs::read_dir(&self.host_dir)?.flatten() {
            let stale = entry.file_name().to_string_lossy().starts_with(PREFIX)
                && entry
                    .metadata()
                    .and_then(|meta| meta.modified())
                    .is_ok_and(|time| now.duration_since(time).is_ok_and(|age| age > limit));
            if stale && let Err(error) = fs::remove_file(entry.path()) {
                eprintln!("warning: cannot remove {}: {error}", entry.path().display());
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

const PRIVATE: u32 = 0o700;

/// `<state>/startup` as the worker names it: below its root when the state
/// directory is, and absolute otherwise.
fn worker_directory(settings: &crate::config::BuildSettings, worker_root: &str) -> String {
    let relative = settings.state_dir.strip_prefix(&settings.root);
    match relative {
        Ok(relative) => format!(
            "{}/{}/{DIRECTORY}",
            worker_root.trim_end_matches('/'),
            relative.to_string_lossy()
        ),
        Err(_) => format!("{}/{DIRECTORY}", settings.state_dir.to_string_lossy()),
    }
}
