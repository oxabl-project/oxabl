//! The runtime PROPATH of a session, and the name that a program has on it.

use std::collections::BTreeSet;
use std::path::{Component, Path, PathBuf};

use oxabl_workspace::RcodePlace;

use super::{BuildWorkspace, Request};

/// A path with `.` and `..` resolved by name, never by the file system.
fn normalize(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                out.pop();
            }
            other => out.push(other.as_os_str()),
        }
    }
    out
}

fn text(path: &Path) -> String {
    path.to_string_lossy().into_owned()
}

/// The file that `written` names, when it is a file below `root`: a relative
/// name is read from `cwd`, then from `root`.
pub fn locate(written: Option<&str>, root: &Path, cwd: &Path) -> Option<PathBuf> {
    let written = written?;
    let candidates = [cwd.join(written), root.join(written)];
    let file = candidates
        .into_iter()
        .map(|candidate| normalize(&candidate))
        .find(|candidate| candidate.is_file())?;
    file.starts_with(root).then_some(file)
}

/// The directories where the runtime looks for a program, in order.
pub struct Search {
    root: PathBuf,
    /// The entries on the host, in order, with no duplicate.
    host: Vec<String>,
}

impl Search {
    /// `$OUT`, the root-relative entries of `base`, the include paths, and the
    /// `tail` (the entries that the environment brings, the installation's
    /// libraries among them).
    pub fn new(
        workspace: &BuildWorkspace,
        request: &Request<'_>,
        base: &Path,
        tail: &[String],
    ) -> Self {
        let root = workspace.settings.root.clone();
        let config = &workspace.config;
        let sources = &config.workspace.sources;
        let mut host: Vec<String> = Vec::new();
        let output = config.build.output.as_path();
        if config.build.rcode == RcodePlace::Directory && !output.as_os_str().is_empty() {
            host.push(text(&normalize(&root.join(output))));
        }
        for entry in &sources.root_relative_include_paths {
            host.push(text(&normalize(&base.join(entry))));
        }
        for entry in &sources.include_paths {
            host.extend(include_entry(workspace, request, entry));
        }
        host.extend(tail.iter().cloned());
        let mut seen = BTreeSet::new();
        host.retain(|entry| seen.insert(entry.clone()));
        Search { root, host }
    }

    /// The entries as the session sees them: a path below the host root is
    /// below `worker_root` (empty: the same root).
    pub fn entries(&self, worker_root: &str) -> Vec<String> {
        let moved = |entry: &String| match (worker_root, Path::new(entry).strip_prefix(&self.root))
        {
            ("", _) | (_, Err(_)) => entry.clone(),
            (worker_root, Ok(rest)) => text(&Path::new(worker_root).join(rest)),
        };
        self.host.iter().map(moved).collect()
    }

    /// The name of the program for the runtime: its path below the first
    /// directory entry that holds `file`, as the compile name is; else the
    /// text as written. A file that no entry holds is named by its whole path.
    pub fn name(&self, written: &str, file: Option<&Path>) -> String {
        let Some(file) = file else {
            return written.to_string();
        };
        let below = self
            .host
            .iter()
            .find_map(|entry| file.strip_prefix(entry).ok());
        text(below.unwrap_or(file))
    }
}

/// The runtime entry of one `include_paths` entry: a directory under the
/// root, a directory under the installation (none when `DLC` is not known),
/// or a library of `[build.libraries]`.
fn include_entry(
    workspace: &BuildWorkspace,
    request: &Request<'_>,
    entry: &Path,
) -> Option<String> {
    let written = entry.to_string_lossy();
    if let Some(name) = written.strip_prefix("$LIB:") {
        return workspace.config.build.libraries.get(name).cloned();
    }
    if let Some(rest) = written.strip_prefix("$DLC") {
        let dlc = request.environment.dlc.as_ref()?;
        return Some(text(&normalize(&dlc.join(rest.trim_start_matches('/')))));
    }
    Some(text(&normalize(&workspace.settings.root.join(entry))))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_name_is_the_path_below_the_first_entry_that_holds_the_file() {
        let search = Search {
            root: PathBuf::from("/w"),
            host: vec!["/w/build/r".into(), "/w/src".into(), "/w".into()],
        };
        let name = search.name("src/a/b.p", Some(Path::new("/w/src/a/b.p")));
        assert_eq!(name, "a/b.p");
        assert_eq!(search.name("x.p", None), "x.p");
    }

    #[test]
    fn a_path_below_the_host_root_moves_to_the_worker_root() {
        let search = Search {
            root: PathBuf::from("/home/me/w"),
            host: vec!["/home/me/w/src".into(), "/opt/dlc".into()],
        };
        assert_eq!(search.entries("/work"), ["/work/src", "/opt/dlc"]);
        assert_eq!(search.entries(""), ["/home/me/w/src", "/opt/dlc"]);
    }
}
