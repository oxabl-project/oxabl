//! Which files list the routes: those that `[routes]` names, or else the `.handlers` files of
//! the walk of the workspace.

use std::io::ErrorKind;
use std::path::{Path, PathBuf};

use oxabl_workspace::{Excludes, RoutesConfig, walk_directory_in, walk_directory_in_excluding};

use super::{RouteFile, RouteFileKind};
use crate::model::RouteProblemKind;

/// The most route files that are read.
const FILES_MAX: usize = 4096;
const EXTENSIONS: [&str; 1] = ["handlers"];

/// Where to look for route files.
#[derive(Debug, Clone, Copy)]
pub struct RouteSearch<'a> {
    pub routes: &'a RoutesConfig,
    /// The directory of `oxabl.toml`: what the paths of `routes` are relative to, and the
    /// excludes too.
    pub config_dir: &'a Path,
    /// The files and directories that the model is built from.
    pub walked: &'a [PathBuf],
    pub excludes: &'a Excludes,
}

/// The route files of `search`, read. A file or directory that `[routes]` names and that
/// cannot be read is in the list with its error.
#[must_use]
pub fn route_files(search: &RouteSearch<'_>) -> Vec<RouteFile> {
    let routes = search.routes;
    let mut found = Vec::new();
    let mut missing = Vec::new();
    if routes.handlers.is_empty() && routes.instances.is_empty() {
        for path in search.walked.iter().filter(|path| path.is_dir()) {
            let walk =
                walk_directory_in_excluding(path, &EXTENSIONS, search.config_dir, search.excludes);
            found.extend(walk);
        }
    }
    for named in &routes.handlers {
        let directory = search.config_dir.join(named);
        if directory.is_dir() {
            found.extend(walk_directory_in(&directory, &EXTENSIONS));
        } else {
            missing.push(directory);
        }
    }
    for named in &routes.instances {
        let instance = search.config_dir.join(named);
        if instance.join("webapps").is_dir() {
            deployed(&instance, &mut found);
        } else {
            missing.push(instance);
        }
    }
    found.sort_unstable();
    found.dedup();
    let mut files: Vec<RouteFile> = found
        .into_iter()
        .take(FILES_MAX + 1)
        .map(|path| RouteFile::read(path, RouteFileKind::Handlers))
        .collect();
    if files.len() > FILES_MAX
        && let Some(last) = files.last_mut()
    {
        last.text = Err(RouteProblemKind::TooMany);
    }
    files.extend(missing.into_iter().map(|path| RouteFile {
        path,
        kind: RouteFileKind::Handlers,
        text: Err(RouteProblemKind::Unreadable),
    }));
    files.extend(
        routes
            .properties
            .iter()
            .map(|named| RouteFile::read(search.config_dir.join(named), RouteFileKind::Properties)),
    );
    files
}

/// The `.handlers` files of `webapps/<app>/WEB-INF/adapters/web/<service>/`. A directory that
/// cannot be listed is in `found`, and is a problem when it is read as a file.
fn deployed(instance: &Path, found: &mut Vec<PathBuf>) {
    for app in entries(&instance.join("webapps"), found) {
        if !app.is_dir() {
            continue;
        }
        for service in entries(&app.join("WEB-INF/adapters/web"), found) {
            if !service.is_dir() {
                continue;
            }
            let files = entries(&service, found);
            found.extend(files.into_iter().filter(|path| {
                path.extension()
                    .is_some_and(|e| e.eq_ignore_ascii_case(EXTENSIONS[0]))
            }));
        }
    }
}

/// What `directory` holds, and nothing when there is none.
fn entries(directory: &Path, unlisted: &mut Vec<PathBuf>) -> Vec<PathBuf> {
    match std::fs::read_dir(directory) {
        Ok(entries) => entries
            .filter_map(Result::ok)
            .map(|entry| entry.path())
            .collect(),
        Err(error) => {
            if !matches!(error.kind(), ErrorKind::NotFound | ErrorKind::NotADirectory) {
                unlisted.push(directory.to_path_buf());
            }
            Vec::new()
        }
    }
}
