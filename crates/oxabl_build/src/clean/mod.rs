//! `oxabl clean`: the list of r-code to remove, and the removal of the files
//! of that list (`docs/design/rcode-hygiene.md`).
//!
//! A file is removed only when the list names it, a new judgment still gives it
//! the same reason, and its size, time and bytes are the listed ones.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::io::{self, ErrorKind};
use std::path::{Component, Path, PathBuf};
use std::time::UNIX_EPOCH;

use oxabl_common::canonical_path;
use oxabl_common::lock::{WorkspaceLock, try_acquire};
use oxabl_pipeline::PipelineConfig;
use serde_json::{Value, json};

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::files::{remove_file_retrying, rename_replacing};
use crate::hygiene::{Ask, judge};
use crate::output::ignore;

/// The list, in the state directory.
pub const FILE: &str = "clean.json";

const VERSION: u64 = 1;

/// Why a file is to be removed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Why {
    Orphan,
    /// Older than this input, a path relative to the root.
    Stale(String),
}

impl Why {
    /// The word that reports and the list show.
    pub fn as_str(&self) -> &'static str {
        match self {
            Why::Orphan => "orphan",
            Why::Stale(_) => "stale",
        }
    }
}

/// R-code that `--remove` removes. The path is relative to the root, with `/`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Candidate {
    pub path: String,
    pub why: Why,
}

/// What `oxabl clean` found and wrote to the list.
#[derive(Debug, Default)]
pub struct Listing {
    pub candidates: Vec<Candidate>,
    /// The r-code that was not judged, with the reason.
    pub not_judged: Vec<(String, &'static str)>,
}

/// What `oxabl clean --remove` did.
#[derive(Debug, Default)]
pub struct Removal {
    pub removed: Vec<String>,
    /// The listed files that stay, with the reason.
    pub kept: Vec<(String, &'static str)>,
    /// The candidates that the list does not name. They stay.
    pub new: Vec<Candidate>,
    /// The files that could not be removed, with the error.
    pub failed: Vec<(String, String)>,
}

/// What a file of the list was when the list was made.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Stamp {
    size: u64,
    /// Nanoseconds since 1970, as text: `-` for a time before it.
    modified: String,
    blake3: String,
}

fn stamp(file: &Path) -> io::Result<Stamp> {
    let modified = fs::metadata(file)?.modified()?;
    let modified = match modified.duration_since(UNIX_EPOCH) {
        Ok(after) => after.as_nanos().to_string(),
        Err(before) => format!("-{}", before.duration().as_nanos()),
    };
    let bytes = fs::read(file)?;
    Ok(Stamp {
        size: bytes.len() as u64,
        modified,
        blake3: blake3::hash(&bytes).to_hex().to_string(),
    })
}

/// The list file.
struct List {
    stale: bool,
    files: Vec<(String, String, Stamp)>,
}

/// `path` relative to `root` with `/`, once the links in its folders are
/// followed. `None` when it is not below the root, or has no Unicode name.
fn below_root(root: &Path, path: &Path) -> Option<String> {
    let folder = canonical_path(path.parent()?).ok()?;
    let real = folder.join(path.file_name()?);
    let below = real.strip_prefix(canonical_path(root).ok()?).ok()?;
    let parts: Option<Vec<&str>> = below
        .components()
        .map(|part| match part {
            Component::Normal(part) => part.to_str(),
            _ => None,
        })
        .collect();
    Some(parts?.join("/"))
}

/// Why the listed candidate at `file` stays, although it is still one.
fn verify(root: &Path, file: &Path, listed: &Stamp) -> Result<(), &'static str> {
    let metadata = fs::symlink_metadata(file).map_err(|_| "unreadable")?;
    if !metadata.is_file() {
        return Err("not-a-regular-file");
    }
    if stamp(file).ok().as_ref() != Some(listed) {
        return Err("changed");
    }
    // Last, so that little time is left to put a link in the place of a folder.
    if below_root(root, file).is_none() {
        return Err("outside-root");
    }
    Ok(())
}

/// The candidates by path, each with its file, and what was not judged.
type Judged = (
    BTreeMap<String, (Why, PathBuf)>,
    Vec<(String, &'static str)>,
);

fn candidates(
    workspace: &BuildWorkspace,
    pipeline: &PipelineConfig,
    stale: bool,
) -> Result<Judged, BuildError> {
    let ask = Ask {
        hidden: false,
        orphans: true,
        stale,
    };
    let hygiene = judge(workspace, pipeline, ask)?;
    let root = workspace.settings.root.as_path();
    let shown =
        |path: &Path| below_root(root, path).unwrap_or_else(|| path.to_string_lossy().into_owned());
    let mut not_judged: Vec<(String, &'static str)> = hygiene
        .not_judged
        .iter()
        .map(|file| (shown(&file.path), file.reason.as_str()))
        .collect();
    let orphans = hygiene
        .orphans
        .into_iter()
        .map(|orphan| (orphan.path, Why::Orphan));
    let stale = hygiene
        .stale
        .into_iter()
        .map(|stale| (stale.path, Why::Stale(shown(&stale.input))));
    let mut found = BTreeMap::new();
    for (path, why) in orphans.chain(stale) {
        match below_root(root, &path) {
            Some(below) => _ = found.insert(below, (why, path)),
            // The list is text: a name that is not Unicode cannot be in it.
            None => not_judged.push((shown(&path), "not-unicode")),
        }
    }
    not_judged.sort();
    Ok((found, not_judged))
}

/// The lock that every build of the workspace takes first.
fn lock(workspace: &BuildWorkspace) -> Result<WorkspaceLock, BuildError> {
    let state = &workspace.settings.state_dir;
    let what = format!("{}/build.lock", state.display());
    crate::run::lock(try_acquire(state), &what)
}

fn cannot(what: &str, file: &Path, error: impl std::fmt::Display) -> BuildError {
    BuildError::Infrastructure(format!("cannot {what} {}: {error}", file.display()))
}

fn write_list(file: &Path, list: &List) -> Result<(), BuildError> {
    let files: Vec<Value> = list
        .files
        .iter()
        .map(|(path, reason, stamp)| {
            json!({
                "path": path,
                "reason": reason,
                "size": stamp.size,
                "modified": stamp.modified,
                "blake3": stamp.blake3,
            })
        })
        .collect();
    let value = json!({ "version": VERSION, "stale": list.stale, "files": files });
    let staged = file.with_extension("json.tmp");
    fs::write(&staged, format!("{value}\n"))
        .and_then(|()| rename_replacing(&staged, file))
        .map_err(|error| cannot("write", file, error))
}

fn parse_list(text: &str) -> Option<List> {
    let value: Value = serde_json::from_str(text).ok()?;
    if value.get("version")?.as_u64()? != VERSION {
        return None;
    }
    let text = |value: &Value, key: &str| Some(value.get(key)?.as_str()?.to_string());
    let files = value.get("files")?.as_array()?.iter().map(|file| {
        let stamp = Stamp {
            size: file.get("size")?.as_u64()?,
            modified: text(file, "modified")?,
            blake3: text(file, "blake3")?,
        };
        Some((text(file, "path")?, text(file, "reason")?, stamp))
    });
    Some(List {
        stale: value.get("stale")?.as_bool()?,
        files: files.collect::<Option<_>>()?,
    })
}

fn read_list(file: &Path) -> Result<List, BuildError> {
    let text = fs::read_to_string(file).map_err(|error| match error.kind() {
        ErrorKind::NotFound => BuildError::Usage(
            "there is no list to remove; run `oxabl clean` and read what it shows".to_string(),
        ),
        _ => cannot("read", file, error),
    })?;
    parse_list(&text).ok_or_else(|| {
        BuildError::Usage(format!(
            "{} is not a list of this oxabl; run `oxabl clean` again",
            file.display()
        ))
    })
}

/// Judge the project and write the list. With `stale`, r-code that is older
/// than an input is a candidate too. No file of the project changes.
pub fn list(
    workspace: &BuildWorkspace,
    pipeline: &PipelineConfig,
    stale: bool,
) -> Result<Listing, BuildError> {
    let _lock = lock(workspace)?;
    let settings = &workspace.settings;
    // A project that was never built gets its state directory here.
    let own = [settings.state_dir.clone(), settings.store_dir.clone()];
    drop(ignore::write(&settings.root, &own, &[]));
    let file = settings.state_dir.join(FILE);
    // An older list must not stay when this run fails.
    match remove_file_retrying(&file) {
        Err(error) if error.kind() != ErrorKind::NotFound => {
            return Err(cannot("remove", &file, error));
        }
        _ => {}
    }
    let (found, mut not_judged) = candidates(workspace, pipeline, stale)?;
    let mut listing = Listing::default();
    let mut files = Vec::new();
    for (path, (why, on_disk)) in found {
        match stamp(&on_disk) {
            Ok(stamp) => {
                files.push((path.clone(), why.as_str().to_string(), stamp));
                listing.candidates.push(Candidate { path, why });
            }
            Err(_) => not_judged.push((path, "unreadable")),
        }
    }
    not_judged.sort();
    listing.not_judged = not_judged;
    write_list(&file, &List { stale, files })?;
    Ok(listing)
}

/// Remove the files of the last list that are still what it showed, then the
/// list. No directory is removed.
pub fn remove(
    workspace: &BuildWorkspace,
    pipeline: &PipelineConfig,
) -> Result<Removal, BuildError> {
    let _lock = lock(workspace)?;
    let root = workspace.settings.root.as_path();
    let file = workspace.settings.state_dir.join(FILE);
    let list = read_list(&file)?;
    let (found, _) = candidates(workspace, pipeline, list.stale)?;
    let mut removal = Removal::default();
    let mut listed = BTreeSet::new();
    for (path, reason, stamp) in list.files {
        listed.insert(path.clone());
        // Only a file of the new judgment is removed, so no text of the list
        // names a file by itself.
        let kept = match found.get(&path) {
            None if root.join(&path).symlink_metadata().is_err() => Err("gone"),
            None => Err("no-longer-a-candidate"),
            Some((why, _)) if why.as_str() != reason => Err("reason-changed"),
            Some((_, on_disk)) => verify(root, on_disk, &stamp).map(|()| on_disk),
        };
        match kept {
            Err(why) => removal.kept.push((path, why)),
            Ok(on_disk) => match remove_file_retrying(on_disk) {
                Ok(()) => removal.removed.push(path),
                Err(error) => removal.failed.push((path, error.to_string())),
            },
        }
    }
    removal.new = found
        .into_iter()
        .filter(|(path, _)| !listed.contains(path))
        .map(|(path, (why, _))| Candidate { path, why })
        .collect();
    // The files are gone: the report must say so when the list stays.
    if let Err(error) = remove_file_retrying(&file) {
        let shown = file.to_string_lossy().into_owned();
        removal.failed.push((shown, error.to_string()));
    }
    Ok(removal)
}

#[cfg(test)]
mod tests;
