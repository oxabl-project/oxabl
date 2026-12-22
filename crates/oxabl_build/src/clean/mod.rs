//! `oxabl clean`: the list of r-code to remove
//! (`docs/design/rcode-hygiene.md`).

use std::collections::BTreeMap;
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

/// R-code to remove. The path is relative to the root, with `/`.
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
