//! Which files of a project the PROPATH hides, and which r-code has no source
//! or is older than its inputs (`docs/design/rcode-hygiene.md`).
//!
//! All of it is static. It reads no r-code content, and where it cannot tell,
//! it says nothing or names the reason, because `oxabl clean` removes what it
//! calls an orphan.

mod rcode;
mod shadow;
mod tree;

use std::path::PathBuf;

use oxabl_pipeline::PipelineConfig;
use oxabl_workspace::{IncludeEntry, include_entry};

use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::output::manifest::Manifest;
use tree::Project;

/// What to judge. Each part that is off costs no work of its own.
#[derive(Debug, Clone, Copy, Default)]
pub struct Ask {
    pub hidden: bool,
    pub orphans: bool,
    pub stale: bool,
}

/// A file that a file of an earlier entry hides.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Hidden {
    pub path: PathBuf,
    pub by: PathBuf,
}

/// R-code with no source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Orphan {
    pub path: PathBuf,
}

/// R-code that is older than one of its inputs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stale {
    pub path: PathBuf,
    pub input: PathBuf,
}

/// Why r-code was not judged.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Reason {
    UnknownSource,
    UnresolvedInclude,
    ParseRecovered,
    IncompletePreprocessing,
    OffPropath,
    EmptyEntry,
    SourceElsewhere,
    OutsideRoot,
    Link,
}

impl Reason {
    /// The word that reports show.
    pub fn as_str(self) -> &'static str {
        match self {
            Reason::UnknownSource => "unknown-source",
            Reason::UnresolvedInclude => "unresolved-include",
            Reason::ParseRecovered => "parse-recovered",
            Reason::IncompletePreprocessing => "incomplete-preprocessing",
            Reason::OffPropath => "off-propath",
            Reason::EmptyEntry => "empty-entry",
            Reason::SourceElsewhere => "source-elsewhere",
            Reason::OutsideRoot => "outside-root",
            Reason::Link => "link",
        }
    }
}

/// R-code that could not be judged.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NotJudged {
    pub path: PathBuf,
    pub reason: Reason,
}

/// The judgment of a project. Every list is sorted by path, and every path is
/// absolute.
#[derive(Debug, Default)]
pub struct Hygiene {
    pub hidden: Vec<Hidden>,
    pub orphans: Vec<Orphan>,
    pub stale: Vec<Stale>,
    pub not_judged: Vec<NotJudged>,
}

/// Judge the files of `workspace`. `pipeline` is the analysis configuration of
/// the same root; only [`Ask::stale`] analyses a source.
pub fn judge(
    workspace: &BuildWorkspace,
    pipeline: &PipelineConfig,
    ask: Ask,
) -> Result<Hygiene, BuildError> {
    let project = open(workspace, pipeline)?;
    let mut hygiene = Hygiene::default();
    if ask.hidden {
        hygiene.hidden = shadow::hidden(&project);
    }
    if ask.orphans || ask.stale {
        rcode::judge(&project, pipeline, ask, &mut hygiene);
    }
    Ok(hygiene)
}

/// The directories of the project, walked.
fn open<'a>(
    workspace: &'a BuildWorkspace,
    pipeline: &'a PipelineConfig,
) -> Result<Project<'a>, BuildError> {
    let settings = &workspace.settings;
    let sources = &workspace.config.workspace.sources;
    let dlc = settings.dlc.as_deref();
    let directory = |entry: &PathBuf| match include_entry(&settings.root, dlc, entry) {
        IncludeEntry::Directory(directory) => Some(directory),
        IncludeEntry::UnresolvedDlc | IncludeEntry::Library(_) => None,
    };
    // An entry below `$DLC` is not looked at.
    let entries: Vec<PathBuf> = match sources.include_paths.is_empty() {
        true => vec![settings.root.clone()],
        false => sources
            .include_paths
            .iter()
            .filter(|entry| !entry.starts_with("$DLC"))
            .filter_map(directory)
            .collect(),
    };
    let mut delivered: Vec<PathBuf> = sources.rcode_only.iter().filter_map(directory).collect();
    delivered.extend(settings.dlc.clone());
    let manifest = Manifest::read(&settings.state_dir).map_err(|error| {
        BuildError::Infrastructure(format!(
            "cannot read the manifest in {}: {error}",
            settings.state_dir.display()
        ))
    })?;
    Ok(Project::walk(
        settings,
        pipeline,
        &entries,
        &delivered,
        manifest.lines.keys().map(String::as_str),
    ))
}

#[cfg(test)]
mod tests;
