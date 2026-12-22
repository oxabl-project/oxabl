//! The r-code with no source, and the r-code older than its inputs.
//!
//! R-code is judged once for each real file, over every path that reaches it,
//! and each doubt wins: an orphan is r-code that no path finds a source for.

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use oxabl_common::catch_panic;
use oxabl_pipeline::{PipelineConfig, SharedRun};
use oxabl_workspace::FileSystem;

use super::tree::{Kind, Project, lower_extension, real_path};
use super::{Ask, Hygiene, NotJudged, Orphan, Reason, Stale};
use crate::refresh::parallel;

/// One real r-code file.
struct Rcode {
    /// The path that reports show.
    path: PathBuf,
    /// Why the file cannot be removed, where it cannot.
    held: Option<Reason>,
    spellings: Vec<PathBuf>,
}

/// What the search for the source of r-code found.
enum Found {
    Source(PathBuf),
    /// Two sources, so no orphan, and no one source to compare.
    TwoSources,
    /// No source, and a file that can be one.
    Unknown,
    OffPropath,
    /// No source, and an entry of `include_paths` that is not there.
    EmptyEntry,
    /// No source of its name, and one of its file name in another directory.
    Elsewhere,
    Nothing,
}

pub(super) fn judge(
    project: &Project<'_>,
    pipeline: &PipelineConfig,
    ask: Ask,
    hygiene: &mut Hygiene,
) {
    let mut sourced: Vec<(Rcode, PathBuf)> = Vec::new();
    for rcode in rcode_files(project) {
        let not_judged = |reason| NotJudged {
            path: rcode.path.clone(),
            reason,
        };
        match find_source(project, &rcode) {
            Found::Source(source) => sourced.push((rcode, source)),
            Found::TwoSources if !ask.stale => {}
            Found::TwoSources | Found::Unknown => {
                hygiene.not_judged.push(not_judged(Reason::UnknownSource))
            }
            Found::OffPropath => hygiene.not_judged.push(not_judged(Reason::OffPropath)),
            Found::EmptyEntry => hygiene.not_judged.push(not_judged(Reason::EmptyEntry)),
            Found::Elsewhere => hygiene.not_judged.push(not_judged(Reason::SourceElsewhere)),
            Found::Nothing if !ask.orphans => {}
            Found::Nothing => match rcode.held {
                Some(reason) => hygiene.not_judged.push(not_judged(reason)),
                None => hygiene.orphans.push(Orphan { path: rcode.path }),
            },
        }
    }
    if ask.stale {
        judge_age(pipeline, sourced, hygiene);
    }
    hygiene.orphans.sort_by(|a, b| a.path.cmp(&b.path));
    hygiene.stale.sort_by(|a, b| a.path.cmp(&b.path));
    hygiene.not_judged.sort_by(|a, b| a.path.cmp(&b.path));
}

/// The r-code of the project that a rule may look at: neither excluded,
/// delivered nor owned by the build, by any path.
fn rcode_files(project: &Project<'_>) -> Vec<Rcode> {
    let root = real_path(project.root);
    let mut directories: BTreeMap<&Path, PathBuf> = BTreeMap::new();
    let mut files: BTreeMap<PathBuf, (bool, Vec<PathBuf>)> = BTreeMap::new();
    for (path, link) in &project.files {
        if project.kind(path) != Kind::Rcode || project.is_excluded(path) {
            continue;
        }
        let (Some(directory), Some(name)) = (path.parent(), path.file_name()) else {
            continue;
        };
        let directory = directories
            .entry(directory)
            .or_insert_with(|| real_path(directory));
        let file = files.entry(directory.join(name)).or_default();
        file.0 |= *link;
        file.1.push(path.clone());
    }
    let kept = |path: &PathBuf| project.is_delivered(path) || project.is_owned(path);
    files
        .into_iter()
        .filter(|(real, (_, spellings))| !kept(real) && !spellings.iter().any(kept))
        .map(|(real, (link, spellings))| {
            let below = real.strip_prefix(&root).ok();
            let direct = below.map(|below| project.root.join(below));
            let path = spellings
                .iter()
                .find(|s| Some(*s) == direct.as_ref())
                .or_else(|| spellings.iter().find(|s| s.starts_with(project.root)))
                .unwrap_or(&spellings[0])
                .clone();
            let held = match (link, below) {
                (true, _) => Some(Reason::Link),
                (false, Some(_)) => None,
                (false, None) if path.starts_with(project.root) => Some(Reason::Link),
                (false, None) => Some(Reason::OutsideRoot),
            };
            Rcode {
                path,
                held,
                spellings,
            }
        })
        .collect()
}

/// The source of `rcode`: the one beside it, else the one of the first entry
/// that has its name.
fn find_source(project: &Project<'_>, rcode: &Rcode) -> Found {
    let mut beside: BTreeSet<PathBuf> = BTreeSet::new();
    let mut own: BTreeSet<PathBuf> = BTreeSet::new();
    let mut shared: BTreeMap<usize, BTreeSet<PathBuf>> = BTreeMap::new();
    let mut unknown = false;
    let mut named = false;
    for spelling in &rcode.spellings {
        for path in project.beside(spelling) {
            match project.kind(path) {
                Kind::Source => _ = beside.insert(real_path(path)),
                Kind::Unknown => unknown = true,
                Kind::Rcode | Kind::Include | Kind::Other => {}
            }
        }
        unknown |= project.may_hide_a_source_beside(spelling);
        for name in project.names(spelling) {
            named = true;
            unknown |= project.may_hide_a_source(&name.stem);
            for file in project.by_stem.get(&name.stem).into_iter().flatten() {
                match (project.kind(&file.path), file.shared) {
                    (Kind::Source, None) => _ = own.insert(real_path(&file.path)),
                    (Kind::Source, Some(at)) => {
                        shared.entry(at).or_default().insert(real_path(&file.path));
                    }
                    (Kind::Unknown, _) => unknown = true,
                    (Kind::Rcode | Kind::Include | Kind::Other, _) => {}
                }
            }
        }
    }
    let sources = match beside.is_empty() {
        false => beside,
        true => {
            own.extend(
                shared
                    .pop_first()
                    .map(|(_, first)| first)
                    .unwrap_or_default(),
            );
            own
        }
    };
    let mut spellings = rcode.spellings.iter();
    let elsewhere = spellings.any(|path| project.may_come_from_elsewhere(path));
    let mut sources = sources.into_iter();
    match (sources.next(), sources.next()) {
        (Some(source), None) => Found::Source(source),
        (Some(_), Some(_)) => Found::TwoSources,
        (None, _) if unknown => Found::Unknown,
        (None, _) if !named => Found::OffPropath,
        (None, _) if project.entry_is_empty => Found::EmptyEntry,
        (None, _) if elsewhere => Found::Elsewhere,
        (None, _) => Found::Nothing,
    }
}

/// Analyse the source of each file on all cores and compare the times.
fn judge_age(pipeline: &PipelineConfig, sourced: Vec<(Rcode, PathBuf)>, hygiene: &mut Hygiene) {
    let fs = pipeline.file_system();
    let run = SharedRun::new(pipeline, &fs);
    let newer = parallel::map(&sourced, |(rcode, source)| {
        // The analysis of a source can panic: then its inputs are not known.
        catch_panic(|| newer_input(&run, &fs, &rcode.path, source))
            .unwrap_or(Err(Reason::IncompletePreprocessing))
    });
    for ((rcode, _), newer) in sourced.into_iter().zip(newer) {
        let input = match newer {
            Ok(Some(input)) => input,
            Ok(None) => continue,
            Err(reason) => {
                hygiene.not_judged.push(NotJudged {
                    path: rcode.path,
                    reason,
                });
                continue;
            }
        };
        match rcode.held {
            Some(reason) => hygiene.not_judged.push(NotJudged {
                path: rcode.path,
                reason,
            }),
            None => hygiene.stale.push(Stale {
                path: rcode.path,
                input,
            }),
        }
    }
}

fn modified(path: &Path) -> Result<SystemTime, Reason> {
    std::fs::metadata(path)
        .and_then(|metadata| metadata.modified())
        .map_err(|_| Reason::UnknownSource)
}

/// The first input of `source` that is newer than `rcode`: the source, then
/// the include files in the order of the analysis. An error when the analysis
/// cannot name every input.
fn newer_input(
    run: &SharedRun<'_>,
    fs: &dyn FileSystem,
    rcode: &Path,
    source: &Path,
) -> Result<Option<PathBuf>, Reason> {
    assert!(lower_extension(source) != "r", "r-code is no source");
    // The file system refuses an encrypted source.
    let text = fs.read(source).map_err(|_| Reason::UnknownSource)?;
    let handle = run.handle();
    let lint = handle.with_file(source.to_path_buf());
    let expansion = lint.expand(&text);
    let Some(expanded) = expansion.expanded() else {
        return Err(Reason::IncompletePreprocessing);
    };
    if !expanded.unresolved_includes().is_empty()
        || !expanded.nested_unresolved_includes().is_empty()
    {
        return Err(Reason::UnresolvedInclude);
    }
    if expanded.lost_include_text() {
        return Err(Reason::IncompletePreprocessing);
    }
    if lint.analyze(&expansion).diagnostics().parse_recovered {
        return Err(Reason::ParseRecovered);
    }
    let than = modified(rcode)?;
    let inputs =
        std::iter::once(source).chain(expansion.dependency_paths().iter().map(PathBuf::as_path));
    for input in inputs {
        if modified(input)? > than {
            return Ok(Some(input.to_path_buf()));
        }
    }
    Ok(None)
}
