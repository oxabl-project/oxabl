//! What-if analysis: the findings of the code under a proposed schema.
//!
//! [`proposed_schema`] loads the configured `.df` files with new texts in
//! place, then an optional delta after them: with two or more databases, last
//! in each database that the delta changes. [`compare`] analyses each root
//! twice with the same pipeline, once under the current schema and once under
//! the proposed one, and lists the findings that exist on one side only. Both
//! analyses run outside any session database, so a difference comes only from
//! the schema.
//!
//! A finding is the same on both sides when its code, file, span and message
//! are the same. A root whose analysis failed on either side is reported as
//! failed and is never counted as "no change".

use std::collections::{BTreeSet, HashMap};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};

use oxabl_common::{Diagnostic, FileId, Severity};
use oxabl_index::SharedFacts;
use oxabl_schema::{DatabaseFile, SCHEMA0020, Schema, SchemaLoader};
use oxabl_workspace::{DirEntry, FileSystem};

use crate::layout::{MultiLayout, SchemaLayout};
use crate::{LintPipeline, LintResult, PipelineConfig};

/// The most bytes of proposed text a request may carry.
pub const MAX_PROPOSED_BYTES: usize = 64 * 1024 * 1024;

/// A load problem is listed at most this many times.
pub const MAX_PROBLEMS: usize = 50;

/// Why a proposal cannot be loaded at all.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ProposedError {
    /// A text is for a path that is not a configured schema file.
    NotConfigured(PathBuf),
    /// The texts together are over [`MAX_PROPOSED_BYTES`].
    TooLarge,
    /// A delta with two or more databases, and no database named for it: its
    /// text does not say which one it changes.
    NoDeltaDatabase,
    /// A database named for the delta that the project does not have.
    UnknownDatabase(String),
}

impl std::fmt::Display for ProposedError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ProposedError::NotConfigured(path) => {
                write!(f, "`{}` is not a configured schema file", path.display())
            }
            ProposedError::TooLarge => write!(
                f,
                "the proposed texts are over {} bytes in all",
                MAX_PROPOSED_BYTES
            ),
            ProposedError::NoDeltaDatabase => f.write_str(
                "the project has two or more databases: name the databases of `delta` in \
                 `deltaDatabases`",
            ),
            ProposedError::UnknownDatabase(name) => write!(
                f,
                "`deltaDatabases`: the project has no database `{}`",
                name.escape_debug()
            ),
        }
    }
}

/// The schema that a proposal gives, and what went wrong while loading it.
#[derive(Debug, Clone)]
pub struct ProposedSchema {
    pub schema: Arc<Schema>,
    /// The messages of the load diagnostics of severity error and of a directive
    /// that the loader did not apply, at most
    /// [`MAX_PROBLEMS`]. A proposal with a problem is no schema to judge the
    /// code by: callers fail closed.
    pub problems: Vec<String>,
    /// Each database of `schema` alone, with its name, for the difference from
    /// the current one. Empty with one database.
    pub databases: Vec<(String, Schema)>,
}

/// Whether two paths are one file under the rules of the platform.
fn same_file(a: &Path, b: &Path) -> bool {
    let (a, b) = (
        oxabl_index::search::normalize_lexically(a),
        oxabl_index::search::normalize_lexically(b),
    );
    oxabl_common::path_starts_with_os(&a, &b) && oxabl_common::path_starts_with_os(&b, &a)
}

/// Whether a proposed file is a configured one: the same text under the rules
/// of the platform, or the same file on disk. A client may name a file through
/// a `subst` drive, an 8.3 short name or a link, which no text rule resolves.
fn same_configured_file(configured: &Path, proposed: &Path) -> bool {
    if same_file(configured, proposed) {
        return true;
    }
    match (
        oxabl_common::canonical_path(configured),
        oxabl_common::canonical_path(proposed),
    ) {
        (Ok(a), Ok(b)) => same_file(&a, &b),
        _ => false,
    }
}

/// The file system of a load: the proposed texts first, then `inner`.
struct ProposedFiles<'a> {
    inner: &'a dyn FileSystem,
    texts: Vec<(PathBuf, Arc<str>)>,
}

impl ProposedFiles<'_> {
    fn text(&self, path: &Path) -> Option<&Arc<str>> {
        self.texts
            .iter()
            .find(|(held, _)| same_file(held, path))
            .map(|(_, text)| text)
    }
}

impl FileSystem for ProposedFiles<'_> {
    fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
        match self.text(path) {
            Some(text) => Ok(Arc::clone(text)),
            None => self.inner.read(path),
        }
    }

    fn exists(&self, path: &Path) -> bool {
        self.text(path).is_some() || self.inner.exists(path)
    }

    fn find_ignoring_case(&self, dir: &Path, relative: &Path) -> Vec<PathBuf> {
        self.inner.find_ignoring_case(dir, relative)
    }

    fn find_ignoring_case_listing(
        &self,
        dir: &Path,
        relative: &Path,
        listed: &mut Vec<PathBuf>,
    ) -> Vec<PathBuf> {
        self.inner.find_ignoring_case_listing(dir, relative, listed)
    }

    fn list_dir(&self, dir: &Path) -> Option<Vec<DirEntry>> {
        self.inner.list_dir(dir)
    }
}

/// The schema of `config` with `files` in place of the configured files of the
/// same paths, then `delta` after all of them. With two or more databases,
/// `delta_databases` names the databases that `delta` changes; with one it is
/// not read.
///
/// `fs` reads the configured files that `files` does not replace.
pub fn proposed_schema(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    files: &[(PathBuf, String)],
    delta: Option<&str>,
    delta_databases: &[String],
) -> Result<ProposedSchema, ProposedError> {
    let bytes: usize =
        files.iter().map(|(_, text)| text.len()).sum::<usize>() + delta.map_or(0, str::len);
    if bytes > MAX_PROPOSED_BYTES {
        return Err(ProposedError::TooLarge);
    }
    let mut texts: Vec<(PathBuf, Arc<str>)> = Vec::with_capacity(files.len() + 1);
    for (path, text) in files {
        let Some(configured) = config
            .schema_files
            .iter()
            .find(|configured| same_configured_file(configured, path))
        else {
            return Err(ProposedError::NotConfigured(path.clone()));
        };
        texts.push((configured.clone(), Arc::from(text.as_str())));
    }
    let delta_path = delta.map(|delta| {
        // Beside the last configured file, under a name that no file has.
        let beside = config
            .schema_files
            .last()
            .and_then(|last| last.parent())
            .map(Path::to_path_buf)
            .unwrap_or_default();
        let path = beside.join(".oxabl-what-if-delta.df");
        texts.push((path.clone(), Arc::from(delta)));
        path
    });
    let layout = match &config.schema_layout {
        SchemaLayout::Single => SchemaLayout::Single,
        SchemaLayout::Multi(multi) => proposed_layout(
            multi,
            config.schema_files.len(),
            delta_path.as_deref(),
            delta_databases,
        )?,
    };
    let overlay = ProposedFiles { inner: fs, texts };
    let (schema, diagnostics) = match &layout {
        SchemaLayout::Single => {
            let mut paths = config.schema_files.clone();
            paths.extend(delta_path);
            SchemaLoader::load_files(&paths, &overlay)
        }
        SchemaLayout::Multi(multi) => {
            SchemaLoader::load_databases(&multi.databases, &multi.aliases, &overlay)
        }
    };
    let problems = diagnostics
        .iter()
        // A directive that the loader does not apply (`SCHEMA0020`) would leave
        // the proposed schema as it was, and hide the change.
        .filter(|diagnostic| {
            diagnostic.severity == Severity::Error || diagnostic.code.0 == SCHEMA0020
        })
        .take(MAX_PROBLEMS)
        .map(|diagnostic| diagnostic.message.clone())
        .collect();
    Ok(ProposedSchema {
        databases: layout.database_schemas(&overlay),
        schema: Arc::new(schema),
        problems,
    })
}

/// The layout of the workspace, of `files` schema files, with `delta` as one
/// more file, last in the files of each database of `delta_databases`.
fn proposed_layout(
    current: &MultiLayout,
    files: usize,
    delta: Option<&Path>,
    delta_databases: &[String],
) -> Result<SchemaLayout, ProposedError> {
    let mut databases = current.databases.clone();
    if let Some(path) = delta {
        if delta_databases.is_empty() {
            return Err(ProposedError::NoDeltaDatabase);
        }
        let mut targets = BTreeSet::new();
        for name in delta_databases {
            let at = databases
                .iter()
                .position(|database| database.name.eq_ignore_ascii_case(name))
                .ok_or_else(|| ProposedError::UnknownDatabase(name.clone()))?;
            targets.insert(at);
        }
        // The file ids of the configured files are 1 to `files`.
        let id = FileId::new(u32::try_from(files + 1).unwrap_or(u32::MAX));
        for at in targets {
            databases[at].files.push(DatabaseFile {
                id,
                path: path.to_path_buf(),
            });
        }
    }
    Ok(SchemaLayout::Multi(Arc::new(MultiLayout {
        databases,
        aliases: current.aliases.clone(),
    })))
}

/// A finding, with the include file that holds it (`None`: the root).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Found {
    pub include: Option<PathBuf>,
    pub diagnostic: Diagnostic,
}

/// What one root gives under the two schemas.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileOutcome {
    pub path: PathBuf,
    /// Findings of the proposed schema that the current one lacks.
    pub added: Vec<Found>,
    /// Findings of the current schema that the proposed one lacks.
    pub removed: Vec<Found>,
    /// Why the root could not be compared: it could not be read, or an
    /// analysis failed. `added` and `removed` are then empty.
    pub failed: Option<String>,
}

/// What [`compare`] needs.
pub struct WhatIfInput<'a> {
    /// The configuration of the current schema.
    pub config: &'a PipelineConfig,
    pub proposed: Arc<Schema>,
    pub roots: &'a [PathBuf],
    pub fs: &'a dyn FileSystem,
    /// Read before each root.
    pub cancel: &'a AtomicBool,
    /// Threads, at least 1.
    pub jobs: usize,
}

/// The identity of a finding: what two analyses must agree on.
type Key = (&'static str, Option<PathBuf>, u32, u32, String);

fn key_of(found: &Found) -> Key {
    let span = found.diagnostic.span.span;
    (
        found.diagnostic.code.0,
        found.include.clone(),
        span.start,
        span.end,
        found.diagnostic.message.clone(),
    )
}

/// Every finding of a run: the root's, then the includes'.
fn findings(result: &LintResult) -> Vec<Found> {
    let root = result.all().map(|collected| Found {
        include: None,
        diagnostic: collected.diagnostic.clone(),
    });
    let includes = result.include_origin().iter().map(|row| Found {
        include: Some(row.path.clone()),
        diagnostic: row.diagnostic.clone(),
    });
    root.chain(includes).collect()
}

/// One side: the findings of `source`, or why the run has none.
fn run_side(pipeline: &LintPipeline<'_>, path: &Path, source: &str) -> Result<Vec<Found>, String> {
    let result = pipeline.with_file(path).run(source);
    if let Some(failure) = result.failure() {
        return Err(format!("the analysis failed: {failure}"));
    }
    if result.preprocessing_failed() {
        return Err("preprocessing failed".to_string());
    }
    Ok(findings(&result))
}

/// `after` minus `before`, by key.
fn only_in(after: Vec<Found>, before: &[Found]) -> Vec<Found> {
    let known: BTreeSet<Key> = before.iter().map(key_of).collect();
    let mut out: Vec<Found> = after
        .into_iter()
        .filter(|found| !known.contains(&key_of(found)))
        .collect();
    out.sort_by_key(key_of);
    out
}

/// Analyse the roots under both schemas. `None` when `cancel` was set: no
/// partial answer is given.
pub fn compare(input: &WhatIfInput<'_>) -> Option<Vec<FileOutcome>> {
    let proposed_config = PipelineConfig {
        schema: (*input.proposed).clone(),
        schema_loaded: true,
        ..input.config.clone()
    };
    // One set of facts for each side: a file that many roots reach is indexed
    // once for the side.
    let facts = [SharedFacts::default(), SharedFacts::default()];
    let outcomes = Mutex::new(HashMap::<usize, FileOutcome>::new());
    let next = AtomicUsize::new(0);
    let work = || {
        let current = LintPipeline::new(input.config, input.fs).with_shared_facts(&facts[0]);
        let proposed = LintPipeline::new(&proposed_config, input.fs).with_shared_facts(&facts[1]);
        loop {
            if input.cancel.load(Ordering::Relaxed) {
                return;
            }
            let at = next.fetch_add(1, Ordering::Relaxed);
            let Some(path) = input.roots.get(at) else {
                return;
            };
            let outcome = outcome_of(&current, &proposed, input.fs, path);
            outcomes
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .insert(at, outcome);
        }
    };
    let jobs = input.jobs.clamp(1, input.roots.len().max(1));
    if jobs == 1 {
        work();
    } else {
        std::thread::scope(|scope| {
            let workers: Vec<_> = (0..jobs)
                .filter_map(|_| {
                    oxabl_common::stack::builder()
                        .spawn_scoped(scope, work)
                        .ok()
                })
                .collect();
            for worker in workers {
                if let Err(panic) = worker.join() {
                    std::panic::resume_unwind(panic);
                }
            }
        });
    }
    if input.cancel.load(Ordering::Relaxed) {
        return None;
    }
    let mut done = outcomes
        .into_inner()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    // A thread that could not start leaves roots undone; they are failed, not
    // unchanged.
    let rows = input
        .roots
        .iter()
        .enumerate()
        .map(|(at, path)| {
            done.remove(&at).unwrap_or_else(|| FileOutcome {
                path: path.clone(),
                added: Vec::new(),
                removed: Vec::new(),
                failed: Some("the analysis did not run".to_string()),
            })
        })
        .collect();
    Some(rows)
}

fn outcome_of(
    current: &LintPipeline<'_>,
    proposed: &LintPipeline<'_>,
    fs: &dyn FileSystem,
    path: &Path,
) -> FileOutcome {
    let failed = |reason: String| FileOutcome {
        path: path.to_path_buf(),
        added: Vec::new(),
        removed: Vec::new(),
        failed: Some(reason),
    };
    let source = match fs.read(path) {
        Ok(source) => source,
        Err(error) => return failed(format!("the file could not be read: {error}")),
    };
    let before = match run_side(current, path, &source) {
        Ok(found) => found,
        Err(reason) => return failed(format!("under the current schema: {reason}")),
    };
    let after = match run_side(proposed, path, &source) {
        Ok(found) => found,
        Err(reason) => return failed(format!("under the proposed schema: {reason}")),
    };
    FileOutcome {
        path: path.to_path_buf(),
        removed: only_in(before.clone(), &after),
        added: only_in(after, &before),
        failed: None,
    }
}
