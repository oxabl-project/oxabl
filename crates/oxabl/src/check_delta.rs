//! `oxabl build --check-delta`: load a delta `.df` into a scratch database and
//! compile the programs that it can affect.
//!
//! The configured files and the delta are loaded twice. The model loads them
//! to name what the delta changes, and the files that depend on those names
//! (plus every file that the dependency pass could not read in full, which can
//! use any name) are the roots to compile. Then OpenEdge loads them: a scratch
//! database that this run makes receives each configured file in order and the
//! delta, and one scratch worker compiles the roots with the `syntax` view. No
//! r-code is written. The compiler, not oxabl, says what the delta breaks.
//!
//! A `.df` loads only into a scratch database that this run made, in a worker
//! that connects that database alone (`docs/design/build-tool/worker-protocol.md`,
//! "Dump and load"). The scratch directory is removed when the run ends, also
//! after a failure.
//!
//! The affected set is an upper bound: with no usage index, a new table name
//! adds every dependent of a table that starts with its first character, since
//! the new name can make an abbreviated use ambiguous.

use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::time::Duration;

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::scratch::{self, ScratchDb};
use oxabl_build::view::{Message, Request, Severity, View, ViewKind, ViewWorker};
use oxabl_build::worker::{Cancel, DfError, Load, PoolSpec, SchemaDir, WorkerError, random};
use oxabl_pipeline::schema_impact::{ChangedNames, affected, changed_names};
use oxabl_pipeline::{
    ConfigOverrides, LintPipeline, ReverseGraph, SharedFacts, resolve_from_config,
};
use oxabl_schema::{RenameHints, Schema, diff};
use oxabl_workspace::discover_path_in_excluding;

use crate::build_view::render;
use crate::schema_drift::{configured_files, load_whole};
use crate::{build_probe, job_count};

/// The most roots one run compiles. A delta that affects more is too wide for
/// one scratch worker: narrow it.
const ROOTS_MAX: usize = 2_000;

/// What the command line asked for.
pub struct Options<'a> {
    pub delta: &'a Path,
    pub json: bool,
}

/// A program to compile, and why it is on the list.
struct Root {
    file: PathBuf,
    /// Why oxabl could not tell whether the file uses a changed name; `None`
    /// for a file that depends on one.
    unanalysed: Option<String>,
}

/// How the scratch run ended.
enum Outcome {
    /// OpenEdge refused a file: its path and the text of the load's error file.
    Rejected { file: PathBuf, text: String },
    /// Every root compiled, in the order of the roots.
    Compiled(Vec<View>),
}

/// The refusal on a system that has no scratch databases.
fn unsupported() -> Option<BuildError> {
    (!cfg!(unix)).then(|| BuildError::Usage(scratch::UNSUPPORTED.to_string()))
}

pub fn run(workspace: &BuildWorkspace, options: &Options<'_>) -> ExitCode {
    match check(workspace, options) {
        Ok(code) => code,
        Err(error) => {
            if !matches!(error, BuildError::Cancelled) {
                eprintln!("error: {error}");
            }
            ExitCode::from(error.exit_code())
        }
    }
}

fn check(workspace: &BuildWorkspace, options: &Options<'_>) -> Result<ExitCode, BuildError> {
    if let Some(error) = unsupported() {
        return Err(error);
    }
    let databases = declared_databases(workspace);
    if databases.len() > 1 {
        return Err(BuildError::Usage(format!(
            "--check-delta loads the .df files into one scratch database, and [workspace.preprocessor].databases names {} ({}): it checks a project of one database",
            databases.len(),
            databases.join(", ")
        )));
    }
    let files = configured_files(
        workspace,
        "--check-delta loads the delta after the .df files of [workspace.schema]",
    )?;
    let delta = std::path::absolute(options.delta).map_err(|error| {
        BuildError::Usage(format!(
            "cannot resolve {}: {error}",
            options.delta.display()
        ))
    })?;
    if !delta.is_file() {
        return Err(BuildError::Usage(format!(
            "{} is not a file",
            options.delta.display()
        )));
    }
    // A delta that is one of the configured files is not applied a second
    // time: the base is the files before it, and the files are loaded as they
    // are listed.
    let (base_files, proposed_files) = match position_of(&files, &delta) {
        Some(at) => (files[..at].to_vec(), files),
        None => {
            let mut proposed = files.clone();
            proposed.push(delta);
            (files, proposed)
        }
    };
    let current = if base_files.is_empty() {
        Schema::default()
    } else {
        load_whole(workspace, &base_files).map_err(BuildError::Usage)?
    };
    let proposed = load_whole(workspace, &proposed_files).map_err(BuildError::Usage)?;
    let changes = diff(&current, &proposed, &RenameHints::default());
    // A delta that the model sees as no change still goes to OpenEdge: the
    // model is not the loader, so only the load can say it loads.
    let roots = if changes.is_empty() {
        Vec::new()
    } else {
        select_roots(workspace, &changed_names(&changes))?
    };
    if roots.len() > ROOTS_MAX {
        return Err(BuildError::Usage(format!(
            "the delta can affect {} programs, more than the {ROOTS_MAX} that one run compiles: narrow the delta",
            roots.len()
        )));
    }
    let cancel = Cancel::new();
    build_probe::install_signal_handler(&cancel);
    let outcome = compile_on_scratch(workspace, &proposed_files, &roots, &cancel)?;
    Ok(report(&roots, &outcome, options.json))
}

/// The databases that `[workspace.preprocessor].databases` names: the ones the
/// project's code compiles against. Empty when the key is absent.
fn declared_databases(workspace: &BuildWorkspace) -> Vec<String> {
    workspace
        .config
        .workspace
        .preprocessor
        .databases
        .clone()
        .unwrap_or_default()
}

/// The index of `delta` in `files`, by the file it names.
fn position_of(files: &[PathBuf], delta: &Path) -> Option<usize> {
    let same = |file: &Path| match (file.canonicalize(), delta.canonicalize()) {
        (Ok(a), Ok(b)) => a == b,
        _ => file == delta,
    };
    files.iter().position(|file| same(file))
}

/// The programs to compile: the dependents of each changed name, and every
/// file that the dependency pass could not read in full. A name that no file
/// depends on does not make the list empty when such a file exists: it can use
/// the name.
fn select_roots(
    workspace: &BuildWorkspace,
    changed: &ChangedNames,
) -> Result<Vec<Root>, BuildError> {
    let root = &workspace.settings.root;
    let (config, warnings) = resolve_from_config(
        &workspace.config,
        root,
        &ConfigOverrides::from_environment(),
    );
    if let Some(message) = crate::config_error(&warnings) {
        return Err(BuildError::Usage(message.to_string()));
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    let found = discover_path_in_excluding(
        root,
        &config.root_extensions,
        config.exclude_root(root),
        &config.source_excludes,
    )
    .map_err(|error| BuildError::Usage(format!("cannot list the programs: {error}")))?;
    let files: Vec<PathBuf> = found
        .iter()
        .map(|file| std::path::absolute(file).unwrap_or_else(|_| file.clone()))
        .collect();
    let jobs = job_count(None);
    let fs = config.file_system();
    let producers = LintPipeline::new(&config, &fs).deferred_producers(&files, jobs);
    let facts = SharedFacts::default();
    let (graph, _) = ReverseGraph::build_with(
        &files,
        jobs,
        || {
            LintPipeline::new(&config, &fs)
                .with_deferred_producers(&producers)
                .with_shared_facts(&facts)
        },
        |_, _, _| (),
    );
    let hit = affected(&graph, changed, None);
    let mut roots: Vec<Root> = hit
        .roots
        .into_iter()
        .map(|file| Root {
            file,
            unanalysed: None,
        })
        .collect();
    // Each file is listed once: an unanalysed file that also depends on a
    // changed name keeps its reason.
    for (file, reason) in hit.unanalysed {
        match roots.iter_mut().find(|root| root.file == file) {
            Some(known) => known.unanalysed = Some(reason),
            None => roots.push(Root {
                file,
                unanalysed: Some(reason),
            }),
        }
    }
    roots.sort_by(|a, b| a.file.cmp(&b.file));
    Ok(roots)
}

/// Makes the scratch database, loads `schema_files` into it in order, and
/// compiles each root against it. The database, its directory and the worker
/// are gone when this returns, whatever the result.
fn compile_on_scratch(
    workspace: &BuildWorkspace,
    schema_files: &[PathBuf],
    roots: &[Root],
    cancel: &Cancel,
) -> Result<Outcome, BuildError> {
    let scratch = ScratchDb::create(workspace, cancel)?;
    for name in scratch.stale() {
        eprintln!("warning: removed the scratch directory {name} of an earlier run");
    }
    let spec = PoolSpec::from_config(workspace, Some(1), random::build_id())?;
    let dir = SchemaDir::new(&spec.state_dir, &spec.host_root, &spec.build_id);
    dir.create().map_err(|error| {
        BuildError::Infrastructure(format!("cannot create the schema directory: {error}"))
    })?;
    let (pool, profile, warnings) = scratch.start_worker(&spec, cancel)?;
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    let timeout = spec.unit_timeout;
    let mut worker = ViewWorker::new(spec, pool, &profile);
    let made = load_and_compile(
        workspace,
        &mut worker,
        (&scratch, &dir, schema_files, timeout),
        roots,
        cancel,
    );
    worker.finish(made.is_ok());
    made
}

fn load_and_compile(
    workspace: &BuildWorkspace,
    worker: &mut ViewWorker,
    (scratch, dir, schema_files, timeout): (&ScratchDb, &SchemaDir, &[PathBuf], Duration),
    roots: &[Root],
    cancel: &Cancel,
) -> Result<Outcome, BuildError> {
    let Some(ldb) = worker.worker_mut().scratch_ldb().map(str::to_string) else {
        return Err(BuildError::Infrastructure(
            "the scratch worker did not name its database".to_string(),
        ));
    };
    // The code names its tables as the project's database does. A scratch
    // database under another logical name makes every qualified name fail,
    // and the report would blame the delta.
    if let [declared] = declared_databases(workspace).as_slice()
        && !declared.eq_ignore_ascii_case(&ldb)
    {
        return Err(BuildError::Usage(format!(
            "the scratch database is connected as {ldb}, and [workspace.preprocessor].databases names {declared}: add `-ld {declared}` to [build.scratch].command"
        )));
    }
    // The worker reads each file from the schema directory of this run, a
    // path that it and oxabl both name.
    for (index, file) in schema_files.iter().enumerate() {
        let name = format!("load-{index}.df");
        std::fs::copy(file, dir.host_file(&name)).map_err(|error| {
            BuildError::Infrastructure(format!("cannot copy {}: {error}", file.display()))
        })?;
        // The load reads its error from a file that other runs share.
        let guard = scratch.lock_load(&ldb, timeout, cancel)?;
        let loaded = worker
            .worker_mut()
            .load_df(&ldb, &dir.worker_file(&name), timeout);
        drop(guard);
        match loaded {
            Ok(Load::Loaded) => {}
            Ok(Load::Rejected(text)) => {
                return Ok(Outcome::Rejected {
                    file: file.clone(),
                    text,
                });
            }
            Err(error) => return Err(load_failure(file, &error)),
        }
    }
    let mut views = Vec::with_capacity(roots.len());
    for root in roots {
        if cancel.is_cancelled() {
            return Err(BuildError::Cancelled);
        }
        let request = Request {
            file: &root.file,
            text: None,
            kind: ViewKind::CheckSyntax,
            cancel: cancel.clone(),
        };
        views.push(worker.view(workspace, &request)?);
    }
    Ok(Outcome::Compiled(views))
}

fn load_failure(file: &Path, error: &DfError) -> BuildError {
    match error {
        DfError::Worker(WorkerError::Cancelled) => BuildError::Cancelled,
        other => BuildError::Infrastructure(format!(
            "the scratch worker failed while it loaded {}: {other}",
            file.display()
        )),
    }
}

fn errors_of(view: &View) -> usize {
    view.messages
        .iter()
        .filter(|message| message.severity == Severity::Error)
        .count()
}

/// Prints the report and gives the exit code: 1 for a load that OpenEdge
/// refused and for any compile error.
fn report(roots: &[Root], outcome: &Outcome, json: bool) -> ExitCode {
    let ok = match outcome {
        Outcome::Rejected { .. } => false,
        Outcome::Compiled(views) => views.iter().all(|view| view.ok && errors_of(view) == 0),
    };
    let text = match json {
        true => report_json(roots, outcome, ok),
        false => report_text(roots, outcome),
    };
    println!("{text}");
    ExitCode::from(u8::from(!ok))
}

fn report_text(roots: &[Root], outcome: &Outcome) -> String {
    let views = match outcome {
        Outcome::Rejected { file, text } => {
            return format!(
                "the load of {} failed, so nothing was compiled:\n{text}",
                file.display()
            );
        }
        Outcome::Compiled(views) => views,
    };
    if views.is_empty() {
        return "the delta loads into the scratch database; no program is affected, so nothing was compiled"
            .to_string();
    }
    let mut out = String::new();
    for (root, view) in roots.iter().zip(views) {
        if let Some(reason) = &root.unanalysed
            && !view.messages.is_empty()
        {
            out.push_str(&format!("{}: compiled because {reason}\n", view.unit));
        }
        for message in &view.messages {
            out.push_str(&render(message));
            out.push('\n');
        }
    }
    let failed = views.iter().filter(|view| errors_of(view) > 0).count();
    let unanalysed = roots
        .iter()
        .filter(|root| root.unanalysed.is_some())
        .count();
    out.push_str(&format!(
        "{} programs compiled against the delta ({unanalysed} because oxabl could not read them in full), {failed} with errors",
        views.len()
    ));
    out
}

fn message_json(message: &Message) -> serde_json::Value {
    serde_json::json!({
        "severity": message.severity.name(),
        "number": message.number,
        "file": message.file,
        "line": message.line,
        "column": message.column,
        "text": message.text,
    })
}

fn report_json(roots: &[Root], outcome: &Outcome, ok: bool) -> String {
    let value = match outcome {
        Outcome::Rejected { file, text } => serde_json::json!({
            "ok": ok,
            "load": { "file": file.display().to_string(), "error": text },
            "roots": [],
        }),
        Outcome::Compiled(views) => serde_json::json!({
            "ok": ok,
            "roots": roots.iter().zip(views).map(|(root, view)| serde_json::json!({
                "unit": view.unit,
                "ok": view.ok && errors_of(view) == 0,
                "unanalysed": root.unanalysed,
                "messages": view.messages.iter().map(message_json).collect::<Vec<_>>(),
            })).collect::<Vec<_>>(),
        }),
    };
    value.to_string()
}

#[cfg(all(test, windows))]
mod tests {
    use super::unsupported;

    #[test]
    fn windows_has_no_scratch_database_and_says_so() {
        let error = unsupported().expect("a refusal");
        assert_eq!(error.exit_code(), 2);
        assert!(error.to_string().contains("Unix only"), "{error}");
    }
}
