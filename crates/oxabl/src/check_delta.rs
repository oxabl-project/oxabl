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
//! In a project whose schema files divide into databases
//! (`docs/design/multi-database.md`), the run makes a scratch database for each
//! one, loads each with its files and the delta into its own, and the one worker
//! connects all of them in the order of `[workspace.preprocessor] databases`.
//!
//! A `.df` loads only into a scratch database that this run made, in a worker
//! that connects those databases alone (`docs/design/build-tool/worker-protocol.md`,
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
use oxabl_build::worker::{
    Cancel, DfError, Load as LoadAnswer, PoolSpec, SchemaDir, WorkerError, random,
};
use oxabl_pipeline::schema_impact::{
    ChangedNames, affected, changed_names, changed_names_of_databases,
};
use oxabl_pipeline::{
    ConfigOverrides, LintPipeline, MultiLayout, ReverseGraph, SchemaLayout, SharedFacts,
    resolve_from_config,
};
use oxabl_schema::{DatabaseFiles, RenameHints, Schema, diff, diff_databases};
use oxabl_workspace::discover_path_in_excluding;

use crate::build_view::render;
use crate::schema_drift::{configured, load_whole, require_files};
use crate::{build_probe, job_count};

/// The most roots one run compiles. A delta that affects more is too wide for
/// one scratch worker: narrow it.
const ROOTS_MAX: usize = 2_000;

/// What the command line asked for.
pub struct Options<'a> {
    pub delta: &'a Path,
    /// The database that the delta changes, when the layout does not say.
    pub database: Option<&'a str>,
    pub json: bool,
}

/// The `.df` files of one scratch database, without and with the delta.
struct Load {
    /// The logical name; `None` for the one database of a project whose files
    /// do not divide, which takes the name that the scratch command gives it.
    database: Option<String>,
    base: Vec<PathBuf>,
    proposed: Vec<PathBuf>,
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
    /// OpenEdge refused a file: its path, the database it was loaded into when
    /// the project has several, and the text of the load's error file.
    Rejected {
        file: PathBuf,
        database: Option<String>,
        text: String,
    },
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
    let (files, layout) = configured(workspace);
    let databases = declared_databases(workspace);
    if layout == SchemaLayout::Single && databases.len() > 1 {
        return Err(BuildError::Usage(format!(
            "--check-delta loads the .df files into one scratch database, and [workspace.preprocessor].databases names {} ({}): it checks a project of one database",
            databases.len(),
            databases.join(", ")
        )));
    }
    require_files(
        &files,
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
    let loads = match &layout {
        SchemaLayout::Single => {
            if options.database.is_some() {
                return Err(BuildError::Usage(
                    "--database names the database that the delta changes, and the .df files of this project do not divide into databases".to_string(),
                ));
            }
            let (base, proposed) = with_delta(files, &delta);
            vec![Load {
                database: None,
                base,
                proposed,
            }]
        }
        SchemaLayout::Multi(multi) => database_loads(workspace, multi, &delta, options.database)?,
    };
    // A delta that the model sees as no change still goes to OpenEdge: the
    // model is not the loader, so only the load can say it loads.
    let roots = match changed(workspace, &loads)? {
        Some(names) => select_roots(workspace, &names)?,
        None => Vec::new(),
    };
    if roots.len() > ROOTS_MAX {
        return Err(BuildError::Usage(format!(
            "the delta can affect {} programs, more than the {ROOTS_MAX} that one run compiles: narrow the delta",
            roots.len()
        )));
    }
    let cancel = Cancel::new();
    build_probe::install_signal_handler(&cancel);
    let outcome = compile_on_scratch(workspace, &loads, &roots, &cancel)?;
    Ok(report(&roots, &outcome, options.json))
}

/// `files` without and with `delta`. A delta that is one of them is not applied
/// a second time: the base is the files before it, and the files are loaded as
/// they are listed.
fn with_delta(files: Vec<PathBuf>, delta: &Path) -> (Vec<PathBuf>, Vec<PathBuf>) {
    match position_of(&files, delta) {
        Some(at) => (files[..at].to_vec(), files),
        None => {
            let mut proposed = files.clone();
            proposed.push(delta.to_path_buf());
            (files, proposed)
        }
    }
}

/// What each database of `layout` loads, in connection order.
fn database_loads(
    workspace: &BuildWorkspace,
    layout: &MultiLayout,
    delta: &Path,
    named: Option<&str>,
) -> Result<Vec<Load>, BuildError> {
    // An empty scratch database would fail every program that names its tables,
    // and leaving it out would move `DICTDB` and the order of the connections.
    let empty: Vec<&str> = layout
        .databases
        .iter()
        .filter(|database| database.files.is_empty())
        .map(|database| database.name.as_str())
        .collect();
    if !empty.is_empty() {
        return Err(BuildError::Usage(format!(
            "--check-delta needs a schema file for each database of [workspace.preprocessor] databases: {} {} none",
            empty.join(", "),
            if empty.len() == 1 { "has" } else { "have" }
        )));
    }
    let targets = delta_databases(layout, delta, named)?;
    let loads = layout.databases.iter().map(|database| {
        let mut own: Vec<PathBuf> = database
            .files
            .iter()
            .map(|file| file.path.clone())
            .collect();
        configured_delta_last(workspace, &mut own);
        let (base, proposed) = match targets.contains(&database.name) {
            true => with_delta(own, delta),
            false => (own.clone(), own),
        };
        Load {
            database: Some(database.name.clone()),
            base,
            proposed,
        }
    });
    Ok(loads.collect())
}

/// The databases that the delta changes: those whose files hold it, or else the
/// one that its stem names, or else the one that `--database` names.
fn delta_databases(
    layout: &MultiLayout,
    delta: &Path,
    named: Option<&str>,
) -> Result<Vec<String>, BuildError> {
    let names = |wanted: &dyn Fn(&DatabaseFiles) -> bool| -> Vec<String> {
        let held = layout.databases.iter().filter(|database| wanted(database));
        held.map(|database| database.name.clone()).collect()
    };
    let mut found = names(&|database| {
        let mut held = database.files.iter();
        held.any(|file| same_file(&file.path, delta))
    });
    // A file outside `[workspace.schema] files` has no entry of
    // `[workspace.schema.database]`, so only its stem can name its database.
    if found.is_empty()
        && let Some(stem) = delta.file_stem().and_then(|stem| stem.to_str())
    {
        found = names(&|database| database.name.eq_ignore_ascii_case(stem));
    }
    let Some(named) = named else {
        if found.is_empty() {
            return Err(BuildError::Usage(format!(
                "cannot tell which database {} changes: name it with --database <ldb>",
                delta.display()
            )));
        }
        return Ok(found);
    };
    let Some(database) = layout
        .databases
        .iter()
        .find(|database| database.name.eq_ignore_ascii_case(named))
    else {
        return Err(BuildError::Usage(format!(
            "--database {named}: [workspace.preprocessor] databases has no such database"
        )));
    };
    if !found.is_empty() && found != [database.name.clone()] {
        return Err(BuildError::Usage(format!(
            "--database {named} does not agree with the configuration, which gives {} to {}",
            delta.display(),
            found.join(", ")
        )));
    }
    Ok(vec![database.name.clone()])
}

/// Moves the configured delta of a database last among its `files`. A database
/// with two or more configured deltas has none.
fn configured_delta_last(workspace: &BuildWorkspace, files: &mut Vec<PathBuf>) {
    let Some(delta) = &workspace.config.workspace.schema.delta else {
        return;
    };
    let deltas: Vec<PathBuf> = delta
        .paths()
        .iter()
        .map(|path| workspace.settings.root.join(path))
        .collect();
    let found: Vec<usize> = (0..files.len())
        .filter(|&at| deltas.iter().any(|delta| same_file(&files[at], delta)))
        .collect();
    if let [at] = found[..] {
        let file = files.remove(at);
        files.push(file);
    }
}

/// The names that the delta changes, or `None` when the model sees no change.
fn changed(workspace: &BuildWorkspace, loads: &[Load]) -> Result<Option<ChangedNames>, BuildError> {
    let load = |files: &[PathBuf]| match files.is_empty() {
        true => Ok(Schema::default()),
        false => load_whole(workspace, files).map_err(BuildError::Usage),
    };
    if let [
        Load {
            database: None,
            base,
            proposed,
        },
    ] = loads
    {
        let changes = diff(&load(base)?, &load(proposed)?, &RenameHints::default());
        return Ok((!changes.is_empty()).then(|| changed_names(&changes)));
    }
    let mut current = Vec::with_capacity(loads.len());
    let mut proposed = Vec::with_capacity(loads.len());
    for one in loads {
        let name = one.database.clone().unwrap_or_default();
        current.push((name.clone(), load(&one.base)?));
        proposed.push((name, load(&one.proposed)?));
    }
    let changes = diff_databases(&current, &proposed);
    let same = changes.iter().all(|database| database.diff.is_empty());
    Ok((!same).then(|| changed_names_of_databases(&changes)))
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
    files.iter().position(|file| same_file(file, delta))
}

/// Whether two paths name one file.
fn same_file(a: &Path, b: &Path) -> bool {
    match (a.canonicalize(), b.canonicalize()) {
        (Ok(a), Ok(b)) => a == b,
        _ => a == b,
    }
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

/// Makes the scratch databases, loads each with its proposed files in order,
/// and compiles each root against them. The databases, their directory and the
/// worker are gone when this returns, whatever the result.
fn compile_on_scratch(
    workspace: &BuildWorkspace,
    loads: &[Load],
    roots: &[Root],
    cancel: &Cancel,
) -> Result<Outcome, BuildError> {
    let names: Vec<String> = loads.iter().filter_map(|l| l.database.clone()).collect();
    let scratch = match names.is_empty() {
        true => ScratchDb::create(workspace, cancel)?,
        false => ScratchDb::create_named(workspace, &names, cancel)?,
    };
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
        (&scratch, &dir, loads, timeout),
        roots,
        cancel,
    );
    worker.finish(made.is_ok());
    made
}

fn load_and_compile(
    workspace: &BuildWorkspace,
    worker: &mut ViewWorker,
    (scratch, dir, loads, timeout): (&ScratchDb, &SchemaDir, &[Load], Duration),
    roots: &[Root],
    cancel: &Cancel,
) -> Result<Outcome, BuildError> {
    let Some(first) = worker.worker_mut().scratch_ldb().map(str::to_string) else {
        return Err(BuildError::Infrastructure(
            "the scratch worker did not name its database".to_string(),
        ));
    };
    // The code names its tables as the project's database does. A scratch
    // database under another logical name makes every qualified name fail,
    // and the report would blame the delta. The handshake has already held
    // several databases to their names.
    if let [Load { database: None, .. }] = loads
        && let [declared] = declared_databases(workspace).as_slice()
        && !declared.eq_ignore_ascii_case(&first)
    {
        return Err(BuildError::Usage(format!(
            "the scratch database is connected as {first}, and [workspace.preprocessor].databases names {declared}: add `-ld {declared}` to [build.scratch].command"
        )));
    }
    // The worker reads each file from the schema directory of this run, a
    // path that it and oxabl both name.
    let files = loads
        .iter()
        .flat_map(|load| load.proposed.iter().map(move |file| (&load.database, file)));
    for (index, (database, file)) in files.enumerate() {
        let ldb = database.as_deref().unwrap_or(&first);
        let name = format!("load-{index}.df");
        std::fs::copy(file, dir.host_file(&name)).map_err(|error| {
            BuildError::Infrastructure(format!("cannot copy {}: {error}", file.display()))
        })?;
        // The load reads its error from a file that other runs share.
        let guard = scratch.lock_load(ldb, timeout, cancel)?;
        let loaded = worker
            .worker_mut()
            .load_df(ldb, &dir.worker_file(&name), timeout);
        drop(guard);
        match loaded {
            Ok(LoadAnswer::Loaded) => {}
            Ok(LoadAnswer::Rejected(text)) => {
                return Ok(Outcome::Rejected {
                    file: file.clone(),
                    database: database.clone(),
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
        Outcome::Rejected {
            file,
            database,
            text,
        } => {
            let into = database
                .as_ref()
                .map_or_else(String::new, |ldb| format!(" into the database {ldb}"));
            return format!(
                "the load of {}{into} failed, so nothing was compiled:\n{text}",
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
        Outcome::Rejected {
            file,
            database,
            text,
        } => {
            let mut load = serde_json::json!({ "file": file.display().to_string(), "error": text });
            if let Some(ldb) = database {
                load["database"] = serde_json::json!(ldb);
            }
            serde_json::json!({ "ok": ok, "load": load, "roots": [] })
        }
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
