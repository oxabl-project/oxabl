//! The `.df` files of a project's scratch databases and their load into them,
//! for `oxabl build --check-delta` and `oxabl db up`.

use std::path::{Path, PathBuf};
use std::time::Duration;

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::scratch::ScratchDb;
use oxabl_build::worker::{Cancel, DfError, Load as LoadAnswer, SchemaDir, Worker, WorkerError};
use oxabl_pipeline::MultiLayout;
use oxabl_schema::DatabaseFiles;

/// One `.df` file and the database it loads into; `None` for the one database
/// of a project whose files do not divide, which takes the name that the
/// scratch command gives it.
pub(crate) type Step<'a> = (Option<&'a str>, &'a Path);

/// How a load ended.
pub(crate) enum Loaded {
    /// Every file loaded. The logical name of the first database.
    All { first: String },
    /// OpenEdge refused a file: its path, the database it was loaded into when
    /// the project has several, and the text of the load's error file.
    Rejected {
        file: PathBuf,
        database: Option<String>,
        text: String,
    },
}

/// The databases that `[workspace.preprocessor].databases` names: the ones the
/// project's code compiles against. Empty when the key is absent.
pub(crate) fn declared_databases(workspace: &BuildWorkspace) -> Vec<String> {
    workspace
        .config
        .workspace
        .preprocessor
        .databases
        .clone()
        .unwrap_or_default()
}

/// The refusal of a project whose files do not divide into databases and that
/// lists two or more. `command` `does` a project of one database.
pub(crate) fn require_one_database(
    workspace: &BuildWorkspace,
    command: &str,
    does: &str,
) -> Result<(), BuildError> {
    let databases = declared_databases(workspace);
    if databases.len() > 1 {
        return Err(BuildError::Usage(format!(
            "{command} loads the .df files into one scratch database, and [workspace.preprocessor].databases names {} ({}): it {does} a project of one database",
            databases.len(),
            databases.join(", ")
        )));
    }
    Ok(())
}

/// The refusal of a listed database with no schema file. An empty scratch
/// database would fail every program that names its tables, and leaving it out
/// would move `DICTDB` and the order of the connections.
pub(crate) fn require_files_of_each(layout: &MultiLayout, command: &str) -> Result<(), BuildError> {
    let empty: Vec<&str> = layout
        .databases
        .iter()
        .filter(|database| database.files.is_empty())
        .map(|database| database.name.as_str())
        .collect();
    if !empty.is_empty() {
        return Err(BuildError::Usage(format!(
            "{command} needs a schema file for each database of [workspace.preprocessor] databases: {} {} none",
            empty.join(", "),
            if empty.len() == 1 { "has" } else { "have" }
        )));
    }
    Ok(())
}

/// The files of one database in the order they load: the configured delta of
/// the database last.
pub(crate) fn database_files(workspace: &BuildWorkspace, database: &DatabaseFiles) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = database
        .files
        .iter()
        .map(|file| file.path.clone())
        .collect();
    configured_delta_last(workspace, &mut files);
    files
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

/// Whether two paths name one file.
pub(crate) fn same_file(a: &Path, b: &Path) -> bool {
    match (a.canonicalize(), b.canonicalize()) {
        (Ok(a), Ok(b)) => a == b,
        _ => a == b,
    }
}

/// Loads `steps` in their order into the scratch databases of `worker`, and
/// stops at the first file that OpenEdge refuses. The worker reads each file
/// from `dir`, the schema directory of this run, a path that it and oxabl both
/// name.
pub(crate) fn load_steps(
    workspace: &BuildWorkspace,
    worker: &mut Worker,
    (scratch, dir, timeout): (&ScratchDb, &SchemaDir, Duration),
    steps: &[Step<'_>],
    cancel: &Cancel,
) -> Result<Loaded, BuildError> {
    let Some(first) = worker.scratch_ldb().map(str::to_string) else {
        return Err(BuildError::Infrastructure(
            "the scratch worker did not name its database".to_string(),
        ));
    };
    // The code names its tables as the project's database does. A scratch
    // database under another logical name makes every qualified name fail.
    // The handshake has already held several databases to their names.
    if let Some((None, _)) = steps.first()
        && let [declared] = declared_databases(workspace).as_slice()
        && !declared.eq_ignore_ascii_case(&first)
    {
        return Err(BuildError::Usage(format!(
            "the scratch database is connected as {first}, and [workspace.preprocessor].databases names {declared}: add `-ld {declared}` to [build.scratch].command"
        )));
    }
    for (index, (database, file)) in steps.iter().enumerate() {
        let ldb = database.unwrap_or(&first);
        let name = format!("load-{index}.df");
        std::fs::copy(file, dir.host_file(&name)).map_err(|error| {
            BuildError::Infrastructure(format!("cannot copy {}: {error}", file.display()))
        })?;
        // The load reads its error from a file that other runs share.
        let guard = scratch.lock_load(ldb, timeout, cancel)?;
        let loaded = worker.load_df(ldb, &dir.worker_file(&name), timeout);
        drop(guard);
        match loaded {
            Ok(LoadAnswer::Loaded) => {}
            Ok(LoadAnswer::Rejected(text)) => {
                return Ok(Loaded::Rejected {
                    file: file.to_path_buf(),
                    database: database.map(str::to_string),
                    text,
                });
            }
            Err(error) => return Err(load_failure(file, &error)),
        }
    }
    Ok(Loaded::All { first })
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
