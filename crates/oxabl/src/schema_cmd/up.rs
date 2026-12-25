//! `oxabl db up`: make the test databases of a project and load its schema
//! files into them (`docs/design/build-tool/test-databases.md`).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::scratch::{self, ScratchDb};
use oxabl_build::worker::{Cancel, PoolSpec, SchemaDir, ScratchTarget, random};
use oxabl_pipeline::SchemaLayout;

use super::store::{
    CONNECT, Database, FORMAT, MARKER, Name, Place, RECORD, Record, State, Store, failed, foreign,
    write_new,
};
use crate::build_probe;
use crate::schema_drift::{configured, load_whole, require_files};
use crate::scratch_load::{
    Loaded, Step, database_files, declared_databases, load_steps, require_files_of_each,
    require_one_database,
};

#[derive(clap::Args)]
pub struct Args {
    /// The name of the databases: letters, digits, `-` and `_`.
    #[arg(default_value = "default")]
    name: String,
    /// Remove the databases of this name first and make them again.
    #[arg(long)]
    replace: bool,
    /// Print the content of `oxabl-db.json`.
    #[arg(long)]
    json: bool,
    #[command(flatten)]
    place: Place,
}

/// The schema files of a project, by database, and their digest.
pub(super) struct Project {
    /// The files of each database, in the order they load. The one database of
    /// a project whose files do not divide has no name.
    loads: Vec<(Option<String>, Vec<PathBuf>)>,
    pub(super) digest: String,
}

pub(super) fn exit(result: Result<ExitCode, BuildError>) -> ExitCode {
    result.unwrap_or_else(|error| {
        if !matches!(error, BuildError::Cancelled) {
            eprintln!("error: {error}");
        }
        ExitCode::from(error.exit_code())
    })
}

pub(super) fn run(args: &Args) -> ExitCode {
    exit(up(args))
}

fn up(args: &Args) -> Result<ExitCode, BuildError> {
    if !cfg!(unix) {
        return Err(BuildError::Usage(scratch::UNSUPPORTED.to_string()));
    }
    let name = Name::parse(&args.name)?;
    let workspace = args.place.open()?;
    let project = project(&workspace)?;
    let store = Store::open(&workspace)?;
    let dir = store.dir(&name);
    require_plain_path(&dir)?;
    let _lock = store.lock(&name)?;
    let state = store.state(&name)?;
    match &state {
        State::Finished(record) if !args.replace => {
            if record.schema != project.digest {
                return Err(BuildError::Usage(format!(
                    "the databases of `{}` have other schema files: `oxabl db up {} --replace` removes them and makes them again",
                    name.0, name.0
                )));
            }
            return report(&dir, &name, "are already up", args.json);
        }
        State::Foreign(why) => return Err(foreign(&dir, why)),
        _ => {}
    }
    // Everything that can be refused is refused before the old databases go.
    scratch::configured(&workspace)?;
    require_whole(&workspace, &project)?;
    if !matches!(state, State::Absent) {
        store.remove(&name)?;
    }
    make(&workspace, &project, &dir)?;
    report(&dir, &name, "are up", args.json)
}

/// The schema files that the databases of this workspace take.
pub(super) fn project(workspace: &BuildWorkspace) -> Result<Project, BuildError> {
    let (files, layout) = configured(workspace);
    require_files(
        &files,
        "db up loads the .df files of [workspace.schema] into the databases",
    )?;
    let loads = match &layout {
        SchemaLayout::Single => {
            require_one_database(workspace, "db up", "needs")?;
            vec![(None, files)]
        }
        SchemaLayout::Multi(multi) => {
            require_files_of_each(multi, "db up")?;
            multi
                .databases
                .iter()
                .map(|database| {
                    let files = database_files(workspace, database);
                    (Some(database.name.clone()), files)
                })
                .collect()
        }
    };
    let digest = digest(&declared_databases(workspace), &loads)?;
    Ok(Project { loads, digest })
}

/// A digest of the declared database names and, in load order, the database and
/// the bytes of each file.
fn digest(
    declared: &[String],
    loads: &[(Option<String>, Vec<PathBuf>)],
) -> Result<String, BuildError> {
    let mut hasher = blake3::Hasher::new();
    let mut add = |bytes: &[u8]| {
        hasher.update(&(bytes.len() as u64).to_le_bytes());
        hasher.update(bytes);
    };
    add(b"oxabl-db 1");
    add(&(declared.len() as u64).to_le_bytes());
    for name in declared {
        add(name.as_bytes());
    }
    for (database, files) in loads {
        add(database.as_deref().unwrap_or_default().as_bytes());
        add(&(files.len() as u64).to_le_bytes());
        for file in files {
            let bytes = fs::read(file).map_err(|error| {
                BuildError::Usage(format!("cannot read {}: {error}", file.display()))
            })?;
            add(&bytes);
        }
    }
    Ok(hasher.finalize().to_hex().to_string())
}

/// A path that a `.pf` can hold. What a `.pf` does with a `#` or a quote inside
/// quotes is not established.
fn require_plain_path(dir: &Path) -> Result<(), BuildError> {
    let plain = dir
        .to_str()
        .is_some_and(|text| !text.contains(|c: char| c.is_control() || "#\"'".contains(c)));
    if !plain {
        return Err(BuildError::Usage(format!(
            "{} has a `#`, a quote, a control character or bytes that are not UTF-8, so no .pf file can name a database in it: move the state directory",
            dir.display()
        )));
    }
    Ok(())
}

fn require_whole(workspace: &BuildWorkspace, project: &Project) -> Result<(), BuildError> {
    for (_, files) in &project.loads {
        load_whole(workspace, files).map_err(BuildError::Usage)?;
    }
    Ok(())
}

/// Makes `dir` with the databases, loads them, and writes what a test needs.
/// The marker is in the directory until everything else is; a failure removes
/// the directory.
fn make(workspace: &BuildWorkspace, project: &Project, dir: &Path) -> Result<(), BuildError> {
    let cancel = Cancel::new();
    build_probe::install_signal_handler(&cancel);
    let names: Vec<String> = project
        .loads
        .iter()
        .filter_map(|(database, _)| database.clone())
        .collect();
    let made = ScratchDb::create_in(workspace, dir.to_path_buf(), MARKER, &names, &cancel)?;
    let ldbs = load(workspace, project, &made, &cancel)?;
    if cancel.is_cancelled() {
        return Err(BuildError::Cancelled);
    }
    write_results(dir, &databases(made.target(), ldbs), &project.digest)?;
    let marker = dir.join(MARKER);
    fs::remove_file(&marker).map_err(|error| failed("remove", &marker, &error))?;
    made.keep();
    Ok(())
}

/// Starts the scratch worker, loads every file and stops it. The logical names
/// of the databases, in connection order.
fn load(
    workspace: &BuildWorkspace,
    project: &Project,
    made: &ScratchDb,
    cancel: &Cancel,
) -> Result<Vec<String>, BuildError> {
    let spec = PoolSpec::from_config(workspace, Some(1), random::build_id())?;
    let dir = SchemaDir::new(&spec.state_dir, &spec.host_root, &spec.build_id);
    dir.create().map_err(|error| {
        BuildError::Infrastructure(format!("cannot create the schema directory: {error}"))
    })?;
    let (mut pool, _, warnings) = made.start_worker(&spec, cancel)?;
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    let steps: Vec<Step<'_>> = project
        .loads
        .iter()
        .flat_map(|(database, files)| {
            let database = database.as_deref();
            files.iter().map(move |file| (database, file.as_path()))
        })
        .collect();
    let session = (made, &dir, spec.unit_timeout);
    let loaded = load_steps(
        workspace,
        &mut pool.workers_mut()[0],
        session,
        &steps,
        cancel,
    );
    // A failed load can leave the worker busy, which `QUIT` would wait for.
    match &loaded {
        Ok(Loaded::All { .. }) => pool.shutdown(),
        _ => pool.kill(),
    }
    match loaded? {
        Loaded::All { first } => {
            let named = project.loads.iter().filter_map(|(name, _)| name.clone());
            let named: Vec<String> = named.collect();
            Ok(match named.is_empty() {
                true => vec![first],
                false => named,
            })
        }
        Loaded::Rejected {
            file,
            database,
            text,
        } => {
            let into = database.map_or_else(String::new, |ldb| format!(" into the database {ldb}"));
            Err(BuildError::Usage(format!(
                "OpenEdge refused to load {}{into}:\n{text}",
                file.display()
            )))
        }
    }
}

fn databases(target: &ScratchTarget, ldbs: Vec<String>) -> Vec<Database> {
    ldbs.into_iter()
        .zip(target.paths())
        .map(|(ldb, path)| Database {
            ldb,
            path: path.to_string(),
        })
        .collect()
}

fn write_results(dir: &Path, databases: &[Database], digest: &str) -> Result<(), BuildError> {
    let mut connect = String::new();
    for database in databases {
        let quote = match database.path.contains(char::is_whitespace) {
            true => "\"",
            false => "",
        };
        connect.push_str(&format!(
            "-db {quote}{}{quote} -ld {}\n",
            database.path, database.ldb
        ));
    }
    let record = Record {
        format: FORMAT,
        databases: databases
            .iter()
            .map(|database| Database {
                ldb: database.ldb.clone(),
                path: database.path.clone(),
            })
            .collect(),
        schema: digest.to_string(),
    };
    let text = serde_json::to_string(&record)
        .map_err(|error| BuildError::Infrastructure(format!("cannot write {RECORD}: {error}")))?;
    for (name, content) in [(CONNECT, connect), (RECORD, format!("{text}\n"))] {
        let path = dir.join(name);
        write_new(&path, content.as_bytes()).map_err(|error| failed("write", &path, &error))?;
    }
    Ok(())
}

fn report(dir: &Path, name: &Name, what: &str, json: bool) -> Result<ExitCode, BuildError> {
    if json {
        let path = dir.join(RECORD);
        let text = fs::read_to_string(&path).map_err(|error| failed("read", &path, &error))?;
        print!("{text}");
    } else {
        println!(
            "the databases of `{}` {what}\nconnect with -pf {}\nremove them with `oxabl db down {}`",
            name.0,
            dir.join(CONNECT).display(),
            name.0
        );
    }
    Ok(ExitCode::SUCCESS)
}
