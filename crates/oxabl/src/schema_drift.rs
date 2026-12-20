//! `oxabl build --schema-drift`: compare the databases that a worker connects
//! with the `.df` files of `[workspace.schema]`.
//!
//! One worker of the normal pool dumps each database it connects. The dumps,
//! in connection order, are one schema; the configured files, in their
//! configured order, are another. The two are compared as unions, not database
//! by database, because `[workspace.schema]` lists files and does not say which
//! database each one describes. A table or sequence that two databases both have
//! is refused (exit 2): a union keeps one definition of it, so it would hide a
//! drift of the other. The report names the database of each table.
//! The comparison is `oxabl_schema::diff` with no rename hints, over the
//! logical attributes unless `--physical` is given: a dump holds storage
//! (areas, buffer pools) that a project's `.df` may leave out.
//!
//! `prodict/dump_df.p ("ALL", ...)` leaves a `HIDDEN` table out of its dump, and
//! writes no sequence for a database whose tables it all leaves out, so a
//! hidden table is not compared, and neither are the configured sequences
//! when the dump holds no table at all ([`leave_out`]).
//!
//! The diff is made here and not in `oxabl_build`, which does not depend on
//! `oxabl_schema`.

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::process::ExitCode;
use std::time::Duration;

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::key::DatabaseInfo;
use oxabl_build::worker::{Cancel, DfError, Pool, PoolSpec, SchemaDir, WorkerError, random};
use oxabl_common::Severity;
use oxabl_pipeline::{ConfigOverrides, configured_schema_files};
use oxabl_schema::{
    ObjectChange, RenameHints, SCHEMA0010, SCHEMA0011, SCHEMA0020, Schema, SchemaDiff,
    SchemaLoader, SchemaType, diff,
};
use oxabl_workspace::{EncodedFileSystem, FileSystem, RealFileSystem};

use crate::build_probe;

/// The most databases one worker connects, as OpenEdge allows. A handshake
/// that names more is not trusted.
const DATABASES_MAX: usize = 240;

/// What the command line asked of the comparison.
pub struct Options {
    pub json: bool,
    /// Keep the physical attributes in the comparison.
    pub physical: bool,
}

/// The `.df` text of one connected database, as a file on the host.
struct Dump {
    ldb: String,
    file: PathBuf,
}

/// The databases that hold each object of a report, by folded name.
#[derive(Default)]
struct Origins {
    tables: BTreeMap<String, Vec<String>>,
    sequences: BTreeMap<String, Vec<String>>,
}

impl Origins {
    /// The refusal for a table or sequence that two databases both have, or
    /// `None`. The union keeps one definition of it, so a difference in the
    /// other database would be hidden, or a difference would be made by the
    /// order of the files: neither is a comparison.
    fn ambiguous(&self) -> Option<String> {
        let lines: Vec<String> = [("table", &self.tables), ("sequence", &self.sequences)]
            .into_iter()
            .flat_map(|(kind, objects)| {
                objects
                    .iter()
                    .filter(|(_, databases)| databases.len() > 1)
                    .map(move |(name, databases)| {
                        format!("{kind} {name} is in the databases {}", databases.join(", "))
                    })
            })
            .collect();
        (!lines.is_empty()).then(|| {
            format!(
                "{}: the union of the databases keeps one definition of it, so no comparison is made",
                lines.join("; ")
            )
        })
    }
}

pub fn run(workspace: &BuildWorkspace, options: Options) -> ExitCode {
    match compare(workspace, &options) {
        Ok(code) => code,
        Err(error) => {
            if !matches!(error, BuildError::Cancelled) {
                eprintln!("error: {error}");
            }
            ExitCode::from(error.exit_code())
        }
    }
}

fn compare(workspace: &BuildWorkspace, options: &Options) -> Result<ExitCode, BuildError> {
    let configured_files = configured_files(
        workspace,
        "--schema-drift compares the databases with the .df files of [workspace.schema]",
    )?;
    let configured = load_whole(workspace, &configured_files).map_err(BuildError::Usage)?;
    let run = dump_databases(workspace)?;
    let (dumped, origins) = load_dumps(&run.dumps).map_err(BuildError::Infrastructure)?;
    if let Some(error) = origins.ambiguous() {
        return Err(BuildError::Usage(error));
    }

    let hints = RenameHints::default();
    let mut result = diff(&configured, &dumped, &hints);
    for note in leave_out(&configured, &dumped, &mut result) {
        eprintln!("note: {note}");
    }
    fill_in(&dumped, &mut result);
    if !options.physical {
        result = result.logical_only();
    }
    let a: Vec<String> = configured_files
        .iter()
        .map(|file| file.display().to_string())
        .collect();
    let b: Vec<String> = run
        .dumps
        .iter()
        .map(|dump| format!("database {}", dump.ldb))
        .collect();
    let report = Report {
        diff: &result,
        origins: &origins,
        physical: options.physical,
        a: &a,
        b: &b,
    };
    let text = match options.json {
        true => report.json()?,
        false => report.text(),
    };
    println!("{text}");
    Ok(ExitCode::from(u8::from(!result.is_empty())))
}

/// The attributes of a field that the database fills in when a `.df` leaves
/// them out: its place in the table and the width it reserves.
const FILLED_IN: [&str; 3] = ["POSITION", "ORDER", "MAX-WIDTH"];

/// The text that a dump gives `INITIAL` of a field of this type when none was
/// stated: the default of the type.
fn default_initial(data_type: &SchemaType) -> &'static str {
    match data_type {
        SchemaType::Character | SchemaType::Longchar => "\"\"",
        SchemaType::Integer | SchemaType::Int64 | SchemaType::Decimal => "0",
        SchemaType::Logical => "no",
        _ => "?",
    }
}

/// Takes out of `result` the attribute changes of a field where the configured
/// files state nothing and the database gives the value it fills in (the
/// effective value is the same): `POSITION`, `ORDER`, `MAX-WIDTH`, and an
/// `INITIAL` that is the default of the type. A value that the files state is
/// compared as it is.
fn fill_in(dumped: &Schema, result: &mut SchemaDiff) {
    for table in &mut result.tables {
        for field in &mut table.fields {
            if field.change != ObjectChange::Changed {
                continue;
            }
            let data_type = dumped
                .table(&table.name)
                .and_then(|t| t.field(&field.name))
                .map(|f| &f.data_type);
            field.attributes.retain(|attribute| {
                let unstated = attribute.old.is_none();
                let filled = FILLED_IN.contains(&attribute.keyword.as_str())
                    || (attribute.keyword == "INITIAL"
                        && data_type.is_some_and(|ty| {
                            attribute.new.as_deref() == Some(default_initial(ty))
                        }));
                !(unstated && filled)
            });
            if field.attributes.is_empty() {
                field.change = ObjectChange::Same;
            }
        }
        table
            .fields
            .retain(|field| field.change != ObjectChange::Same);
    }
    result.tables.retain(|table| {
        table.change != ObjectChange::Same
            || !table.fields.is_empty()
            || !table.indexes.is_empty()
            || !table.attributes.is_empty()
    });
}

/// Takes out of `result` what `dump_df.p` could not have written (step PR): a
/// `HIDDEN` table of the configured files, which the dump leaves out, and the
/// configured sequences when the dump holds no table at all and the files hold
/// a hidden one (a database whose only tables are hidden dumps no sequence
/// either). Returns a line for each object left out.
fn leave_out(configured: &Schema, dumped: &Schema, result: &mut SchemaDiff) -> Vec<String> {
    let mut notes = Vec::new();
    result.tables.retain(|table| {
        let hidden = table.change == ObjectChange::Removed
            && configured
                .table(&table.name)
                .is_some_and(|configured| configured.hidden);
        if hidden {
            notes.push(format!(
                "the hidden table `{}` is not compared: a dump of all tables leaves it out",
                table.name
            ));
        }
        !hidden
    });
    let all_hidden_in_dump = dumped.tables().next().is_none();
    if all_hidden_in_dump && configured.tables().any(|(_, table)| table.hidden) {
        result.sequences.retain(|sequence| {
            let left_out = sequence.change == ObjectChange::Removed;
            if left_out {
                notes.push(format!(
                    "the sequence `{}` is not compared: the dump holds no table, and a dump of a database with only hidden tables has no sequence either",
                    sequence.name
                ));
            }
            !left_out
        });
    }
    notes
}

/// The files of `[workspace.schema]`, directories expanded, in load order.
/// `purpose` says what the command needs them for, for the error when none is
/// configured.
pub(crate) fn configured_files(
    workspace: &BuildWorkspace,
    purpose: &str,
) -> Result<Vec<PathBuf>, BuildError> {
    let (files, warnings) = configured_schema_files(
        &workspace.config,
        &workspace.settings.root,
        &ConfigOverrides::default(),
    );
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    if files.is_empty() {
        return Err(BuildError::Usage(format!(
            "{purpose}, and none is configured"
        )));
    }
    Ok(files)
}

/// Starts one worker, dumps each database it connects into the schema
/// directory of this run, and stops the worker.
fn dump_databases(workspace: &BuildWorkspace) -> Result<DumpDir, BuildError> {
    let spec = PoolSpec::from_config(workspace, Some(1), random::build_id())?;
    let cancel = Cancel::new();
    build_probe::install_signal_handler(&cancel);
    let (mut pool, profile, warnings) = Pool::start_one(&spec, &cancel)?;
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    // The directory outlives the worker on every path: on Windows a file that
    // the AVM still holds open cannot be removed.
    let dir = SchemaDir::new(&spec.state_dir, &spec.host_root, &spec.build_id);
    let result = dump_all(&mut pool, &spec, &dir, &profile.facts.databases);
    pool.shutdown();
    result.map(|dumps| DumpDir { _dir: dir, dumps })
}

/// The directory of one run and the dumps in it. The directory is removed when
/// this is dropped, so the dumps live as long as the comparison needs them.
struct DumpDir {
    _dir: SchemaDir,
    dumps: Vec<Dump>,
}

fn dump_all(
    pool: &mut Pool,
    spec: &PoolSpec,
    dir: &SchemaDir,
    databases: &[DatabaseInfo],
) -> Result<Vec<Dump>, BuildError> {
    if databases.is_empty() {
        return Err(BuildError::Usage(
            "the worker connects no database, so there is nothing to compare with the .df files"
                .to_string(),
        ));
    }
    if databases.len() > DATABASES_MAX {
        return Err(BuildError::Usage(format!(
            "the worker names {} databases, more than the {DATABASES_MAX} that OpenEdge connects",
            databases.len()
        )));
    }
    dir.create().map_err(|error| {
        BuildError::Infrastructure(format!("cannot create the schema directory: {error}"))
    })?;
    let timeout: Duration = spec.unit_timeout;
    let worker = &mut pool.workers_mut()[0];
    let mut dumps = Vec::with_capacity(databases.len());
    for database in databases {
        let name = format!("database-{}.df", database.number);
        worker
            .dump_df(&database.ldb, &dir.worker_file(&name), timeout)
            .map_err(|error| dump_failure(&database.ldb, &error))?;
        dumps.push(Dump {
            ldb: database.ldb.clone(),
            file: dir.host_file(&name),
        });
    }
    Ok(dumps)
}

fn dump_failure(ldb: &str, error: &DfError) -> BuildError {
    match error {
        DfError::Worker(WorkerError::Cancelled) => BuildError::Cancelled,
        DfError::Worker(error) => BuildError::Infrastructure(format!(
            "the worker failed while it dumped the database {ldb}: {error}"
        )),
        DfError::Failed(text) => BuildError::Infrastructure(format!(
            "the worker could not dump the database {ldb}: {text}"
        )),
        DfError::NotScratch => BuildError::Infrastructure(format!(
            "the dump of the database {ldb} was refused: {error}"
        )),
    }
}

/// The dumps as one schema (the worker writes each as UTF-8), and the databases that hold each object. A table
/// of the same name in two databases is one table of the union (the loader
/// keeps the last): `Origins::ambiguous` finds it, and the comparison stops.
fn load_dumps(dumps: &[Dump]) -> Result<(Schema, Origins), String> {
    let files: Vec<PathBuf> = dumps.iter().map(|dump| dump.file.clone()).collect();
    let schema = load_named(&files, Duplicates::Allowed, &RealFileSystem, |index| {
        dumps
            .get(index)
            .map_or_else(String::new, |dump| format!("database {}", dump.ldb))
    })?;
    let mut origins = Origins::default();
    for dump in dumps {
        let own = load_named(
            std::slice::from_ref(&dump.file),
            Duplicates::Allowed,
            &RealFileSystem,
            |_| format!("database {}", dump.ldb),
        )?;
        for (_, table) in own.tables() {
            origins
                .tables
                .entry(fold(&table.name))
                .or_default()
                .push(dump.ldb.clone());
        }
        for sequence in own.sequences() {
            origins
                .sequences
                .entry(fold(&sequence.name))
                .or_default()
                .push(dump.ldb.clone());
        }
    }
    Ok((schema, origins))
}

/// The configured files as one schema. A load error, and a directive that the
/// loader read and did not apply, make a schema that is not what the files
/// say, so no comparison of it is true. A file that defines a table, sequence
/// or field a second time is a failure too: the loader keeps the last
/// definition, but a real load refuses it, so the model is not what OpenEdge
/// will see.
pub(crate) fn load_whole(workspace: &BuildWorkspace, files: &[PathBuf]) -> Result<Schema, String> {
    // The files are read as `[workspace.sources].encoding` says.
    let fs = EncodedFileSystem::new(workspace.config.workspace.sources.decoding());
    load_named(files, Duplicates::Fail, &fs, |index| {
        files
            .get(index)
            .map_or_else(String::new, |file| file.display().to_string())
    })
}

/// What a load does with a duplicate definition across its files.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Duplicates {
    /// A warning; the last definition wins.
    Allowed,
    /// A failure, like an error.
    Fail,
}

/// Loads `files` as one schema; `name` gives the text of the file at an index
/// for a message. Fails on an error, on `SCHEMA0020`, and on a duplicate
/// definition when `duplicates` says so.
fn load_named(
    files: &[PathBuf],
    duplicates: Duplicates,
    fs: &dyn FileSystem,
    name: impl Fn(usize) -> String,
) -> Result<Schema, String> {
    let (schema, diagnostics) = SchemaLoader::load_files_without_metaschema(files, fs);
    let mut failed = false;
    for diagnostic in &diagnostics {
        failed |= diagnostic.severity == Severity::Error || diagnostic.code.0 == SCHEMA0020;
        failed |=
            duplicates == Duplicates::Fail && matches!(diagnostic.code.0, SCHEMA0010 | SCHEMA0011);
        let level = match diagnostic.severity {
            Severity::Error => "error",
            _ => "warning",
        };
        let place = usize::try_from(diagnostic.span.file.raw())
            .ok()
            .and_then(|n| n.checked_sub(1))
            .map(&name)
            .filter(|text| !text.is_empty())
            .map_or_else(String::new, |text| format!("{text}: "));
        eprintln!(
            "{level}[{}]: {place}{}",
            diagnostic.code.0, diagnostic.message
        );
    }
    if failed {
        return Err(
            "a schema did not load whole (an error, or a directive that the loader does not apply, can hide a difference), so no comparison is made"
                .to_string(),
        );
    }
    Ok(schema)
}

/// What the command prints.
struct Report<'a> {
    diff: &'a SchemaDiff,
    origins: &'a Origins,
    physical: bool,
    a: &'a [String],
    b: &'a [String],
}

/// The label of an object that only the configured files have.
const CONFIGURED_ONLY: &str = "configured files only";

impl Report<'_> {
    /// The lines of `oxabl db diff`, then, for a difference, the databases that
    /// hold each reported object.
    fn text(&self) -> String {
        if self.diff.is_empty() {
            let kind = if self.physical {
                ""
            } else {
                " (logical attributes)"
            };
            return format!("the databases and the configured files are the same{kind}");
        }
        let mut out = self.diff.to_text();
        out.push_str("databases\n");
        for (kind, name, databases) in self.placed() {
            let place = if databases.is_empty() {
                CONFIGURED_ONLY.to_string()
            } else {
                databases.join(", ")
            };
            out.push_str(&format!("  {kind} {name}: {place}\n"));
        }
        out.trim_end_matches('\n').to_string()
    }

    /// Each reported table and sequence with the databases that hold it, in
    /// the order of the report.
    fn placed(&self) -> Vec<(&'static str, &str, &[String])> {
        let tables = self.diff.tables.iter().map(|table| {
            let found = self.origins.tables.get(&fold(&table.name));
            ("table", table.name.as_str(), found)
        });
        let sequences = self.diff.sequences.iter().map(|sequence| {
            let found = self.origins.sequences.get(&fold(&sequence.name));
            ("sequence", sequence.name.as_str(), found)
        });
        tables
            .chain(sequences)
            .map(|(kind, name, found)| (kind, name, found.map_or(&[][..], Vec::as_slice)))
            .collect()
    }

    /// The JSON of `oxabl db diff`, with `mode` and, for each reported object,
    /// the databases that hold it (`origin`; an empty list is an object that
    /// only the configured files have).
    fn json(&self) -> Result<String, BuildError> {
        let mut value: serde_json::Value = serde_json::from_str(&self.diff.to_json(self.a, self.b))
            .map_err(|error| {
                BuildError::Infrastructure(format!("cannot form the report: {error}"))
            })?;
        let mut origin = serde_json::Map::new();
        for (kind, name, databases) in self.placed() {
            origin.insert(format!("{kind} {name}"), serde_json::json!(databases));
        }
        value["mode"] = serde_json::json!(if self.physical { "physical" } else { "logical" });
        value["databases"] = serde_json::json!(self.b);
        value["origin"] = serde_json::Value::Object(origin);
        Ok(value.to_string())
    }
}

/// The key that `Origins` uses: the name as the schema folds it.
fn fold(name: &str) -> String {
    name.to_ascii_lowercase()
}
