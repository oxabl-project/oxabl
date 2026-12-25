//! `DUMPDF`, `SCRATCH` and `LOADDF`: the `.df` text of a database, and the
//! scratch database that a load may reach.
//!
//! The fake keeps no schema model behind a `.df` file. A database that the
//! environment file describes has the text it dumps (`df`); a scratch database
//! is the file `<path>.db`, which a load appends to, so the text outlives the
//! worker and a second worker of the same database dumps it.

use std::io::{self, Write};
use std::path::{Path, PathBuf};

use crate::frame::{Line, emit};
use crate::log;
use crate::model::{Database, Model};
use crate::session::Session;

/// The marker in a `.df` file that makes a load fail, with the text after it.
const LOAD_ERROR: &str = "FAKE-LOAD-ERROR";

/// The marker in a `.df` file that holds its load until the file named after
/// it exists in the working directory of the worker.
const LOAD_HOLD: &str = "FAKE-LOAD-HOLD";

/// How many times a held load looks for its file, 10 ms apart, before it goes on.
const HOLD_TRIES: usize = 12_000;

/// A database path as two spellings of it share: slashes, no `.db` at the end.
fn plain(path: &str) -> &str {
    path.strip_suffix(".db").unwrap_or(path)
}

fn database_file(physical: &str) -> PathBuf {
    PathBuf::from(format!("{}.db", plain(physical)))
}

/// `oxabl_fake_avm --create-db <path>`: the empty file `<path>.db`.
pub fn create_database(path: &str) -> Result<(), String> {
    if std::env::var_os("FAKE_AVM_CREATE_FAIL").is_some_and(|value| value == "1") {
        return Err(format!(
            "** Unable to create database {path} (create failed)"
        ));
    }
    let file = database_file(path);
    if file.exists() {
        return Err(format!("** Database {path} already exists"));
    }
    std::fs::write(&file, b"").map_err(|error| format!("cannot write {}: {error}", file.display()))
}

/// `--db <path>` with an optional `--ld <name>` after it, once for each
/// database: connects the databases whose file `<path>.db` exists, in this
/// order and in place of those of the environment file.
pub fn connect_scratch(
    model: &mut Model,
    databases: &[(String, Option<String>)],
) -> Result<(), String> {
    model.databases = databases
        .iter()
        .map(|(path, name)| {
            let file = database_file(path);
            if !file.is_file() {
                return Err(format!(
                    "** Database {path} does not exist ({})",
                    file.display()
                ));
            }
            let ldb = name
                .as_deref()
                .unwrap_or_else(|| plain(path).rsplit('/').next().unwrap_or(path))
                .to_string();
            Ok(Database {
                ldb,
                dbtype: "PROGRESS".to_string(),
                aliases: Vec::new(),
                schema: Vec::new(),
                guid: None,
                stamp: None,
                stamps: Vec::new(),
                physical: Some(path.clone()),
                df: None,
                dump_error: None,
            })
        })
        .collect::<Result<Vec<_>, String>>()?;
    Ok(())
}

impl Session {
    /// Whether the database is a scratch database: its text is in a file.
    fn kept_in_file(database: &Database) -> Option<PathBuf> {
        let physical = database.physical.as_deref()?;
        let file = database_file(physical);
        file.is_file().then_some(file)
    }

    fn failed(out: &mut impl Write, req: &str, text: &str) -> io::Result<()> {
        emit(out, "FAILED", &[req.as_bytes(), text.as_bytes()])
    }

    /// `SCRATCH <id> (<ldb> <path>)...`.
    pub fn name_scratch(&mut self, out: &mut impl Write, line: &Line) -> io::Result<()> {
        self.scratch = (1..line.fields.len())
            .step_by(2)
            .map(|at| (Self::text(line, at), Self::text(line, at + 1)))
            .collect();
        emit(out, "OK", &[Self::text(line, 0).as_bytes()])
    }

    /// `DUMPDF <req> <ldb> <file>`.
    pub fn dump_df(&mut self, out: &mut impl Write, line: &Line) -> io::Result<()> {
        if self.faults.exit_on_df {
            std::process::exit(1);
        }
        let (req, ldb, file) = (
            Self::text(line, 0),
            Self::text(line, 1),
            Self::text(line, 2),
        );
        self.dump_dir = std::path::Path::new(&file).parent().map(Into::into);
        let Some(database) = self.database(&ldb) else {
            return Self::failed(out, &req, &format!("database {ldb} is not connected"));
        };
        if let Some(error) = &database.dump_error {
            return Self::failed(out, &req, error);
        }
        let text = match Self::kept_in_file(database) {
            Some(kept) => std::fs::read_to_string(kept).unwrap_or_default(),
            None => database.df.clone().unwrap_or_default(),
        };
        if let Err(error) = std::fs::write(&file, text.as_bytes()) {
            return Self::failed(out, &req, &format!("cannot write {file}: {error}"));
        }
        log::append(self.faults.log.as_deref(), &format!("dump {ldb}"));
        emit(
            out,
            "DUMPED",
            &[
                req.as_bytes(),
                ldb.as_bytes(),
                text.len().to_string().as_bytes(),
            ],
        )
    }

    /// Why this worker may not load into `ldb`, or `None`.
    fn load_refusal(&self, ldb: &str) -> Option<String> {
        if self.faults.no_scratch_check {
            return None;
        }
        if self.scratch.is_empty() {
            return Some("this worker is not a scratch worker".to_string());
        }
        let connected = &self.model.databases;
        if connected.len() != self.scratch.len() {
            return Some(
                "the worker does not connect exactly the databases that SCRATCH named".to_string(),
            );
        }
        for (database, (name, path)) in connected.iter().zip(&self.scratch) {
            if !database.ldb.eq_ignore_ascii_case(name)
                || database.physical.as_deref().map(plain) != Some(plain(path))
            {
                return Some(format!("{} is not the scratch database", database.ldb));
            }
        }
        match connected.iter().any(|d| d.ldb.eq_ignore_ascii_case(ldb)) {
            true => None,
            false => Some(format!("{ldb} is not a connected database")),
        }
    }

    /// Logs `hold <ldb>` and waits for the file that the rest of the marker's line names.
    fn hold_load(&self, ldb: &str, rest: &str) {
        let line = rest.lines().next().unwrap_or_default();
        let release = Path::new(line.trim().trim_matches('"'));
        log::append(self.faults.log.as_deref(), &format!("hold {ldb}"));
        for _ in 0..HOLD_TRIES {
            if release.exists() {
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
    }

    /// `LOADDF <req> <ldb> <file>`.
    pub fn load_df(&mut self, out: &mut impl Write, line: &Line) -> io::Result<()> {
        if self.faults.exit_on_df {
            std::process::exit(1);
        }
        let (req, ldb, file) = (
            Self::text(line, 0),
            Self::text(line, 1),
            Self::text(line, 2),
        );
        if let Some(why) = self.load_refusal(&ldb) {
            return Self::failed(out, &req, &why);
        }
        let Ok(text) = std::fs::read_to_string(Path::new(&file)) else {
            return Self::failed(out, &req, &format!("cannot read {file}"));
        };
        if let Some(at) = text.find(LOAD_ERROR) {
            let reason = text[at + LOAD_ERROR.len()..]
                .lines()
                .next()
                .unwrap_or_default();
            let number = text[..at].matches('\n').count() + 1;
            let message = format!("** load error at line {number}:{reason}");
            return emit(out, "LOADERR", &[req.as_bytes(), message.as_bytes()]);
        }
        if let Some(at) = text.find(LOAD_HOLD) {
            self.hold_load(&ldb, &text[at + LOAD_HOLD.len()..]);
        }
        let mut databases = self.model.databases.iter_mut();
        let Some(database) = databases.find(|d| d.ldb.eq_ignore_ascii_case(&ldb)) else {
            return Self::failed(out, &req, &format!("database {ldb} is not connected"));
        };
        match Self::kept_in_file(database) {
            Some(kept) => {
                let appended = std::fs::OpenOptions::new()
                    .append(true)
                    .open(kept)
                    .and_then(|mut handle| handle.write_all(text.as_bytes()));
                if let Err(error) = appended {
                    return Self::failed(out, &req, &format!("cannot write the database: {error}"));
                }
            }
            None => database.df.get_or_insert_with(String::new).push_str(&text),
        }
        log::append(self.faults.log.as_deref(), &format!("load {ldb}"));
        emit(out, "LOADED", &[req.as_bytes()])
    }
}
