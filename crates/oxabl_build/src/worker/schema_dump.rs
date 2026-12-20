//! Dumping a database to a `.df` file and loading a `.df` file into a scratch
//! database, through `DUMPDF` and `LOADDF` (`docs/design/build-tool/worker-protocol.md`,
//! "Dump and load").
//!
//! A load never reaches a database of the project. Two checks stand between a
//! `LOADDF` and a database, and each one fails closed. The first is oxabl's:
//! the handshake of a scratch worker must name exactly one database
//! ([`scratch_refusal`]), and only then does oxabl send `SCRATCH`
//! ([`name_scratch`]); [`load`] sends `LOADDF` only on a session that got it,
//! and only for the database that the handshake named. The second is the
//! worker's: it loads only when `NUM-DBS` is 1 and `PDBNAME(1)` is the path
//! that `SCRATCH` gave, which is the database that oxabl made. The handshake
//! does not name a physical path, so the second check is the one that tells a
//! project database from the scratch one.
//!
//! What the OpenEdge 12.8.9 runs of the schema tracker showed
//! (`docs/design/build-tool/worker-protocol.md`, "Dump and load"):
//!
//! | Id | Result | What the code does |
//! | --- | --- | --- |
//! | WK01 | `dump_df.p` dumps the database of `DICTDB` | the worker makes `DICTDB` for the named database before each dump |
//! | WK02 | `load_df.p` writes `<ldb>.e` in the working directory and raises no `ERROR` | the worker reads that file; an old file stops the load |
//! | WK03 | a dump of 500 tables takes 0.25 s | the caller's deadline |
//! | SD01 | `prodb <db> empty` and `procopy $DLC/empty <db>` both work, in 0.04 s | `[build.scratch].create` has no default |
//! | SD02 | `PDBNAME(1)` is the path as it was given, with no `.db` and no normalisation | the worker compares the path of `SCRATCH` after it removes a trailing `.db` and turns backslashes into slashes |

use std::fmt;
use std::path::{Path, PathBuf};
use std::time::Instant;

use super::codec::Codec;
use super::error::WorkerError;
use super::frame::{Reply, Request};
use super::session::Session;
use crate::key::DatabaseInfo;

/// Why a dump or a load did not happen.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DfError {
    /// The worker was lost, timed out, broke the protocol or was cancelled.
    Worker(WorkerError),
    /// The worker answered `FAILED`: the reason it gives. A load that the
    /// worker refuses is this too.
    Failed(String),
    /// oxabl did not send `LOADDF`: this worker was not started as a scratch
    /// worker.
    NotScratch,
}

impl fmt::Display for DfError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            DfError::Worker(error) => error.fmt(f),
            DfError::Failed(text) => write!(f, "the worker could not do it: {text}"),
            DfError::NotScratch => f.write_str(
                "a .df file loads only into a scratch database, and this worker is not a scratch worker",
            ),
        }
    }
}

impl std::error::Error for DfError {}

impl From<WorkerError> for DfError {
    fn from(error: WorkerError) -> Self {
        DfError::Worker(error)
    }
}

/// How a `LOADDF` that ran ended.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Load {
    Loaded,
    /// The load reported errors: the text of the error file, or the message
    /// of the error, as the worker read it.
    Rejected(String),
}

/// The database that a scratch worker may load into.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScratchTarget {
    /// The path of the database as `[build.scratch]` writes it with `{db}`,
    /// without `.db`.
    pub db: String,
}

/// What `SCRATCH` named to a worker: the path of the database and the logical
/// name under which the worker connected it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Named {
    pub(super) path: String,
    pub(super) ldb: String,
}

/// The logical name of the one database of a scratch worker, or why oxabl will
/// not load into the worker whose handshake named `databases`: it connects
/// none, or more than one. The name is whatever the worker's command gave it
/// (`-ld`), so the command can make it the name that the project's code uses.
pub fn scratch_refusal(databases: &[DatabaseInfo]) -> Result<&str, String> {
    match databases {
        [only] => Ok(&only.ldb),
        [] => Err("it connects no database".to_string()),
        many => Err(format!(
            "it connects {}, and a scratch worker connects the scratch database alone",
            many.iter()
                .map(|database| database.ldb.as_str())
                .collect::<Vec<_>>()
                .join(", "),
        )),
    }
}

/// Names the scratch database to the worker: it loads only while it is set,
/// and only into the one database it has connected, `ldb`.
pub(super) fn name_scratch(
    session: &mut Session,
    path: &str,
    ldb: &str,
    deadline: Instant,
) -> Result<(), WorkerError> {
    let id = session.id();
    session.send(&Request::Scratch { id, path })?;
    match session.recv(deadline)? {
        Reply::Ok { id: got } if got == id.to_string() => {
            session.scratch = Some(Named {
                path: path.to_string(),
                ldb: ldb.to_string(),
            });
            Ok(())
        }
        other => Err(WorkerError::Protocol(format!(
            "expected OK {id} for SCRATCH, got {other:?}"
        ))),
    }
}

fn decode(codec: Codec, bytes: &[u8]) -> Result<String, WorkerError> {
    codec.decode(bytes).map_err(WorkerError::Protocol)
}

fn same_request(got: &str, req: u64, what: &str) -> Result<(), WorkerError> {
    match got == req.to_string() {
        true => Ok(()),
        false => Err(WorkerError::Protocol(format!(
            "{what} for request {got}, expected {req}"
        ))),
    }
}

/// Dumps the schema of the connected database `ldb` to the worker-side file
/// `file`. Returns the size in bytes that the worker says it wrote.
pub fn dump(
    session: &mut Session,
    ldb: &str,
    file: &str,
    deadline: Instant,
) -> Result<u64, DfError> {
    let req = session.id();
    session.send(&Request::DumpDf { req, ldb, file })?;
    let codec = session.codec;
    match session.recv(deadline)? {
        Reply::Dumped {
            req: got,
            ldb: dumped,
            bytes,
        } => {
            same_request(&got, req, "DUMPED")?;
            if decode(codec, &dumped)? != ldb {
                return Err(WorkerError::Protocol(format!(
                    "DUMPED for another database than {ldb}"
                ))
                .into());
            }
            bytes
                .parse()
                .map_err(|_| WorkerError::Protocol(format!("bad dump size `{bytes}`")).into())
        }
        Reply::Failed { req: got, text } => {
            same_request(&got, req, "FAILED")?;
            Err(DfError::Failed(decode(codec, &text)?))
        }
        other => Err(WorkerError::Protocol(format!("expected DUMPED, got {other:?}")).into()),
    }
}

/// Loads the worker-side `.df` file `file` into the scratch database `ldb`.
/// Nothing is sent unless `SCRATCH` named a database to this worker, and `ldb`
/// is the one it connected.
pub fn load(
    session: &mut Session,
    ldb: &str,
    file: &str,
    deadline: Instant,
) -> Result<Load, DfError> {
    match &session.scratch {
        None => return Err(DfError::NotScratch),
        Some(named) if named.ldb != ldb => {
            return Err(DfError::Failed(format!(
                "{ldb} is not the scratch database of this worker ({})",
                named.ldb
            )));
        }
        Some(_) => {}
    }
    let req = session.id();
    session.send(&Request::LoadDf { req, ldb, file })?;
    let codec = session.codec;
    match session.recv(deadline)? {
        Reply::Loaded { req: got } => {
            same_request(&got, req, "LOADED")?;
            Ok(Load::Loaded)
        }
        Reply::LoadErr { req: got, text } => {
            same_request(&got, req, "LOADERR")?;
            Ok(Load::Rejected(decode(codec, &text)?))
        }
        Reply::Failed { req: got, text } => {
            same_request(&got, req, "FAILED")?;
            Err(DfError::Failed(decode(codec, &text)?))
        }
        other => Err(WorkerError::Protocol(format!("expected LOADED, got {other:?}")).into()),
    }
}

/// `<state>/schema/<id>`: where the `.df` files of one run sit, as the host
/// and the worker name them. The directory is private and a drop removes it.
#[derive(Debug)]
pub struct SchemaDir {
    host: PathBuf,
    /// The same directory as the worker sees it; relative paths start with `./`.
    worker: String,
}

impl SchemaDir {
    /// `state_dir` is the state directory; `root` the workspace root.
    pub fn new(state_dir: &Path, root: &Path, id: &str) -> SchemaDir {
        let relative = state_dir.strip_prefix(root).unwrap_or(state_dir);
        // `has_root`, not `is_absolute`: on Windows a path such as `\state` has a
        // root and no drive, and is still no path below the working directory.
        let prefix = if relative.has_root() { "" } else { "./" };
        SchemaDir {
            host: state_dir.join("schema").join(id),
            worker: format!(
                "{prefix}{}/schema/{id}",
                crate::paths::windows::worker_text(relative)
            ),
        }
    }

    /// Makes the directory, private to the current user.
    pub fn create(&self) -> std::io::Result<()> {
        if let Some(parent) = self.host.parent() {
            std::fs::create_dir_all(parent)?;
        }
        oxabl_sys::security::create_private_dir(&self.host)
    }

    /// The host path of the file `name`.
    pub fn host_file(&self, name: &str) -> PathBuf {
        self.host.join(name)
    }

    /// The path of the file `name` as the worker names it.
    pub fn worker_file(&self, name: &str) -> String {
        format!("{}/{name}", self.worker)
    }
}

impl Drop for SchemaDir {
    fn drop(&mut self) {
        drop(std::fs::remove_dir_all(&self.host));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn database(ldb: &str) -> DatabaseInfo {
        DatabaseInfo {
            number: 1,
            ldb: ldb.to_string(),
            dbtype: "PROGRESS".to_string(),
            aliases: Vec::new(),
        }
    }

    #[test]
    fn one_database_alone_is_a_scratch_worker_and_its_name_is_whatever_it_is() {
        assert_eq!(scratch_refusal(&[database("s1")]), Ok("s1"));
        assert_eq!(scratch_refusal(&[database("ledger")]), Ok("ledger"));
        for connected in [
            vec![],
            vec![database("s1"), database("ledger")],
            vec![database("ledger"), database("s1")],
        ] {
            assert!(scratch_refusal(&connected).is_err(), "{connected:?}");
        }
    }

    #[test]
    fn the_schema_directory_is_named_below_the_root_with_a_leading_dot() {
        let dir = SchemaDir::new(Path::new("/r/.oxabl/build"), Path::new("/r"), "abc");
        assert_eq!(
            dir.host_file("a.df"),
            Path::new("/r/.oxabl/build/schema/abc/a.df")
        );
        assert_eq!(dir.worker_file("a.df"), "./.oxabl/build/schema/abc/a.df");
        let outside = SchemaDir::new(Path::new("/state"), Path::new("/r"), "abc");
        assert_eq!(outside.worker_file("a.df"), "/state/schema/abc/a.df");
    }
}
