//! Dumping a database to a `.df` file and loading a `.df` file into a scratch
//! database, through `DUMPDF` and `LOADDF` (`docs/design/build-tool/worker-protocol.md`,
//! "Dump and load").
//!
//! A load never reaches a database of the project. Two checks stand between a
//! `LOADDF` and a database, and each one fails closed. The first is oxabl's:
//! the handshake of a scratch worker must name the scratch databases and no
//! other ([`scratch_pairs`]), and only then does oxabl send `SCRATCH`
//! ([`name_scratch`]); [`load`] sends `LOADDF` only on a session that got it,
//! and only for a database that the handshake named. The second is the
//! worker's: it loads only when each connected database has the logical name
//! and the `PDBNAME` of its pair of `SCRATCH`, which are the databases that
//! oxabl made. The handshake does not name a physical path, so the second
//! check is the one that tells a project database from a scratch one.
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

/// The databases that a scratch worker may load into. Each `db` is the path as
/// `[build.scratch]` writes it, without `.db`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ScratchTarget {
    /// One database, under whatever logical name the worker gives it.
    One { db: String },
    /// Databases by logical name, in the order in which the worker connects
    /// them.
    Named(Vec<ScratchDatabase>),
}

impl ScratchTarget {
    /// The path of each database, in the order of connection.
    pub fn paths(&self) -> Vec<&str> {
        match self {
            ScratchTarget::One { db } => vec![db],
            ScratchTarget::Named(databases) => databases
                .iter()
                .map(|database| database.db.as_str())
                .collect(),
        }
    }
}

/// One database of [`ScratchTarget::Named`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ScratchDatabase {
    pub ldb: String,
    pub db: String,
}

fn connected(databases: &[DatabaseInfo]) -> String {
    databases
        .iter()
        .map(|database| database.ldb.as_str())
        .collect::<Vec<_>>()
        .join(", ")
}

/// What `SCRATCH` names to a worker whose handshake named `databases`: the
/// logical name and the path of each scratch database, or why oxabl will not
/// load into this worker. With [`ScratchTarget::One`] the name is whatever the
/// worker's command gave the database (`-ld`), so the command can make it the
/// name that the project's code uses.
pub fn scratch_pairs(
    databases: &[DatabaseInfo],
    target: &ScratchTarget,
) -> Result<Vec<(String, String)>, String> {
    match target {
        ScratchTarget::One { db } => match databases {
            [only] => Ok(vec![(only.ldb.clone(), db.clone())]),
            [] => Err("it connects no database".to_string()),
            many => Err(format!(
                "it connects {}, and a scratch worker connects the scratch database alone",
                connected(many),
            )),
        },
        ScratchTarget::Named(wanted) => {
            let same = databases.len() == wanted.len()
                && databases
                    .iter()
                    .zip(wanted)
                    .all(|(got, want)| got.ldb.eq_ignore_ascii_case(&want.ldb));
            if !same {
                let names: Vec<&str> = wanted.iter().map(|w| w.ldb.as_str()).collect();
                return Err(format!(
                    "it connects [{}], and the scratch databases are [{}]: connect each one \
                     with its `{{db:<name>}}` and `-ld <name>`, in this order",
                    connected(databases),
                    names.join(", "),
                ));
            }
            Ok(databases
                .iter()
                .zip(wanted)
                .map(|(got, want)| (got.ldb.clone(), want.db.clone()))
                .collect())
        }
    }
}

/// Names the scratch databases to the worker: it loads only while they are
/// set, and only into the databases that it has connected.
pub(super) fn name_scratch(
    session: &mut Session,
    pairs: Vec<(String, String)>,
    deadline: Instant,
) -> Result<(), WorkerError> {
    let id = session.id();
    session.send(&Request::Scratch { id, pairs: &pairs })?;
    match session.recv(deadline)? {
        Reply::Ok { id: got } if got == id.to_string() => {
            session.scratch = pairs.into_iter().map(|(ldb, _)| ldb).collect();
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
/// Nothing is sent unless `SCRATCH` named databases to this worker, and `ldb`
/// is one of them, with ASCII case ignored.
pub fn load(
    session: &mut Session,
    ldb: &str,
    file: &str,
    deadline: Instant,
) -> Result<Load, DfError> {
    if session.scratch.is_empty() {
        return Err(DfError::NotScratch);
    }
    if !session
        .scratch
        .iter()
        .any(|named| named.eq_ignore_ascii_case(ldb))
    {
        return Err(DfError::Failed(format!(
            "{ldb} is not a scratch database of this worker ({})",
            session.scratch.join(", ")
        )));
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
        let target = ScratchTarget::One { db: "/s/db".into() };
        for name in ["s1", "ledger"] {
            assert_eq!(
                scratch_pairs(&[database(name)], &target),
                Ok(vec![(name.to_string(), "/s/db".to_string())])
            );
        }
        for connected in [
            vec![],
            vec![database("s1"), database("ledger")],
            vec![database("ledger"), database("s1")],
        ] {
            assert!(scratch_pairs(&connected, &target).is_err(), "{connected:?}");
        }
    }

    #[test]
    fn named_databases_are_connected_each_once_and_in_their_order() {
        let pair = |ldb: &str, db: &str| ScratchDatabase {
            ldb: ldb.into(),
            db: db.into(),
        };
        let target = ScratchTarget::Named(vec![pair("ledger", "/s/db0"), pair("stock", "/s/db1")]);
        assert_eq!(
            scratch_pairs(&[database("Ledger"), database("stock")], &target),
            Ok(vec![
                ("Ledger".to_string(), "/s/db0".to_string()),
                ("stock".to_string(), "/s/db1".to_string()),
            ])
        );
        for connected in [
            vec![],
            vec![database("ledger")],
            vec![database("stock"), database("ledger")],
            vec![database("ledger"), database("ledger")],
            vec![database("ledger"), database("stock"), database("audit")],
        ] {
            assert!(scratch_pairs(&connected, &target).is_err(), "{connected:?}");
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
