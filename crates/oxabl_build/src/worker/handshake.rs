//! The handshake of one worker: environment, schema images and hashes.

use std::time::Instant;

use oxabl_workspace::PreprocessorConfig;

use super::codec::Codec;
use super::error::WorkerError;
use super::frame::{PROTOCOL_VERSION, Reply, Request};
use super::session::Session;
use super::startup::StartupSpec;
use crate::key::predefined::{self, Disagreement};
use crate::key::{
    DatabaseInfo, Facts, FileDigest, Library, Parameter, Profile, Startup, parameters,
};
use crate::paths::windows::{below, forward, is_windows_path, same_place, trim_separators};

/// What the handshake checks the worker against.
pub struct Context<'a> {
    /// The workspace root as the worker sees it, without a trailing `/`.
    pub worker_root: &'a str,
    pub preprocessor: &'a PreprocessorConfig,
    /// The logical names the `[workspace.schema]` files stand for.
    pub schema_names: &'a [String],
    /// `[build.workers].startup`: the program the worker runs first.
    pub startup: Option<&'a StartupSpec>,
    /// The worker is a scratch worker: it connects the scratch database and
    /// not the project's, so the databases of `[workspace.preprocessor]` are
    /// not compared with the ones it reports. Every other name is.
    pub scratch: bool,
}

/// Why a handshake failed.
#[derive(Debug, PartialEq, Eq)]
pub enum Failure {
    /// The worker is fine but does not match the configuration.
    Config(String),
    Worker(WorkerError),
}

impl From<WorkerError> for Failure {
    fn from(error: WorkerError) -> Failure {
        Failure::Worker(error)
    }
}

fn protocol(message: impl Into<String>) -> Failure {
    Failure::Worker(WorkerError::Protocol(message.into()))
}

/// What a failed startup program tells the person. The worker names the code
/// page of the text, because the handshake has not read `cpinternal` yet.
fn startup_failed(path: &str, codepage: &str, text: &[u8]) -> Failure {
    let text = Codec::for_name(codepage)
        .and_then(|codec| codec.decode(text))
        .unwrap_or_else(|_| String::from_utf8_lossy(text).into_owned());
    Failure::Config(format!(
        "the startup program `{path}` ([build.workers].startup) failed:\n{}",
        text.trim_end()
    ))
}

/// A worker that ends or stalls while its startup program runs is not a
/// worker to start again: the program is what ended it (a `QUIT`) or what
/// takes the time.
fn while_starting<T>(
    path: Option<&str>,
    result: Result<T, WorkerError>,
    began: bool,
) -> Result<T, Failure> {
    match (path, result) {
        (Some(path), Err(WorkerError::Lost(why))) if began => Err(Failure::Config(format!(
            "the startup program `{path}` ([build.workers].startup) ended the worker before it finished (a QUIT?): {why}"
        ))),
        (Some(path), Err(WorkerError::Timeout(_))) if began => Err(Failure::Config(format!(
            "the startup program `{path}` ([build.workers].startup) did not finish within [build.workers].start_timeout"
        ))),
        (_, result) => Ok(result?),
    }
}

/// Reads up to the start of the startup program: its `begin`, with the size
/// and the SHA-256 of the bytes the worker is about to run, or its failure.
fn startup_begin(
    session: &mut Session,
    path: &str,
    deadline: Instant,
) -> Result<FileDigest, Failure> {
    match while_starting(Some(path), session.recv(deadline), false)? {
        Reply::StartupBegin { size, sha256 } => {
            let size = size
                .parse()
                .map_err(|_| protocol(format!("bad startup program size `{size}`")))?;
            match sha256.len() == 64 && sha256.bytes().all(|b| b.is_ascii_hexdigit()) {
                true => Ok(FileDigest::File {
                    size,
                    sha256: sha256.to_ascii_lowercase(),
                }),
                false => Err(protocol(format!("bad startup program digest `{sha256}`"))),
            }
        }
        Reply::StartupFailed { codepage, text } => Err(startup_failed(path, &codepage, &text)),
        other => Err(protocol(format!("expected STARTUP, got {other:?}"))),
    }
}

/// The reply to `HELLO` must echo oxabl's version and token. With a startup
/// program, the worker may instead report that it failed.
fn expect_hello(
    session: &mut Session,
    token: &str,
    startup: Option<&str>,
    deadline: Instant,
) -> Result<(), Failure> {
    match while_starting(startup, session.recv(deadline), true)? {
        Reply::StartupFailed { codepage, text } => Err(startup_failed(
            startup.unwrap_or_default(),
            &codepage,
            &text,
        )),
        Reply::Hello {
            version,
            token: echoed,
        } => {
            if version != PROTOCOL_VERSION {
                return Err(protocol(format!(
                    "the worker speaks protocol version {version}, oxabl speaks {PROTOCOL_VERSION}"
                )));
            }
            if echoed != token {
                return Err(protocol("the worker echoed a different session token"));
            }
            Ok(())
        }
        other => Err(protocol(format!("expected HELLO, got {other:?}"))),
    }
}

/// One `DB` line, with text fields still as bytes.
struct RawDatabase {
    number: String,
    ldb: Vec<u8>,
    dbtype: Vec<u8>,
    aliases: Vec<u8>,
}

/// The raw `ENV` and `DB` lines, up to `ENV-END`.
struct RawLines {
    env: Vec<(String, Vec<u8>)>,
    databases: Vec<RawDatabase>,
}

fn read_environment(session: &mut Session, deadline: Instant) -> Result<RawLines, Failure> {
    let mut raw = RawLines {
        env: Vec::new(),
        databases: Vec::new(),
    };
    loop {
        match session.recv(deadline)? {
            Reply::Env { name, value } => raw.env.push((name, value)),
            Reply::Db {
                number,
                ldb,
                dbtype,
                aliases,
            } => raw.databases.push(RawDatabase {
                number,
                ldb,
                dbtype,
                aliases,
            }),
            Reply::EnvEnd { count } => {
                let seen = raw.env.len() + raw.databases.len();
                if count != seen.to_string() {
                    return Err(protocol(format!(
                        "ENV-END says {count} lines, oxabl read {seen}"
                    )));
                }
                return Ok(raw);
            }
            other => return Err(protocol(format!("unexpected {other:?} in the environment"))),
        }
    }
}

fn facts(session: &mut Session, raw: RawLines) -> Result<Facts, Failure> {
    let cpinternal = raw
        .env
        .iter()
        .find(|(name, _)| name == "cpinternal")
        .map(|(_, value)| String::from_utf8_lossy(value).into_owned())
        .ok_or_else(|| protocol("environment field `cpinternal` is missing"))?;
    let codec = Codec::for_name(&cpinternal).map_err(protocol)?;
    session.codec = codec;
    let decode = |bytes: &[u8]| codec.decode(bytes).map_err(protocol);
    let env = raw
        .env
        .iter()
        .map(|(name, value)| Ok((name.clone(), decode(value)?)))
        .collect::<Result<Vec<_>, Failure>>()?;
    let databases = raw
        .databases
        .iter()
        .map(|database| {
            let number = &database.number;
            Ok(DatabaseInfo {
                number: number
                    .parse()
                    .map_err(|_| protocol(format!("bad database number `{number}`")))?,
                ldb: decode(&database.ldb)?,
                dbtype: decode(&database.dbtype)?,
                aliases: decode(&database.aliases)?
                    .split(',')
                    .filter(|alias| !alias.is_empty())
                    .map(str::to_string)
                    .collect(),
            })
        })
        .collect::<Result<Vec<_>, Failure>>()?;
    Facts::new(env, databases).map_err(protocol)
}

fn check_facts(facts: &Facts, context: &Context<'_>) -> Result<(), Failure> {
    if facts.get("program") != "1" {
        return Err(protocol(format!(
            "the worker program is version {}, oxabl needs 1",
            facts.get("program")
        )));
    }
    let cwd = facts.get("cwd");
    let cwd = if cwd == "/" {
        cwd
    } else {
        cwd.trim_end_matches('/')
    };
    if !same_place(cwd, context.worker_root) {
        return Err(Failure::Config(format!(
            "the worker runs in `{cwd}`, not in the worker root `{}`; start the command in the root (for a container, `-w {{root}}`)",
            context.worker_root
        )));
    }
    let scratch_names;
    let preprocessor = match context.scratch {
        true => {
            scratch_names = PreprocessorConfig {
                databases: Some(facts.databases.iter().map(|d| d.ldb.clone()).collect()),
                database_types: Default::default(),
                ..context.preprocessor.clone()
            };
            &scratch_names
        }
        false => context.preprocessor,
    };
    match predefined::check(facts, preprocessor, context.schema_names) {
        Ok(()) => Ok(()),
        Err(Disagreement::ProversionUnset) => Err(Failure::Config(
            "[workspace.preprocessor].proversion is not set; `oxabl build` needs the OpenEdge version the workers compile with".into(),
        )),
        Err(Disagreement::Differences(list)) => Err(Failure::Config(format!(
            "the analysis and the worker disagree on predefined names:\n  {}",
            list.join("\n  ")
        ))),
    }
}

/// Canonical startup parameters. A value that names a file counts by its
/// digest. A directory makes the environment unknown.
fn canonical_parameters(
    session: &mut Session,
    raw: &str,
    deadline: Instant,
    unknown: &mut Vec<String>,
) -> Result<Vec<Parameter>, Failure> {
    let mut parameters = parameters::parse(raw);
    for parameter in &mut parameters {
        if parameter.value.is_empty() || session.codec.encode(&parameter.value).is_err() {
            continue;
        }
        match session.hash(&parameter.value, deadline)? {
            FileDigest::File { sha256, .. } => parameter.value = format!("sha256:{sha256}"),
            FileDigest::Dir | FileDigest::Unreadable => {
                unknown.push(format!("unhashable-parameter: {}", parameter.name));
            }
            FileDigest::Absent => {}
        }
    }
    Ok(parameters)
}

/// Where one entry of the worker's startup PROPATH sits.
#[derive(Debug, PartialEq, Eq)]
enum StartupEntry {
    /// At or below `$DLC`, in the form `$DLC/<rest>` with forward slashes.
    Under(String),
    /// `.`, the directory the worker runs in. It is the worker root, which
    /// the handshake checked and which the compile PROPATH starts from.
    WorkerRoot,
    Outside,
}

/// Classifies `entry` against `dlc`. A Windows worker reports backslashes and
/// its own case, while `dlc` may be written with slashes, so a Windows `dlc`
/// matches by case and by separator.
fn startup_entry(dlc: &str, entry: &str) -> StartupEntry {
    if entry == "." {
        return StartupEntry::WorkerRoot;
    }
    if dlc.is_empty() {
        return StartupEntry::Outside;
    }
    if same_place(trim_separators(entry), dlc) {
        return StartupEntry::Under("$DLC".to_string());
    }
    match below(entry, dlc) {
        Some(rest) if is_windows_path(dlc) => {
            StartupEntry::Under(format!("$DLC/{}", forward(rest)))
        }
        Some(rest) => StartupEntry::Under(format!("$DLC/{rest}")),
        None => StartupEntry::Outside,
    }
}

/// The library entries of the worker's own startup PROPATH that sit under
/// `$DLC`, hashed; the others are named in `warnings` and dropped.
fn dlc_libraries(
    session: &mut Session,
    facts: &Facts,
    deadline: Instant,
    warnings: &mut Vec<String>,
) -> Result<Vec<Library>, Failure> {
    let dlc = trim_separators(facts.get("dlc"));
    let mut libraries = Vec::new();
    let mut outside = Vec::new();
    for entry in facts
        .get("propath")
        .split(',')
        .filter(|entry| !entry.is_empty())
    {
        match startup_entry(dlc, entry) {
            StartupEntry::Under(entry) => {
                let digest = session.hash(&entry, deadline)?;
                libraries.push(Library { entry, digest });
            }
            StartupEntry::WorkerRoot => {}
            StartupEntry::Outside => outside.push(entry.to_string()),
        }
    }
    if !outside.is_empty() {
        warnings.push(format!(
            "worker startup PROPATH entries outside $DLC are not on the compile PROPATH: {}",
            outside.join(", ")
        ));
    }
    Ok(libraries)
}

/// Runs the whole handshake, then asks for the fingerprints and the hashes.
/// The schema images are not part of it: the pool asks one worker for each.
/// Returns the profile and the warnings the worker caused.
pub fn run(
    session: &mut Session,
    context: &Context<'_>,
    token: &str,
    deadline: Instant,
) -> Result<(Profile, Vec<String>), Failure> {
    session.send(&Request::Hello {
        token,
        startup: context.startup,
    })?;
    let path = context.startup.map(|startup| startup.path.as_str());
    let digest = path
        .map(|path| startup_begin(session, path, deadline))
        .transpose()?;
    expect_hello(session, token, path, deadline)?;
    let raw = read_environment(session, deadline)?;
    let facts = facts(session, raw)?;
    check_facts(&facts, context)?;
    let mut fingerprints = Vec::new();
    for info in &facts.databases {
        fingerprints.push(session.fingerprint(&info.ldb, deadline)?);
    }
    let mut unknown = Vec::new();
    let mut warnings = Vec::new();
    let parameters = canonical_parameters(
        session,
        facts.get("startup_parameters"),
        deadline,
        &mut unknown,
    )?;
    let libraries = dlc_libraries(session, &facts, deadline, &mut warnings)?;
    let startup = path.zip(digest).map(|(path, digest)| Startup {
        path: path.to_string(),
        digest,
    });
    let profile = Profile {
        facts,
        parameters,
        libraries,
        unknown,
        fingerprints,
        startup,
    };
    Ok((profile, warnings))
}

#[cfg(test)]
mod tests {
    use super::{StartupEntry, startup_entry};

    fn under(text: &str) -> StartupEntry {
        StartupEntry::Under(text.to_string())
    }

    #[test]
    fn a_windows_startup_entry_matches_a_dlc_written_with_slashes() {
        let dlc = "C:/Progress/OpenEdge";
        assert_eq!(startup_entry(dlc, r"C:\Progress\OpenEdge"), under("$DLC"));
        assert_eq!(
            startup_entry(dlc, r"C:\Progress\OpenEdge\tty"),
            under("$DLC/tty")
        );
        assert_eq!(
            startup_entry(dlc, r"c:\progress\openedge\tty\ablunit.apl"),
            under("$DLC/tty/ablunit.apl")
        );
        assert_eq!(
            startup_entry(dlc, r"C:\Progress\OpenEdge\bin"),
            under("$DLC/bin")
        );
    }

    #[test]
    fn a_windows_entry_outside_dlc_stays_outside() {
        let dlc = "C:/Progress/OpenEdge";
        assert_eq!(
            startup_entry(dlc, r"C:\Progress\OpenEdge2\tty"),
            StartupEntry::Outside
        );
        assert_eq!(startup_entry(dlc, r"D:\work"), StartupEntry::Outside);
    }

    #[test]
    fn the_current_directory_is_the_worker_root_and_is_not_outside() {
        assert_eq!(
            startup_entry("C:/Progress/OpenEdge", "."),
            StartupEntry::WorkerRoot
        );
        assert_eq!(startup_entry("/opt/dlc", "."), StartupEntry::WorkerRoot);
    }

    #[test]
    fn a_unix_dlc_matches_as_written() {
        assert_eq!(startup_entry("/opt/dlc", "/opt/dlc"), under("$DLC"));
        assert_eq!(startup_entry("/opt/dlc", "/opt/dlc/tty"), under("$DLC/tty"));
        assert_eq!(
            startup_entry("/opt/dlc", "/opt/DLC/tty"),
            StartupEntry::Outside
        );
        assert_eq!(
            startup_entry("/opt/dlc", "/opt/dlc2"),
            StartupEntry::Outside
        );
        assert_eq!(startup_entry("", "/opt/dlc"), StartupEntry::Outside);
    }
}
