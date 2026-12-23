//! The request loop of one fake worker.

use std::io::{self, BufRead, Write};
use std::path::{Path, PathBuf};

use crate::compile::Compiler;
use crate::faults::Faults;
use crate::frame::{self, Line, emit};
use crate::hashing::{self, Hashed, Listed};
use crate::log;
use crate::model::Model;
use crate::schema;
use crate::startup::{self, Outcome};

pub struct Session {
    pub model: Model,
    pub faults: Faults,
    pub compiler: Compiler,
    /// The `RAWDIGEST` requests this process answered.
    pub raw_requests: usize,
    /// The logical name and path of each database that `SCRATCH` named: the
    /// only ones a load may reach.
    pub scratch: Vec<(String, String)>,
    /// The directory of the last `DUMPDF` file. A worker that quits logs
    /// whether the directory is still there (`FAKE_AVM_LOG`).
    pub dump_dir: Option<PathBuf>,
}

const ENV_FIELDS: &[&str] = &[
    "program",
    "dlc",
    "dlc_version",
    "dlc_real",
    "proversion",
    "opsys",
    "window_system",
    "batch_mode",
    "process_architecture",
    "binary_format",
    "cpinternal",
    "cpstream",
    "cpcoll",
    "cpcase",
    "date_format",
    "year_offset",
    "numeric_decimal_point",
    "numeric_separator",
    "startup_parameters",
    "propath",
    "cwd",
];

impl Session {
    pub(crate) fn database(&self, ldb: &str) -> Option<&crate::model::Database> {
        self.model
            .databases
            .iter()
            .find(|database| database.ldb.eq_ignore_ascii_case(ldb))
    }

    fn dlc(&self) -> PathBuf {
        self.model
            .dlc_dir
            .as_ref()
            .map(PathBuf::from)
            .or_else(|| self.faults.dlc.clone())
            .unwrap_or_else(|| PathBuf::from(self.model.field("dlc")))
    }

    fn field(&self, name: &str) -> String {
        match name {
            "startup_parameters" => self.model.startup_parameters(),
            "cwd" if !self.model.env.contains_key("cwd") => std::env::current_dir()
                .map(|dir| dir.to_string_lossy().into_owned())
                .unwrap_or_default(),
            _ => self.model.field(name),
        }
    }

    /// One line of the request log: the request type and its first field,
    /// and for `COMPILE` the presence of each watched path.
    fn log_request(&self, line: &Line) {
        let mut what = line.kind.clone();
        if line.kind == "COMPILE" || line.kind == "VIEW" {
            for path in &self.faults.watch {
                what.push_str(&format!(" watch:{}={}", path.display(), path.exists()));
            }
        }
        log::request(self.faults.request_log.as_deref(), &what);
    }

    fn noise(&self, out: &mut impl Write) -> io::Result<()> {
        if self.faults.noise {
            writeln!(out, "** noise: session starting")?;
        }
        Ok(())
    }

    /// Runs the startup program the `HELLO` names, with the PROPATH `entries`
    /// when there are some. `None` ends the session: the program failed or
    /// quit. Otherwise the aliases it made.
    fn run_startup(
        &self,
        out: &mut impl Write,
        path: &str,
        dir: &str,
        entries: &[String],
    ) -> io::Result<Option<Vec<(String, String)>>> {
        log::append(self.faults.log.as_deref(), &format!("startup {path}"));
        if !entries.is_empty() {
            let line = format!("startup propath {}", entries.join(","));
            log::append(self.faults.log.as_deref(), &line);
        }
        fn begin(out: &mut impl Write, size: usize, sha256: &str) -> io::Result<()> {
            let size = size.to_string();
            emit(
                out,
                "STARTUP",
                &[b"begin", size.as_bytes(), sha256.as_bytes()],
            )
        }
        let session_path: Vec<String> = self
            .field("propath")
            .split(',')
            .filter(|entry| !entry.is_empty())
            .map(str::to_string)
            .collect();
        let log = self.faults.log.as_deref();
        let mut copied = |copy: &Path| {
            let name = copy.file_name().map(|n| n.to_string_lossy().into_owned());
            log::append(
                log,
                &format!("startup copy {dir}/{}", name.unwrap_or_default()),
            );
        };
        if dir.is_empty() {
            let codepage = self.field("cpinternal");
            let text = b"HELLO names no private directory for the program";
            emit(out, "STARTUP", &[b"failed", codepage.as_bytes(), text])?;
            return Ok(None);
        }
        match startup::run(path, &session_path, Path::new(dir), &mut copied) {
            Outcome::Done {
                size,
                sha256,
                aliases,
            } => {
                begin(out, size, &sha256)?;
                Ok(Some(aliases))
            }
            Outcome::Failed { size, sha256, text } => {
                begin(out, size, &sha256)?;
                let codepage = self.field("cpinternal");
                emit(out, "STARTUP", &[b"failed", codepage.as_bytes(), &text])?;
                Ok(None)
            }
            Outcome::Quit { size, sha256 } => {
                begin(out, size, &sha256)?;
                std::process::exit(0);
            }
            Outcome::NotFound => {
                let cwd = std::env::current_dir().unwrap_or_default();
                let text = format!(
                    "the program is not below {} and not on the PROPATH",
                    cwd.display()
                );
                let codepage = self.field("cpinternal");
                emit(
                    out,
                    "STARTUP",
                    &[b"failed", codepage.as_bytes(), text.as_bytes()],
                )?;
                Ok(None)
            }
        }
    }

    /// Answers `HELLO`; `false` when the session ends with it.
    fn handshake(&self, out: &mut impl Write, request: &Line) -> io::Result<bool> {
        let made = match request.fields.get(2) {
            Some(path) => match self.run_startup(
                out,
                &String::from_utf8_lossy(path),
                &request
                    .fields
                    .get(3)
                    .map_or_else(String::new, |dir| String::from_utf8_lossy(dir).into_owned()),
                &request
                    .fields
                    .get(4..)
                    .unwrap_or_default()
                    .iter()
                    .map(|entry| String::from_utf8_lossy(entry).into_owned())
                    .collect::<Vec<_>>(),
            )? {
                Some(aliases) => aliases,
                None => return Ok(false),
            },
            None => Vec::new(),
        };
        let token = request.fields.get(1).cloned().unwrap_or_default();
        let echoed = if self.faults.bad_token {
            b"0".repeat(32)
        } else {
            token
        };
        self.noise(out)?;
        emit(out, "HELLO", &[b"2", &echoed])?;
        let mut count = 0;
        for name in ENV_FIELDS {
            if self.faults.noise {
                writeln!(out, "** noise before {name}")?;
            }
            emit(out, "ENV", &[name.as_bytes(), self.field(name).as_bytes()])?;
            count += 1;
        }
        for (index, database) in self.model.databases.iter().enumerate() {
            emit(
                out,
                "DB",
                &[
                    (index + 1).to_string().as_bytes(),
                    database.ldb.as_bytes(),
                    database.dbtype.as_bytes(),
                    database
                        .aliases
                        .iter()
                        .chain(
                            made.iter()
                                .filter(|(_, ldb)| ldb.eq_ignore_ascii_case(&database.ldb))
                                .map(|(alias, _)| alias),
                        )
                        .cloned()
                        .collect::<Vec<_>>()
                        .join(",")
                        .as_bytes(),
                ],
            )?;
            count += 1;
        }
        emit(out, "ENV-END", &[count.to_string().as_bytes()])?;
        Ok(true)
    }

    pub(crate) fn text(line: &Line, index: usize) -> String {
        line.fields
            .get(index)
            .map(|field| String::from_utf8_lossy(field).into_owned())
            .unwrap_or_default()
    }

    fn hashed(out: &mut impl Write, id: &str, found: Hashed) -> io::Result<()> {
        let id = id.as_bytes();
        match found {
            Hashed::File { size, sha256 } => emit(
                out,
                "HASHED",
                &[id, b"file", size.to_string().as_bytes(), sha256.as_bytes()],
            ),
            Hashed::Dir => emit(out, "HASHED", &[id, b"dir", b"-", b"-"]),
            Hashed::None => emit(out, "HASHED", &[id, b"none", b"-", b"-"]),
            Hashed::Unreadable => emit(out, "HASHED", &[id, b"unreadable", b"-", b"-"]),
        }
    }

    /// Runs until `QUIT`, end of input, or an injected exit.
    pub fn run(&mut self, input: &mut impl BufRead, out: &mut impl Write) -> io::Result<()> {
        let mut text = String::new();
        let mut handshook = false;
        loop {
            text.clear();
            if input.read_line(&mut text)? == 0 {
                return Ok(());
            }
            let Some(line) = frame::parse(text.trim_end_matches('\n')) else {
                continue;
            };
            self.log_request(&line);
            if let Some(delay) = self.faults.request_delay {
                std::thread::sleep(delay);
            }
            match line.kind.as_str() {
                "HELLO" => {
                    if self.faults.exit_in_handshake {
                        std::process::exit(1);
                    }
                    if let Some(marker) = &self.faults.exit_in_handshake_once
                        && !marker.exists()
                    {
                        let _ = std::fs::write(marker, b"");
                        std::process::exit(1);
                    }
                    if !self.handshake(out, &line)? {
                        return Ok(());
                    }
                    handshook = true;
                }
                "FINGERPRINT" if handshook => {
                    let ldb = Self::text(&line, 0);
                    match self.database(&ldb) {
                        Some(database) => {
                            let guid = database
                                .guid
                                .clone()
                                .unwrap_or(format!("guid-{}", database.ldb));
                            let stamp = database.stamp.clone().unwrap_or("stamp-1".to_string());
                            emit(
                                out,
                                "FPRINT",
                                &[ldb.as_bytes(), guid.as_bytes(), stamp.as_bytes()],
                            )?;
                        }
                        None => emit(out, "ERROR", &[format!("no database {ldb}").as_bytes()])?,
                    }
                }
                "STAMPS" if handshook => {
                    let ldb = Self::text(&line, 0);
                    match self.database(&ldb) {
                        Some(database) => {
                            for stamp in &database.stamps {
                                emit(out, "STAMP", &[stamp.to_string().as_bytes()])?;
                            }
                            let count = database.stamps.len().to_string();
                            emit(out, "STAMPS-END", &[ldb.as_bytes(), count.as_bytes()])?;
                        }
                        None => emit(out, "ERROR", &[format!("no database {ldb}").as_bytes()])?,
                    }
                }
                "SCHEMA" if handshook => {
                    let ldb = Self::text(&line, 0);
                    match self.database(&ldb) {
                        Some(database) => {
                            let part: usize = Self::text(&line, 1).parse().unwrap_or(0);
                            let parts: usize = Self::text(&line, 2).parse().unwrap_or(1).max(1);
                            log::append(
                                self.faults.log.as_deref(),
                                &format!("schema {ldb} {part}/{parts}"),
                            );
                            let changed = self
                                .faults
                                .schema_change_after
                                .is_some_and(|after| self.compiler.compiled >= after)
                                || self
                                    .faults
                                    .schema_change_file
                                    .as_ref()
                                    .is_some_and(|file| file.exists());
                            let broken = self
                                .faults
                                .schema_error_after
                                .is_some_and(|after| self.compiler.compiled >= after);
                            schema::emit_image(
                                out,
                                database,
                                part,
                                parts,
                                &self.faults,
                                changed,
                                broken,
                            )?
                        }
                        None => emit(out, "ERROR", &[format!("no database {ldb}").as_bytes()])?,
                    }
                }
                "RAWDIGEST" if handshook => {
                    let ldb = Self::text(&line, 0);
                    self.raw_requests += 1;
                    let number = |at: usize, default: usize| -> usize {
                        Self::text(&line, at).parse().unwrap_or(default)
                    };
                    let (part, parts, buckets) = (number(1, 0), number(2, 1).max(1), number(3, 1));
                    match self.database(&ldb) {
                        Some(database) => {
                            log::append(
                                self.faults.log.as_deref(),
                                &format!("raw {ldb} {part}/{parts}"),
                            );
                            let changed = self
                                .faults
                                .schema_change_after
                                .is_some_and(|after| self.compiler.compiled >= after)
                                || self
                                    .faults
                                    .schema_change_file
                                    .as_ref()
                                    .is_some_and(|file| file.exists());
                            let late = self
                                .faults
                                .raw_change_from
                                .is_some_and(|from| self.raw_requests >= from)
                                || self
                                    .faults
                                    .raw_change_file
                                    .as_ref()
                                    .is_some_and(|file| file.exists());
                            let salt = format!(
                                "{}{}",
                                self.faults.raw_salt.as_deref().unwrap_or_default(),
                                if late { "late" } else { "" }
                            );
                            let broken = self
                                .faults
                                .schema_error_after
                                .is_some_and(|after| self.compiler.compiled >= after);
                            let quit = schema::emit_raw(
                                out,
                                database,
                                (part, parts, buckets),
                                &self.faults,
                                schema::RawState {
                                    changed,
                                    salt: &salt,
                                    broken,
                                },
                            )?;
                            if quit {
                                return Ok(());
                            }
                        }
                        None => emit(out, "ERROR", &[format!("no database {ldb}").as_bytes()])?,
                    }
                }
                "HASH" if handshook => {
                    let id = Self::text(&line, 0);
                    let path = Self::text(&line, 1);
                    Self::hashed(out, &id, hashing::hash(&path, &self.dlc()))?;
                }
                "HASHTREE" if handshook => {
                    let id = Self::text(&line, 0);
                    let limit: usize = Self::text(&line, 2).parse().unwrap_or(0);
                    let depth: usize = Self::text(&line, 3).parse().unwrap_or(0);
                    let id = id.as_bytes();
                    match hashing::list_tree(&Self::text(&line, 1), limit, depth, &self.dlc()) {
                        Listed::None => emit(out, "TREE", &[id, b"none", b"0", b"0"])?,
                        Listed::Limit => emit(out, "TREE", &[id, b"limit", b"0", b"0"])?,
                        Listed::Deep => emit(out, "TREE", &[id, b"deep", b"0", b"0"])?,
                        Listed::Files { files, now } => {
                            let count = files.len().to_string();
                            emit(
                                out,
                                "TREE",
                                &[id, b"tree", count.as_bytes(), now.to_string().as_bytes()],
                            )?;
                            for file in files {
                                emit(
                                    out,
                                    "TREE-FILE",
                                    &[
                                        id,
                                        &file.path,
                                        file.size.to_string().as_bytes(),
                                        file.modified.to_string().as_bytes(),
                                    ],
                                )?;
                            }
                        }
                    }
                }
                "HASHSET" if handshook => {
                    let id = Self::text(&line, 0);
                    let count: usize = Self::text(&line, 1).parse().unwrap_or(0);
                    let mut paths = Vec::with_capacity(count);
                    for _ in 0..count {
                        text.clear();
                        input.read_line(&mut text)?;
                        if let Some(path) = frame::parse(text.trim_end_matches('\n')) {
                            paths.push(Self::text(&path, 1));
                        }
                    }
                    let digest = hashing::hash_set(&paths, &self.dlc());
                    emit(out, "HASHSET-DONE", &[id.as_bytes(), digest.as_bytes()])?;
                }
                "PROPATH" if handshook => self.compiler.define_propath(out, &line)?,
                "OPTIONS" if handshook => Compiler::define_options(out, &line)?,
                "COMPILE" if handshook => {
                    let dlc = self.dlc();
                    self.compiler.binary = (self.model.rcode == "binary").then(|| {
                        let databases = self.model.databases.iter();
                        let stamps = databases.flat_map(|db| &db.stamps);
                        let mut held = self.model.rcode_salt.clone().into_bytes();
                        held.extend(stamps.flat_map(|stamp| stamp.to_le_bytes()));
                        held
                    });
                    self.compiler
                        .request(input, out, &line, &self.faults, &dlc)?
                }
                "VIEW" if handshook => {
                    let dlc = self.dlc();
                    self.compiler.latin1 = self
                        .model
                        .field("cpstream")
                        .eq_ignore_ascii_case("ISO8859-1");
                    self.compiler.view(out, &line, &self.faults, &dlc)?
                }
                "PING" if handshook => {
                    emit(out, "PONG", &[Self::text(&line, 0).as_bytes()])?;
                }
                "SCRATCH" if handshook => self.name_scratch(out, &line)?,
                "DUMPDF" if handshook => self.dump_df(out, &line)?,
                "LOADDF" if handshook => self.load_df(out, &line)?,
                "QUIT" => {
                    if let Some(dir) = &self.dump_dir {
                        let state = if dir.is_dir() { "present" } else { "gone" };
                        log::append(
                            self.faults.log.as_deref(),
                            &format!("quit schema-dir {state}"),
                        );
                    }
                    emit(out, "BYE", &[])?;
                    return Ok(());
                }
                other => {
                    emit(
                        out,
                        "ERROR",
                        &[format!("unsupported request {other}").as_bytes()],
                    )?;
                    return Ok(());
                }
            }
        }
    }
}
