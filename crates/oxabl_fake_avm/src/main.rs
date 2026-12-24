//! A fake AVM for black-box tests of `oxabl build`.
//!
//! Usage: `oxabl_fake_avm <program> [--env <file>]`. `<program>` is the
//! worker program path that oxabl passes as `{program}`; the fake checks it.
//! The environment comes from the JSON file named by `--env`, else by
//! `FAKE_AVM_ENV`.
//!
//! Two more forms stand in for the AVM outside the worker protocol. A session
//! command may put `-b`, `-q` and the worker's `--env <file>` before them; the
//! fake ignores those. Both take
//! the PROPATH from the `PROPATH` variable (entries split at `,` and `:`), and
//! fail when it is unset or empty.
//! - The runtime: `oxabl_fake_avm -p <program>` runs a program by a name or a
//!   full path, and `oxabl_fake_avm -new <class>` makes an object of a class.
//!   It finds the file as measured on OpenEdge: entry by entry, `<stem>.r`
//!   before the source in each entry, no date check; a full path runs the `.r`
//!   beside it first. It prints `RUN <name> <file> rcode` or `RUN <name> <file>
//!   compiled-on-the-fly`, then `SAYS <text>` for each `FAKE-SAY <text>` of the
//!   program and its includes, and the `read <path> <hash>` lines of its r-code
//!   (of the compile in memory for a source). Then it loads each class the
//!   program uses by the same rule and prints the same lines after `NEW
//!   <class> <file> ...`. A name it cannot find is `** "<name>" was not found.
//!   (293)` on stderr and exit code 1; a `.r` that is not fake r-code is error
//!   2888.
//! - A compile: `oxabl_fake_avm -c <name> [-save-into <dir>]` writes the r-code
//!   of `<name>` as `COMPILE <name> SAVE [INTO <dir>]` does, beside the source
//!   it found on the PROPATH or below `<dir>`.
//!
//! A third form stands in for a debugged AVM: `oxabl_fake_avm ... -p <wrapper>
//! -debugReady <port> -param <program>` listens on the port and speaks the
//! classic debug protocol while it runs `<program>` in a small model of ABL
//! (`debug/mod.rs`).
//!
//! A fourth form makes a database: `oxabl_fake_avm --create-db <path>` writes the
//! empty file `<path>.db`, as `prodb <path> empty` does, and fails with exit
//! code 1 when `FAKE_AVM_CREATE_FAIL=1` or the file is there. A worker started
//! with `--db <path>` after its program, once or more, connects those
//! databases in this order (single user), each under the logical name that is
//! the last part of its path (`--ld <name>` after its `--db` gives another, as
//! `-ld` does), and fails when a `<path>.db` is not there. `DUMPDF <req> <ldb> <file>` writes the
//! `.df` text of a database (the `df` of the environment file, or the text of
//! `<path>.db` for a scratch database) and answers `DUMPED`, or `FAILED` when
//! the database has a `dump_error` or is not connected. `SCRATCH <id>
//! (<ldb> <path>)...` names the scratch databases, and `LOADDF <req> <ldb> <file>` appends the
//! text of the file to it and answers `LOADED`, `LOADERR` with the text after
//! the first `FAKE-LOAD-ERROR` of the file (and loads nothing), or `FAILED`
//! when the worker is not a scratch worker: `SCRATCH` was not sent, its
//! databases are not the ones that `SCRATCH` named, or `<ldb>` is none of
//! them. A `FAKE-LOAD-HOLD <file>` in the file logs `hold <ldb>` and waits
//! until that file exists. `FAKE_AVM_NO_SCRATCH_CHECK=1` leaves that check out, and
//! `FAKE_AVM_EXIT_ON_DF=1` ends the worker on a dump or a load. A load that
//! happens is `load <ldb>` in `FAKE_AVM_LOG`. A worker that had a `DUMPDF`
//! logs `quit schema-dir present` or `gone` on `QUIT`, by whether the directory
//! of the last dump file is still there.
//!
//! A `HELLO` with a third field names a startup program, which the fake runs
//! before it answers (`startup.rs`: `FAKE-ALIAS <alias> <ldb>`, `FAKE-FAIL
//! <text>`, `FAKE-FAIL-HEX <hex>`, `FAKE-STOP`, `FAKE-QUIT`, `FAKE-OUT <text>`,
//! `FAKE-PUT <text>` and `FAKE-APPEND <file> <text>` lines). It reads the file
//! once and reports the size and SHA-256 of those bytes. It finds the file
//! below the working directory or on the `propath` of the environment. The
//! `HELLO` names a private directory: the fake writes the bytes it read to
//! `oxstartup<id><extension>` there, keeping the extension of the file, and
//! removes the copy when the program ends (`startup copy <path>` in the log).
//! The aliases it makes show in the `DB` lines. `startup <path>` goes to `FAKE_AVM_LOG` when it runs, and
//! `startup propath <entries>` when the `HELLO` brings a PROPATH for it.
//!
//! A compile reads the unit, its includes and the classes it uses on the
//! request's PROPATH, and writes a text r-code file that lists what it read
//! with a hash of each, and a time. Text in a source asks for a fault:
//! `FAKE-FAIL` (an error at that line),
//! `FAKE-FAIL-NAMED` (an error whose text quotes the file name as the compiler
//! sees it), `FAKE-FAIL-ONCE` (the first compile only), `FAKE-FAIL-TWICE` (the first two compiles), `FAKE-FAIL-SILENT` (a
//! failure with no message), `FAKE-WARN`,
//! `FAKE-WARN-DLC` (a warning that names a file below the DLC by its absolute path),
//! `FAKE-WARN-NOPOS` (a warning with a number and no file, row or column),
//! `FAKE-CRASH` (exit 1), `FAKE-CRASH-ONCE`, `FAKE-HANG`, `FAKE-SLOW` (two
//! seconds before the outputs), `FAKE-NO-OUTPUT` (success with no output
//! files), `FAKE-READ <path>` (a file the analysis cannot see) and
//! `FAKE-RESOLVE-OTHER <name> <path>` (the include resolves to that path).
//! Like the real compiler, it opens an XREF or XREF-XML file whose relative
//! name starts with `.` with that dot removed. A request with the XREF mode
//! `private` writes a text XREF under `verify/`. An XREF-XML names each file
//! read as a `Source`, each include as an `INCLUDE` reference with the text
//! between its braces (its name and arguments), and each class as a `NEW`
//! reference. A text XREF has a `COMPILE` row, the same references as rows,
//! and a row in each other file read, which puts the file in the second
//! column; names with a space are quoted. `FAKE-XREF-RAW <text>` in a source
//! ends the text XREF with that text, where `\n` is a line break and `\xHH`
//! the byte HH.
//!
//! A `VIEW` request (a compile for a listing, a debug list, an XREF, the
//! preprocessed text or only messages) compiles the unit as `COMPILE` does,
//! writes no r-code, and writes `<stage>/out/<kind>/<unit>.out` when the unit
//! compiles. The text has the shape of a real OpenEdge 12.8.9 compile
//! (`compile/render.rs`, whose tests hold the real text): the listing with
//! its page headers and block table, the debug list, the preprocessed text,
//! the text XREF with its code page rows, and the XML XREF with its default
//! namespace, `Source-guid`, and `File-num` and `Line-num` as child elements.
//! The faults of a source apply as for `COMPILE`. As the real view part does,
//! it writes the viewer procedure `<stage>/gen/v-<options>-<kind>.p` for the
//! first view of a shape and, for a later view of the shape, ends the process
//! with exit 0 and no reply (error 293 on standard error) when that file of
//! the stage is not there.
//!
//! On Windows the `file` of a `MSG` line, and that name in its text, has `\`
//! for each `/`, as `_progres.exe` writes them (`.\.oxabl\...` for the copy
//! of a buffer).
//!
//! Environment variables: `FAKE_AVM_STATE` is a directory for the markers of
//! the `-ONCE` faults; `FAKE_AVM_LOG` receives one line for each compiled
//! unit; `FAKE_AVM_REQUEST_LOG` receives the time and type of each request,
//! and for `COMPILE` the presence of each path of `FAKE_AVM_WATCH`;
//! `FAKE_AVM_SCHEMA_CHANGE_AFTER=<n>` and `FAKE_AVM_SCHEMA_CHANGE_FILE=<path>`
//! change the schema image after `n` compiles, or while the file exists;
//! `FAKE_AVM_SCHEMA_DELAY_MS` delays each schema answer;
//! `FAKE_AVM_SCHEMA_ERROR_AFTER=<n>` gives a wrong count after `n` compiles;
//! `FAKE_AVM_NO_PRIVATE_XREF=1` writes no private XREF;
//! `FAKE_AVM_XREF_LOG` receives the XREF mode of each compiled unit's request,
//! and `view <unit> <kind> <first PROPATH entry>` for each view;
//! `FAKE_AVM_COMPILE_MS=<n>` makes each compile take `n` milliseconds;
//! `FAKE_AVM_COMPILED_AT=<n>` writes `n` as the compile time of each r-code;
//! `FAKE_AVM_DROP_MSG=1` sends one `MSG` line fewer than `DONE` counts;
//! `FAKE_AVM_BUILD_ID_LOG=<path>` receives the id that `--build-id <id>` gives, one line for
//! each start.
//!
//! The raw digest (`RAWDIGEST`) hashes the schema records, so it changes with
//! the image. `FAKE_AVM_RAW_SALT=<text>` changes it and not the image, as an
//! edit of a field that the image leaves out does; so does
//! `FAKE_AVM_RAW_CHANGE_FILE=<path>` while the file exists, and
//! `FAKE_AVM_RAW_CHANGE_FROM=<n>` from the `n`-th raw request of the process
//! on. `FAKE_AVM_RAW_FAULT` breaks the answer of share
//! `FAKE_AVM_RAW_FAULT_SHARE` (default 0): `missing-piece`, `extra-piece`,
//! `bounds`, `bad-hash`, `bad-count`, `error` (an `ERROR` line) or `exit`.

mod compile;
mod debug;
mod faults;
mod frame;
mod hashing;
mod log;
mod model;
mod propath;
mod schema;
mod schema_df;
mod session;
mod startup;

use std::io::{self, BufReader};
use std::path::{Path, PathBuf};

use model::Model;
use session::Session;

const HEADER: &str = "/* oxabl-worker protocol 2 */";

/// The program must exist, start with the header line and sit in a directory
/// named after the BLAKE3 hash of its bytes.
fn check_program(path: &Path) -> Result<(), String> {
    let bytes = std::fs::read(path).map_err(|e| format!("cannot read {}: {e}", path.display()))?;
    let text = String::from_utf8_lossy(&bytes);
    if text.lines().next() != Some(HEADER) {
        return Err(format!("{} does not start with {HEADER}", path.display()));
    }
    let expected = blake3::hash(&bytes).to_hex().to_string();
    let directory = path
        .parent()
        .and_then(Path::file_name)
        .and_then(|name| name.to_str());
    if directory != Some(expected.as_str()) {
        return Err(format!(
            "{} is not in a directory named after its hash {expected}",
            path.display()
        ));
    }
    Ok(())
}

/// The arguments of a runtime or compile form without the flags that a
/// session command may carry and the fake ignores: `-b`, `-q` and the
/// worker's `--env <file>`. The worker form is left as it is.
fn without_session_flags(args: &[String]) -> Vec<String> {
    let runtime = args
        .iter()
        .any(|arg| matches!(arg.as_str(), "-p" | "-new" | "-c"));
    let mut kept = Vec::with_capacity(args.len());
    let mut rest = args.iter();
    while let Some(arg) = rest.next() {
        match (runtime, arg.as_str()) {
            (true, "-b" | "-q") => {}
            (true, "--env") => {
                rest.next();
            }
            _ => kept.push(arg.clone()),
        }
    }
    kept
}

/// The runtime and compile forms; `None` for the worker form.
fn outside_the_protocol(args: &[String]) -> Option<Result<(), String>> {
    let args = without_session_flags(args);
    if let Some(result) = debug::run(&args) {
        return Some(result);
    }
    match args.as_slice() {
        [flag, path] if flag == "--create-db" => Some(schema_df::create_database(path)),
        [start, target] if start == "-p" || start == "-new" => {
            Some(compile::runtime::run(start, target))
        }
        [flag, name] if flag == "-c" => Some(compile::runtime::compile_and_save(name, None)),
        [flag, name, into, dir] if flag == "-c" && into == "-save-into" => {
            Some(compile::runtime::compile_and_save(name, Some(dir)))
        }
        [first, ..] if matches!(first.as_str(), "-p" | "-new" | "-c") => Some(Err(
            "usage: oxabl_fake_avm -p <program> | -new <class> | -c <name> [-save-into <dir>]"
                .to_string(),
        )),
        _ => None,
    }
}

/// `--build-id <id>`: the id of the build that started this worker (`{build}` in the
/// command). It is appended as a line to the file `FAKE_AVM_BUILD_ID_LOG` names, when set, so a
/// test sees the id that a worker gets with no shell between the tool and the fake.
fn note_build_id(id: &str) {
    use std::io::Write;
    let Some(file) = std::env::var_os("FAKE_AVM_BUILD_ID_LOG") else {
        return;
    };
    let written = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&file)
        .and_then(|mut log| writeln!(log, "{id}"));
    if let Err(error) = written {
        eprintln!("cannot write {}: {error}", Path::new(&file).display());
        std::process::exit(2);
    }
}

fn main() {
    let all: Vec<String> = std::env::args().skip(1).collect();
    if let Some(result) = outside_the_protocol(&all) {
        if let Err(message) = result {
            eprintln!("{message}");
            std::process::exit(1);
        }
        return;
    }
    let mut args = all.into_iter();
    let Some(program) = args.next() else {
        eprintln!("usage: oxabl_fake_avm <program> [--env <file>]");
        std::process::exit(2);
    };
    let mut env_file = std::env::var_os("FAKE_AVM_ENV").map(PathBuf::from);
    let mut scratch_dbs: Vec<(String, Option<String>)> = Vec::new();
    while let Some(arg) = args.next() {
        match (arg.as_str(), args.next()) {
            ("--env", Some(file)) => env_file = Some(PathBuf::from(file)),
            ("--db", Some(path)) => scratch_dbs.push((path, None)),
            ("--ld", Some(name)) if !scratch_dbs.is_empty() => {
                if let Some((_, ldb)) = scratch_dbs.last_mut() {
                    *ldb = Some(name);
                }
            }
            ("--build-id", Some(id)) => note_build_id(&id),
            _ => {
                eprintln!("unknown argument {arg}");
                std::process::exit(2);
            }
        }
    }
    if let Err(message) = check_program(Path::new(&program)) {
        eprintln!("{message}");
        std::process::exit(2);
    }
    let mut model = match Model::load(env_file.as_deref()) {
        Ok(model) => model,
        Err(message) => {
            eprintln!("{message}");
            std::process::exit(2);
        }
    };
    if !scratch_dbs.is_empty()
        && let Err(message) = schema_df::connect_scratch(&mut model, &scratch_dbs)
    {
        eprintln!("{message}");
        std::process::exit(2);
    }
    let faults = faults::Faults::from_env();
    log::append(faults.log.as_deref(), "start");
    if let Some(delay) = faults.start_delay {
        std::thread::sleep(delay);
    }
    let mut session = Session {
        model,
        faults,
        compiler: compile::Compiler::default(),
        raw_requests: 0,
        scratch: Vec::new(),
        dump_dir: None,
    };
    let stdin = io::stdin();
    let mut input = BufReader::new(stdin.lock());
    let mut out = io::stdout().lock();
    let result = session.run(&mut input, &mut out);
    log::append(session.faults.log.as_deref(), "exit");
    if let Err(error) = result {
        eprintln!("fake avm: {error}");
        std::process::exit(1);
    }
}
