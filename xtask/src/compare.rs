//! `cargo xtask compare-binaries <a> <b>`: whether two `oxabl` binaries give the same output
//! (`docs/performance.md`, "Profile-guided build"). The release publishes the profile-guided
//! binary only when this command passes.
//!
//! Each case runs once with each binary. Both binaries are copied to the same path and run in
//! the same directory, made new for each run, so that no path differs between the two runs. A
//! case compares the exit status, standard output, standard error and every file of the run
//! directory afterwards, apart from the [`MASKS`].

mod cases;

use crate::pgo::{claim_out, remove_dir};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

pub const USAGE: &str = "\
usage: cargo xtask compare-binaries <a> <b> [--out <dir>] [--only <substring>]

Runs check, format, build (fake AVM), effects, doc, db diff and a language server session with
both binaries on generated workspaces and on the ABL fixtures of the repository, and fails when
an exit status, the output or a written file differs. --out changes the work directory (default
target/compare-binaries), --only runs the cases whose name holds the substring.

Exit codes: 0 identical, 1 a difference or a case that did not run, 2 usage error.";

/// Differences that stop the list; the count goes on.
const REPORTED_MAX: usize = 20;

/// Text that differs between two runs of one binary. A mask replaces it in the files and the
/// output whose name it matches.
pub(crate) struct Mask {
    pub name: &'static str,
    /// The end of the path of the file, or `stdout`/`stderr`.
    pub applies: &'static str,
    pub apply: fn(&str) -> String,
}

/// Directories of the run directory that are not compared, each with its reason.
pub(crate) const SKIPPED: &[(&str, &str)] = &[
    (
        ".oxabl",
        "the build store and logs: SQLite pages, times and build ids",
    ),
    (".fake-avm", "the log of the fake AVM: process ids"),
];

pub(crate) const MASKS: &[Mask] = &[];

/// What prepares the run directory after the template is copied into it.
#[derive(Clone)]
pub(crate) enum Setup {
    Nothing,
    /// The `strict` lint groups, added to `oxabl.toml`.
    Strict,
    /// A `[build]` table that names this fake AVM.
    Build(PathBuf),
}

/// What a case runs.
#[derive(Clone)]
pub(crate) enum Runner {
    /// `oxabl <args>`.
    Oxabl(Vec<String>),
    /// The language server session of this script, which writes a transcript in the run
    /// directory.
    Lsp(PathBuf),
}

#[derive(Clone)]
pub(crate) struct Case {
    pub name: String,
    /// The directory that the run directory is a copy of.
    pub template: PathBuf,
    pub setup: Setup,
    pub runner: Runner,
    /// The exit statuses of a run that did its work. Any other status fails the case, so that
    /// two binaries that both fail to start do not count as identical.
    pub statuses: Vec<i32>,
}

/// What one run of one case gave.
#[derive(PartialEq, Eq)]
struct Observation {
    status: Option<i32>,
    stdout: Vec<u8>,
    stderr: Vec<u8>,
    files: BTreeMap<String, Vec<u8>>,
}

struct Options {
    a: PathBuf,
    b: PathBuf,
    out: PathBuf,
    only: Option<String>,
}

pub fn run(arguments: &[String]) -> ExitCode {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
    let root = crate::plain_path(root.canonicalize().unwrap_or(root));
    let options = match parse(arguments, &root) {
        Ok(Some(options)) => options,
        Ok(None) => {
            println!("{USAGE}");
            return ExitCode::SUCCESS;
        }
        Err(message) => {
            eprintln!("{message}\n\n{USAGE}");
            return ExitCode::from(2);
        }
    };
    match compare_all(&root, &options) {
        Ok(true) => ExitCode::SUCCESS,
        Ok(false) => ExitCode::FAILURE,
        Err(message) => {
            eprintln!("compare-binaries: {message}");
            ExitCode::FAILURE
        }
    }
}

fn parse(arguments: &[String], root: &Path) -> Result<Option<Options>, String> {
    let mut binaries: Vec<PathBuf> = Vec::new();
    let mut out = root.join("target/compare-binaries");
    let mut only = None;
    let mut iterator = arguments.iter();
    while let Some(argument) = iterator.next() {
        let mut value = |flag: &str| {
            iterator
                .next()
                .cloned()
                .ok_or_else(|| format!("{flag} needs a value"))
        };
        match argument.as_str() {
            "-h" | "--help" => return Ok(None),
            "--out" => out = root.join(value("--out")?),
            "--only" => only = Some(value("--only")?),
            flag if flag.starts_with('-') => return Err(format!("unknown argument {flag}")),
            path => binaries.push(PathBuf::from(path)),
        }
    }
    let [a, b] = <[PathBuf; 2]>::try_from(binaries).map_err(|_| "give two binaries")?;
    for binary in [&a, &b] {
        if !binary.is_file() {
            return Err(format!("{} is not a file", binary.display()));
        }
    }
    Ok(Some(Options { a, b, out, only }))
}

fn compare_all(root: &Path, options: &Options) -> Result<bool, String> {
    claim_out(&options.out)?;
    // Two runs in one directory would compare each other's files.
    let lock = fs::File::create(options.out.join(".lock"))
        .map_err(|error| format!("cannot create the lock file: {error}"))?;
    lock.try_lock()
        .map_err(|error| format!("another run uses {}: {error}", options.out.display()))?;
    let mut all = cases::all(root, &options.out)?;
    if let Some(only) = &options.only {
        all.retain(|case| case.name.contains(only.as_str()));
    }
    if all.is_empty() {
        return Err("no case to run".to_owned());
    }
    let failures = compare(&options.a, &options.b, &all, &options.out)?;
    for failure in failures.iter().take(REPORTED_MAX) {
        eprintln!("{failure}");
    }
    for (directory, reason) in SKIPPED {
        println!("compare-binaries: not compared: {directory}/, {reason}");
    }
    for mask in MASKS {
        println!(
            "compare-binaries: masked in {}: {}",
            mask.applies, mask.name
        );
    }
    let count = all.len();
    if failures.is_empty() {
        println!("compare-binaries: {count} cases, identical");
        Ok(true)
    } else {
        eprintln!(
            "compare-binaries: {} of {count} cases differ or did not run: {} and {}",
            failures.len(),
            options.a.display(),
            options.b.display()
        );
        Ok(false)
    }
}

/// Run every case with both binaries and describe each case that differs or did not run.
fn compare(a: &Path, b: &Path, cases: &[Case], out: &Path) -> Result<Vec<String>, String> {
    let mut failures = Vec::new();
    for (index, case) in cases.iter().enumerate() {
        println!(
            "compare-binaries: {}/{}: {}",
            index + 1,
            cases.len(),
            case.name
        );
        let first = observe(a, case, out)?;
        let second = observe(b, case, out)?;
        let ran = |observation: &Observation| {
            observation
                .status
                .is_some_and(|status| case.statuses.contains(&status))
        };
        if let Some(difference) = difference(&first, &second) {
            failures.push(format!("{}: {difference}", case.name));
        } else if !ran(&first) {
            failures.push(format!(
                "{}: did not run: both exit with {:?}, wanted one of {:?}: {}",
                case.name,
                first.status,
                case.statuses,
                first_line(&first.stderr)
            ));
        }
    }
    Ok(failures)
}

fn observe(binary: &Path, case: &Case, out: &Path) -> Result<Observation, String> {
    let run = out.join("run");
    let home = out.join("home");
    let program = out
        .join("bin")
        .join(format!("oxabl{}", std::env::consts::EXE_SUFFIX));
    for directory in [&run, &home, &out.join("bin")] {
        remove_dir(directory)?;
        create_dir(directory)?;
    }
    // A link, not a copy: a file that was open for writing can refuse to start.
    if fs::hard_link(binary, &program).is_err() {
        copy_file(binary, &program)?;
    }
    copy_tree(&case.template, &run)?;
    prepare(&case.setup, &run)?;
    // Short, because the socket of the language server daemon is in it.
    let runtime = std::env::temp_dir().join(format!("oxabl-cmp-{}", std::process::id()));
    remove_dir(&runtime)?;
    create_dir(&runtime)?;
    let mut command = match &case.runner {
        Runner::Oxabl(args) => {
            let mut command = Command::new(&program);
            command.args(args);
            command
        }
        Runner::Lsp(script) => {
            let mut command = Command::new("python3");
            command
                .arg("-I")
                .arg(script)
                .arg("--transcript")
                .arg(run.join("lsp-transcript.jsonl"))
                .arg(&program)
                .arg(&run)
                .arg(&runtime);
            command
        }
    };
    for (name, _) in std::env::vars_os() {
        if name.to_string_lossy().starts_with("OXABL_") {
            command.env_remove(name);
        }
    }
    command
        .current_dir(&run)
        .env("HOME", &home)
        .env("XDG_CACHE_HOME", home.join("cache"))
        .env("XDG_RUNTIME_DIR", &runtime)
        .env("OXABL_SCHEMA_CACHE", "off");
    let output = command
        .output()
        .map_err(|error| format!("{}: cannot start: {error}", case.name))?;
    let mut files = BTreeMap::new();
    read_tree(&run, "", &mut files)?;
    remove_dir(&runtime)?;
    // The status line of the script names process ids; the transcript holds the answers.
    let stdout = match case.runner {
        Runner::Oxabl(_) => masked("stdout", output.stdout),
        Runner::Lsp(_) => Vec::new(),
    };
    Ok(Observation {
        status: output.status.code(),
        stdout,
        stderr: masked("stderr", output.stderr),
        files: files
            .into_iter()
            .map(|(path, bytes)| {
                let bytes = masked(&path, bytes);
                (path, bytes)
            })
            .collect(),
    })
}

fn masked(name: &str, bytes: Vec<u8>) -> Vec<u8> {
    let mut masks = MASKS
        .iter()
        .filter(|mask| name.ends_with(mask.applies))
        .peekable();
    if masks.peek().is_none() {
        return bytes;
    }
    let text = String::from_utf8_lossy(&bytes).into_owned();
    masks
        .fold(text, |text, mask| (mask.apply)(&text))
        .into_bytes()
}

fn prepare(setup: &Setup, run: &Path) -> Result<(), String> {
    match setup {
        Setup::Nothing => Ok(()),
        Setup::Strict => {
            let path = run.join("oxabl.toml");
            let read = fs::read_to_string(&path)
                .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
            fs::write(
                &path,
                format!("{read}\n[workspace.lint]\nenable = [\"strict\"]\n"),
            )
            .map_err(|error| format!("cannot write {}: {error}", path.display()))
        }
        Setup::Build(fake_avm) => crate::pgo::write_build_config(run, fake_avm),
    }
}

fn create_dir(path: &Path) -> Result<(), String> {
    fs::create_dir_all(path).map_err(|error| format!("cannot create {}: {error}", path.display()))
}

fn copy_file(from: &Path, to: &Path) -> Result<(), String> {
    fs::copy(from, to)
        .map(drop)
        .map_err(|error| format!("cannot copy {}: {error}", from.display()))
}

fn entries(path: &Path) -> Result<Vec<fs::DirEntry>, String> {
    let read = |error| format!("cannot read {}: {error}", path.display());
    fs::read_dir(path)
        .map_err(read)?
        .collect::<Result<Vec<_>, _>>()
        .map_err(read)
}

fn copy_tree(from: &Path, to: &Path) -> Result<(), String> {
    for entry in entries(from)? {
        let target = to.join(entry.file_name());
        if entry.path().is_dir() {
            create_dir(&target)?;
            copy_tree(&entry.path(), &target)?;
        } else {
            copy_file(&entry.path(), &target)?;
        }
    }
    Ok(())
}

/// Every file below `path` but the [`SKIPPED`] directories, by its path with `/`. A directory
/// with nothing in it is an entry too, so that one binary cannot make one unseen.
fn read_tree(
    path: &Path,
    prefix: &str,
    files: &mut BTreeMap<String, Vec<u8>>,
) -> Result<(), String> {
    for entry in entries(path)? {
        let name = entry.file_name().to_string_lossy().into_owned();
        let relative = format!("{prefix}{name}");
        if entry.path().is_dir() {
            if SKIPPED.iter().any(|(skipped, _)| *skipped == name) {
                continue;
            }
            files.insert(format!("{relative}/"), Vec::new());
            read_tree(&entry.path(), &format!("{relative}/"), files)?;
        } else {
            let bytes = fs::read(entry.path())
                .map_err(|error| format!("cannot read {relative}: {error}"))?;
            files.insert(relative, bytes);
        }
    }
    Ok(())
}

/// The first thing that differs, in words.
fn difference(a: &Observation, b: &Observation) -> Option<String> {
    if a.status != b.status {
        return Some(format!("exit status {:?} and {:?}", a.status, b.status));
    }
    for (stream, left, right) in [
        ("stdout", &a.stdout, &b.stdout),
        ("stderr", &a.stderr, &b.stderr),
    ] {
        if left != right {
            return Some(format!("{stream}: {}", text_difference(left, right)));
        }
    }
    let paths = a.files.keys().chain(b.files.keys());
    let path = paths
        .filter(|path| a.files.get(*path) != b.files.get(*path))
        .min()?;
    Some(match (a.files.get(path), b.files.get(path)) {
        (Some(left), Some(right)) => format!("file {path}: {}", text_difference(left, right)),
        (Some(_), None) => format!("file {path}: only the first binary has it"),
        _ => format!("file {path}: only the second binary has it"),
    })
}

/// The first line that differs, cut to a readable length.
fn text_difference(a: &[u8], b: &[u8]) -> String {
    let at = a.iter().zip(b).take_while(|(x, y)| x == y).count();
    let line = a[..at].iter().filter(|byte| **byte == b'\n').count() + 1;
    let start = a[..at]
        .iter()
        .rposition(|byte| *byte == b'\n')
        .map_or(0, |newline| newline + 1);
    let show = |bytes: &[u8]| first_line(bytes.get(start..).unwrap_or_default());
    format!("line {line}: `{}` and `{}`", show(a), show(b))
}

fn first_line(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes)
        .lines()
        .next()
        .unwrap_or_default()
        .chars()
        .take(200)
        .collect()
}

#[cfg(test)]
mod tests;
