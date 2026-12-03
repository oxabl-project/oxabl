//! `builtin-reflect`: run the reflection program on an OpenEdge installation, check its dump and
//! import it into the catalog (`docs/design/builtin-catalog.md`, "The reflection").
//!
//! The runtime is the only source of the facts, so the result is checked in. The command needs
//! an installation with a licence that permits `_progres`, on this machine (`DLC`) or behind a
//! prefix (`OXABL_OPENEDGE_EXEC`, `OXABL_OPENEDGE_SCRATCH`, `OXABL_OPENEDGE_DLC`).

mod libraries;
mod runner;

use crate::{builtin_catalog, builtin_class_table, progress_docs};
use runner::{DUMP_FILE, Environment, LIST_FILE, PROGRAM_FILE, Setup, Workdir};
use std::fs;
use std::path::{Path, PathBuf};

/// The reflection program. It travels with the command, so a run needs no copy of the repository.
const PROGRAM: &str = include_str!("../resources/dump-builtin-classes.p");

const MAX_NAMES: usize = 10_000;
const MAX_NAME_PARAMS: usize = 8;

struct Options {
    dump: Option<PathBuf>,
    dump_only: bool,
    out: PathBuf,
}

pub fn run_builtin_reflect(args: &[String]) -> Result<(), String> {
    let options = parse_args(args)?;
    let crawl = progress_docs::workspace_root().join(builtin_class_table::JSON_PATH);
    let names = crawl_names(&crawl)?;
    let setup = runner::setup(&Environment::from_process())?;
    let dump = reflect(&setup, &names)?;
    if let Some(path) = &options.dump {
        keep(path, &dump)?;
    }
    if options.dump_only {
        return Ok(());
    }
    let label = match &options.dump {
        Some(path) => path.display().to_string(),
        None => "the dump of the runtime".to_string(),
    };
    builtin_catalog::import(&dump, &label, &options.out)
}

fn parse_args(args: &[String]) -> Result<Options, String> {
    let current = std::env::current_dir().map_err(|e| format!("the current directory: {e}"))?;
    let mut dump = None;
    let mut dump_only = false;
    let mut out = progress_docs::workspace_root().join(builtin_catalog::CATALOG_PATH);
    let mut words = args.iter();
    while let Some(word) = words.next() {
        match word.as_str() {
            "--dump" => {
                let value = words.next().ok_or("`--dump` needs a file")?;
                dump = Some(current.join(value));
            }
            "--dump-only" => dump_only = true,
            "--out" => {
                let value = words.next().ok_or("`--out` needs a file")?;
                out = current.join(value);
            }
            other => return Err(format!("unknown argument `{other}`")),
        }
    }
    if dump_only && dump.is_none() {
        return Err("`--dump-only` needs `--dump FILE`".to_string());
    }
    Ok(Options {
        dump,
        dump_only,
        out,
    })
}

/// The names of the documented types, from the crawl.
fn crawl_names(path: &Path) -> Result<Vec<String>, String> {
    let index = builtin_class_table::read_index(path)?;
    if index.types.is_empty() {
        return Err("the crawl lists no type".to_string());
    }
    if index.types.len() > MAX_NAMES {
        return Err(format!("the crawl lists more than {MAX_NAMES} types"));
    }
    if let Some(bad) = index.types.keys().find(|name| !is_type_name(name)) {
        return Err(format!("a type name has an unexpected form: {bad}"));
    }
    Ok(index.types.into_keys().collect())
}

/// A dotted name, with the type parameters of a generic type: `Progress.Collections.HashMap<K,V>`.
/// No other character may reach the list file of the program.
fn is_type_name(name: &str) -> bool {
    let word = |text: &str| {
        !text.is_empty()
            && text
                .chars()
                .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '.' | '-'))
    };
    match name.split_once('<') {
        None => word(name),
        Some((base, rest)) => match rest.strip_suffix('>') {
            Some(params) => {
                let count = params.split(',').count();
                word(base) && count <= MAX_NAME_PARAMS && params.split(',').all(word)
            }
            None => false,
        },
    }
}

/// Run the program on the installation and give the checked dump. The work directory is gone
/// when the function returns, also on an error.
fn reflect(setup: &Setup, names: &[String]) -> Result<String, String> {
    let runner = &setup.runner;
    let dlc = setup.installation.dlc.as_str();
    let propath = libraries::propath(runner, dlc)?;
    let work = Workdir::create(runner, &setup.installation.scratch)?;
    work.put(PROGRAM_FILE, PROGRAM.as_bytes())?;
    work.put(LIST_FILE, format!("{}\n", names.join("\n")).as_bytes())?;
    let (list, dump) = (work.file(LIST_FILE), work.file(DUMP_FILE));
    let (procfg, promsgs, protermcap) = (
        format!("{dlc}/progress.cfg"),
        format!("{dlc}/promsgs"),
        format!("{dlc}/protermcap"),
    );
    let env = [
        ("DLC", dlc),
        ("PROPATH", propath.as_str()),
        ("PROCFG", procfg.as_str()),
        ("PROMSGS", promsgs.as_str()),
        ("PROTERMCAP", protermcap.as_str()),
        ("OXABL_REFLECT_LIST", list.as_str()),
        ("OXABL_REFLECT_OUT", dump.as_str()),
    ];
    let client = format!("{dlc}/bin/_progres");
    let program = work.file(PROGRAM_FILE);
    // `QUIT` has no exit code: a failed program writes no END line and removes its dump. The
    // checks of the dump below are the real gate.
    let output = runner.run(
        work.root(),
        &env,
        &[client.as_str(), "-b", "-p", program.as_str()],
        None,
    )?;
    let log = log_of(&output);
    if !output.status.success() {
        return Err(format!(
            "the batch client exited with status {}{log}",
            output.status
        ));
    }
    let bytes = work
        .get(DUMP_FILE)
        .map_err(|e| format!("the program wrote no dump ({e}){log}"))?;
    let text = String::from_utf8(bytes).map_err(|_| format!("the dump is not UTF-8{log}"))?;
    builtin_catalog::check_dump(&text).map_err(|e| format!("{e}{log}"))?;
    Ok(text)
}

/// What the batch client printed, for a message.
fn log_of(output: &std::process::Output) -> String {
    let mut bytes = output.stdout.clone();
    bytes.extend_from_slice(&output.stderr);
    runner::shown(&bytes)
}

/// Write the dump to `path`, through a temporary file and a rename.
fn keep(path: &Path, dump: &str) -> Result<(), String> {
    let mut partial = path.as_os_str().to_owned();
    partial.push(format!(".partial.{}", std::process::id()));
    let partial = PathBuf::from(partial);
    fs::write(&partial, dump).map_err(|e| format!("writing {}: {e}", partial.display()))?;
    fs::rename(&partial, path).map_err(|e| format!("writing {}: {e}", path.display()))?;
    let end = dump.lines().last().unwrap_or("").replace('\t', " ");
    eprintln!("wrote {} ({end})", path.display());
    Ok(())
}
