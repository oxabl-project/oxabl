//! The canonical `.df` printer against `prodict/dump_df.p` on a real AVM
//! (#756, opt-in).
//!
//! For each whole-schema fixture of `crates/oxabl_schema/fixtures/print/`, the
//! test loads the fixture into a scratch database, dumps that database with
//! `DUMPDF`, and compares the dump with `print_schema` of the loaded fixture.
//! The comparison is byte for byte except the trailer: its count is the row
//! TR of the plan (what the count counts is not known), so the test prints the
//! trailer as an `EVIDENCE` line and compares the text before it. A line end of
//! `\r\n` (a Windows AVM) is read as `\n`.
//!
//! A fixture that holds a directive that changes a database (`UPDATE`, `DROP`,
//! `RENAME`, `CHANGE`) is a delta, which does not load into an empty database,
//! and is left out and named in the output.
//!
//! Needs `OXABL_OPENEDGE_SCRATCH_CREATE` and `OXABL_OPENEDGE_SCRATCH_COMMAND`
//! (see `schema/mod.rs`). The rows that this settles are PR01 (the layout of
//! each attribute and the order of the objects) and TR01 to TR03 (the trailer).

use std::path::{Path, PathBuf};
use std::time::Duration;

use oxabl::build::config::BuildWorkspace;
use oxabl::build::scratch::ScratchDb;
use oxabl::build::worker::random::build_id;
use oxabl::build::worker::{Cancel, Load, PoolSpec, SchemaDir};
use oxabl_common::Severity;
use oxabl_schema::{LineEnd, PrintOptions, SchemaLoader, print_schema, trailer_count};
use oxabl_workspace::RealFileSystem;

use crate::common::openedge::Target;
use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::{setup, var};

/// Long enough for a load into a new database and its dump.
const TIMEOUT: Duration = Duration::from_secs(600);

/// A delta directive starts a line of a file that does not load into an empty
/// database.
const DELTA_WORDS: [&str; 4] = ["UPDATE ", "DROP ", "RENAME ", "CHANGE "];

/// The most fixtures one run reads. The directory has a handful.
const FIXTURES_MAX: usize = 64;

fn json_list(name: &str) -> Vec<String> {
    serde_json::from_str(&var(name))
        .unwrap_or_else(|error| panic!("{name} is a JSON array of strings: {error}"))
}

fn scratch_workspace(target: &Target) -> Compile {
    let quote = |items: Vec<String>| {
        items
            .iter()
            .map(|item| format!("{item:?}"))
            .collect::<Vec<_>>()
            .join(", ")
    };
    let extra = format!(
        "[build.scratch]\ncreate = [{}]\ncommand = [{}]\n",
        quote(json_list("OXABL_OPENEDGE_SCRATCH_CREATE")),
        quote(json_list("OXABL_OPENEDGE_SCRATCH_COMMAND")),
    );
    compile_workspace_with(
        target,
        Options {
            extra,
            workers: 1,
            ..Options::default()
        },
    )
}

/// The `.df` files of the fixture directory, by name.
fn fixtures() -> Vec<PathBuf> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_schema/fixtures/print");
    let mut files: Vec<PathBuf> = std::fs::read_dir(&dir)
        .unwrap_or_else(|error| panic!("cannot read {}: {error}", dir.display()))
        .filter_map(|entry| entry.ok().map(|entry| entry.path()))
        .filter(|path| path.extension().is_some_and(|ext| ext == "df"))
        .collect();
    files.sort();
    assert!(!files.is_empty(), "{} holds no fixture", dir.display());
    files.truncate(FIXTURES_MAX);
    files
}

fn is_delta(text: &str) -> bool {
    text.lines()
        .any(|line| DELTA_WORDS.iter().any(|word| line.starts_with(word)))
}

/// The text of a dump before its trailer, and the trailer.
fn split_trailer(dump: &str) -> (&str, &str) {
    match dump.rfind("\n.\nPSC\n") {
        Some(at) => dump.split_at(at + 1),
        None => (dump, ""),
    }
}

/// The first line where `printed` and `dumped` differ, for a failure message.
fn first_difference(printed: &str, dumped: &str) -> String {
    let mut printed_lines = printed.split('\n');
    let mut dumped_lines = dumped.split('\n');
    for number in 1.. {
        match (printed_lines.next(), dumped_lines.next()) {
            (Some(a), Some(b)) if a == b => {}
            (None, None) => return "the same lines, a different end".to_string(),
            (a, b) => {
                return format!("line {number}: printed {a:?}, dumped {b:?}");
            }
        }
    }
    unreachable!("the loop returns at the end of the shorter text")
}

/// Loads `text` into a new scratch database and dumps it back.
fn dump_of(
    config: &BuildWorkspace,
    spec: &PoolSpec,
    dir: &SchemaDir,
    name: &str,
    text: &str,
) -> String {
    let scratch = ScratchDb::create(config, &Cancel::new()).expect("a scratch database");
    let (mut pool, _, _) = scratch
        .start_worker(spec, &Cancel::new())
        .expect("a scratch worker connects the one database");
    let worker = &mut pool.workers_mut()[0];
    let ldb = worker.scratch_ldb().expect("a scratch worker").to_string();
    std::fs::write(dir.host_file(&format!("{name}.in.df")), text).unwrap();
    let loaded = worker.load_df(&ldb, &dir.worker_file(&format!("{name}.in.df")), TIMEOUT);
    assert_eq!(loaded, Ok(Load::Loaded), "{name} loads");
    worker
        .dump_df(&ldb, &dir.worker_file(&format!("{name}.out.df")), TIMEOUT)
        .unwrap_or_else(|error| panic!("the dump of {name} failed: {error}"));
    let dump = std::fs::read_to_string(dir.host_file(&format!("{name}.out.df"))).unwrap();
    pool.shutdown();
    dump.replace("\r\n", "\n")
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_printer_writes_what_dump_df_writes() {
    let target = setup();
    let workspace = scratch_workspace(&target);
    let config = BuildWorkspace::open(Some(&workspace.host)).expect("a usable configuration");
    let spec = PoolSpec::from_config(&config, None, build_id()).expect("a worker command");
    let dir = SchemaDir::new(&config.settings.state_dir, &config.settings.root, "print");
    dir.create().expect("the schema directory");

    let mut differences = Vec::new();
    for path in fixtures() {
        let name = path.file_stem().unwrap().to_string_lossy().into_owned();
        let text = std::fs::read_to_string(&path).unwrap();
        if is_delta(&text) {
            eprintln!("EVIDENCE PR01 {name}: a delta, not loaded");
            continue;
        }
        let (schema, diagnostics) = SchemaLoader::load_files_without_metaschema(
            std::slice::from_ref(&path),
            &RealFileSystem,
        );
        assert!(
            diagnostics.iter().all(|d| d.severity != Severity::Error),
            "{name} loads"
        );
        let printed = print_schema(
            &schema,
            &PrintOptions {
                codepage: None,
                line_end: LineEnd::Lf,
            },
        );
        let dump = dump_of(&config, &spec, &dir, &name, &text);
        let (body, trailer) = split_trailer(&dump);
        // pending OpenEdge confirmation (steps TR01 to TR03)
        eprintln!(
            "EVIDENCE TR {name}: trailer {trailer:?}, bytes before it {}, trailer_count {}",
            body.len(),
            trailer_count(body)
        );
        if printed != body {
            differences.push(format!("{name}: {}", first_difference(&printed, body)));
        }
    }
    // pending OpenEdge confirmation (step PR01): a difference is a row of the
    // layout table to correct, never a reason to loosen this comparison.
    assert!(
        differences.is_empty(),
        "the printer and dump_df.p differ:\n{}",
        differences.join("\n")
    );
}
