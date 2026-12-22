//! `oxabl build --check-delta`: a delta `.df` loads into a scratch database
//! and the programs it can affect compile against it, on the fake AVM.
//!
//! The fake keeps no schema model, so a compile error comes from a source that
//! asks for one (`FAKE-FAIL`) and a load error from a `.df` that holds
//! `FAKE-LOAD-ERROR`. What the tests show is which programs are compiled and
//! which files are loaded, in what order, and that nothing stays behind.

use std::fs;
use std::process::Command;

use serde_json::{Value, json};

use crate::common::{Workspace, fake_avm, run, stderr, stdout};

const BASE: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Id\" OF \"customer\" AS integer\n  FORMAT \"9\"\n\nADD FIELD \"Name\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n\nADD TABLE \"item\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Sku\" OF \"item\" AS character\n  FORMAT \"x(8)\"\n\nADD SEQUENCE \"NextCust\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n";

/// Adds a field to `customer`, which every program that names `customer`
/// depends on.
const ADD_FIELD: &str = "ADD FIELD \"Region\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n";

const DROP_FIELD: &str = "DROP FIELD \"Name\" OF \"customer\"\n";

fn quoted(argv: &[String]) -> String {
    argv.iter()
        .map(|arg| format!("{arg:?}"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// A workspace with `schema/base.df`, a delta `delta.df` of `delta`, the
/// programs `sources` (path and text), a scratch database made by the fake,
/// and a worker command that is the fake too.
fn workspace(delta: &str, sources: &[(&str, &str)]) -> Workspace {
    let workspace = Workspace::new(
        "count = 1\nenv = { FAKE_AVM_LOG = \"fake-avm.log\", FAKE_AVM_REQUEST_LOG = \"requests.log\" }\n",
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(&["db"]);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [{ "ldb": "db", "df": BASE }] }),
    );
    let fake = fake_avm().to_string_lossy().into_owned();
    let create = quoted(&[fake.clone(), "--create-db".into(), "{db}".into()]);
    let command = quoted(&[
        fake,
        "{program}".into(),
        "--env".into(),
        "{root}/env.json".into(),
        "--db".into(),
        "{db}".into(),
    ]);
    workspace.write("schema/base.df", BASE);
    workspace.write("delta.df", delta);
    for (path, text) in sources {
        workspace.write(path, text);
    }
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!(
            "{config}\n[workspace.schema]\nfiles = [\"schema/base.df\"]\n\n[build.scratch]\ncreate = [{create}]\ncommand = [{command}]\n"
        ),
    );
    workspace
}

struct Outcome {
    code: Option<i32>,
    out: String,
    err: String,
}

fn check_delta(workspace: &Workspace, args: &[&str]) -> Outcome {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .args(["build", "--check-delta", "delta.df"])
        .args(args);
    let output = run(command);
    Outcome {
        code: output.status.code(),
        out: stdout(&output),
        err: stderr(&output),
    }
}

/// The lines of the fake's log without the process id that starts each one:
/// `view <kind> <unit>` and `load <ldb>`, besides `start` and `exit`.
fn fake_log(workspace: &Workspace) -> Vec<String> {
    fs::read_to_string(workspace.fake_log())
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_once(' ').map(|(_, rest)| rest.to_string()))
        .filter(|line| line.starts_with("view ") || line.starts_with("load "))
        .collect()
}

/// The units that were compiled, sorted.
fn compiled(workspace: &Workspace) -> Vec<String> {
    let mut units: Vec<String> = fake_log(workspace)
        .iter()
        .filter_map(|line| line.strip_prefix("view "))
        .filter_map(|rest| rest.split_whitespace().nth(1).map(str::to_string))
        .collect();
    units.sort();
    units
}

fn requests(workspace: &Workspace) -> Vec<String> {
    fs::read_to_string(workspace.path("requests.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().nth(2).map(str::to_string))
        .collect()
}

/// Nothing of a run is left below the state directory: no scratch database and
/// no `.df` copy.
fn nothing_left(workspace: &Workspace) {
    for directory in ["scratch", "schema"] {
        let path = workspace.path(&format!(".oxabl/build/{directory}"));
        let left: Vec<String> = fs::read_dir(&path)
            .map(|entries| {
                entries
                    .flatten()
                    .map(|entry| entry.file_name().to_string_lossy().into_owned())
                    .filter(|name| !name.ends_with(".lock"))
                    .collect()
            })
            .unwrap_or_default();
        assert!(left.is_empty(), "{directory} keeps {left:?}");
    }
}

const READS_CUSTOMER: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Name.\n";
const READS_ITEM: &str = "FIND FIRST item NO-LOCK.\nDISPLAY item.Sku.\n";

#[test]
fn a_delta_that_loads_and_compiles_is_exit_0_and_the_database_is_removed() {
    let workspace = workspace(
        ADD_FIELD,
        &[("src/a.p", READS_CUSTOMER), ("src/b.p", READS_ITEM)],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .out
            .contains("1 programs compiled against the delta"),
        "{}",
        outcome.out
    );
    let log = fake_log(&workspace);
    assert_eq!(
        log.iter().filter(|line| *line == "load db").count(),
        2,
        "the configured file, then the delta: {log:?}"
    );
    let starts = fs::read_to_string(workspace.fake_log())
        .unwrap()
        .lines()
        .filter(|line| line.ends_with(" start"))
        .count();
    assert_eq!(
        starts, 1,
        "the scratch worker is the only worker of the run"
    );
    nothing_left(&workspace);
}

#[test]
fn the_configured_files_load_before_the_delta_and_the_delta_is_the_last() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    let log = fake_log(&workspace);
    let first_view = log
        .iter()
        .position(|line| line.starts_with("view "))
        .unwrap();
    assert_eq!(
        log[..first_view],
        ["load db", "load db"],
        "both loads come before the first compile: {log:?}"
    );
    nothing_left(&workspace);
}

#[test]
fn a_load_error_is_exit_1_with_the_error_text_and_nothing_compiles() {
    let delta = format!("{ADD_FIELD}  DESCRIPTION \"FAKE-LOAD-ERROR no such area\"\n");
    let workspace = workspace(&delta, &[("src/a.p", READS_CUSTOMER)]);

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.out.contains("delta.df") && outcome.out.contains("no such area"),
        "the report names the file and holds the .e text: {}",
        outcome.out
    );
    assert!(
        compiled(&workspace).is_empty(),
        "no program compiles against a database that did not load"
    );
    assert_eq!(
        fake_log(&workspace),
        ["load db"],
        "the configured file loaded before the delta was refused"
    );
    nothing_left(&workspace);
}

#[test]
fn an_error_in_a_configured_file_stops_before_the_delta_is_loaded() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    workspace.write(
        "schema/base.df",
        &BASE.replace(
            "FORMAT \"9\"",
            "FORMAT \"9\"\n  DESCRIPTION \"FAKE-LOAD-ERROR bad area\"",
        ),
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.out.contains("base.df") && outcome.out.contains("bad area"),
        "{}",
        outcome.out
    );
    assert!(fake_log(&workspace).is_empty(), "the delta was not loaded");
    nothing_left(&workspace);
}

#[test]
fn a_compile_error_after_the_load_is_exit_1_at_its_file_and_line() {
    let broken = "FIND FIRST customer NO-LOCK.\n/* FAKE-FAIL the field is gone */\n";
    let workspace = workspace(DROP_FIELD, &[("src/a.p", broken), ("src/b.p", READS_ITEM)]);

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.out.contains("src/a.p:2:"),
        "the message is at its file and line: {}",
        outcome.out
    );
    assert!(outcome.out.contains("1 with errors"), "{}", outcome.out);
    nothing_left(&workspace);
}

#[test]
fn the_json_report_names_each_root_and_its_messages() {
    let broken = "FIND FIRST customer NO-LOCK.\n/* FAKE-FAIL the field is gone */\n";
    let workspace = workspace(DROP_FIELD, &[("src/a.p", broken)]);

    let outcome = check_delta(&workspace, &["--json"]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    let report: Value = serde_json::from_str(&outcome.out).unwrap();
    assert_eq!(report["ok"], false);
    let roots = report["roots"].as_array().unwrap();
    assert_eq!(roots.len(), 1, "{report}");
    assert_eq!(roots[0]["unit"], "src/a.p");
    assert_eq!(roots[0]["messages"][0]["line"], 2);
    assert_eq!(roots[0]["messages"][0]["severity"], "error");
}

#[test]
fn only_the_programs_that_depend_on_a_changed_name_are_compiled() {
    let workspace = workspace(
        ADD_FIELD,
        &[
            ("src/a.p", READS_CUSTOMER),
            ("src/b.p", READS_ITEM),
            ("src/c.p", "MESSAGE \"none\".\n"),
        ],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/a.p"], "{}", outcome.out);
}

#[test]
fn several_programs_compile_one_after_another_on_the_one_scratch_worker() {
    // The real worker writes the program of a view once, and runs it for every
    // later view of the session: a stage that goes away between two views
    // stops the worker.
    let workspace = workspace(
        ADD_FIELD,
        &[
            ("src/a.p", READS_CUSTOMER),
            ("src/b.p", READS_CUSTOMER),
            ("src/c.p", READS_CUSTOMER),
        ],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(
        compiled(&workspace),
        ["src/a.p", "src/b.p", "src/c.p"],
        "{}",
        outcome.out
    );
}

#[test]
fn a_file_that_oxabl_cannot_read_in_full_is_compiled_too() {
    // A statement that does not parse is recovered from: the file can hide a
    // use of any table, so it is never "not affected". The fake compiler does
    // not read ABL, so it compiles it.
    let hidden = "MESSAGE \"x\".\nFOR EACH.\n";
    let workspace = workspace(
        ADD_FIELD,
        &[
            ("src/a.p", READS_CUSTOMER),
            ("src/b.p", READS_ITEM),
            ("src/hidden.p", hidden),
        ],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(
        compiled(&workspace),
        ["src/a.p", "src/hidden.p"],
        "{}",
        outcome.out
    );
    assert!(
        outcome.out.contains(
            "2 programs compiled against the delta (1 because oxabl could not read them in full)"
        ),
        "{}",
        outcome.out
    );
}

#[test]
fn a_dropped_sequence_compiles_the_program_that_reads_it() {
    let reads = "DISPLAY NEXT-VALUE(NextCust).\n";
    let workspace = workspace(
        "DROP SEQUENCE \"NextCust\"\n",
        &[("src/s.p", reads), ("src/b.p", READS_ITEM)],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/s.p"], "{}", outcome.out);
}

#[test]
fn a_delta_that_changes_nothing_is_still_loaded_and_compiles_nothing() {
    let workspace = workspace(
        "UPDATE FIELD \"Name\" OF \"customer\"\n  FORMAT \"x(8)\"\n",
        &[("src/a.p", READS_CUSTOMER)],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.out.contains("no program is affected"),
        "{}",
        outcome.out
    );
    let log = fake_log(&workspace);
    assert_eq!(
        log,
        ["load db", "load db"],
        "OpenEdge loads the files and the delta; nothing is compiled"
    );
    nothing_left(&workspace);
}

/// Makes `delta.df` one of the configured files, as `[workspace.schema].delta`
/// names it.
fn configure_the_delta(workspace: &Workspace) {
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    let config = config.replace(
        "files = [\"schema/base.df\"]",
        "files = [\"schema/base.df\", \"delta.df\"]\ndelta = \"delta.df\"",
    );
    workspace.write("oxabl.toml", &config);
}

#[test]
fn the_configured_delta_is_loaded_once_after_the_files_before_it() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    configure_the_delta(&workspace);

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        !outcome.err.contains("SCHEMA0011"),
        "the delta is not applied twice in the model: {}",
        outcome.err
    );
    assert_eq!(
        compiled(&workspace),
        ["src/a.p"],
        "the delta adds a field, so the dependents compile: {}",
        outcome.out
    );
    let log = fake_log(&workspace);
    assert_eq!(
        log.iter().filter(|line| *line == "load db").count(),
        2,
        "the file before the delta, then the delta once: {log:?}"
    );
    nothing_left(&workspace);
}

#[test]
fn a_delta_that_repeats_a_definition_of_the_files_is_exit_2_and_starts_no_worker() {
    let workspace = workspace(
        "ADD FIELD \"Name\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n",
        &[("src/a.p", READS_CUSTOMER)],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(outcome.err.contains("SCHEMA0011"), "{}", outcome.err);
    assert!(requests(&workspace).is_empty(), "no worker was started");
    assert!(!workspace.path(".oxabl/build/scratch").exists());
}

/// Names other databases than the `db` of the scratch database.
fn declare(workspace: &Workspace, list: &str) {
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    assert!(config.contains("databases = [\"db\"]"), "{config}");
    workspace.write(
        "oxabl.toml",
        &config.replace("databases = [\"db\"]", &format!("databases = [{list}]")),
    );
}

#[test]
fn a_project_with_more_than_one_database_is_exit_2_and_makes_no_scratch_database() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    declare(&workspace, "\"ledger\", \"stock\"");

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("one database") && outcome.err.contains("ledger, stock"),
        "{}",
        outcome.err
    );
    assert!(requests(&workspace).is_empty(), "no worker was started");
    assert!(!workspace.path(".oxabl/build/scratch").exists());
}

#[test]
fn a_scratch_database_under_another_logical_name_is_exit_2_and_says_to_add_ld() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    declare(&workspace, "\"ledger\"");

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(outcome.err.contains("-ld ledger"), "{}", outcome.err);
    assert!(
        fake_log(&workspace).is_empty(),
        "nothing is loaded or compiled: {:?}",
        fake_log(&workspace)
    );
    nothing_left(&workspace);
}

#[test]
fn a_load_waits_while_another_run_loads_under_the_same_name() {
    use oxabl_common::lock::{LockOutcome, try_acquire_file};
    use std::process::Stdio;
    use std::time::Duration;

    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    // Another run is in the middle of a load: `<ldb>.e` is its to read.
    let LockOutcome::Held(other_run) =
        try_acquire_file(&workspace.path(".oxabl/build/scratch"), "load-db.lock")
    else {
        panic!("the lock of the other run");
    };
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .args(["build", "--check-delta", "delta.df"])
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let child = command.spawn().expect("oxabl starts");

    std::thread::sleep(Duration::from_millis(1500));
    assert!(
        fake_log(&workspace).is_empty(),
        "no load while the other run holds the lock: {:?}",
        fake_log(&workspace)
    );
    drop(other_run);
    let output = child.wait_with_output().expect("oxabl ends");

    assert_eq!(output.status.code(), Some(0), "{}", stderr(&output));
    let loads = fake_log(&workspace)
        .iter()
        .filter(|line| *line == "load db")
        .count();
    assert_eq!(loads, 2, "the loads go ahead once the lock is free");
    nothing_left(&workspace);
}

#[test]
fn a_delta_the_model_cannot_apply_is_exit_2_and_makes_no_database() {
    let workspace = workspace(
        "DROP FIELD \"NoSuch\" OF \"customer\"\n",
        &[("src/a.p", READS_CUSTOMER)],
    );

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(requests(&workspace).is_empty(), "no worker was started");
    assert!(!workspace.path(".oxabl/build/scratch").exists());
}

#[test]
fn a_workspace_with_no_scratch_command_is_exit_2_and_says_what_to_set() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    let without = config.split("\n[build.scratch]").next().unwrap();
    workspace.write("oxabl.toml", without);

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("[build.scratch].create"),
        "{}",
        outcome.err
    );
    assert!(compiled(&workspace).is_empty());
}

#[test]
fn the_directory_of_an_earlier_run_is_listed_and_removed_by_name() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    let stale = workspace.path(".oxabl/build/scratch/0123456789abcdef");
    fs::create_dir_all(&stale).unwrap();
    fs::write(stale.join("db.db"), b"").unwrap();

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("0123456789abcdef"),
        "the run says which directory it removed: {}",
        outcome.err
    );
    assert!(!stale.exists());
    nothing_left(&workspace);
}

#[test]
fn a_delta_that_affects_more_programs_than_one_run_compiles_is_exit_2() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);
    for number in 0..2_000 {
        workspace.write(&format!("src/many/p{number}.p"), READS_CUSTOMER);
    }

    let outcome = check_delta(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}", outcome.err);
    assert!(outcome.err.contains("narrow the delta"), "{}", outcome.err);
    assert!(requests(&workspace).is_empty(), "no worker was started");
}

/// The tables `acct` and `wzb` and the sequence `seqab` of `dba`.
const DBA: &str = "ADD TABLE \"acct\"\n  AREA \"Schema Area\"\n\nADD FIELD \"k\" OF \"acct\" AS integer\n  FORMAT \"9\"\n\nADD TABLE \"wzb\"\n  AREA \"Schema Area\"\n\nADD FIELD \"k\" OF \"wzb\" AS integer\n  FORMAT \"9\"\n\nADD SEQUENCE \"seqab\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n";
/// The tables `acct`, with other fields, and `wzc` of `dbb`.
const DBB: &str = "ADD TABLE \"acct\"\n  AREA \"Schema Area\"\n\nADD FIELD \"kb\" OF \"acct\" AS integer\n  FORMAT \"9\"\n\nADD TABLE \"wzc\"\n  AREA \"Schema Area\"\n\nADD FIELD \"k\" OF \"wzc\" AS integer\n  FORMAT \"9\"\n";

const READS_DBA: &str = "FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.k.\n";
const READS_DBB_KB: &str =
    "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.kb.\n/* FAKE-FAIL no field kb */\n";

const BOTH: &str = r#""--db", "{db:dba}", "--ld", "dba", "--db", "{db:dbb}", "--ld", "dbb""#;

/// A project of the databases `dba` and `dbb`, with the file of each, and a
/// scratch command that connects both.
fn two_databases(sources: &[(&str, &str)]) -> Workspace {
    let workspace = Workspace::new(
        "count = 1\nenv = { FAKE_AVM_LOG = \"fake-avm.log\", FAKE_AVM_REQUEST_LOG = \"requests.log\" }\n",
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(&["dba", "dbb"]);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [{ "ldb": "dba", "df": DBA }, { "ldb": "dbb", "df": DBB }] }),
    );
    let fake = fake_avm().to_string_lossy().into_owned();
    let create = quoted(&[fake.clone(), "--create-db".into(), "{db}".into()]);
    let command = quoted(&[
        fake,
        "{program}".into(),
        "--env".into(),
        "{root}/env.json".into(),
    ]);
    workspace.write("schema/dba.df", DBA);
    workspace.write("schema/dbb.df", DBB);
    for (path, text) in sources {
        workspace.write(path, text);
    }
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!(
            "{config}\n[workspace.schema]\nfiles = [\"schema/dba.df\", \"schema/dbb.df\"]\n\n[build.scratch]\ncreate = [{create}]\ncommand = [{command}, {BOTH}]\n"
        ),
    );
    workspace
}

fn replace_config(workspace: &Workspace, from: &str, to: &str) {
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    assert!(config.contains(from), "{config}");
    workspace.write("oxabl.toml", &config.replace(from, to));
}

/// `--check-delta <delta>` of a project whose files divide into databases.
fn check_by_database(workspace: &Workspace, delta: &str, args: &[&str]) -> Outcome {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .env("OXABL_TEST_MULTI_DATABASE", "1")
        .args(["build", "--check-delta", delta])
        .args(args);
    let output = run(command);
    Outcome {
        code: output.status.code(),
        out: stdout(&output),
        err: stderr(&output),
    }
}

/// The databases of the loads, in order.
fn loads(workspace: &Workspace) -> Vec<String> {
    fake_log(workspace)
        .iter()
        .filter_map(|line| line.strip_prefix("load ").map(str::to_string))
        .collect()
}

#[test]
fn a_dropped_field_of_one_database_compiles_the_programs_that_read_it() {
    let workspace = two_databases(&[("src/a.p", READS_DBA), ("src/b.p", READS_DBB_KB)]);
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/b.p"], "{}", outcome.out);
    assert!(outcome.out.contains("1 with errors"), "{}", outcome.out);
    assert_eq!(
        loads(&workspace),
        ["dba", "dbb", "dbb"],
        "each file in its database, in the order of `databases`"
    );
    nothing_left(&workspace);
}

#[test]
fn a_delta_of_the_first_database_loads_into_it_alone() {
    let workspace = two_databases(&[("src/a.p", READS_DBA), ("src/b.p", READS_DBB_KB)]);
    workspace.write("changes.df", "DROP FIELD \"k\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "changes.df", &["--database", "DBA"]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/a.p"], "{}", outcome.out);
    assert_eq!(loads(&workspace), ["dba", "dba", "dbb"]);
    nothing_left(&workspace);
}

#[test]
fn a_sequence_that_a_second_database_gains_compiles_the_programs_that_use_the_name() {
    let next = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = NEXT-VALUE(seqab).\n/* FAKE-FAIL seqab is ambiguous */\n";
    let workspace = two_databases(&[("src/a.p", next), ("src/b.p", READS_DBA)]);
    workspace.write(
        "dbb.df",
        "ADD SEQUENCE \"seqab\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n",
    );

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/a.p"], "{}", outcome.out);
}

#[test]
fn a_dropped_table_compiles_the_program_whose_abbreviation_now_means_another_database() {
    let abbreviated = "FIND FIRST wz NO-LOCK.\n/* FAKE-FAIL wz changed */\n";
    let workspace = two_databases(&[("src/a.p", abbreviated), ("src/b.p", READS_DBA)]);
    workspace.write("dba.df", "DROP TABLE \"wzb\"\n");

    let outcome = check_by_database(&workspace, "dba.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/a.p"], "{}", outcome.out);
}

#[test]
fn a_shared_schema_file_loads_into_each_of_its_databases() {
    let workspace = two_databases(&[("src/a.p", READS_DBA)]);
    workspace.write(
        "schema/common.df",
        "ADD TABLE \"code\"\n  AREA \"Schema Area\"\n",
    );
    replace_config(
        &workspace,
        "\"schema/dbb.df\"]",
        "\"schema/dbb.df\", \"schema/common.df\"]\n\n[workspace.schema.database]\n\"schema/common.df\" = [\"dba\", \"dbb\"]",
    );
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert_eq!(loads(&workspace), ["dba", "dba", "dbb", "dbb", "dbb"]);
    nothing_left(&workspace);
}

#[test]
fn the_configured_delta_of_a_database_is_the_last_of_its_files() {
    let workspace = two_databases(&[("src/a.p", READS_DBB_KB)]);
    // Listed first, so the model and the load both need it moved after dbb.df.
    workspace.write(
        "schema/changes.df",
        "ADD FIELD \"extra\" OF \"acct\" AS integer\n  FORMAT \"9\"\n",
    );
    replace_config(
        &workspace,
        "files = [",
        "delta = \"schema/changes.df\"\nfiles = [\"schema/changes.df\", ",
    );
    replace_config(
        &workspace,
        "[build.scratch]",
        "[workspace.schema.database]\n\"schema/changes.df\" = \"dbb\"\n\n[build.scratch]",
    );
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(loads(&workspace), ["dba", "dbb", "dbb", "dbb"]);
}

#[test]
fn a_use_under_a_qualifier_that_is_not_known_is_compiled_for_the_compiler_to_decide() {
    let unknown = "FIND FIRST xx.acct NO-LOCK.\n/* FAKE-FAIL no database xx */\n";
    let workspace = two_databases(&[("src/a.p", unknown), ("src/b.p", READS_DBA)]);
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(compiled(&workspace), ["src/a.p"], "{}", outcome.out);
}

#[test]
fn a_delta_that_two_databases_share_changes_both() {
    let in_dba = "FIND FIRST dba.code NO-LOCK.\n/* FAKE-FAIL dba.code is new */\n";
    let in_dbb = "FIND FIRST dbb.code NO-LOCK.\n/* FAKE-FAIL dbb.code is new */\n";
    let workspace = two_databases(&[("src/a.p", in_dba), ("src/b.p", in_dbb)]);
    workspace.write(
        "schema/both.df",
        "ADD TABLE \"code\"\n  AREA \"Schema Area\"\n",
    );
    replace_config(
        &workspace,
        "\"schema/dbb.df\"]",
        "\"schema/dbb.df\", \"schema/both.df\"]\n\n[workspace.schema.database]\n\"schema/both.df\" = [\"dba\", \"dbb\"]",
    );

    let outcome = check_by_database(&workspace, "schema/both.df", &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert_eq!(
        compiled(&workspace),
        ["src/a.p", "src/b.p"],
        "{}",
        outcome.out
    );
    assert_eq!(loads(&workspace), ["dba", "dba", "dbb", "dbb"]);
    nothing_left(&workspace);
}

#[test]
fn a_load_that_fails_names_the_database() {
    let workspace = two_databases(&[("src/a.p", READS_DBB_KB)]);
    workspace.write(
        "dbb.df",
        "DROP FIELD \"kb\" OF \"acct\"\n/* FAKE-LOAD-ERROR no such area */\n",
    );

    let outcome = check_by_database(&workspace, "dbb.df", &["--json"]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    let report: Value = serde_json::from_str(&outcome.out).unwrap();
    assert_eq!(report["load"]["database"], "dbb", "{report}");
    nothing_left(&workspace);
}

#[test]
fn a_listed_database_with_no_file_is_refused() {
    let workspace = two_databases(&[("src/a.p", READS_DBA)]);
    replace_config(
        &workspace,
        "[\"dba\", \"dbb\"]",
        "[\"dba\", \"dbb\", \"audit\"]",
    );
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains(
            "--check-delta needs a schema file for each database of [workspace.preprocessor] databases: audit has none"
        ),
        "{}",
        outcome.err
    );
    assert!(requests(&workspace).is_empty(), "no worker starts");
}

#[test]
fn a_delta_of_an_unknown_database_needs_database_and_it_must_agree() {
    let workspace = two_databases(&[("src/a.p", READS_DBA)]);
    workspace.write("changes.df", "DROP FIELD \"kb\" OF \"acct\"\n");
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    for (delta, args, message) in [
        ("changes.df", &[][..], "name it with --database <ldb>"),
        (
            "changes.df",
            &["--database", "audit"][..],
            "no such database",
        ),
        ("dbb.df", &["--database", "dba"][..], "does not agree"),
        (
            "schema/dbb.df",
            &["--database", "dba"][..],
            "does not agree",
        ),
    ] {
        let outcome = check_by_database(&workspace, delta, args);
        assert_eq!(outcome.code, Some(2), "{delta} {args:?}: {}", outcome.err);
        assert!(
            outcome.err.contains(message),
            "{delta} {args:?}: {}",
            outcome.err
        );
    }
    assert!(requests(&workspace).is_empty(), "no worker starts");
}

#[test]
fn database_is_refused_for_a_project_of_one_database() {
    let workspace = workspace(ADD_FIELD, &[("src/a.p", READS_CUSTOMER)]);

    let outcome = check_delta(&workspace, &["--database", "db"]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("do not divide into databases"),
        "{}",
        outcome.err
    );
}

#[test]
fn a_scratch_command_that_connects_the_databases_in_another_order_is_refused() {
    let workspace = two_databases(&[("src/a.p", READS_DBB_KB)]);
    let reversed = r#""--db", "{db:dbb}", "--ld", "dbb", "--db", "{db:dba}", "--ld", "dba""#;
    replace_config(&workspace, BOTH, reversed);
    workspace.write("dbb.df", "DROP FIELD \"kb\" OF \"acct\"\n");

    let outcome = check_by_database(&workspace, "dbb.df", &[]);

    assert_ne!(outcome.code, Some(0), "{}", outcome.out);
    assert!(
        outcome.err.contains("is not a scratch worker"),
        "{}",
        outcome.err
    );
    assert!(loads(&workspace).is_empty(), "nothing is loaded");
}
