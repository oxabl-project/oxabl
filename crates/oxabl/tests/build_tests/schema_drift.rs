//! `oxabl build --schema-drift`: the databases that a worker connects compared
//! with the `.df` files of `[workspace.schema]`, against the fake AVM.
//!
//! The fake dumps the text that its environment file gives each database. The
//! configured files are written beside it, so each test states both sides.

use std::fs;
use std::process::Command;

use serde_json::{Value, json};

use crate::common::{Workspace, run, stderr, stdout};

const LEDGER: &str = "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Id\" OF \"customer\" AS integer\n  FORMAT \"9\"\n";
const STOCK: &str = "ADD TABLE \"item\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Sku\" OF \"item\" AS character\n  FORMAT \"x(8)\"\n";

/// A workspace whose databases `ledger` and `stock` dump `dumps`, and whose
/// `[workspace.schema]` files are `configured` (name and text).
fn workspace(dumps: [&str; 2], configured: &[(&str, &str)]) -> Workspace {
    let workspace = Workspace::new(
        "count = 1\nenv = { FAKE_AVM_REQUEST_LOG = \"requests.log\" }\n",
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(&["ledger", "stock"]);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": dumps[0] },
            { "ldb": "stock", "df": dumps[1] },
        ] }),
    );
    configure(&workspace, configured);
    workspace
}

/// Adds `[workspace.schema]` with these files to the configuration.
fn configure(workspace: &Workspace, configured: &[(&str, &str)]) {
    if configured.is_empty() {
        return;
    }
    let mut names = Vec::new();
    for (name, text) in configured {
        workspace.write(&format!("schema/{name}"), text);
        names.push(format!("\"schema/{name}\""));
    }
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!(
            "{config}\n[workspace.schema]\nfiles = [{}]\n",
            names.join(", ")
        ),
    );
}

fn command(workspace: &Workspace, args: &[&str]) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .args(["build", "--schema-drift"])
        .args(args);
    command
}

struct Outcome {
    code: Option<i32>,
    out: String,
    err: String,
}

fn drift(workspace: &Workspace, args: &[&str]) -> Outcome {
    let output = run(command(workspace, args));
    Outcome {
        code: output.status.code(),
        out: stdout(&output),
        err: stderr(&output),
    }
}

fn requests(workspace: &Workspace) -> Vec<String> {
    fs::read_to_string(workspace.path("requests.log"))
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_whitespace().nth(2).map(str::to_string))
        .collect()
}

fn json_of(outcome: &Outcome) -> Value {
    serde_json::from_str(&outcome.out).unwrap_or_else(|e| panic!("{e}: {}", outcome.out))
}

#[test]
fn databases_that_match_the_configured_files_are_no_drift() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}", outcome.err);
    assert!(outcome.out.contains("are the same"), "{}", outcome.out);
    let sent = requests(&workspace);
    assert_eq!(
        sent.iter().filter(|r| *r == "DUMPDF").count(),
        2,
        "one dump for each database: {sent:?}"
    );
    assert!(
        !sent.iter().any(|r| r == "LOADDF" || r == "SCRATCH"),
        "a comparison loads nothing: {sent:?}"
    );
    let state = workspace.path(".oxabl/build/schema");
    assert!(
        fs::read_dir(&state).is_ok_and(|mut left| left.next().is_none()),
        "the dumps of the run are removed"
    );
}

#[test]
fn the_union_of_the_dumps_is_compared_with_the_union_of_the_files() {
    // One file holds both databases' tables, and the order of the dumps does
    // not have to be the order of the files.
    let both = format!("{STOCK}{LEDGER}");
    let workspace = workspace([LEDGER, STOCK], &[("all.df", &both)]);

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
}

#[test]
fn a_difference_in_a_logical_attribute_is_drift_with_its_line_and_database() {
    let configured = LEDGER.replace("FORMAT \"9\"", "FORMAT \"99\"");
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", &configured), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}", outcome.err);
    assert!(
        outcome
            .out
            .contains("~ field customer.Id: FORMAT \"99\" -> \"9\"\n"),
        "{}",
        outcome.out
    );
    assert!(
        outcome.out.contains("  table customer: ledger"),
        "the table is named with its database: {}",
        outcome.out
    );
    assert!(
        !outcome.out.contains("item"),
        "the table that matches is not listed: {}",
        outcome.out
    );
}

#[test]
fn a_table_that_only_one_side_has_is_added_or_removed() {
    let dumped = format!("{STOCK}ADD TABLE \"extra\"\n  AREA \"Schema Area\"\n");
    let configured = format!("{LEDGER}ADD TABLE \"legacy\"\n  AREA \"Schema Area\"\n");
    let workspace = workspace([LEDGER, &dumped], &[("a.df", &configured), ("b.df", STOCK)]);

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}", outcome.err);
    assert!(outcome.out.contains("+ table extra\n"), "{}", outcome.out);
    assert!(outcome.out.contains("- table legacy\n"), "{}", outcome.out);
    assert!(
        outcome.out.contains("  table extra: stock\n"),
        "{}",
        outcome.out
    );
    assert!(
        outcome
            .out
            .contains("  table legacy: configured files only\n"),
        "an object that no database has says so: {}",
        outcome.out
    );
}

#[test]
fn a_hidden_table_is_not_drift_because_a_dump_of_all_tables_leaves_it_out() {
    // `dump_df.p ("ALL", ...)` writes no hidden table (step PR), so a hidden
    // table of the configured files is not a table that the database lost.
    let hidden = "ADD TABLE \"secret\"\n  AREA \"Schema Area\"\n  HIDDEN\n";
    let configured = format!("{LEDGER}{hidden}");
    let first = workspace([LEDGER, STOCK], &[("a.df", &configured), ("b.df", STOCK)]);

    let outcome = drift(&first, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .err
            .contains("the hidden table `secret` is not compared"),
        "{}",
        outcome.err
    );
    // Control: the same table with no `HIDDEN` is a table the database lacks.
    let plain = format!("{LEDGER}{}", hidden.replace("  HIDDEN\n", ""));
    let control = workspace([LEDGER, STOCK], &[("a.df", &plain), ("b.df", STOCK)]);
    let outcome = drift(&control, &[]);
    assert_eq!(outcome.code, Some(1), "{}", outcome.err);
    assert!(outcome.out.contains("- table secret\n"), "{}", outcome.out);
}

#[test]
fn the_sequences_of_a_dump_with_no_table_are_not_compared_when_a_table_is_hidden() {
    // A database whose only tables are hidden dumps no table and no sequence.
    let configured = "ADD SEQUENCE \"NextId\"\n  INITIAL 0\n\nADD TABLE \"secret\"\n  HIDDEN\n";
    let first = workspace(["", ""], &[("a.df", configured)]);

    let outcome = drift(&first, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .err
            .contains("the sequence `NextId` is not compared"),
        "{}",
        outcome.err
    );
    // Control: a dump that holds a table says what it has, so the sequence that
    // it lacks is a difference.
    let configured = format!("{LEDGER}{configured}");
    let control = workspace([LEDGER, ""], &[("a.df", &configured)]);
    let outcome = drift(&control, &[]);
    assert_eq!(outcome.code, Some(1), "{}", outcome.err);
    assert!(
        outcome.out.contains("- sequence NextId\n"),
        "{}",
        outcome.out
    );
}

#[test]
fn a_difference_in_area_alone_is_drift_only_with_physical() {
    let configured = LEDGER.replace("Schema Area", "Customer Area");
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", &configured), ("stock.df", STOCK)],
    );

    let logical = drift(&workspace, &[]);
    let physical = drift(&workspace, &["--physical"]);

    assert_eq!(logical.code, Some(0), "{}{}", logical.out, logical.err);
    assert_eq!(physical.code, Some(1), "{}", physical.err);
    assert!(
        physical
            .out
            .contains("~ table customer: AREA \"Customer Area\" -> \"Schema Area\" (physical)\n"),
        "{}",
        physical.out
    );
}

#[test]
fn physical_without_schema_drift_is_a_usage_error() {
    let workspace = workspace([LEDGER, STOCK], &[("ledger.df", LEDGER)]);

    let output = run({
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .current_dir(workspace.root())
            .args(["build", "--physical"]);
        command
    });

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(requests(&workspace).is_empty(), "no worker started");
}

#[test]
fn schema_drift_does_not_combine_with_the_other_modes() {
    let workspace = workspace([LEDGER, STOCK], &[("ledger.df", LEDGER)]);

    for other in ["--plan", "--probe", "--print-config", "--check-syntax"] {
        let output = run(command(&workspace, &[other]));
        assert_eq!(
            output.status.code(),
            Some(2),
            "{other}: {}",
            stderr(&output)
        );
    }
    assert!(requests(&workspace).is_empty(), "no worker started");
}

#[test]
fn no_configured_schema_file_is_a_configuration_error_and_starts_no_worker() {
    let workspace = workspace([LEDGER, STOCK], &[]);

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}", outcome.out);
    assert!(
        outcome.err.contains("[workspace.schema]"),
        "the message names the key: {}",
        outcome.err
    );
    assert!(requests(&workspace).is_empty(), "no worker was started");
}

#[test]
fn a_configured_file_that_does_not_load_whole_is_a_configuration_error() {
    let workspace = workspace([LEDGER, STOCK], &[("ledger.df", LEDGER)]);
    configure(&workspace, &[]);
    let missing = fs::read_to_string(workspace.path("oxabl.toml"))
        .unwrap()
        .replace("schema/ledger.df", "schema/absent.df");
    workspace.write("oxabl.toml", &missing);

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("did not load whole"),
        "{}",
        outcome.err
    );
    assert!(
        !requests(&workspace).iter().any(|r| r == "DUMPDF"),
        "nothing is dumped for a comparison that cannot be made"
    );
}

#[test]
fn a_directive_that_the_loader_does_not_apply_can_hide_drift_and_stops_the_comparison() {
    let hidden = format!("{LEDGER}CHANGE TABLE \"customer\" TO \"client\"\n");
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", &hidden), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("SCHEMA0020"),
        "the loader's warning is shown: {}",
        outcome.err
    );
    // Control: the same file without the directive compares and matches.
    let control = self::workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );
    assert_eq!(drift(&control, &[]).code, Some(0));
}

#[test]
fn a_dump_that_the_worker_cannot_make_is_a_failure_of_the_workers() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": LEDGER },
            { "ldb": "stock", "dump_error": "the dictionary is locked" },
        ] }),
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(3), "{}", outcome.out);
    assert!(
        outcome.err.contains("stock") && outcome.err.contains("the dictionary is locked"),
        "the message names the database and the reason: {}",
        outcome.err
    );
    assert!(outcome.out.is_empty(), "no report from a partial dump");
}

/// On Windows a file that the AVM holds open cannot be removed, so the schema
/// directory of a failed run goes only after the worker has quit.
#[test]
fn the_schema_directory_of_a_failed_dump_is_removed_after_the_worker_quits() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": LEDGER },
            { "ldb": "stock", "dump_error": "the dictionary is locked" },
        ] }),
    );
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace(
            "FAKE_AVM_REQUEST_LOG = \"requests.log\"",
            "FAKE_AVM_REQUEST_LOG = \"requests.log\", FAKE_AVM_LOG = \"fake-avm.log\"",
        ),
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(3), "{}", outcome.err);
    let log = fs::read_to_string(workspace.fake_log()).unwrap_or_default();
    assert!(
        log.contains("quit schema-dir present"),
        "the worker quits while its dump directory is still there: {log}"
    );
    let state = workspace.path(".oxabl/build/schema");
    assert!(
        fs::read_dir(&state).is_ok_and(|mut left| left.next().is_none()),
        "the directory of the failed run is removed"
    );
}

#[test]
fn a_worker_that_ends_during_a_dump_is_a_failure_of_the_workers() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &config.replace(
            "FAKE_AVM_REQUEST_LOG = \"requests.log\"",
            "FAKE_AVM_REQUEST_LOG = \"requests.log\", FAKE_AVM_EXIT_ON_DF = \"1\"",
        ),
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(3), "{}", outcome.out);
    assert!(outcome.err.contains("ledger"), "{}", outcome.err);
}

#[test]
fn a_dump_that_does_not_load_is_not_compared() {
    let workspace = workspace(
        [LEDGER, "ADD FIELD \"x\" OF \"nosuch\" AS integer\n"],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(3), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("did not load whole"),
        "{}",
        outcome.err
    );
}

#[test]
fn a_worker_that_connects_no_database_has_nothing_to_compare() {
    let workspace = Workspace::new(
        "count = 1\nenv = { FAKE_AVM_REQUEST_LOG = \"requests.log\" }\n",
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(&[]);
    workspace.env_file("env.json", &json!({ "databases": [] }));
    configure(&workspace, &[("ledger.df", LEDGER)]);

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome.err.contains("connects no database"),
        "{}",
        outcome.err
    );
}

#[test]
fn a_table_in_two_databases_is_not_compared_and_is_exit_2_naming_both() {
    let workspace = workspace(
        [LEDGER, LEDGER],
        &[("ledger.df", &LEDGER.replace("\"9\"", "\"99\""))],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .err
            .contains("table customer is in the databases ledger, stock"),
        "{}",
        outcome.err
    );
    assert!(
        outcome.out.is_empty(),
        "no comparison is printed: {}",
        outcome.out
    );
}

#[test]
fn drift_in_the_first_of_two_databases_with_a_table_of_one_name_is_not_hidden() {
    // `one` has drifted (a field `Other` and no `Code`), `two` has not. A union
    // keeps only the last `config`, so it would match the configured `two.df`.
    let one_dump = "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Other\" OF \"config\" AS character\n  FORMAT \"x(8)\"\n";
    let one_df = "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Code\" OF \"config\" AS character\n  FORMAT \"x(8)\"\n";
    let two_df = "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Key\" OF \"config\" AS integer\n  FORMAT \"9\"\n";
    let workspace = workspace(
        [one_dump, two_df],
        &[("one.df", one_df), ("two.df", two_df)],
    );

    let outcome = drift(&workspace, &[]);

    assert_ne!(
        outcome.code,
        Some(0),
        "a drifted database must not pass: {}{}",
        outcome.out,
        outcome.err
    );
    assert!(!outcome.out.contains("are the same"), "{}", outcome.out);
}

/// A command in a project whose files divide into databases.
fn drift_by_database(workspace: &Workspace, args: &[&str]) -> Outcome {
    let mut command = command(workspace, args);
    command.env("OXABL_TEST_MULTI_DATABASE", "1");
    let output = run(command);
    Outcome {
        code: output.status.code(),
        out: stdout(&output),
        err: stderr(&output),
    }
}

/// `LEDGER` with another format of `customer.Id`, so a second database can
/// hold a table of the same name that is not the same table.
fn wide_ledger() -> String {
    LEDGER.replace("FORMAT \"9\"", "FORMAT \"99\"")
}

#[test]
fn each_database_is_compared_with_its_own_files_so_one_name_in_two_is_no_refusal() {
    let wide = wide_ledger();
    let workspace = workspace(
        [LEDGER, &wide],
        &[("ledger.df", LEDGER), ("stock.df", &wide)],
    );

    let outcome = drift_by_database(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(outcome.out.contains("are the same"), "{}", outcome.out);
}

#[test]
fn a_difference_names_the_database_and_the_files_of_another_database_do_not_hide_it() {
    // `ledger` has the field of the `stock` files: a union of the files would
    // hold one `customer` and could call one side the same.
    let wide = wide_ledger();
    let workspace = workspace(
        [&wide, &wide],
        &[("ledger.df", LEDGER), ("stock.df", &wide)],
    );

    let outcome = drift_by_database(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .out
            .contains("~ field ledger.customer.Id: FORMAT \"9\" -> \"99\"\n"),
        "{}",
        outcome.out
    );
    assert!(
        outcome.out.contains("table ledger.customer: ledger"),
        "{}",
        outcome.out
    );
    assert!(!outcome.out.contains("stock.customer"), "{}", outcome.out);

    let json = json_of(&drift_by_database(&workspace, &["--json"]));
    assert_eq!(json["tables"][0]["name"], "ledger.customer", "{json}");
    assert_eq!(
        json["origin"],
        json!({ "table ledger.customer": ["ledger"] }),
        "{json}"
    );
    assert_eq!(
        json["databases"],
        json!(["database ledger", "database stock"]),
        "{json}"
    );
}

#[test]
fn a_table_that_the_files_of_a_database_have_and_its_dump_lacks_is_drift_of_that_database() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[
            ("ledger.df", LEDGER),
            ("stock.df", &format!("{STOCK}{LEDGER}")),
        ],
    );

    let outcome = drift_by_database(&workspace, &[]);

    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .out
            .contains("table stock.customer: configured files only"),
        "{}",
        outcome.out
    );
}

#[test]
fn a_database_with_no_file_is_not_compared_and_is_a_note() {
    let workspace = Workspace::new(
        "count = 1\nenv = { FAKE_AVM_REQUEST_LOG = \"requests.log\" }\n",
        &["--env", "{root}/env.json"],
    );
    workspace.declare_databases(&["ledger", "stock", "audit"]);
    workspace.env_file(
        "env.json",
        &json!({ "databases": [
            { "ldb": "ledger", "df": LEDGER },
            { "ldb": "stock", "df": STOCK },
            { "ldb": "audit", "df": LEDGER },
        ] }),
    );
    configure(&workspace, &[("ledger.df", LEDGER), ("stock.df", STOCK)]);

    let outcome = drift_by_database(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
    assert!(
        outcome
            .err
            .contains("note: the database audit has no schema file and is not compared"),
        "{}",
        outcome.err
    );
}

#[test]
fn a_database_with_files_that_the_worker_does_not_connect_is_exit_2() {
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", LEDGER), ("stock.df", STOCK)],
    );
    workspace.env_file(
        "env.json",
        &json!({ "databases": [{ "ldb": "ledger", "df": LEDGER }] }),
    );

    let outcome = drift_by_database(&workspace, &[]);

    assert_eq!(outcome.code, Some(2), "{}{}", outcome.out, outcome.err);
    assert!(outcome.err.contains("stock"), "{}", outcome.err);
    assert!(outcome.out.is_empty(), "{}", outcome.out);
}

/// A field as the database dumps it: with the values that it fills in.
fn dumped_code(initial: &str, position: u32) -> String {
    format!(
        "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Code\" OF \"config\" AS character\n  FORMAT \"x(8)\"\n  INITIAL {initial}\n  POSITION {position}\n  MAX-WIDTH 16\n  ORDER 10\n"
    )
}

const MINIMAL_CODE: &str = "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n\nADD FIELD \"Code\" OF \"config\" AS character\n  FORMAT \"x(8)\"\n";

#[test]
fn a_value_that_the_database_fills_in_and_the_files_leave_out_is_no_drift() {
    let workspace = workspace(
        [&dumped_code("\"\"", 2), STOCK],
        &[("config.df", MINIMAL_CODE), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
}

#[test]
fn a_value_that_the_files_state_or_that_is_not_the_default_is_still_drift() {
    // The files state POSITION 3 and the database says 2.
    let stated = MINIMAL_CODE.replace("x(8)\"\n", "x(8)\"\n  POSITION 3\n");
    let workspace = workspace(
        [&dumped_code("\"\"", 2), STOCK],
        &[("config.df", &stated), ("stock.df", STOCK)],
    );
    let outcome = drift(&workspace, &[]);
    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(outcome.out.contains("POSITION 3 -> 2"), "{}", outcome.out);

    // The database holds an initial value that is not the default of a
    // character field, and the files say nothing.
    let workspace = self::workspace(
        [&dumped_code("\"abc\"", 2), STOCK],
        &[("config.df", MINIMAL_CODE), ("stock.df", STOCK)],
    );
    let outcome = drift(&workspace, &[]);
    assert_eq!(outcome.code, Some(1), "{}{}", outcome.out, outcome.err);
    assert!(outcome.out.contains("INITIAL"), "{}", outcome.out);
}

#[test]
fn a_configured_file_is_read_in_the_encoding_of_the_sources_and_the_dump_as_utf8() {
    // The files are Latin-1 and the dump is UTF-8: the same text.
    let with_text = |text: &str| {
        format!(
            "ADD TABLE \"config\"\n  AREA \"Schema Area\"\n  DESCRIPTION \"{text}\"\n\nADD FIELD \"Code\" OF \"config\" AS character\n  FORMAT \"x(8)\"\n"
        )
    };
    let workspace = workspace(
        [&with_text("caf\u{e9}"), STOCK],
        &[("config.df", ""), ("stock.df", STOCK)],
    );
    fs::write(
        workspace.path("schema/config.df"),
        with_text("caf\u{e9}")
            .chars()
            .map(|c| c as u8)
            .collect::<Vec<u8>>(),
    )
    .unwrap();
    let config = fs::read_to_string(workspace.path("oxabl.toml")).unwrap();
    workspace.write(
        "oxabl.toml",
        &format!("{config}\n[workspace.sources]\nencoding = \"iso-8859-1\"\n"),
    );

    let outcome = drift(&workspace, &[]);

    assert_eq!(outcome.code, Some(0), "{}{}", outcome.out, outcome.err);
}

#[test]
fn json_has_the_diff_the_mode_and_the_databases_of_each_object() {
    let configured = LEDGER.replace("FORMAT \"9\"", "FORMAT \"99\"");
    let workspace = workspace(
        [LEDGER, STOCK],
        &[("ledger.df", &configured), ("stock.df", STOCK)],
    );

    let outcome = drift(&workspace, &["--json"]);

    assert_eq!(outcome.code, Some(1), "{}", outcome.err);
    let report = json_of(&outcome);
    assert_eq!(report["mode"], "logical");
    assert_eq!(
        report["databases"],
        json!(["database ledger", "database stock"])
    );
    assert_eq!(report["origin"]["table customer"], json!(["ledger"]));
    let table = &report["tables"][0];
    assert_eq!(table["name"], "customer");
    assert_eq!(table["fields"][0]["attributes"][0]["keyword"], "FORMAT");

    let physical = json_of(&drift(&workspace, &["--json", "--physical"]));
    assert_eq!(physical["mode"], "physical");

    let same = {
        let workspace = self::workspace(
            [LEDGER, STOCK],
            &[("ledger.df", LEDGER), ("stock.df", STOCK)],
        );
        drift(&workspace, &["--json"])
    };
    assert_eq!(same.code, Some(0), "{}", same.err);
    assert_eq!(json_of(&same)["tables"], json!([]));
}

/// A system with no scratch databases refuses `--check-delta` before it does
/// any work: exit 2, the reason, no scratch directory and no worker.
#[cfg(not(unix))]
#[test]
fn check_delta_is_refused_where_scratch_databases_are_unix_only() {
    let workspace = workspace([LEDGER, STOCK], &[("ledger.df", LEDGER)]);
    workspace.write("delta.df", "DROP FIELD \"Id\" OF \"customer\"\n");
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .current_dir(workspace.root())
        .args(["build", "--check-delta", "delta.df"]);

    let output = run(command);

    assert_eq!(output.status.code(), Some(2), "{}", stderr(&output));
    assert!(stderr(&output).contains("Unix only"), "{}", stderr(&output));
    assert!(
        !workspace.path(".oxabl/build/scratch").exists(),
        "a refusal makes no scratch directory"
    );
    assert!(requests(&workspace).is_empty(), "no worker was started");
}
