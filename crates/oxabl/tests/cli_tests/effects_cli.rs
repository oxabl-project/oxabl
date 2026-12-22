//! `oxabl effects --index-report`: the indexes that no search chose, the
//! indexes that DF008 calls redundant, the searches that read a whole index,
//! and the searches that oxabl cannot place.

use std::path::Path;
use std::process::{Command, Output};

use serde_json::Value;

use crate::common::parity::{MULTI_DATABASE, isolated};

const SCHEMA: &str = "\
ADD TABLE \"customer\"
  AREA \"Data\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  ORDER 10

ADD FIELD \"CustName\" OF \"customer\" AS character
  ORDER 20

ADD FIELD \"Region\" OF \"customer\" AS character
  ORDER 30

ADD INDEX \"CustNum\" ON \"customer\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD INDEX \"Region\" ON \"customer\"
  AREA \"Data\"
  INDEX-FIELD \"Region\" ASCENDING

ADD INDEX \"RegionNum\" ON \"customer\"
  AREA \"Data\"
  INDEX-FIELD \"Region\" ASCENDING
  INDEX-FIELD \"CustNum\" ASCENDING

ADD INDEX \"CustName\" ON \"customer\"
  AREA \"Data\"
  INDEX-FIELD \"CustName\" ASCENDING

ADD TABLE \"ordhead\"
  AREA \"Data\"

ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer
  ORDER 10

ADD INDEX \"OrdNum\" ON \"ordhead\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrdNum\" ASCENDING

.
";

const CONFIG: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

// `CustNum` finds one record; the sort by `Region` chooses `Region`.
const A: &str = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n\
    FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n";
const C: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
    h:QUERY-PREPARE(\"FOR EACH customer\").\n";
const D: &str = "FOR EACH customer NO-LOCK:\nEND.\n";

fn workspace(config: &str, schema: bool) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write("oxabl.toml", config);
    if schema {
        write("schema.df", SCHEMA);
    }
    write("a.p", A);
    write("c.p", C);
    write("d.p", D);
    dir
}

/// The workspace without its dynamic query: every search can be read.
fn readable_workspace() -> tempfile::TempDir {
    let dir = workspace(CONFIG, true);
    std::fs::remove_file(dir.path().join("c.p")).unwrap();
    dir
}

fn oxabl(dir: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .arg("effects")
        .args(args)
        .output()
        .unwrap()
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

#[test]
fn the_report_names_the_unused_the_redundant_and_the_whole_index_search() {
    let dir = readable_workspace();
    let output = oxabl(dir.path(), &["--index-report", "."]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let text = stdout(&output);
    // No known search chose `RegionNum` or `CustName`.
    assert!(text.contains("unused: RegionNum"), "{text}");
    assert!(text.contains("unused: CustName"), "{text}");
    // `Region` is a leading part of `RegionNum`: DF008's own answer.
    assert!(text.contains("redundant: Region (as RegionNum)"), "{text}");
    // The search of `d.p` reads the primary index whole.
    assert!(text.contains("whole index: CustNum"), "{text}");
    assert!(text.contains("d.p"), "{text}");
    // `CustNum` and `Region` are chosen by `a.p`: they are not unused.
    assert!(!text.contains("unused: CustNum"), "{text}");
    assert!(!text.contains("unused: Region\n"), "{text}");
}

/// A report of a folder or a file reads only those files: it says so, and
/// `unused` means that none of them chose the index.
/// A unique or primary index that no search chose is still the index that
/// enforces the key: the report says so, so that nobody reads "unused" as "drop".
#[test]
fn an_unused_unique_index_says_that_it_enforces_the_key() {
    let dir = readable_workspace();
    // Only `Region` is chosen: `CustNum` (unique, primary) and `CustName` are not.
    std::fs::write(
        dir.path().join("a.p"),
        "FOR EACH customer NO-LOCK WHERE customer.Region = \"n\":\nEND.\n",
    )
    .unwrap();
    std::fs::remove_file(dir.path().join("d.p")).unwrap();
    let text = stdout(&oxabl(dir.path(), &["--index-report", "."]));
    let line = |name: &str| {
        text.lines()
            .find(|l| l.trim_start().starts_with(&format!("unused: {name} ")))
            .unwrap_or_else(|| panic!("no unused {name}: {text}"))
    };
    assert!(
        line("CustNum").contains("unique primary index: it enforces the key"),
        "{text}"
    );
    // A plain index has no note.
    assert!(!line("CustName").contains("enforces"), "{text}");
    let json: Value =
        serde_json::from_slice(&oxabl(dir.path(), &["--index-report", "--json", "."]).stdout)
            .unwrap();
    let table = &json["tables"][0];
    assert!(
        table["unused"]
            .as_array()
            .unwrap()
            .contains(&Value::from("CustNum")),
        "{json:#}"
    );
    let keys = table["unusedKeys"].as_array().unwrap();
    assert_eq!(keys.len(), 1, "{json:#}");
    assert_eq!(keys[0]["index"], "CustNum");
    assert!(
        keys[0]["note"]
            .as_str()
            .unwrap()
            .contains("enforces the key")
    );
}

#[test]
fn a_report_of_part_of_the_workspace_says_that_it_read_part() {
    let dir = readable_workspace();
    std::fs::create_dir(dir.path().join("src")).unwrap();
    std::fs::write(
        dir.path().join("src/e.p"),
        "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n",
    )
    .unwrap();
    // The files of the whole workspace: no mention of a part.
    let whole = stdout(&oxabl(dir.path(), &["--index-report", "."]));
    assert!(!whole.contains("partial"), "{whole}");
    let json: Value =
        serde_json::from_slice(&oxabl(dir.path(), &["--index-report", "--json", "."]).stdout)
            .unwrap();
    assert_eq!(json["partial"], false, "{json:#}");
    // A folder, and a file: `d.p` and `a.p` search by other indexes, and are not read.
    for part in ["src", "src/e.p"] {
        let text = stdout(&oxabl(dir.path(), &["--index-report", part]));
        assert!(
            text.starts_with("partial report: 1 file(s) read under "),
            "{part}: {text}"
        );
        assert!(
            text.contains("unused: Region (no search in the files read chose it"),
            "{part}: {text}"
        );
        let json: Value =
            serde_json::from_slice(&oxabl(dir.path(), &["--index-report", "--json", part]).stdout)
                .unwrap();
        assert_eq!(
            (json["partial"].as_bool(), json["filesRead"].as_u64()),
            (Some(true), Some(1))
        );
    }
}

#[test]
fn a_dynamic_query_is_listed_as_unknown_and_never_counted_as_a_use() {
    let dir = workspace(CONFIG, true);
    let text = stdout(&oxabl(dir.path(), &["--index-report", "."]));
    assert!(text.contains("c.p: dynamic"), "{text}");
    // It could use any index, so it is no proof that one is used or unused:
    // an index that no known search chose is of unknown use.
    assert!(text.contains("use not known: RegionNum"), "{text}");
    assert!(text.contains("use not known: CustName"), "{text}");
    assert!(!text.contains("unused: "), "{text}");
}

#[test]
fn one_table_can_be_asked_for() {
    let dir = workspace(CONFIG, true);
    let output = oxabl(dir.path(), &["--index-report", "--table", "CUST", "."]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let text = stdout(&output);
    assert!(text.starts_with("customer:"), "{text}");
    assert!(!text.contains("ordhead"), "{text}");
    let missing = oxabl(dir.path(), &["--index-report", "--table", "nosuch", "."]);
    assert_eq!(missing.status.code(), Some(2), "{missing:?}");
    assert!(String::from_utf8_lossy(&missing.stderr).contains("nosuch"));
}

#[test]
fn json_has_the_tables_the_gaps_and_a_version() {
    let dir = workspace(CONFIG, true);
    let output = oxabl(dir.path(), &["--index-report", "--json", "."]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let report: Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(report["version"], 1);
    let customer = report["tables"]
        .as_array()
        .unwrap()
        .iter()
        .find(|table| table["table"] == "customer")
        .unwrap_or_else(|| panic!("no customer in {report:#}"));
    let names = |key: &str| -> Vec<&str> {
        customer[key]
            .as_array()
            .unwrap()
            .iter()
            .map(|name| name.as_str().unwrap())
            .collect()
    };
    // The dynamic query of `c.p` can have chosen any index.
    assert!(names("unused").is_empty(), "{customer:#}");
    assert_eq!(
        names("useUnknown"),
        ["RegionNum", "CustName"],
        "{customer:#}"
    );
    assert_eq!(customer["redundant"][0]["index"], "Region");
    assert_eq!(customer["redundant"][0]["redundantTo"], "RegionNum");
    // The sort of `a.p` reads `Region` whole, and the loop of `d.p` reads the
    // primary index whole.
    let mut whole: Vec<(&str, &str)> = customer["wholeIndex"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            (
                row["index"].as_str().unwrap(),
                Path::new(row["path"].as_str().unwrap())
                    .file_name()
                    .unwrap()
                    .to_str()
                    .unwrap(),
            )
        })
        .collect();
    whole.sort();
    assert_eq!(
        whole,
        [("CustNum", "d.p"), ("Region", "a.p")],
        "{customer:#}"
    );
    assert!(report["totalGaps"].as_u64().unwrap() >= 1, "{report:#}");
    assert!(
        report["gaps"]
            .as_array()
            .unwrap()
            .iter()
            .any(|gap| gap["reason"] == "dynamic" && gap["root"].as_str().unwrap().ends_with("c.p")),
        "{report:#}"
    );
}

#[test]
fn no_schema_is_exit_two() {
    let dir = workspace("[workspace]\nname = \"p\"\n", false);
    let output = oxabl(dir.path(), &["--index-report", "."]);
    assert_eq!(output.status.code(), Some(2), "{output:?}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("no schema is loaded"), "{stderr}");
}

#[test]
fn without_a_report_the_command_prints_its_usage_and_exits_two() {
    let dir = workspace(CONFIG, true);
    let output = oxabl(dir.path(), &["."]);
    assert_eq!(output.status.code(), Some(2), "{output:?}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("usage: oxabl effects"));
}

const RELATION_SCHEMA: &str = "\
ADD TABLE \"customer\"
  AREA \"Data\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  ORDER 10

ADD INDEX \"CustNum\" ON \"customer\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD TABLE \"ordhead\"
  AREA \"Data\"

ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer
  ORDER 10

ADD FIELD \"CustNum\" OF \"ordhead\" AS integer
  ORDER 20

ADD INDEX \"OrdNum\" ON \"ordhead\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrdNum\" ASCENDING

.
";

fn relation_workspace() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write("oxabl.toml", CONFIG);
    write("schema.df", RELATION_SCHEMA);
    write(
        "a.p",
        "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.\n",
    );
    write("b.p", "FIND FIRST customer NO-LOCK.\n");
    dir
}

fn relations_json(dir: &Path, extra: &[&str]) -> Value {
    let mut args = vec!["--relations", "--json"];
    args.extend_from_slice(extra);
    args.push(".");
    let output = oxabl(dir, &args);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    serde_json::from_slice(&output.stdout).unwrap()
}

/// The relation of `explain --json` and of `effects --relations --json` is one
/// object, so a client reads both with one parser.
#[test]
fn explain_and_effects_give_a_relation_the_same_json() {
    let dir = relation_workspace();
    let effects = relations_json(dir.path(), &[]);
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args([
            "explain".as_ref(),
            dir.path().join("a.p").as_os_str(),
            "--json".as_ref(),
        ])
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let explain: Value = serde_json::from_slice(&output.stdout).unwrap();
    let from_explain = &explain["relations"]["relations"];
    assert_eq!(from_explain.as_array().unwrap().len(), 1, "{explain:#}");
    assert_eq!(
        from_explain, &effects["relations"],
        "{explain:#} {effects:#}"
    );
}

#[test]
fn relations_lists_each_relation_with_its_evidence() {
    let dir = relation_workspace();
    let report = relations_json(dir.path(), &[]);
    assert_eq!(report["version"], 1);
    let rows = report["relations"].as_array().unwrap();
    assert_eq!(rows.len(), 1, "{report:#}");
    let relation = &rows[0];
    assert_eq!(relation["from"], "ordhead");
    assert_eq!(relation["to"], "customer");
    assert_eq!(relation["confidence"], 800);
    assert_eq!(relation["state"], "inferred");
    assert_eq!(relation["pairs"][0]["from"], "CustNum");
    let evidence = relation["evidence"].as_array().unwrap();
    assert_eq!(evidence[0]["kind"], "of");
    assert!(evidence[0]["path"].as_str().unwrap().ends_with("a.p"));
    assert_eq!(evidence[1]["kind"], "name-match");

    let text = stdout(&oxabl(dir.path(), &["--relations", "."]));
    assert!(
        text.starts_with("ordhead -> customer  80%  inferred  key CustNum"),
        "{text}"
    );
    assert!(text.contains("    of "), "{text}");
}

#[test]
fn relations_can_be_asked_for_one_table() {
    let dir = relation_workspace();
    let report = relations_json(dir.path(), &["--table", "CUST"]);
    assert_eq!(report["table"], "customer");
    assert_eq!(report["relations"].as_array().unwrap().len(), 1);
    let missing = oxabl(dir.path(), &["--relations", "--table", "nosuch", "."]);
    assert_eq!(missing.status.code(), Some(2), "{missing:?}");
    assert!(String::from_utf8_lossy(&missing.stderr).contains("nosuch"));
}

#[test]
fn the_overrides_file_beside_the_configuration_rejects_a_relation() {
    let dir = relation_workspace();
    std::fs::write(
        dir.path().join("oxabl-relations.toml"),
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n\
         [[confirm]]\nfrom = \"ordhead\"\nto = \"nowhere\"\nfields = [[\"x\", \"y\"]]\n",
    )
    .unwrap();
    let report = relations_json(dir.path(), &[]);
    let relation = &report["relations"][0];
    assert_eq!(relation["state"], "rejected");
    assert_eq!(relation["confidence"], 0);
    assert_eq!(relation["evidence"].as_array().unwrap().len(), 2);
    let warnings = report["warnings"].as_array().unwrap();
    assert_eq!(warnings.len(), 1, "{report:#}");
    assert!(
        warnings[0]
            .as_str()
            .unwrap()
            .contains("unknown table `nowhere`")
    );
}

#[test]
fn the_two_reports_are_not_asked_for_together() {
    let dir = relation_workspace();
    let output = oxabl(dir.path(), &["--relations", "--index-report", "."]);
    assert_eq!(output.status.code(), Some(2), "{output:?}");
}

/// A place in the text output is `path:line`, never a byte offset.
#[test]
fn the_text_output_names_the_line_of_each_place() {
    let dir = workspace(CONFIG, true);
    std::fs::write(
        dir.path().join("d.p"),
        "/* a whole-index search */\n\nFOR EACH customer NO-LOCK:\nEND.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(dir.path(), &["--index-report", "."]));
    assert!(text.contains("d.p:3 (main)"), "{text}");

    let dir = relation_workspace();
    std::fs::write(
        dir.path().join("a.p"),
        "/* joins */\nFOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(dir.path(), &["--relations", "."]));
    assert!(text.contains("a.p:2\n"), "{text}");
}

/// A file that is not all known can search any index: the report hedges, as it
/// does for a dynamic query, and `--json` lists the gap by its reason.
fn gap_of_file(file: &str, text: &str, reason: &str) {
    let dir = workspace(CONFIG, true);
    std::fs::write(dir.path().join(file), text).unwrap();
    let output = oxabl(dir.path(), &["--index-report", "--json", "."]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let report: Value = serde_json::from_slice(&output.stdout).unwrap();
    assert!(
        report["gaps"].as_array().unwrap().iter().any(|gap| {
            gap["reason"] == reason && gap["root"].as_str().unwrap().ends_with(file)
        }),
        "{report:#}"
    );
    let text = stdout(&oxabl(dir.path(), &["--index-report", "."]));
    assert!(text.contains(&format!("{file}: {reason}")), "{text}");
}

#[test]
fn an_include_that_did_not_expand_is_a_gap_of_its_file() {
    gap_of_file(
        "e.p",
        "{missing.i}\nFIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\n",
        "unexpanded-include",
    );
}

#[test]
fn a_parse_that_recovered_from_an_error_is_a_gap_of_its_file() {
    gap_of_file(
        "r.p",
        "FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK.\nIF THEN ELSE (((.\n",
        "recovered-parse",
    );
}

/// A table written as an abbreviation is that table: the search it makes
/// chooses the index, and the table is touched (`FIND FIRST custo` compiles
/// and reads `customer`).
#[test]
fn an_abbreviated_table_name_is_a_use_of_the_table() {
    let dir = workspace(CONFIG, true);
    std::fs::remove_file(dir.path().join("c.p")).unwrap();
    std::fs::remove_file(dir.path().join("d.p")).unwrap();
    std::fs::write(
        dir.path().join("a.p"),
        "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK NO-ERROR.\n\
         FIND FIRST custo WHERE custo.CustName = \"x\" NO-LOCK NO-ERROR.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(
        dir.path(),
        &["--index-report", "--table", "customer", "."],
    ));
    assert!(text.contains("2 known search(es)"), "{text}");
    assert!(!text.contains("unused: CustName"), "{text}");

    std::fs::write(
        dir.path().join("a.p"),
        "FIND FIRST custo WHERE custo.CustName = \"x\" NO-LOCK NO-ERROR.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(
        dir.path(),
        &["--index-report", "--table", "customer", "."],
    ));
    assert!(text.contains("1 known search(es)"), "{text}");
    assert!(!text.contains("unused: CustName"), "{text}");
    assert!(text.contains("0 table(s) no statement touches"), "{text}");
}

#[test]
fn json_has_the_unused_indexes_when_every_search_can_be_read() {
    let dir = readable_workspace();
    let output = oxabl(dir.path(), &["--index-report", "--json", "."]);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    let report: Value = serde_json::from_slice(&output.stdout).unwrap();
    let customer = report["tables"]
        .as_array()
        .unwrap()
        .iter()
        .find(|table| table["table"] == "customer")
        .unwrap_or_else(|| panic!("no customer in {report:#}"));
    assert_eq!(
        customer["unused"],
        serde_json::json!(["RegionNum", "CustName"])
    );
    assert_eq!(customer["useUnknown"], serde_json::json!([]));
}

/// A class with a base class that is not on the include path: its `customer`
/// can be a temp-table of the base class, so its search is no known search and
/// the class is a gap of the pass. An index that no file chooses is then not
/// known to be unused.
#[test]
fn a_class_with_an_unread_base_class_leaves_the_use_of_an_index_unknown() {
    let dir = workspace(CONFIG, true);
    std::fs::remove_file(dir.path().join("c.p")).unwrap();
    std::fs::remove_file(dir.path().join("d.p")).unwrap();
    std::fs::write(
        dir.path().join("H.cls"),
        "CLASS H INHERITS OpenEdge.Web.WebHandler:\n  METHOD PUBLIC VOID Run():\n    \
         FIND FIRST customer WHERE customer.CustName = \"x\" NO-LOCK NO-ERROR.\n  END METHOD.\n\
         END CLASS.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(
        dir.path(),
        &["--index-report", "--table", "customer", "."],
    ));
    // `a.p` has the two known searches; no file chooses `RegionNum`.
    assert!(text.contains("2 known search(es)"), "{text}");
    assert!(text.contains("use not known: RegionNum"), "{text}");
    assert!(!text.contains("unused: RegionNum"), "{text}");
    // The class's own search is not a use of `CustName`, and the class is the gap.
    assert!(text.contains("use not known: CustName"), "{text}");
    assert!(text.contains("H.cls: unknown-table"), "{text}");
    assert!(!text.contains("every search is known"), "{text}");
}

/// A name that no table of the schema can have is not a gap: another
/// database's table is no search of the loaded tables.
#[test]
fn a_table_of_another_database_leaves_the_use_of_an_index_known() {
    let dir = readable_workspace();
    std::fs::write(
        dir.path().join("e.p"),
        "FIND FIRST otherdb.widget NO-LOCK NO-ERROR.\nFIND FIRST widget NO-LOCK NO-ERROR.\n",
    )
    .unwrap();
    let text = stdout(&oxabl(
        dir.path(),
        &["--index-report", "--table", "customer", "."],
    ));
    assert!(text.contains("unused: RegionNum"), "{text}");
    assert!(!text.contains("use not known"), "{text}");
    assert!(!text.contains("unknown-table"), "{text}");
}

const DBA: &str = "\
ADD TABLE \"customer\"
  AREA \"Data\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  ORDER 10

ADD INDEX \"CustNum\" ON \"customer\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

.
";

const DBB: &str = "\
ADD TABLE \"customer\"
  AREA \"Data\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  ORDER 10

ADD INDEX \"CustNum\" ON \"customer\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD TABLE \"ordhead\"
  AREA \"Data\"

ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer
  ORDER 10

ADD FIELD \"CustNum\" OF \"ordhead\" AS integer
  ORDER 20

ADD INDEX \"OrdNum\" ON \"ordhead\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrdNum\" ASCENDING

.
";

/// `customer` is in both databases; the join names the one of `dba`.
fn two_databases() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n",
    );
    write("dba.df", DBA);
    write("dbb.df", DBB);
    write(
        "join.p",
        "FOR EACH dbb.ordhead NO-LOCK, EACH dba.customer NO-LOCK\n\
         WHERE dba.customer.CustNum = dbb.ordhead.CustNum: END.\n",
    );
    write("open.p", "FIND FIRST customer NO-LOCK.\n");
    dir
}

fn two_database_oxabl(dir: &Path, args: &[&str]) -> Output {
    let home = tempfile::tempdir().unwrap();
    isolated(env!("CARGO_BIN_EXE_oxabl"), dir, home.path())
        .env(MULTI_DATABASE, "1")
        .args(args)
        .output()
        .unwrap()
}

fn two_database_json(dir: &Path, args: &[&str]) -> Value {
    let output = two_database_oxabl(dir, args);
    assert_eq!(output.status.code(), Some(0), "{output:?}");
    serde_json::from_slice(&output.stdout).unwrap()
}

#[test]
fn a_relation_of_two_databases_names_both() {
    let dir = two_databases();
    let report = two_database_json(dir.path(), &["effects", "--relations", "--json", "."]);
    let rows = report["relations"].as_array().unwrap();
    let joined = rows
        .iter()
        .find(|row| row["from"] == "dbb.ordhead" && row["to"] == "dba.customer")
        .unwrap_or_else(|| panic!("{report:#}"));
    assert_eq!(joined["evidence"][0]["kind"], "join");

    let explain = two_database_json(dir.path(), &["explain", "join.p", "--json"]);
    let explained = explain["relations"]["relations"].as_array().unwrap();
    let same = |row: &Value| {
        ["from", "to", "confidence", "state"]
            .iter()
            .all(|key| row[*key] == joined[*key])
    };
    assert!(explained.iter().any(same), "{explain:#}");

    let one = &[
        "effects",
        "--relations",
        "--json",
        "--table",
        "ordhead",
        ".",
    ];
    assert_eq!(two_database_json(dir.path(), one)["table"], "dbb.ordhead");
    // Two databases hold the name, so it means no table.
    let either = &["effects", "--relations", "--table", "customer", "."];
    let output = two_database_oxabl(dir.path(), either);
    assert_eq!(output.status.code(), Some(2), "{output:?}");
}

#[test]
fn an_override_that_two_databases_could_mean_is_a_warning() {
    let dir = two_databases();
    std::fs::write(
        dir.path().join("oxabl-relations.toml"),
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\n\
         fields = [[\"CustNum\", \"CustNum\"]]\n",
    )
    .unwrap();
    let report = two_database_json(dir.path(), &["effects", "--relations", "--json", "."]);
    let warnings = report["warnings"].to_string();
    assert!(warnings.contains("more than one database"), "{warnings}");
    let rows = report["relations"].as_array().unwrap();
    assert!(
        rows.iter().all(|row| row["state"] == "inferred"),
        "{report:#}"
    );
}

#[test]
fn the_index_report_names_each_table_with_its_database() {
    let dir = two_databases();
    let report = two_database_json(dir.path(), &["effects", "--index-report", "--json", "."]);
    // The search of `join.p` reads `dbb.ordhead` whole, the one of `dba.customer`
    // uses its key, and nothing reads `dbb.customer`.
    assert_eq!(report["tables"][0]["table"], "dbb.ordhead", "{report:#}");
    assert_eq!(report["cleanTables"], 1, "{report:#}");
    assert_eq!(report["untouchedTables"], 1, "{report:#}");
    // The name of `open.p` means a table of either database.
    assert_eq!(report["gaps"][0]["reason"], "ambiguous-table", "{report:#}");

    let one = &[
        "effects",
        "--index-report",
        "--json",
        "--table",
        "dbb.customer",
        ".",
    ];
    let report = two_database_json(dir.path(), one);
    assert_eq!(report["untouchedTables"], 1, "{report:#}");
}

#[test]
fn a_name_that_two_databases_hold_names_its_tables() {
    let dir = tempfile::tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    );
    let acct = "ADD TABLE \"acct\"\n\nADD FIELD \"k\" OF \"acct\" AS integer\n\n";
    write("dba.df", acct);
    write("dbb.df", acct);
    write("a.p", "FIND FIRST dbb.acct.\n");
    for report in ["--index-report", "--relations"] {
        let asked = |table: &str| {
            Command::new(env!("CARGO_BIN_EXE_oxabl"))
                .current_dir(dir.path())
                .args(["effects", report, "--table", table, "."])
                .env(MULTI_DATABASE, "1")
                .output()
                .unwrap()
        };
        let plain = asked("acct");
        assert_eq!(plain.status.code(), Some(2), "{report}: {plain:?}");
        let said = String::from_utf8_lossy(&plain.stderr);
        assert!(
            said.contains("`acct` does not name one table; ask with one of: dba.acct, dbb.acct"),
            "{report}: {said}"
        );
        let one = asked("dbb.acct");
        assert_eq!(one.status.code(), Some(0), "{report}: {one:?}");
        let missing = asked("nosuch");
        let said = String::from_utf8_lossy(&missing.stderr);
        assert!(said.contains("no table `nosuch`"), "{report}: {said}");
    }
}
