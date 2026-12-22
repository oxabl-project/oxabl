//! `oxabl db check` with two or more databases: the objects are compared
//! database by database, and a change of the layout of the databases makes every
//! name that it can move not known.
//!
//! Each case is a repository of two commits under a temporary directory that
//! holds the git ceiling.

use std::path::PathBuf;
use std::process::{Command, Output};

use serde_json::Value;

use crate::common::parity::{MULTI_DATABASE, isolated};

const LAYOUT: &str = "the database layout changed";

/// One side of a case: the databases, the aliases and the schema files.
#[derive(Clone)]
struct Side {
    /// Empty for a project that declares no database.
    databases: &'static [&'static str],
    aliases: &'static str,
    /// The lines of `[workspace.schema.database]`.
    mapped: &'static str,
    files: Vec<(&'static str, String)>,
}

impl Side {
    fn new(databases: &'static [&'static str], files: &[(&'static str, &str)]) -> Side {
        Side {
            databases,
            aliases: "",
            mapped: "",
            files: files
                .iter()
                .map(|&(name, text)| (name, text.to_string()))
                .collect(),
        }
    }

    fn aliases(mut self, aliases: &'static str) -> Side {
        self.aliases = aliases;
        self
    }

    fn config(&self) -> String {
        let files: Vec<String> = self
            .files
            .iter()
            .map(|(name, _)| format!("\"db/{name}\""))
            .collect();
        let mut config = format!(
            "[workspace]\nname = \"shop\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
             [workspace.schema]\nfiles = [{}]\n",
            files.join(", ")
        );
        if !self.databases.is_empty() {
            let names: Vec<String> = self.databases.iter().map(|n| format!("\"{n}\"")).collect();
            config.push_str(&format!(
                "[workspace.preprocessor]\ndatabases = [{}]\n",
                names.join(", ")
            ));
            if !self.aliases.is_empty() {
                config.push_str(&format!("aliases = {{ {} }}\n", self.aliases));
            }
        }
        if !self.mapped.is_empty() {
            config.push_str(&format!("[workspace.schema.database]\n{}\n", self.mapped));
        }
        config
    }
}

struct Workspace {
    tmp: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(base: &Side, head: &Side, programs: &[(&str, &str)]) -> Workspace {
        let tmp = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(tmp.path()).unwrap().join("ws");
        std::fs::create_dir_all(root.join("db")).unwrap();
        let ws = Workspace { tmp, root };
        for (name, text) in programs {
            ws.write(name, text);
        }
        ws.git(&["init", "-q"]);
        ws.put(base);
        ws.commit("base");
        ws.put(head);
        ws.commit("change");
        ws
    }

    fn write(&self, name: &str, text: &str) {
        std::fs::write(self.root.join(name), text).unwrap();
    }

    fn put(&self, side: &Side) {
        std::fs::remove_dir_all(self.root.join("db")).unwrap();
        std::fs::create_dir_all(self.root.join("db")).unwrap();
        self.write("oxabl.toml", &side.config());
        for (name, text) in &side.files {
            self.write(&format!("db/{name}"), text);
        }
    }

    fn git(&self, args: &[&str]) {
        let output = Command::new("git")
            .arg("-C")
            .arg(&self.root)
            .args([
                "-c",
                "user.name=test",
                "-c",
                "user.email=test@example.com",
                "-c",
                "commit.gpgsign=false",
            ])
            .args(args)
            .env("GIT_CEILING_DIRECTORIES", self.tmp.path())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "git {args:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    fn commit(&self, message: &str) {
        self.git(&["add", "-A", "."]);
        self.git(&["commit", "-q", "--allow-empty", "-m", message]);
    }

    fn check(&self, against: &str, more: &[&str]) -> Output {
        let binary = env!("CARGO_BIN_EXE_oxabl");
        isolated(binary, &self.root, self.tmp.path())
            .args(["db", "check"])
            .arg(&self.root)
            .args(["--against", against])
            .args(more)
            .env("GIT_CEILING_DIRECTORIES", self.tmp.path())
            .env(MULTI_DATABASE, "1")
            .output()
            .unwrap()
    }

    fn json(&self) -> (Option<i32>, Value) {
        let output = self.check("HEAD~1", &["--json"]);
        let text = String::from_utf8(output.stdout.clone()).unwrap();
        let value = serde_json::from_str(&text)
            .unwrap_or_else(|e| panic!("{e}: {text}\n{}", String::from_utf8_lossy(&output.stderr)));
        (output.status.code(), value)
    }
}

/// A table with its fields, and one index for each of `indexes`, on the first
/// field.
fn table(name: &str, fields: &[&str], indexes: &[&str]) -> String {
    let mut out = format!("ADD TABLE \"{name}\"\n  AREA \"Data\"\n\n");
    for (at, field) in fields.iter().enumerate() {
        out.push_str(&format!(
            "ADD FIELD \"{field}\" OF \"{name}\" AS character\n  ORDER {}\n\n",
            (at + 1) * 10
        ));
    }
    for index in indexes {
        out.push_str(&format!(
            "ADD INDEX \"{index}\" ON \"{name}\"\n  AREA \"Data\"\n  INDEX-FIELD \"{}\" \
             ASCENDING\n\n",
            fields[0]
        ));
    }
    out
}

fn sequence(name: &str) -> String {
    format!("ADD SEQUENCE \"{name}\"\n  INITIAL 0\n\n")
}

/// The paths of `notKnown` for the layout.
fn layout_paths(report: &Value) -> Vec<&str> {
    let rows = report["notKnown"].as_array().unwrap();
    rows.iter()
        .filter(|row| row["reason"] == LAYOUT)
        .map(|row| row["path"].as_str().unwrap())
        .collect()
}

fn notes(report: &Value) -> Vec<&str> {
    let notes = report["notes"].as_array();
    notes.map_or_else(Vec::new, |notes| {
        notes.iter().map(|n| n.as_str().unwrap()).collect()
    })
}

fn uses<'a>(report: &'a Value, object: &str) -> &'a Value {
    let rows = report["uses"].as_array().unwrap();
    rows.iter()
        .find(|row| row["object"] == object)
        .unwrap_or_else(|| panic!("no uses row for {object}: {report:#}"))
}

/// The rows of `conflicts`, as `(written, kind, place)`.
fn conflicts(report: &Value) -> Vec<(&str, &str, &str)> {
    let rows = report["conflicts"].as_array().unwrap();
    rows.iter()
        .map(|row| {
            let text = |key: &str| row[key].as_str().unwrap();
            (text("written"), text("kind"), text("place"))
        })
        .collect()
}

fn dba() -> String {
    table("acct", &["ka"], &[]) + &table("customer", &["region", "id"], &["regionidx"])
}

fn dbb() -> String {
    table("acct", &["kb", "id"], &["kbidx"])
}

fn two() -> Side {
    Side::new(&["dba", "dbb"], &[("dba.df", &dba()), ("dbb.df", &dbb())])
}

/// `two()` with `audit`, which has no schema file.
fn with_audit() -> Side {
    let mut side = two();
    side.databases = &["dba", "dbb", "audit"];
    side
}

fn replaced(side: &Side, file: &str, text: String) -> Side {
    let mut side = side.clone();
    let found = side.files.iter_mut().find(|(name, _)| *name == file);
    found.unwrap().1 = text;
    side
}

#[test]
fn a_single_database_base_with_a_head_of_two_says_so_and_lists_every_name() {
    let base = Side::new(&[], &[("dba.df", &dba())]);
    let ws = Workspace::new(&base, &two(), &[("a.p", "FIND FIRST customer.\n")]);
    let (_, report) = ws.json();
    assert!(
        notes(&report)[0].starts_with("the base has one database"),
        "{report:#}"
    );
    assert_eq!(layout_paths(&report), ["a.p"], "{report:#}");
    assert_eq!(report["diagnostics"]["affected"], 1, "{report:#}");
    let text = String::from_utf8(ws.check("HEAD~1", &[]).stdout).unwrap();
    assert!(text.contains("note: the base has one database"), "{text}");
    assert!(
        text.contains("a.p: 1 name: the database layout changed"),
        "{text}"
    );
}

#[test]
fn a_dropped_field_behind_a_query_definition_is_not_known_and_is_used_behind_a_find() {
    let head = replaced(&two(), "dbb.df", table("acct", &["id"], &["kbidx"]));
    for display in ["DISPLAY acct.kb.", "DISPLAY kb."] {
        for (first, state) in [
            ("DEFINE NEW SHARED QUERY q FOR dbb.acct.", "not known"),
            ("FIND FIRST dbb.acct.", "used"),
        ] {
            let program = format!("{first}\nFIND FIRST acct.\n{display}\n");
            let ws = Workspace::new(&two(), &head, &[("a.p", &program)]);
            let (_, report) = ws.json();
            assert_eq!(
                uses(&report, "field dbb.acct.kb")["state"],
                state,
                "{program}: {report:#}"
            );
            assert!(notes(&report).is_empty(), "{report:#}");
        }
    }
}

#[test]
fn a_dropped_index_behind_a_query_definition_is_not_known_and_is_used_behind_a_find() {
    let head = replaced(&two(), "dbb.df", table("acct", &["kb", "id"], &[]));
    for (program, state) in [
        (
            "DEFINE NEW SHARED QUERY q FOR dbb.acct.\nFIND FIRST acct USE-INDEX kbidx.\n",
            "not known",
        ),
        ("FIND FIRST dbb.acct USE-INDEX kbidx.\n", "used"),
    ] {
        let ws = Workspace::new(&two(), &head, &[("a.p", program)]);
        let (_, report) = ws.json();
        assert_eq!(
            uses(&report, "index dbb.acct.kbidx")["state"],
            state,
            "{program}: {report:#}"
        );
    }
}

#[test]
fn a_dropped_index_read_through_an_abbreviation_is_not_known_beside_a_database_with_no_file() {
    let base = with_audit();
    let head = replaced(
        &base,
        "dba.df",
        table("acct", &["ka"], &[]) + &table("customer", &["region", "id"], &[]),
    );
    let ws = Workspace::new(
        &base,
        &head,
        &[("a.p", "FIND FIRST cust USE-INDEX regionidx.\n")],
    );
    let (_, report) = ws.json();
    assert_eq!(
        uses(&report, "index dba.customer.regionidx")["state"],
        "not known",
        "{report:#}"
    );
}

#[test]
fn a_use_with_no_read_of_an_unknown_table_leaves_a_dropped_field_not_known() {
    let head = replaced(&two(), "dbb.df", table("acct", &["id"], &["kbidx"]));
    for program in [
        "DEFINE SHARED BUFFER sb FOR xx.acct.\n",
        "DEFINE PARAMETER BUFFER pb FOR xx.acct.\n",
        "CREATE xx.acct.\n",
        "DEFINE TEMP-TABLE tt LIKE xx.acct.\n",
    ] {
        let ws = Workspace::new(&two(), &head, &[("a.p", program)]);
        let (_, report) = ws.json();
        assert_eq!(
            uses(&report, "field dbb.acct.kb")["state"],
            "not known",
            "{program}: {report:#}"
        );
    }
    let base = with_audit();
    let head = replaced(
        &base,
        "dba.df",
        table("acct", &["ka"], &[]) + &table("customer", &["id"], &[]),
    );
    let program = "DEFINE SHARED BUFFER sb FOR cust.\nDISPLAY sb.region.\n";
    let ws = Workspace::new(&base, &head, &[("a.p", program)]);
    let (_, report) = ws.json();
    assert_eq!(
        uses(&report, "field dba.customer.region")["state"],
        "not known",
        "{report:#}"
    );
}

#[test]
fn a_new_table_that_a_database_with_no_file_may_hold_lists_the_file() {
    let base = with_audit();
    let head = replaced(&base, "dba.df", dba() + &table("audtab", &["a"], &[]));
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST audtab.\n")]);
    let (_, report) = ws.json();
    assert_eq!(report["diagnostics"]["affected"], 1, "{report:#}");
    assert!(layout_paths(&report).is_empty(), "{report:#}");
}

#[test]
fn a_base_file_that_maps_to_no_database_is_refused() {
    let ws = Workspace::new(&two(), &two(), &[("a.p", "FIND FIRST customer.\n")]);
    std::fs::create_dir(ws.root.join("old")).unwrap();
    ws.write("old/dba.df", &dba());
    ws.write("old/other.df", &dbb());
    let old = ws.root.join("old");
    let output = ws.check(old.to_str().unwrap(), &[]);
    let said = String::from_utf8(output.stderr).unwrap();
    assert_eq!(output.status.code(), Some(2), "{said}");
    assert!(
        said.contains("map to no database") && said.contains("other.df"),
        "{said}"
    );
    std::fs::remove_file(ws.root.join("old/other.df")).unwrap();
    ws.write("old/dbb.df", &dbb());
    let output = ws.check(old.to_str().unwrap(), &[]);
    let text = String::from_utf8(output.stdout).unwrap();
    assert_eq!(output.status.code(), Some(0), "{text}");
    assert!(text.contains("note: the base has no oxabl.toml"), "{text}");
}

/// A case of the layout rule: the programs that must be listed as not known for
/// the layout, and those that must not.
struct Moved {
    base: Side,
    head: Side,
    listed: &'static [&'static str],
    stays: &'static [&'static str],
}

fn expect_moved(case: &Moved) -> Vec<String> {
    let mut programs = Vec::new();
    let all = case.listed.iter().chain(case.stays);
    for (at, text) in all.enumerate() {
        programs.push((format!("p{at}.p"), format!("{text}\n")));
    }
    let named: Vec<(&str, &str)> = programs
        .iter()
        .map(|(name, text)| (name.as_str(), text.as_str()))
        .collect();
    let ws = Workspace::new(&case.base, &case.head, &named);
    let (_, report) = ws.json();
    let found = layout_paths(&report);
    for (at, (name, text)) in named.iter().enumerate() {
        assert_eq!(
            found.contains(name),
            at < case.listed.len(),
            "{text}: {report:#}"
        );
    }
    assert!(
        report["diagnostics"]["affected"].as_u64().unwrap() >= case.listed.len() as u64,
        "{report:#}"
    );
    notes(&report).into_iter().map(String::from).collect()
}

fn reordered(base: &Side, databases: &'static [&'static str]) -> Side {
    let mut head = base.clone();
    head.databases = databases;
    head
}

#[test]
fn a_new_order_of_the_databases_moves_the_names_that_depend_on_it() {
    let base = two();
    let notes = expect_moved(&Moved {
        head: reordered(&base, &["dbb", "dba"]),
        base,
        listed: &["FIND FIRST dictdb.acct.", "FIND FIRST customer."],
        stays: &["FIND FIRST dba.acct."],
    });
    assert_eq!(
        notes,
        ["layout: the databases were dba, dbb and are dbb, dba"]
    );
}

#[test]
fn a_database_with_no_file_moves_the_unqualified_names() {
    expect_moved(&Moved {
        base: two(),
        head: with_audit(),
        listed: &["FIND FIRST acct.", "FIND FIRST audit.acct."],
        stays: &["FIND FIRST dbb.acct."],
    });
}

#[test]
fn a_file_moved_to_another_database_removes_its_objects_and_adds_them() {
    let extra = table("moved", &["m"], &[]);
    let mut base = Side::new(
        &["dba", "dbb"],
        &[("dba.df", &dba()), ("dbb.df", &dbb()), ("x.df", &extra)],
    );
    base.mapped = "\"db/x.df\" = \"dba\"";
    let mut head = base.clone();
    head.mapped = "\"db/x.df\" = \"dbb\"";
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST dba.moved.\n")]);
    let (code, report) = ws.json();
    assert_eq!(code, Some(1), "{report:#}");
    assert_eq!(report["changes"], 2, "{report:#}");
    assert_eq!(
        notes(&report),
        ["layout: `db/x.df` was a file of dba and is a file of dbb"]
    );
    assert_eq!(uses(&report, "table dba.moved")["state"], "used");
    assert_eq!(
        conflicts(&report),
        [("moved", "breaks", "a.p:1")],
        "{report:#}"
    );
}

#[test]
fn a_database_that_comes_between_two_others_leaves_the_keys_of_their_names() {
    let base = Side::new(
        &["dba", "dbb"],
        &[("dba.df", &dba()), ("dbb.df", &table("aca", &["a"], &[]))],
    );
    let head = Side::new(
        &["dba", "dbc", "dbb"],
        &[
            ("dba.df", &dba()),
            ("dbc.df", &table("other", &["o"], &[])),
            (
                "dbb.df",
                &(table("aca", &["a"], &[]) + &table("acx", &["x"], &[])),
            ),
        ],
    );
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST dbb.ac.\n")]);
    let (code, report) = ws.json();
    assert_eq!(code, Some(1), "{report:#}");
    assert_eq!(
        conflicts(&report),
        [("ac", "breaks", "a.p:1")],
        "{report:#}"
    );
    // The logical name of a database with files on both sides does not move.
    assert!(layout_paths(&report).is_empty(), "{report:#}");
}

#[test]
fn a_new_order_moves_a_run_time_name_that_two_databases_hold() {
    let mut base = two();
    base.databases = &["dba", "dbb", "dbc"];
    base.files.push(("dbc.df", table("other", &["o"], &[])));
    expect_moved(&Moved {
        head: reordered(&base, &["dba", "dbc", "dbb"]),
        base,
        listed: &["DEFINE VARIABLE h AS HANDLE.\nCREATE BUFFER h FOR TABLE \"acct\"."],
        stays: &[],
    });
}

#[test]
fn a_new_database_takes_over_a_qualifier_that_was_a_record() {
    let base = two();
    // `zz` is a buffer: the only name that a database `zz` could take is the
    // qualifier of `zz.ka`.
    let program = "DEFINE BUFFER zz FOR dba.acct.\nFIND FIRST zz.\nDISPLAY zz.ka.";
    let mut with_file = base.clone();
    with_file.databases = &["dba", "dbb", "zz"];
    with_file.files.push(("zz.df", table("ka", &["k"], &[])));
    let no_file = reordered(&base, &["dba", "dbb", "zz"]);
    let alias = base.clone().aliases("zz = \"dbb\"");
    for head in [with_file, no_file, alias] {
        let ws = Workspace::new(&base, &head, &[("a.p", program)]);
        let (_, report) = ws.json();
        assert_eq!(layout_paths(&report), ["a.p"], "{report:#}");
        assert_eq!(report["diagnostics"]["affected"], 1, "{report:#}");
    }
}

#[test]
fn a_use_that_no_longer_resolves_is_a_conflict_of_kind_breaks_and_fails() {
    let holds = |tables: &[&str]| {
        let tables = tables.iter().map(|name| table(name, &["a"], &[]));
        tables.collect::<String>()
    };
    let base = Side::new(
        &["dba", "dbb"],
        &[("dba.df", &holds(&["cust", "wzb"])), ("dbb.df", &dbb())],
    );
    let head = replaced(&base, "dba.df", holds(&["cust"]));
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST wzb.\n")]);
    let (code, report) = ws.json();
    assert_eq!(code, Some(1), "{report:#}");
    assert_eq!(
        conflicts(&report),
        [("wzb", "breaks", "a.p:1")],
        "{report:#}"
    );
    let text = String::from_utf8(ws.check("HEAD~1", &[]).stdout).unwrap();
    assert!(text.contains("`wzb` names nothing"), "{text}");
}

#[test]
fn a_use_that_a_new_name_and_a_dropped_one_both_reach_is_one_row() {
    let holds = |name: &str| table(name, &["a"], &[]);
    let base = Side::new(
        &["dba", "dbb"],
        &[("dba.df", &holds("wzba")), ("dbb.df", &dbb())],
    );
    let head = replaced(&base, "dba.df", holds("wzbb"));
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST wzb.\n")]);
    let (_, report) = ws.json();
    assert_eq!(conflicts(&report).len(), 1, "{report:#}");
}

#[test]
fn a_table_added_to_the_first_database_lists_the_names_that_dictdb_gives() {
    for (aliases, program) in [
        ("", "IF AVAILABLE dictdb.cust THEN MESSAGE 1."),
        ("app = \"dba\"", "DISPLAY app.cust."),
    ] {
        let base = two().aliases(aliases);
        let head = replaced(&base, "dba.df", dba() + &table("cust", &["c"], &[]));
        let ws = Workspace::new(&base, &head, &[("a.p", program)]);
        let (_, report) = ws.json();
        assert_eq!(report["diagnostics"]["affected"], 1, "{report:#}");
        assert!(!conflicts(&report).is_empty(), "{report:#}");
    }
}

#[test]
fn a_new_order_or_alias_target_moves_the_names_that_go_through_them() {
    let base = two();
    expect_moved(&Moved {
        head: reordered(&base, &["dbb", "dba"]),
        base,
        listed: &["FIND FIRST dictdb.cust."],
        stays: &["FIND FIRST dba.cust."],
    });
    let base = two().aliases("app = \"dba\"");
    let head = two().aliases("app = \"dbb\"");
    let notes = expect_moved(&Moved {
        base,
        head,
        listed: &["FIND FIRST app.cust."],
        stays: &["FIND FIRST dba.cust."],
    });
    assert_eq!(
        notes,
        ["layout: the database of the alias `app` was dba and is dbb"]
    );
}

#[test]
fn a_database_that_gains_its_first_file_adds_each_of_its_tables() {
    let base = with_audit();
    let mut head = base.clone();
    head.files.push(("audit.df", table("trail", &["t"], &[])));
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST trail.\n")]);
    let (_, report) = ws.json();
    assert_eq!(report["changes"], 1, "{report:#}");
    assert_eq!(
        notes(&report),
        ["layout: `audit` had no schema file and has one"]
    );
    assert_eq!(layout_paths(&report), ["a.p"], "{report:#}");
}

#[test]
fn a_qualifier_that_becomes_a_database_moves_the_names_under_it() {
    let base = two().aliases("app = \"dba\"");
    let mut new_database = base.clone();
    new_database.databases = &["dba", "dbb", "xx"];
    new_database
        .files
        .push(("xx.df", table("other", &["o"], &[])));
    new_database.files[0].1 = dba() + &sequence("seqa");
    let mut base = base;
    base.files[0].1 = dba() + &sequence("seqa");
    expect_moved(&Moved {
        head: new_database,
        base: base.clone(),
        listed: &[
            "FIND FIRST xx.acct.",
            "DEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, xx).",
            "FIND FIRST onlyb.",
        ],
        stays: &["FIND FIRST dba.acct.\nDEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, dba)."],
    });
    let alias = base.clone().aliases("app = \"dba\", xx = \"dba\"");
    expect_moved(&Moved {
        base: base.clone(),
        head: alias,
        listed: &["DEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, xx)."],
        stays: &[],
    });
    let mut retargeted = base.clone().aliases("app = \"dbb\"");
    expect_moved(&Moved {
        base: base.clone(),
        head: retargeted.clone(),
        listed: &["DEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, app)."],
        stays: &["DEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, dba)."],
    });
    retargeted = reordered(&base, &["dbb", "dba"]);
    expect_moved(&Moved {
        base,
        head: retargeted,
        listed: &["DEFINE VARIABLE i AS INT64.\ni = DYNAMIC-NEXT-VALUE(\"seqa\", \"dictdb\")."],
        stays: &["DEFINE VARIABLE i AS INT64.\ni = NEXT-VALUE(seqa, dba)."],
    });
}

#[test]
fn a_new_file_of_a_database_that_had_one_is_no_layout_change() {
    let base = two();
    let mut head = base.clone();
    head.mapped = "\"db/more.df\" = \"dba\"";
    head.files.push(("more.df", table("more", &["m"], &[])));
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST customer.\n")]);
    let (_, report) = ws.json();
    assert!(notes(&report).is_empty(), "{report:#}");
    assert!(layout_paths(&report).is_empty(), "{report:#}");
    assert_eq!(report["changes"], 1, "{report:#}");
}

// `dbb.fa` is the field `fa` of the table `dbb` of `dba` until `dbb` is also a
// database name.
#[test]
fn a_new_database_or_alias_takes_over_a_qualifier_that_was_a_table() {
    let dba = dba() + &table("dbb", &["fa"], &[]);
    let base = Side::new(
        &["dba", "dbc"],
        &[("dba.df", &dba), ("dbc.df", &table("other", &["o"], &[]))],
    );
    let mut with_file = base.clone();
    with_file.databases = &["dba", "dbc", "dbb"];
    with_file.files.push(("dbb.df", table("fa", &["x"], &[])));
    let no_file = reordered(&base, &["dba", "dbc", "dbb"]);
    let alias = base.clone().aliases("dbb = \"dbc\"");
    for head in [with_file, no_file, alias] {
        let ws = Workspace::new(&base, &head, &[("a.p", "DISPLAY dbb.fa.\n")]);
        let (_, report) = ws.json();
        assert_eq!(layout_paths(&report), ["a.p"], "{report:#}");
        assert_eq!(report["diagnostics"]["affected"], 1, "{report:#}");
    }
}

// `wz` means the table of `dbb`. With `dba.wzb` gone as well it names nothing,
// so it is a use of both dropped tables.
#[test]
fn the_uses_of_dropped_tables_are_those_that_break_when_all_are_gone() {
    let holds = |name: &str| table(name, &["a"], &[]);
    let base = Side::new(
        &["dba", "dbb"],
        &[
            ("dba.df", &(holds("keep") + &holds("wzb"))),
            ("dbb.df", &(dbb() + &holds("wz"))),
        ],
    );
    let head = replaced(&replaced(&base, "dba.df", holds("keep")), "dbb.df", dbb());
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST wz.\n")]);
    let (_, report) = ws.json();
    for object in ["table dbb.wz", "table dba.wzb"] {
        assert_eq!(uses(&report, object)["state"], "used", "{report:#}");
    }
}

/// Read as one database, the `acct` of `dbb` replaces that of `dba`, and the
/// field that only `dba` had is in no schema that the check compares.
#[test]
fn a_base_of_two_databases_that_cannot_be_read_as_one_is_refused() {
    let shared_sequence = |name: &str| sequence("seqone") + &table(name, &["ka"], &[]);
    let cases = [
        // A table of one name, and `ka` is lost.
        (two(), "SCHEMA0010"),
        // A sequence of one name.
        (
            Side::new(
                &["dba", "dbb"],
                &[
                    ("dba.df", &shared_sequence("one")),
                    ("dbb.df", &shared_sequence("two")),
                ],
            ),
            "SCHEMA0010",
        ),
    ];
    let kept = dbb() + &table("customer", &["region", "id"], &["regionidx"]);
    let head = Side::new(&[], &[("shop.df", &kept)]);
    for (base, code) in cases {
        let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST customer.\n")]);
        let output = ws.check("HEAD~1", &[]);
        let said = String::from_utf8(output.stderr).unwrap();
        assert_eq!(output.status.code(), Some(2), "{said}");
        assert!(
            said.contains(code)
                && said.contains("two or more databases and the new schema has one"),
            "{said}"
        );
    }

    // With no object of one name the two databases are read as one.
    let base = Side::new(
        &["dba", "dbb"],
        &[
            ("dba.df", &table("one", &["ka"], &[])),
            ("dbb.df", &table("two", &["kb"], &[])),
        ],
    );
    let head = Side::new(&[], &[("shop.df", &table("one", &["ka"], &[]))]);
    let ws = Workspace::new(&base, &head, &[("a.p", "FIND FIRST two.\n")]);
    let (code, report) = ws.json();
    assert_eq!(code, Some(1), "{report:#}");
    assert!(
        notes(&report)[0].starts_with("the base has two or more databases"),
        "{report:#}"
    );
}
