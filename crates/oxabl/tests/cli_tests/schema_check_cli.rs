//! `oxabl db check --against <base>` through the binary: the base as a git
//! revision, a `.df` file or a folder; the uses of dropped and renamed objects;
//! the names that an added field makes ambiguous; the diagnostics the code gets
//! under the new schema; the exit codes and the JSON.
//!
//! Every workspace is a temporary folder under a temporary directory that holds
//! the git ceiling, so no test reads a repository above it.

use std::path::PathBuf;
use std::process::{Command, Output};

use serde_json::Value;

const CONFIG: &str = "[workspace]\nname = \"shop\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";

/// A schema with a table, three fields, a primary and a second index, and a
/// sequence. `{region}` and `{sequence}` are filled in or left out.
fn schema(region: &str, sequence: &str, label: &str) -> String {
    format!(
        "ADD TABLE \"customer\"\n  AREA \"Data\"\n  LABEL \"{label}\"\n\n\
         ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
         ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
         {region}\
         ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"CustNum\" ASCENDING\n\n\
         {sequence}.\n"
    )
}

const REGION: &str = "ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n";
const NEXT_CUST: &str = "ADD SEQUENCE \"NextCust\"\n  INITIAL 0\n\n";

/// Reads `customer.Region` and `customer.CustNam` (a prefix of `CustName`), and
/// takes the next value of `NextCust`.
const A: &str = "DEFINE VARIABLE i AS INT64 NO-UNDO.\n\
    FIND FIRST customer NO-LOCK.\n\
    DISPLAY customer.Region.\n\
    DISPLAY customer.CustNam.\n\
    i = NEXT-VALUE(NextCust).\n";

struct Workspace {
    /// Holds the git ceiling: the workspace is `root`, one level below.
    tmp: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(schema_text: &str, programs: &[(&str, &str)]) -> Workspace {
        let tmp = tempfile::tempdir().unwrap();
        // The paths of the report are shown below the root that the binary
        // finds, which is a canonical path.
        let root = oxabl_common::canonical_path(tmp.path()).unwrap().join("ws");
        std::fs::create_dir_all(root.join("db")).unwrap();
        let workspace = Workspace { tmp, root };
        workspace.write("oxabl.toml", CONFIG);
        workspace.write("db/shop.df", schema_text);
        for (name, text) in programs {
            workspace.write(name, text);
        }
        workspace
    }

    fn write(&self, name: &str, text: &str) {
        std::fs::write(self.root.join(name), text).unwrap();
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
        if !self.root.join(".git").exists() {
            self.git(&["init", "-q"]);
        }
        self.git(&["add", "."]);
        self.git(&["commit", "-q", "-m", message]);
    }

    /// The workspace with a base commit, then the schema `after` (a second
    /// commit).
    fn two_commits(before: &str, after: &str, programs: &[(&str, &str)]) -> Workspace {
        let workspace = Workspace::new(before, programs);
        workspace.commit("base");
        workspace.write("db/shop.df", after);
        workspace.commit("change");
        workspace
    }

    fn check(&self, args: &[&str]) -> Output {
        self.check_at(&self.root, args)
    }

    fn check_at(&self, path: &std::path::Path, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .args(["db", "check"])
            .arg(path)
            .args(args)
            .env("GIT_CEILING_DIRECTORIES", self.tmp.path())
            .output()
            .unwrap()
    }

    fn json(&self, args: &[&str]) -> (Option<i32>, Value) {
        let mut all = args.to_vec();
        all.push("--json");
        let output = self.check(&all);
        let text = out(&output);
        let value =
            serde_json::from_str(&text).unwrap_or_else(|e| panic!("{e}: {text}\n{}", err(&output)));
        (output.status.code(), value)
    }
}

fn out(output: &Output) -> String {
    String::from_utf8(output.stdout.clone()).unwrap()
}

fn err(output: &Output) -> String {
    String::from_utf8(output.stderr.clone()).unwrap()
}

/// The `uses` row of `object`.
fn row<'a>(json: &'a Value, object: &str) -> &'a Value {
    json["uses"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["object"] == object)
        .unwrap_or_else(|| panic!("no uses row for {object}: {json:#}"))
}

#[test]
fn a_dropped_field_that_the_code_uses_is_reported_with_the_use_and_the_new_diagnostic() {
    // The compiler refuses `a.p` too: error 201, unknown field `Region` (step WI01).
    let ws = Workspace::two_commits(
        &schema(REGION, "", "c"),
        &schema("", "", "c"),
        &[("a.p", A)],
    );
    let output = ws.check(&["--against", "HEAD~1"]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let text = out(&output);
    assert!(
        text.contains("field customer.Region (dropped): used in 1 place\n    a.p:3\n"),
        "{text}"
    );
    // The code gets a diagnostic that it did not have under the base schema.
    assert!(
        text.contains("a.p:3: warning[LINT0003]: unknown field `Region`"),
        "{text}"
    );
}

#[test]
fn the_usage_is_built_against_the_base_schema() {
    // Against the new schema `customer.Region` no longer resolves, so no use of
    // it would be found: the row of the dropped field must hold its place.
    let ws = Workspace::two_commits(
        &schema(REGION, "", "c"),
        &schema("", "", "c"),
        &[("a.p", A)],
    );
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1));
    let region = row(&json, "field customer.Region");
    assert_eq!(region["count"], 1, "{json:#}");
    assert_eq!(region["places"], serde_json::json!(["a.p:3"]));
    assert_eq!(region["state"], "used");
}

#[test]
fn a_renamed_table_with_a_hint_is_one_renamed_object_and_not_a_drop_and_an_add() {
    // The compiler refuses each program that names `customer`: error 725, unknown
    // or ambiguous table (step WI02).
    let before = schema(REGION, "", "c");
    let after = before
        .replace("ADD TABLE \"customer\"", "ADD TABLE \"client\"")
        .replace("OF \"customer\"", "OF \"client\"")
        .replace("ON \"customer\"", "ON \"client\"");
    let ws = Workspace::two_commits(&before, &after, &[("a.p", A)]);
    ws.write("renames.txt", "T,customer,client\n");
    let hints = ws.root.join("renames.txt");
    let (code, json) = ws.json(&["--against", "HEAD~1", "--renames", hints.to_str().unwrap()]);
    assert_eq!(code, Some(1));
    let table = row(&json, "table customer");
    assert_eq!(table["change"], "renamed to client", "{json:#}");
    assert!(table["count"].as_u64().unwrap() >= 2, "{json:#}");
    // Without the hint the same files are a dropped table and an added one.
    let (_, unhinted) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(row(&unhinted, "table customer")["change"], "dropped");
}

#[test]
fn an_added_field_that_makes_a_written_prefix_ambiguous_is_a_conflict() {
    // The compiler refuses `customer.CustNam` too: error 3509, `CustNam` matches
    // more than one field (step WI04).
    let before = schema(REGION, "", "c");
    let after = before.replace(
        REGION,
        &format!("{REGION}ADD FIELD \"CustNameAlt\" OF \"customer\" AS character\n  ORDER 40\n\n"),
    );
    let ws = Workspace::two_commits(&before, &after, &[("a.p", A)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1), "{json:#}");
    let conflicts = json["conflicts"].as_array().unwrap();
    assert_eq!(conflicts.len(), 1, "{json:#}");
    assert_eq!(conflicts[0]["name"], "customer.CustNameAlt");
    assert_eq!(conflicts[0]["kind"], "ambiguous");
    assert_eq!(conflicts[0]["place"], "a.p:4");
    assert_eq!(conflicts[0]["written"], "CustNam");
    // Nothing was dropped or renamed.
    assert_eq!(json["uses"], serde_json::json!([]));
    let text = out(&ws.check(&["--against", "HEAD~1"]));
    assert!(text.contains("a.p:4 customer.CustNameAlt:"), "{text}");
}

#[test]
fn a_dropped_sequence_is_used_where_the_graph_has_an_edge_of_its_name() {
    // The compiler refuses `NEXT-VALUE(NextCust)` too: error 3588, sequence not
    // found (step WI05).
    let ws = Workspace::two_commits(
        &schema(REGION, NEXT_CUST, "c"),
        &schema(REGION, "", "c"),
        &[("a.p", A)],
    );
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1), "{json:#}");
    let sequence = row(&json, "sequence NextCust");
    assert_eq!(sequence["count"], 1);
    assert_eq!(sequence["places"], serde_json::json!(["a.p:5"]));
    // A sequence is counted by file: two reads in one file are one use.
    let text = out(&ws.check(&["--against", "HEAD~1"]));
    assert!(
        text.contains("sequence NextCust (dropped): used in 1 file\n"),
        "{text}"
    );
}

#[test]
fn a_renamed_sequence_with_a_hint_is_one_renamed_object_and_not_a_drop_and_an_add() {
    // The `S,old,new` line of the rename file of `dump_inc.p` (step RN01).
    let before = schema(REGION, NEXT_CUST, "c");
    let after = schema(REGION, &NEXT_CUST.replace("NextCust", "NextClient"), "c");
    let ws = Workspace::two_commits(&before, &after, &[("a.p", A)]);
    ws.write("renames.txt", "S,NextCust,NextClient\n");
    let hints = ws.root.join("renames.txt");
    let (code, json) = ws.json(&["--against", "HEAD~1", "--renames", hints.to_str().unwrap()]);
    assert_eq!(code, Some(1), "{json:#}");
    let sequence = row(&json, "sequence NextCust");
    assert_eq!(sequence["change"], "renamed to NextClient", "{json:#}");
    assert_eq!(sequence["count"], 1);
    assert_eq!(sequence["places"], serde_json::json!(["a.p:5"]));
    assert_eq!(json["hintProblems"], serde_json::json!([]), "{json:#}");
    // Without the hint the same files are a dropped sequence and an added one.
    let (_, unhinted) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(row(&unhinted, "sequence NextCust")["change"], "dropped");
}

#[test]
fn a_file_or_folder_as_the_path_still_reads_the_whole_workspace() {
    // `b.p` and `sub/c.p` are the only readers of the dropped sequence.
    let reader = "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(NextCust).\n";
    let ws = Workspace::new(
        &schema(REGION, NEXT_CUST, "c"),
        &[("a.p", A), ("b.p", reader)],
    );
    std::fs::create_dir_all(ws.root.join("sub")).unwrap();
    ws.write("sub/c.p", reader);
    ws.commit("base");
    ws.write("db/shop.df", &schema(REGION, "", "c"));
    ws.commit("change");
    for path in [ws.root.clone(), ws.root.join("a.p"), ws.root.join("sub")] {
        let output = ws.check_at(&path, &["--against", "HEAD~1", "--json"]);
        let json: Value = serde_json::from_str(&out(&output)).unwrap();
        // Used in the three files, wherever the path points: never "not used".
        let sequence = row(&json, "sequence NextCust");
        assert_eq!(
            (sequence["count"].as_u64(), sequence["state"].as_str()),
            (Some(3), Some("used")),
            "path {}: {json:#}",
            path.display()
        );
        assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    }
}

#[test]
fn a_dynamic_sequence_call_makes_a_dropped_sequence_not_known_and_a_plain_one_does_not() {
    let dynamic = "DEFINE VARIABLE n AS CHARACTER NO-UNDO.\nDEFINE VARIABLE i AS INT64 NO-UNDO.\n\
                   i = DYNAMIC-NEXT-VALUE(n, \"db\").\n";
    let plain_other = "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = NEXT-VALUE(OtherSeq).\n";
    let before = schema(
        REGION,
        &format!("{NEXT_CUST}ADD SEQUENCE \"OtherSeq\"\n  INITIAL 0\n\n"),
        "c",
    );
    let after = schema(REGION, "ADD SEQUENCE \"OtherSeq\"\n  INITIAL 0\n\n", "c");
    // The dynamic call can read any sequence: no use is found and it is not
    // known that none exists.
    let ws = Workspace::two_commits(&before, &after, &[("d.p", dynamic)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(0), "{json:#}");
    let sequence = row(&json, "sequence NextCust");
    assert_eq!(
        (sequence["count"].as_u64(), sequence["state"].as_str()),
        (Some(0), Some("not known"))
    );
    // Control: a plain read of another sequence is no gap for `NextCust`, and a
    // dynamic call with the literal name of another sequence is none either.
    let literal_other =
        "DEFINE VARIABLE i AS INT64 NO-UNDO.\ni = DYNAMIC-NEXT-VALUE(\"OtherSeq\").\n";
    for program in [plain_other, literal_other] {
        let ws = Workspace::two_commits(&before, &after, &[("p.p", program)]);
        let (code, json) = ws.json(&["--against", "HEAD~1"]);
        assert_eq!(code, Some(0), "{program}: {json:#}");
        let sequence = row(&json, "sequence NextCust");
        assert_eq!(
            (sequence["count"].as_u64(), sequence["state"].as_str()),
            (Some(0), Some("not used")),
            "{program}"
        );
    }
}

#[test]
fn a_dropped_index_is_used_where_a_search_chooses_it() {
    // The compiler refuses a `USE-INDEX` of an index that is gone: error 229
    // (step WI06).
    let index = "ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  \
                 INDEX-FIELD \"Region\" ASCENDING\n\n";
    let before = schema(REGION, "", "c").replace(".\n", &format!("{index}.\n"));
    let after = schema(REGION, "", "c");
    let by_index = "FOR EACH customer NO-LOCK USE-INDEX Region:\nEND.\n";
    let ws = Workspace::two_commits(&before, &after, &[("a.p", by_index)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1), "{json:#}");
    let region = row(&json, "index customer.Region");
    assert_eq!(region["places"], serde_json::json!(["a.p:1"]), "{json:#}");
    assert_eq!(region["state"], "used");
    // Control: an index that no search chooses is not used.
    let quiet = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n";
    let ws = Workspace::two_commits(&before, &after, &[("a.p", quiet)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(0), "{json:#}");
    assert_eq!(row(&json, "index customer.Region")["state"], "not used");
}

#[test]
fn a_changed_data_type_shows_as_a_new_diagnostic_where_the_field_is_assigned() {
    // The compiler refuses a program that uses the field with its old data type:
    // error 223, incompatible data types (step WI03). It does so for an
    // expression too (`customer.CustName + "x"`), which no rule of oxabl reports:
    // a known gap, listed in `docs/design/schema-check.md`.
    let before = schema(REGION, "", "c");
    let after = before.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character",
        "ADD FIELD \"CustName\" OF \"customer\" AS integer",
    );
    let assigned = "DEFINE VARIABLE s AS CHARACTER NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
                    s = customer.CustName.\n";
    let ws = Workspace::two_commits(&before, &after, &[("a.p", assigned)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1), "{json:#}");
    let added = &json["diagnostics"]["files"][0]["added"][0];
    assert_eq!(added["code"], "LINT0004", "{json:#}");
    assert_eq!(added["place"], "a.p:3");
    // A data type change drops nothing and renames nothing.
    assert_eq!(json["uses"], serde_json::json!([]));
}

#[test]
fn a_changed_data_type_lists_every_reader_of_the_field_as_not_known_and_does_not_fail() {
    // After the change the compiler refuses `customer.CustNum + 1` as an
    // incompatible expression (step WI03); oxabl does not type every expression.
    let reads_number = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNum + 1.\n";
    let reads_name = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
    let before = schema("", "", "c");
    let after = before.replace(
        "\"CustNum\" OF \"customer\" AS integer",
        "\"CustNum\" OF \"customer\" AS character",
    );
    assert_ne!(before, after);
    let ws = Workspace::two_commits(
        &before,
        &after,
        &[("num.p", reads_number), ("name.p", reads_name)],
    );
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    // Printed, as an `unsure` conflict is, and not a failure.
    assert_eq!(code, Some(0), "{json:#}");
    let unknown = json["notKnown"].as_array().unwrap();
    assert_eq!(unknown.len(), 1, "{json:#}");
    assert_eq!(unknown[0]["path"], "num.p");
    assert_eq!(unknown[0]["field"], "customer.CustNum");
    assert_eq!(
        unknown[0]["reason"],
        "the data type changes; oxabl does not type every expression"
    );
    let text = out(&ws.check(&["--against", "HEAD~1"]));
    assert!(
        text.contains("num.p: customer.CustNum: the data type changes"),
        "{text}"
    );
    assert!(!text.contains("name.p"), "{text}");
    // The run does not claim that nothing breaks.
    assert!(!text.contains("nothing in the code breaks"), "{text}");

    // Control: a change that keeps the data type lists no program.
    let relabelled = schema("", "", "other");
    let ws = Workspace::two_commits(&before, &relabelled, &[("num.p", reads_number)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(0), "{json:#}");
    assert_eq!(json["notKnown"], serde_json::json!([]));
}

#[test]
fn a_change_that_breaks_nothing_exits_0() {
    // The compiler refuses none of the programs either (step WI07).
    let ws = Workspace::two_commits(
        &schema(REGION, NEXT_CUST, "before"),
        &schema(REGION, NEXT_CUST, "after"),
        &[("a.p", A)],
    );
    let output = ws.check(&["--against", "HEAD~1"]);
    assert_eq!(
        output.status.code(),
        Some(0),
        "{}{}",
        out(&output),
        err(&output)
    );
    let text = out(&output);
    assert!(text.contains("nothing in the code breaks"), "{text}");
    let (_, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(json["failed"], false);
    assert_eq!(json["changes"], 1);
}

#[test]
fn equal_schemas_exit_0() {
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    ws.commit("base");
    let (code, json) = ws.json(&["--against", "HEAD"]);
    assert_eq!(code, Some(0));
    assert_eq!(json["changes"], 0);
    assert_eq!(json["failed"], false);
}

#[test]
fn a_df_file_and_a_folder_are_bases() {
    let ws = Workspace::new(&schema("", "", "c"), &[("a.p", A)]);
    let old = ws.root.join("old.df");
    std::fs::write(&old, schema(REGION, "", "c")).unwrap();
    let (code, json) = ws.json(&["--against", old.to_str().unwrap()]);
    assert_eq!(code, Some(1), "{json:#}");
    assert_eq!(row(&json, "field customer.Region")["count"], 1);

    let folder = ws.root.join("old");
    std::fs::create_dir_all(&folder).unwrap();
    std::fs::write(folder.join("shop.df"), schema(REGION, "", "c")).unwrap();
    let (code, json) = ws.json(&["--against", folder.to_str().unwrap()]);
    assert_eq!(code, Some(1), "{json:#}");
    assert_eq!(row(&json, "field customer.Region")["count"], 1);
}

#[test]
fn a_root_that_is_not_in_a_git_work_tree_exits_2() {
    let ws = Workspace::new(&schema("", "", "c"), &[("a.p", A)]);
    let output = ws.check(&["--against", "HEAD"]);
    assert_eq!(output.status.code(), Some(2), "{}", out(&output));
    assert!(
        err(&output).contains("is not in a git work tree"),
        "{}",
        err(&output)
    );
    assert_eq!(out(&output), "");
}

#[test]
fn a_revision_that_git_does_not_know_exits_2() {
    let ws = Workspace::two_commits(
        &schema(REGION, "", "c"),
        &schema("", "", "c"),
        &[("a.p", A)],
    );
    let output = ws.check(&["--against", "no-such-revision"]);
    assert_eq!(output.status.code(), Some(2));
    assert!(
        err(&output).contains("no-such-revision"),
        "{}",
        err(&output)
    );
    // A revision cannot be an option of git.
    let output = ws.check(&["--against=--output=x"]);
    assert_eq!(output.status.code(), Some(2));
    assert!(!ws.root.join("x").exists());
}

#[test]
fn a_delta_that_the_change_adds_is_not_in_the_base() {
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    ws.commit("base");
    // The change adds the delta file and names it in the configuration.
    ws.write(
        "db/delta.df",
        "DROP FIELD \"Region\" OF \"customer\"\n\n.\n",
    );
    ws.write(
        "oxabl.toml",
        &CONFIG.replace("\"db/shop.df\"", "\"db/shop.df\", \"db/delta.df\""),
    );
    let (code, json) = ws.json(&["--against", "HEAD"]);
    assert_eq!(code, Some(1), "{json:#}");
    assert_eq!(row(&json, "field customer.Region")["count"], 1);
    // The delta is new: the change has no other difference.
    assert_eq!(json["changes"], 1, "{json:#}");
}

#[test]
fn a_folder_of_the_base_configuration_is_read_at_the_revision() {
    let folder_config = CONFIG.replace("\"db/shop.df\"", "\"db\"");
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    ws.write("oxabl.toml", &folder_config);
    ws.commit("base");
    // A file that the folder gains is not in the base.
    ws.write(
        "db/zdelta.df",
        "DROP FIELD \"Region\" OF \"customer\"\n\n.\n",
    );
    let (code, json) = ws.json(&["--against", "HEAD"]);
    assert_eq!(code, Some(1), "{json:#}");
    assert_eq!(row(&json, "field customer.Region")["count"], 1);
}

#[test]
fn a_file_that_the_configuration_at_the_revision_names_and_the_revision_lacks_exits_2() {
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    ws.write(
        "oxabl.toml",
        &CONFIG.replace("\"db/shop.df\"", "\"db/shop.df\", \"db/more.df\""),
    );
    // The file is on disk and is not in the commit.
    ws.write("db/more.df", ".\n");
    ws.git(&["init", "-q"]);
    ws.git(&["add", "oxabl.toml", "db/shop.df", "a.p"]);
    ws.git(&["commit", "-q", "-m", "base"]);
    let output = ws.check(&["--against", "HEAD"]);
    assert_eq!(output.status.code(), Some(2), "{}", out(&output));
    assert!(
        err(&output).contains("has no schema file db/more.df"),
        "{}",
        err(&output)
    );
}

#[test]
fn a_revision_with_no_configuration_exits_2() {
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    // The configuration is new: the base has no schema file to read.
    ws.git(&["init", "-q"]);
    ws.git(&["add", "db/shop.df", "a.p"]);
    ws.git(&["commit", "-q", "-m", "base"]);
    let output = ws.check(&["--against", "HEAD"]);
    assert_eq!(output.status.code(), Some(2), "{}", out(&output));
    assert!(
        err(&output).contains("has no oxabl.toml"),
        "{}",
        err(&output)
    );
}

#[test]
fn the_df_rules_name_the_places_of_the_uses() {
    // The delta is a second configured file; the base commit has it empty.
    let config = CONFIG.replace("\"db/shop.df\"", "\"db/shop.df\", \"db/delta.df\"");
    // `b.p` writes `CustNa` for `CustName`: the new field `CustNa` takes the name.
    let abbreviated = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let ws = Workspace::new(
        &schema(REGION, "", "c"),
        &[("a.p", A), ("b.p", abbreviated)],
    );
    ws.write("oxabl.toml", &config);
    ws.write("db/delta.df", ".\n");
    ws.commit("base");
    ws.write(
        "db/delta.df",
        "DROP FIELD \"Region\" OF \"customer\"\n\n\
         ADD FIELD \"CustNa\" OF \"customer\" AS character\n  ORDER 40\n\n.\n",
    );
    ws.commit("delta");
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1), "{json:#}");
    let findings = json["findings"].as_array().unwrap();
    let message = |code: &str| {
        findings
            .iter()
            .find(|f| f["code"] == code)
            .map(|f| f["message"].as_str().unwrap().to_string())
            .unwrap_or_else(|| panic!("no {code}: {json:#}"))
    };
    assert!(
        message("DF013").starts_with(
            "`DROP FIELD \"Region\" OF \"customer\"` drops a field that 1 place of the code uses, \
             such as a.p:3"
        ),
        "{}",
        message("DF013")
    );
    // DF012 is about the added `CustNa`; the use that it would rebind is named.
    assert!(
        message("DF012").ends_with("; 1 use would break, such as b.p:2"),
        "{}",
        message("DF012")
    );
    assert_eq!(findings[0]["file"], "db/delta.df");
    assert_eq!(findings[0]["line"], 1);
}

#[test]
fn a_finding_on_an_object_that_the_change_leaves_alone_is_not_reported() {
    // The file adds a second table with no unique index (DF009) in the base and
    // in the new schema. The change is a label of `customer`: DF009 on the
    // other table is not about a changed object.
    let extra = "ADD TABLE \"loose\"\n  AREA \"Data\"\n\n";
    let before = schema(REGION, "", "before").replace(".\n", &format!("{extra}.\n"));
    let after = schema(REGION, "", "after").replace(".\n", &format!("{extra}.\n"));
    let ws = Workspace::two_commits(&before, &after, &[("a.p", A)]);
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(0), "{json:#}");
    assert_eq!(json["findings"], serde_json::json!([]));
}

fn encrypted_bytes() -> Vec<u8> {
    let mut bytes = vec![0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];
    let mut state = 0x9e37_79b9_7f4a_7c15_u64;
    for _ in 0..400 {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        bytes.push((state >> 24) as u8);
    }
    bytes
}

#[test]
fn a_file_that_could_not_be_analysed_makes_an_unused_object_not_known() {
    let before = schema(REGION, "", "c");
    let after = schema("", "", "c");
    let quiet = "MESSAGE \"nothing\".\n";
    let ws = Workspace::two_commits(&before, &after, &[("quiet.p", quiet)]);
    let (_, json) = ws.json(&["--against", "HEAD~1"]);
    // Control: with every file read, nothing uses the field.
    assert_eq!(
        row(&json, "field customer.Region")["state"],
        "not used",
        "{json:#}"
    );

    std::fs::write(ws.root.join("enc.p"), encrypted_bytes()).unwrap();
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(0), "{json:#}");
    assert_eq!(
        row(&json, "field customer.Region")["state"],
        "not known",
        "{json:#}"
    );
    // The file is named, never counted as safe.
    let unanalysed = json["diagnostics"]["unanalysed"].as_array().unwrap();
    assert!(
        unanalysed
            .iter()
            .any(|row| row["path"].as_str().unwrap().ends_with("enc.p")),
        "{json:#}"
    );
}

#[test]
fn the_json_has_the_four_lists_and_the_text_has_the_same_facts() {
    let ws = Workspace::two_commits(
        &schema(REGION, NEXT_CUST, "c"),
        &schema("", "", "c"),
        &[("a.p", A)],
    );
    let (code, json) = ws.json(&["--against", "HEAD~1"]);
    assert_eq!(code, Some(1));
    for key in ["findings", "uses", "conflicts"] {
        assert!(json[key].is_array(), "{key}: {json:#}");
    }
    assert!(json["diagnostics"]["files"].is_array(), "{json:#}");
    assert_eq!(json["failed"], true);
    assert!(json["base"].as_str().unwrap().contains("HEAD~1"));
    // The text and the JSON are made of one report.
    let text = out(&ws.check(&["--against", "HEAD~1"]));
    for object in ["field customer.Region", "sequence NextCust"] {
        assert!(text.contains(object), "{text}");
    }
}

/// A `git` that says far more on its error stream than is kept must still be
/// read to its end: when the pipe closes early, git dies of the closed pipe
/// and a call that succeeded counts as a failure.
#[cfg(unix)]
#[test]
fn a_git_that_writes_a_lot_to_its_error_stream_still_gives_its_answer() {
    use std::os::unix::fs::PermissionsExt;
    let ws = Workspace::new(&schema(REGION, "", "c"), &[("a.p", A)]);
    let bin = ws.tmp.path().join("bin");
    std::fs::create_dir_all(&bin).unwrap();
    let fake = bin.join("git");
    // The shell builtin dies of the closed pipe, as git does.
    std::fs::write(
        &fake,
        "#!/bin/sh\ni=0\nwhile [ $i -lt 400 ]; do printf '%01000d' 0 >&2; i=$((i+1)); done\n\
         echo true\n",
    )
    .unwrap();
    std::fs::set_permissions(&fake, std::fs::Permissions::from_mode(0o755)).unwrap();
    let path = format!(
        "{}:{}",
        bin.display(),
        std::env::var("PATH").unwrap_or_default()
    );
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["db", "check"])
        .arg(&ws.root)
        .args(["--against", "HEAD"])
        .env("PATH", path)
        .env("GIT_CEILING_DIRECTORIES", ws.tmp.path())
        .output()
        .unwrap();
    // The first call of git answered `true`: the failure is a later one.
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    assert!(
        !err(&output).contains("is not in a git work tree"),
        "{}",
        err(&output)
    );
}
