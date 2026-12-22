//! `oxabl db diff` through the binary: the exit codes, the text, the JSON, the
//! rename file, folders as sides, and that the bare `oxabl schema` is as it was.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use serde_json::Value;

const TABLE: &str = "ADD TABLE \"t\"\n  LABEL \"first\"\nADD FIELD \"f\" OF \"t\" AS integer\n";
const CHANGED: &str = "ADD TABLE \"t\"\n  LABEL \"second\"\nADD FIELD \"f\" OF \"t\" AS integer\n";

fn oxabl(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .output()
        .unwrap()
}

fn db_diff(args: &[&Path]) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command.args(["db", "diff"]).args(args);
    command.output().unwrap()
}

fn write(dir: &Path, name: &str, text: &str) -> PathBuf {
    let path = dir.join(name);
    std::fs::write(&path, text).unwrap();
    path
}

fn out(output: &Output) -> String {
    String::from_utf8(output.stdout.clone()).unwrap()
}

fn err(output: &Output) -> String {
    String::from_utf8(output.stderr.clone()).unwrap()
}

fn fixture(name: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../oxabl_schema/fixtures/delta/dump-inc")
        .join(name)
}

#[test]
fn equal_files_exit_0_and_print_nothing() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", TABLE);
    let output = db_diff(&[&a, &b]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    assert_eq!(out(&output), "");
}

#[test]
fn a_difference_exits_1_and_prints_one_line_for_each_change() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(
        tmp.path(),
        "b.df",
        &format!("{CHANGED}ADD FIELD \"g\" OF \"t\" AS character\n"),
    );
    let output = db_diff(&[&a, &b]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    assert_eq!(
        out(&output),
        "~ table t: LABEL \"first\" -> \"second\"\n+ field t.g\n"
    );
}

#[test]
fn a_missing_path_exits_2_on_either_side() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let missing = tmp.path().join("nope.df");
    for args in [
        [a.as_path(), missing.as_path()],
        [missing.as_path(), a.as_path()],
    ] {
        let output = db_diff(&args);
        assert_eq!(output.status.code(), Some(2));
        assert!(
            err(&output).contains("nope.df is not a file or a folder"),
            "{}",
            err(&output)
        );
        assert_eq!(out(&output), "");
    }
}

#[test]
fn a_file_with_a_load_error_exits_2_and_makes_no_diff() {
    let tmp = tempfile::tempdir().unwrap();
    let good = write(tmp.path(), "good.df", TABLE);
    let other = write(tmp.path(), "other.df", CHANGED);
    // A control: the same pair without the bad directive gives a diff.
    assert_eq!(db_diff(&[&good, &other]).status.code(), Some(1));
    // An error: a field of a table that no `ADD TABLE` made.
    let orphan = write(
        tmp.path(),
        "orphan.df",
        &format!("{TABLE}ADD FIELD \"g\" OF \"nope\" AS integer\n"),
    );
    // A warning that the schema is not what the file says: a directive that the
    // loader reads and does not apply.
    let skipped = write(
        tmp.path(),
        "skipped.df",
        &format!("{TABLE}CHANGE TABLE \"t\" TO \"u\"\n"),
    );
    for (bad, code) in [(&orphan, "SCHEMA0001"), (&skipped, "SCHEMA0020")] {
        for args in [
            [good.as_path(), bad.as_path()],
            [bad.as_path(), good.as_path()],
        ] {
            let output = db_diff(&args);
            assert_eq!(output.status.code(), Some(2), "{code}: {}", err(&output));
            assert!(
                err(&output).contains("can hide a difference"),
                "{}",
                err(&output)
            );
            assert!(err(&output).contains(code), "{}", err(&output));
            assert_eq!(out(&output), "");
        }
    }
}

#[test]
fn a_folder_with_no_df_file_exits_2() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let empty = tmp.path().join("empty");
    std::fs::create_dir(&empty).unwrap();
    let output = db_diff(&[&a, &empty]);
    assert_eq!(output.status.code(), Some(2));
    assert!(
        err(&output).contains("holds no .df file"),
        "{}",
        err(&output)
    );
}

#[test]
fn a_missing_argument_is_a_usage_error() {
    let output = oxabl(&["db", "diff", "only-one.df"]);
    assert_eq!(output.status.code(), Some(2));
}

#[test]
fn a_folder_is_a_schema_and_a_file_is_another_with_the_same_content() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().join("split");
    std::fs::create_dir(&dir).unwrap();
    write(&dir, "1.df", "ADD TABLE \"one\"\n");
    write(
        &dir,
        "2.df",
        "ADD TABLE \"two\"\nADD FIELD \"f\" OF \"two\" AS integer\n",
    );
    write(&dir, "notes.txt", "not a schema file");
    let single = write(
        tmp.path(),
        "all.df",
        "ADD TABLE \"one\"\nADD TABLE \"two\"\nADD FIELD \"f\" OF \"two\" AS integer\n",
    );
    for args in [
        [dir.as_path(), single.as_path()],
        [single.as_path(), dir.as_path()],
    ] {
        let output = db_diff(&args);
        assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    }
    // A control: the folder does read both files.
    let only_one = write(tmp.path(), "one.df", "ADD TABLE \"one\"\n");
    let output = db_diff(&[&dir, &only_one]);
    assert_eq!(output.status.code(), Some(1));
    assert!(out(&output).starts_with("- table two"), "{}", out(&output));
}

#[test]
fn a_physical_attribute_is_marked() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", "ADD TABLE \"t\"\n  AREA \"a\"\n");
    let b = write(tmp.path(), "b.df", "ADD TABLE \"t\"\n  AREA \"b\"\n");
    let output = db_diff(&[&a, &b]);
    assert_eq!(output.status.code(), Some(1));
    assert_eq!(out(&output), "~ table t: AREA \"a\" -> \"b\" (physical)\n");
}

#[test]
fn the_rename_file_pairs_what_it_names() {
    let (a, b, renames) = (fixture("a.df"), fixture("b.df"), fixture("rename.txt"));
    let plain = db_diff(&[&a, &b]);
    assert_eq!(plain.status.code(), Some(1));
    assert!(out(&plain).contains("- table tren\n"), "{}", out(&plain));
    assert!(out(&plain).contains("+ field t1.fnew\n"), "{}", out(&plain));

    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .args(["db", "diff"])
        .arg(&a)
        .arg(&b)
        .arg("--renames")
        .arg(&renames);
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let text = out(&output);
    for want in [
        "> table tren -> tnew\n",
        "> field t1.fold -> t1.fnew\n",
        "> index t1.iold -> t1.irenamed\n",
    ] {
        assert!(text.contains(want), "{text}");
    }
    assert!(!text.contains("- table tren"), "{text}");
    assert_eq!(err(&output), "");
}

#[test]
fn a_sequence_hint_renames_the_sequence_in_the_text_and_in_the_delta() {
    // The `S,old,new` line of the rename file of `dump_inc.p` (step RN01).
    let tmp = tempfile::tempdir().unwrap();
    let a = write(
        tmp.path(),
        "a.df",
        "ADD SEQUENCE \"seqold\"\n  INITIAL 0\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n",
    );
    let b = write(
        tmp.path(),
        "b.df",
        "ADD SEQUENCE \"seqnew\"\n  INITIAL 0\n  INCREMENT 3\n  CYCLE-ON-LIMIT no\n",
    );
    let renames = write(tmp.path(), "r.txt", "S,seqold,seqnew\n");
    let diff = |format: &str, with_hint: bool| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .args(["db", "diff", "--format", format])
            .arg(&a)
            .arg(&b);
        if with_hint {
            command.arg("--renames").arg(&renames);
        }
        command.output().unwrap()
    };
    let text = diff("text", true);
    assert_eq!(text.status.code(), Some(1), "{}", err(&text));
    assert_eq!(
        out(&text),
        "> sequence seqold -> seqnew\n~ sequence seqnew: INCREMENT 1 -> 3\n"
    );
    assert_eq!(err(&text), "");
    let delta = diff("df", true);
    let delta_text = out(&delta);
    assert!(
        delta_text.starts_with("RENAME SEQUENCE \"seqold\" TO \"seqnew\"\n"),
        "{delta_text}"
    );
    assert!(delta_text.contains("UPDATE SEQUENCE \"seqnew\"\n  INCREMENT 3\n"));
    assert!(!delta_text.contains("DROP SEQUENCE"), "{delta_text}");
    // Control: without the hint the sequences are a removal and an addition.
    assert_eq!(
        out(&diff("text", false)),
        "+ sequence seqnew\n- sequence seqold\n"
    );
}

#[test]
fn a_hint_that_cannot_be_applied_is_a_warning_and_changes_nothing() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", "ADD TABLE \"a\"\n");
    let b = write(tmp.path(), "b.df", "ADD TABLE \"b\"\n");
    let renames = write(tmp.path(), "renames.txt", "T,ghost,b\nnonsense\n");
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .args(["db", "diff"])
        .arg(&a)
        .arg(&b)
        .arg("--renames")
        .arg(&renames);
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(1));
    assert_eq!(out(&output), "- table a\n+ table b\n");
    let stderr = err(&output);
    assert!(
        stderr.contains("line 1: the table `ghost` is not in the first schema"),
        "{stderr}"
    );
    assert!(stderr.contains("line 2: "), "{stderr}");
}

#[test]
fn a_rename_file_that_cannot_be_read_exits_2() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let missing = tmp.path().join("none.txt");
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .args(["db", "diff"])
        .arg(&a)
        .arg(&a)
        .arg("--renames")
        .arg(&missing);
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(2));
    assert!(
        err(&output).contains("cannot read the rename file"),
        "{}",
        err(&output)
    );
}

#[test]
fn the_json_has_the_documented_shape() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(
        tmp.path(),
        "a.df",
        "ADD TABLE \"t\"\n  LABEL \"say \"\"hi\"\"\"\n  AREA \"a\"\nADD SEQUENCE \"s\"\n",
    );
    let b = write(
        tmp.path(),
        "b.df",
        "ADD TABLE \"t\"\n  LABEL \"x\"\n  AREA \"b\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD TABLE \"u\"\n",
    );
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .args(["db", "diff"])
        .arg(&a)
        .arg(&b)
        .args(["--format", "json"]);
    let output = command.output().unwrap();
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let json: Value = serde_json::from_str(&out(&output)).unwrap();
    assert_eq!(json["version"], 1);
    assert_eq!(json["a"], serde_json::json!([a.display().to_string()]));
    assert_eq!(json["b"], serde_json::json!([b.display().to_string()]));
    assert_eq!(json["hintProblems"], serde_json::json!([]));
    let tables = json["tables"].as_array().unwrap();
    assert_eq!(tables.len(), 2);
    assert_eq!(tables[0]["name"], "t");
    assert_eq!(tables[0]["change"], "changed");
    assert_eq!(tables[0]["attributes"][0]["class"], "physical");
    assert_eq!(
        tables[0]["attributes"][1],
        serde_json::json!({
            "keyword": "LABEL",
            "class": "logical",
            "old": "\"say \"\"hi\"\"\"",
            "new": "\"x\""
        })
    );
    assert_eq!(
        tables[0]["fields"],
        serde_json::json!([{ "name": "f", "change": "added", "attributes": [] }])
    );
    assert_eq!(tables[0]["indexes"], serde_json::json!([]));
    assert_eq!(tables[1]["change"], "added");
    assert_eq!(
        json["sequences"],
        serde_json::json!([{ "name": "s", "change": "removed", "attributes": [] }])
    );
}

#[test]
fn the_json_of_a_renamed_object_names_where_it_came_from() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", "ADD TABLE \"old\"\n");
    let b = write(tmp.path(), "b.df", "ADD TABLE \"new\"\n");
    let renames = write(tmp.path(), "r.txt", "T,old,new\n");
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command
        .args(["db", "diff", "--format", "json"])
        .arg(&a)
        .arg(&b)
        .arg("--renames")
        .arg(&renames);
    let output = command.output().unwrap();
    let json: Value = serde_json::from_str(&out(&output)).unwrap();
    assert_eq!(json["tables"][0]["change"], "renamed");
    assert_eq!(json["tables"][0]["from"], "old");
    assert_eq!(json["tables"][0]["name"], "new");
}

#[test]
fn database_is_an_alias_of_db() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", CHANGED);
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["database", "diff"])
        .arg(&a)
        .arg(&b)
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1));
    let help = out(&oxabl(&["--help"]));
    assert!(help.contains("db "), "{help}");
}

#[test]
fn the_bare_schema_command_still_prints_the_json_schema_of_oxabl_toml() {
    let output = oxabl(&["schema"]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    let json: Value = serde_json::from_str(&out(&output)).unwrap();
    assert!(json.get("properties").is_some(), "{json}");
    assert!(json["properties"].get("workspace").is_some(), "{json}");
}

// `--format df` and `--reverse`: the delta that turns one schema into the other.

/// `base` and then `delta` loaded as two files, compared with `want`.
fn assert_delta_gives(base: &Path, delta: &str, want: &Path) {
    let tmp = tempfile::tempdir().unwrap();
    let delta_file = write(tmp.path(), "delta.df", delta);
    let load = |files: &[PathBuf]| {
        let (schema, diagnostics) = oxabl_schema::SchemaLoader::load_files_without_metaschema(
            files,
            &oxabl_workspace::RealFileSystem,
        );
        assert_eq!(diagnostics, [], "{files:?}\n{delta}");
        schema
    };
    let applied = load(&[base.to_path_buf(), delta_file]);
    let wanted = load(&[want.to_path_buf()]);
    let rest = oxabl_schema::diff(&applied, &wanted, &oxabl_schema::RenameHints::default());
    assert!(rest.is_empty(), "left over:\n{}\n{delta}", rest.to_text());
}

fn db_diff_df(args: &[&Path], extra: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["db", "diff"])
        .args(args)
        .args(["--format", "df"])
        .args(extra)
        .output()
        .unwrap()
}

fn db_diff_json(a: &Path, b: &Path) -> Value {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["db", "diff", "--format", "json"])
        .args([a, b])
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    serde_json::from_str(&out(&output)).unwrap()
}

#[test]
fn the_delta_that_it_writes_turns_a_into_b() {
    let (a, b, renames) = (fixture("a.df"), fixture("b.df"), fixture("rename.txt"));
    let renames_arg = renames.to_str().unwrap();
    let output = db_diff_df(&[&a, &b], &["--renames", renames_arg]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let delta = out(&output);
    assert!(
        delta.starts_with("RENAME TABLE \"tren\" TO \"tnew\"\n"),
        "{delta}"
    );
    assert_delta_gives(&a, &delta, &b);
}

#[test]
fn reverse_writes_the_delta_that_turns_b_into_a() {
    let (a, b, renames) = (fixture("a.df"), fixture("b.df"), fixture("rename.txt"));
    let renames_arg = renames.to_str().unwrap();
    let output = db_diff_df(&[&a, &b], &["--renames", renames_arg, "--reverse"]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let delta = out(&output);
    assert!(
        delta.starts_with("RENAME TABLE \"tnew\" TO \"tren\"\n"),
        "{delta}"
    );
    assert_delta_gives(&b, &delta, &a);
    // The forward delta is another text.
    let forward = db_diff_df(&[&a, &b], &["--renames", renames_arg]);
    assert_ne!(out(&forward), delta);
}

#[test]
fn reverse_also_swaps_the_sides_of_the_text() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", CHANGED);
    let forward = db_diff(&[&a, &b]);
    let back = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["db", "diff", "--reverse"])
        .args([&a, &b])
        .output()
        .unwrap();
    assert_eq!(out(&forward), "~ table t: LABEL \"first\" -> \"second\"\n");
    assert_eq!(out(&back), "~ table t: LABEL \"second\" -> \"first\"\n");
}

#[test]
fn equal_files_give_an_empty_delta_and_exit_0() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", TABLE);
    let output = db_diff_df(&[&a, &b], &[]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    assert_eq!(out(&output), "");
    assert_eq!(err(&output), "");
}

#[test]
fn a_field_that_changes_type_is_a_data_loss_line_on_stderr() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(
        tmp.path(),
        "a.df",
        "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n  FORMAT \">9\"\n",
    );
    let b = write(
        tmp.path(),
        "b.df",
        "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  FORMAT \"x(9)\"\n",
    );
    let output = db_diff_df(&[&a, &b], &[]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    assert_eq!(
        err(&output),
        "warning: data loss, t.f: the data type changes; the field is dropped and added\n"
    );
    let delta = out(&output);
    assert!(delta.contains("DROP FIELD \"f\" OF \"t\""), "{delta}");
    assert_delta_gives(&a, &delta, &b);

    let json = db_diff_json(&a, &b);
    assert_eq!(
        json["dataLoss"],
        serde_json::json!(["t.f: the data type changes; the field is dropped and added"])
    );
    assert_eq!(json["notWritable"], serde_json::json!([]));
}

#[test]
fn a_change_that_no_directive_makes_exits_2_with_no_delta() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", "ADD TABLE \"t\"\n  FROZEN\n");
    let b = write(tmp.path(), "b.df", "ADD TABLE \"t\"\n");
    let output = db_diff_df(&[&a, &b], &[]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    assert_eq!(out(&output), "");
    assert!(err(&output).contains("table t: FROZEN"), "{}", err(&output));

    let json = db_diff_json(&a, &b);
    assert_eq!(json["dataLoss"], serde_json::json!([]));
    assert!(
        json["notWritable"][0].as_str().unwrap().contains("FROZEN"),
        "{json}"
    );
}

#[test]
fn the_codepage_option_ends_the_delta_with_the_trailer() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", CHANGED);
    let plain = db_diff_df(&[&a, &b], &[]);
    let with = db_diff_df(&[&a, &b], &["--codepage", "utf-8"]);
    assert!(!out(&plain).contains("PSC"), "{}", out(&plain));
    let text = out(&with);
    let body = out(&plain);
    assert!(text.starts_with(&body), "{text}");
    // The count is the bytes through the first `.` of the trailer and its line
    // feed.
    let trailer = format!(".\nPSC\ncpstream=utf-8\n.\n{:010}\n", body.len() + 2);
    assert!(text.ends_with(&trailer), "{text:?}");
    assert_delta_gives(&a, &text, &b);
}

#[test]
fn a_delta_loads_both_ways_for_each_direction() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = write(tmp.path(), "b.df", CHANGED);
    let forward = db_diff_df(&[&a, &b], &[]);
    assert_delta_gives(&a, &out(&forward), &b);
    let back = db_diff_df(&[&b, &a], &[]);
    assert_delta_gives(&b, &out(&back), &a);
    // `--reverse` of a, b is the delta of b, a.
    let reversed = db_diff_df(&[&a, &b], &["--reverse"]);
    assert_eq!(out(&reversed), out(&back));
}

#[test]
fn the_delta_leaves_physical_changes_out_unless_physical_is_given() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(
        tmp.path(),
        "a.df",
        "ADD TABLE \"t\"\n  AREA \"a\"\n  LABEL \"first\"\nADD FIELD \"f\" OF \"t\" AS integer\n\
         ADD INDEX \"i\" ON \"t\"\n  AREA \"a\"\n  INDEX-FIELD \"f\" ASCENDING\n",
    );
    // B names no area and changes the label: a cleared area has no directive.
    let b = write(
        tmp.path(),
        "b.df",
        "ADD TABLE \"t\"\n  LABEL \"second\"\nADD FIELD \"f\" OF \"t\" AS integer\n\
         ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n",
    );
    let output = db_diff_df(&[&a, &b], &[]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    assert_eq!(out(&output), "UPDATE TABLE \"t\"\n  LABEL \"second\"\n\n");

    let output = db_diff_df(&[&a, &b], &["--physical"]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    assert_eq!(out(&output), "");
    assert!(
        err(&output).contains("no directive clears a physical attribute"),
        "{}",
        err(&output)
    );

    // Only the area differs: with no `--physical` there is nothing to write, and
    // the exit code says so.
    let c = write(
        tmp.path(),
        "c.df",
        "ADD TABLE \"t\"\n  AREA \"c\"\n  LABEL \"first\"\nADD FIELD \"f\" OF \"t\" AS integer\n\
         ADD INDEX \"i\" ON \"t\"\n  AREA \"a\"\n  INDEX-FIELD \"f\" ASCENDING\n",
    );
    let output = db_diff_df(&[&a, &c], &[]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    assert_eq!(out(&output), "");
    let output = db_diff_df(&[&a, &c], &["--physical"]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    assert_eq!(out(&output), "UPDATE TABLE \"t\"\n  AREA \"c\"\n\n");
}

/// `Café` and its Latin-1 bytes.
const CAFE_UTF8: &[u8] = "Café".as_bytes();
const CAFE_LATIN1: &[u8] = b"Caf\xE9";

fn labelled(label: &[u8], trailer: &str) -> Vec<u8> {
    let mut bytes = b"ADD TABLE \"t\"\n  LABEL \"".to_vec();
    bytes.extend_from_slice(label);
    bytes.extend_from_slice(b"\"\nADD FIELD \"f\" OF \"t\" AS integer\n\n");
    bytes.extend_from_slice(trailer.as_bytes());
    bytes
}

fn contains(haystack: &[u8], needle: &[u8]) -> bool {
    haystack.windows(needle.len()).any(|w| w == needle)
}

#[test]
fn the_delta_is_written_in_the_code_page_of_codepage() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = tmp.path().join("b.df");
    std::fs::write(&b, labelled(CAFE_UTF8, "")).unwrap();
    let output = db_diff_df(&[&a, &b], &["--codepage", "ISO8859-1"]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let bytes = output.stdout;
    assert!(contains(&bytes, b"LABEL \"Caf\xE9\""), "{bytes:?}");
    assert!(!contains(&bytes, CAFE_UTF8), "{bytes:?}");
    // The count is of the bytes that are written (one less than the characters
    // of UTF-8): the text before the trailer's first `.`, then `.` and its line
    // feed.
    let marker = b".\nPSC\ncpstream=ISO8859-1\n.\n";
    let at = bytes
        .windows(marker.len())
        .rposition(|w| w == marker)
        .expect("a trailer");
    let count = format!("{:010}\n", at + 2);
    assert!(bytes.ends_with(count.as_bytes()), "{bytes:?} wants {count}");
}

#[test]
fn a_code_page_that_is_unknown_or_cannot_hold_the_delta_exits_2_with_no_output() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    let b = tmp.path().join("b.df");
    std::fs::write(&b, labelled(CAFE_UTF8, "")).unwrap();
    let output = db_diff_df(&[&a, &b], &["--codepage", "no-such-page"]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    assert!(output.stdout.is_empty());
    assert!(err(&output).contains("no-such-page"), "{}", err(&output));
    let c = tmp.path().join("c.df");
    std::fs::write(&c, labelled("\u{2713}".as_bytes(), "")).unwrap();
    let output = db_diff_df(&[&a, &c], &["--codepage", "ISO8859-1"]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    assert!(output.stdout.is_empty());
    assert!(err(&output).contains("ISO8859-1"), "{}", err(&output));
}

#[test]
fn a_dump_in_the_code_page_of_its_trailer_is_read_and_diffed() {
    let tmp = tempfile::tempdir().unwrap();
    let trailer = ".\nPSC\ncpstream=ISO8859-1\n.\n0000000100\n";
    let latin1 = tmp.path().join("dump.df");
    std::fs::write(&latin1, labelled(CAFE_LATIN1, trailer)).unwrap();
    let utf8 = tmp.path().join("project.df");
    std::fs::write(&utf8, labelled(CAFE_UTF8, "")).unwrap();
    // The same label in two encodings is no difference.
    let output = db_diff(&[&utf8, &latin1]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    // A different label is shown as text.
    let other = tmp.path().join("other.df");
    std::fs::write(&other, labelled(b"Cafe", "")).unwrap();
    let output = db_diff(&[&other, &latin1]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    assert!(out(&output).contains("\"Café\""), "{}", out(&output));
    // Control: a single-byte file whose trailer names no code page cannot be
    // read, and the error says what to do.
    let bare = tmp.path().join("bare.df");
    std::fs::write(&bare, labelled(CAFE_LATIN1, "")).unwrap();
    let output = db_diff(&[&utf8, &bare]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
}

#[test]
fn a_file_cut_inside_a_directive_is_exit_2_and_never_the_same() {
    let tmp = tempfile::tempdir().unwrap();
    let whole = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n\n";
    let a = write(tmp.path(), "a.df", whole);
    // The same text cut inside a directive: OpenEdge refuses it (11564) and
    // backs out the whole load.
    let cut = write(
        tmp.path(),
        "b.df",
        &format!("{whole}ADD FIELD \"g\" OF \"t\" AS\n"),
    );
    for extra in [&["--format", "text"][..], &["--format", "df"]] {
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .args(["db", "diff"])
            .args([&a, &cut])
            .args(extra)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(2), "{extra:?}: {}", err(&output));
        assert_eq!(out(&output), "");
        assert!(err(&output).contains("SCHEMA0001"), "{}", err(&output));
    }
    // A form that is no `ADD` is refused the same way.
    let odd = write(
        tmp.path(),
        "c.df",
        &format!("{whole}ADD PRIMARY SEQUENCE \"z\"\n"),
    );
    let output = db_diff(&[&a, &odd]);
    assert_eq!(output.status.code(), Some(2), "{}", err(&output));
    // Control: the whole file is the same as itself.
    let output = db_diff(&[&a, &a]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
}

#[test]
fn an_object_that_a_side_adds_twice_is_exit_2_because_openedge_refuses_the_second_add() {
    let tmp = tempfile::tempdir().unwrap();
    let a = write(tmp.path(), "a.df", TABLE);
    for (name, twice) in [
        ("table.df", "ADD TABLE \"t\"\n  LABEL \"again\"\n"),
        (
            "field.df",
            "ADD FIELD \"f\" OF \"t\" AS integer\n  LABEL \"again\"\n",
        ),
        ("sequence.df", "ADD SEQUENCE \"s\"\nADD SEQUENCE \"s\"\n"),
    ] {
        let b = write(tmp.path(), name, &format!("{TABLE}{twice}"));
        let output = db_diff(&[&a, &b]);
        assert_eq!(output.status.code(), Some(2), "{name}: {}", err(&output));
        assert_eq!(out(&output), "", "{name}");
        assert!(
            err(&output).contains("duplicate"),
            "{name}: {}",
            err(&output)
        );
    }
}

fn folder(root: &Path, name: &str, files: &[(&str, &str)]) -> PathBuf {
    let dir = root.join(name);
    std::fs::create_dir(&dir).unwrap();
    for (file, text) in files {
        write(&dir, file, text);
    }
    dir
}

fn databases_diff(a: &Path, b: &Path, more: &[&str]) -> Output {
    let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
    command.args(["db", "diff", "--databases"]).args(more);
    command.arg(a).arg(b).output().unwrap()
}

#[test]
fn databases_are_compared_by_the_stem_of_their_files_one_section_each() {
    let tmp = tempfile::tempdir().unwrap();
    // `shop` and `stock` both have `t`: joined as one schema it would be added
    // twice, and a change of one would pair with the other.
    let a = folder(
        tmp.path(),
        "a",
        &[("shop.df", TABLE), ("stock.df", TABLE), ("old.df", TABLE)],
    );
    let b = folder(
        tmp.path(),
        "b",
        &[("Shop.df", CHANGED), ("stock.df", TABLE), ("new.df", TABLE)],
    );
    let output = databases_diff(&a, &b, &[]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let text = out(&output);
    assert_eq!(
        text,
        "database new (only in the second):\n+ table t\n\
         database Shop:\n~ table t: LABEL \"first\" -> \"second\"\n\
         database stock:\n\
         database old (only in the first):\n- table t\n"
    );
}

#[test]
fn equal_databases_exit_0_and_the_json_has_one_object_for_each() {
    let tmp = tempfile::tempdir().unwrap();
    let a = folder(tmp.path(), "a", &[("shop.df", TABLE), ("stock.df", TABLE)]);
    let b = folder(
        tmp.path(),
        "b",
        &[("shop.df", TABLE), ("stock.df", CHANGED)],
    );
    let output = databases_diff(&a, &a, &[]);
    assert_eq!(output.status.code(), Some(0), "{}", err(&output));
    assert_eq!(out(&output), "database shop:\ndatabase stock:\n");
    let output = databases_diff(&a, &b, &["--format", "json"]);
    assert_eq!(output.status.code(), Some(1), "{}", err(&output));
    let json: Value = serde_json::from_str(&out(&output)).unwrap();
    let databases = json["databases"].as_array().unwrap();
    assert_eq!(databases.len(), 2, "{json:#}");
    assert_eq!(databases[0]["name"], "shop", "{json:#}");
    assert_eq!(databases[0]["tables"], serde_json::json!([]), "{json:#}");
    assert_eq!(databases[1]["name"], "stock", "{json:#}");
    assert_eq!(databases[1]["inA"], true, "{json:#}");
    assert_eq!(databases[1]["tables"][0]["name"], "t", "{json:#}");
    assert_eq!(databases[1]["dataLoss"], serde_json::json!([]), "{json:#}");
}

#[test]
fn a_rename_hint_that_one_database_holds_is_no_problem() {
    let tmp = tempfile::tempdir().unwrap();
    let renamed = "ADD TABLE \"u\"\n  LABEL \"first\"\nADD FIELD \"f\" OF \"u\" AS integer\n";
    let other = "ADD TABLE \"v\"\n";
    // The hint is for the second database: the first one cannot apply it.
    let a = folder(tmp.path(), "a", &[("shop.df", other), ("stock.df", TABLE)]);
    let b = folder(
        tmp.path(),
        "b",
        &[("shop.df", other), ("stock.df", renamed)],
    );
    let renames = write(tmp.path(), "renames", "T,t,u\n");
    let output = databases_diff(&a, &b, &["--renames", renames.to_str().unwrap()]);
    assert!(out(&output).contains("> table t -> u"), "{}", out(&output));
    assert_eq!(err(&output), "");
    let renames = write(tmp.path(), "renames", "T,nothing,u\n");
    let output = databases_diff(&a, &b, &["--renames", renames.to_str().unwrap()]);
    assert!(
        err(&output).contains("rename hint, line 1:"),
        "{}",
        err(&output)
    );
}

#[test]
fn databases_take_two_folders_and_write_no_delta() {
    let tmp = tempfile::tempdir().unwrap();
    let a = folder(tmp.path(), "a", &[("shop.df", TABLE)]);
    let file = a.join("shop.df");
    let output = databases_diff(&a, &file, &[]);
    assert_eq!(output.status.code(), Some(2));
    assert!(err(&output).contains("two folders"), "{}", err(&output));
    let output = databases_diff(&a, &a, &["--format", "df"]);
    assert_eq!(output.status.code(), Some(2));
    assert!(err(&output).contains("writes no delta"), "{}", err(&output));
}
