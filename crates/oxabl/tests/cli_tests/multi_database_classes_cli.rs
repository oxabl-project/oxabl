//! `[workspace.schema.classes]` in a project with two databases that both hold
//! a table `person`: each table has its own classified fields. All input is
//! synthetic.

use std::fs;
use std::process::{Command, Output};

use tempfile::TempDir;

/// `dba.person.password` has an `ASSIGN` trigger, `dbb.person.password` none.
const DBA: &str = r#"ADD TABLE "person"

ADD FIELD "ssn" OF "person" AS character

ADD FIELD "email" OF "person" AS character

ADD FIELD "note" OF "person" AS character

ADD FIELD "password" OF "person" AS character
  FIELD-TRIGGER "ASSIGN" NO-OVERRIDE PROCEDURE "trig/password.p" CRC "?"

.
"#;

const DBB: &str = r#"ADD TABLE "person"

ADD FIELD "ssn" OF "person" AS character

ADD FIELD "email" OF "person" AS character

ADD FIELD "note" OF "person" AS character

ADD FIELD "password" OF "person" AS character

ADD TABLE "vault"

ADD FIELD "apikey" OF "vault" AS character

.
"#;

const CLASSES: &str = "pii = [\"dba.person.ssn\", \"person.email\"]\n\
                       secret = [\"vault.apikey\"]\n\
                       credential = [\"dbb.person.password\"]\n";

fn workspace(classes: &str, files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let config = format!(
        "[workspace]\nname = \"p\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\n[workspace.schema.classes]\n\
         {classes}\n[workspace.lint]\nenable = [\"security\"]\n"
    );
    for (name, text) in [
        ("oxabl.toml", config.as_str()),
        ("dba.df", DBA),
        ("dbb.df", DBB),
    ]
    .iter()
    .chain(files)
    {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

fn oxabl(dir: &TempDir, args: &[&str]) -> Output {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(args)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    for sign in ["panicked", "lookup of one database", "internal error"] {
        assert!(!stderr.contains(sign), "{args:?}: {stderr}");
    }
    output
}

/// `line message` of each finding of `code` in the program `body`.
fn program(code: &str, body: &str) -> Vec<String> {
    let dir = workspace(CLASSES, &[("a.p", body)]);
    let output = oxabl(&dir, &["check", "--no-format", "--json", "a.p"]);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let report: serde_json::Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("{e}\n{stdout}\n{}", String::from_utf8_lossy(&output.stderr)));
    assert!(
        report["failures"].as_array().is_none_or(|f| f.is_empty()),
        "{stdout}"
    );
    let mut found: Vec<(u64, String)> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == code)
        .map(|d| {
            (
                d["start"]["line"].as_u64().unwrap(),
                d["message"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    found.sort();
    found
        .into_iter()
        .map(|(line, message)| format!("{line} {message}"))
        .collect()
}

/// The line of each finding and the fields that its message names.
#[track_caller]
fn names(found: &[String], wanted: &[(u32, &[&str])]) {
    assert_eq!(found.len(), wanted.len(), "{found:#?}");
    for (message, (line, fields)) in found.iter().zip(wanted) {
        assert!(message.starts_with(&format!("{line} ")), "{found:#?}");
        let named: Vec<&str> = message
            .split('`')
            .skip(1)
            .step_by(2)
            .filter(|quoted| quoted.contains('.'))
            .collect();
        assert_eq!(&named, fields, "{found:#?}");
    }
}

const LOGGED: &str = "ABLSEC020";
const SERIALIZED: &str = "ABLSEC021";
const STORED: &str = "ABLSEC022";

#[test]
fn a_record_has_the_classified_fields_of_its_own_database() {
    let found = program(
        LOGGED,
        "FIND FIRST dba.person NO-LOCK.\n\
         FIND FIRST dbb.person NO-LOCK.\n\
         MESSAGE dba.person.ssn.\n\
         MESSAGE dbb.person.ssn.\n\
         MESSAGE dba.person.email.\n\
         MESSAGE dbb.person.email.\n\
         MESSAGE dbb.person.password.\n\
         MESSAGE dba.person.password.\n",
    );
    names(
        &found,
        &[
            (3, &["dba.person.ssn"]),
            (5, &["dba.person.email"]),
            (6, &["dbb.person.email"]),
            (7, &["dbb.person.password"]),
        ],
    );
}

#[test]
fn a_temp_table_like_a_table_holds_the_classes_of_that_table() {
    let found = program(
        LOGGED,
        "DEFINE TEMP-TABLE ttA NO-UNDO LIKE dba.person.\n\
         DEFINE TEMP-TABLE ttB NO-UNDO LIKE dbb.person.\n\
         DEFINE TEMP-TABLE ttC NO-UNDO LIKE ttB.\n\
         DEFINE TEMP-TABLE ttF NO-UNDO\n\
             FIELD one LIKE dba.person.ssn\n\
             FIELD two LIKE dbb.person.ssn\n\
             FIELD three LIKE person.ssn.\n\
         FIND FIRST ttA. FIND FIRST ttB. FIND FIRST ttC. FIND FIRST ttF.\n\
         MESSAGE ttA.ssn.\n\
         MESSAGE ttB.ssn.\n\
         MESSAGE ttC.password.\n\
         MESSAGE ttF.one.\n\
         MESSAGE ttF.two.\n\
         MESSAGE ttF.three.\n",
    );
    let lines: Vec<&str> = found.iter().filter_map(|f| f.split(' ').next()).collect();
    assert_eq!(lines, ["9", "11", "12"], "{found:#?}");
}

#[test]
fn a_like_of_a_bare_name_reads_the_table_that_the_default_buffer_is_bound_to() {
    let found = program(
        LOGGED,
        "FIND FIRST dbb.person NO-LOCK.\n\
         DEFINE TEMP-TABLE ttG NO-UNDO LIKE person.\n\
         FIND FIRST ttG.\n\
         MESSAGE ttG.password.\n",
    );
    let lines: Vec<&str> = found.iter().filter_map(|f| f.split(' ').next()).collect();
    assert_eq!(lines, ["4"], "{found:#?}");
}

#[test]
fn a_serialized_record_writes_the_classified_fields_of_its_own_database() {
    let found = program(
        SERIALIZED,
        "DEFINE VARIABLE c AS LONGCHAR NO-UNDO.\n\
         DEFINE BUFFER bb FOR dbb.person.\n\
         DEFINE TEMP-TABLE ttA NO-UNDO LIKE dba.person.\n\
         FIND FIRST bb NO-LOCK.\n\
         BUFFER bb:WRITE-JSON(\"LONGCHAR\", c).\n\
         TEMP-TABLE ttA:WRITE-JSON(\"LONGCHAR\", c).\n\
         FIND FIRST dba.person NO-LOCK.\n\
         BUFFER person:WRITE-JSON(\"LONGCHAR\", c).\n\
         BUFFER vault:WRITE-JSON(\"LONGCHAR\", c).\n",
    );
    names(
        &found,
        &[
            (5, &["dbb.person.email", "dbb.person.password"]),
            (6, &["tta.email", "tta.ssn"]),
            (8, &["dba.person.email", "dba.person.ssn"]),
            (9, &["dbb.vault.apikey"]),
        ],
    );
}

/// A bare name that two databases hold is no table of either one.
#[test]
fn a_name_of_two_tables_has_no_classified_field() {
    let found = program(
        SERIALIZED,
        "DEFINE VARIABLE c AS LONGCHAR NO-UNDO.\n\
         BUFFER person:WRITE-JSON(\"LONGCHAR\", c).\n",
    );
    assert_eq!(found, Vec::<String>::new());
}

#[test]
fn a_stored_credential_is_judged_by_the_table_that_it_is_stored_in() {
    let found = program(
        STORED,
        "FIND FIRST dba.person EXCLUSIVE-LOCK.\n\
         FIND FIRST dbb.person EXCLUSIVE-LOCK.\n\
         dba.person.password = \"one\".\n\
         dbb.person.password = \"two\".\n\
         dba.person.email = ENCODE(\"x\").\n\
         dbb.person.password = dbb.person.email.\n",
    );
    assert_eq!(found.len(), 2, "{found:#?}");
    assert!(
        found[0].starts_with("4 The credential field `dbb.person.password`"),
        "{found:#?}"
    );
    assert!(
        found[1].starts_with("6 The credential field `dbb.person.password`"),
        "{found:#?}"
    );
}

/// The trigger of one database keeps nothing safe in the other.
#[test]
fn an_assign_trigger_counts_for_its_own_table() {
    let classes = "credential = [\"person.password\"]\n";
    let body = "FIND FIRST dba.person EXCLUSIVE-LOCK.\n\
                FIND FIRST dbb.person EXCLUSIVE-LOCK.\n\
                dba.person.password = \"one\".\n\
                dbb.person.password = \"two\".\n";
    let dir = workspace(classes, &[("a.p", body)]);
    let output = oxabl(&dir, &["check", "--no-format", "a.p"]);
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(text.matches("The credential field").count(), 1, "{text}");
    assert!(text.contains("`dbb.person.password`"), "{text}");
}

#[test]
fn a_pattern_names_a_metaschema_field_of_one_database_or_of_each() {
    let body = "FIND FIRST dba._User NO-LOCK.\n\
                FIND FIRST dbb._User NO-LOCK.\n\
                MESSAGE dba._User._Password.\n\
                MESSAGE dbb._User._Password.\n\
                MESSAGE dba._User._Userid.\n\
                MESSAGE dbb._User._Userid.\n";
    let classes = "credential = [\"_User._Password\"]\npii = [\"dbb._User._Userid\"]\n";
    let dir = workspace(classes, &[("a.p", body)]);
    let output = oxabl(&dir, &["check", "--no-format", "a.p"]);
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    for wanted in [
        "dba._User._Password",
        "dbb._User._Password",
        "dbb._User._Userid",
    ] {
        assert!(text.contains(wanted), "{wanted}: {text}");
    }
    assert!(!text.contains("dba._User._Userid"), "{text}");
}

#[test]
fn a_pattern_of_a_database_that_does_not_hold_the_field_matches_nothing() {
    let dir = workspace(
        "pii = [\"dba.vault.apikey\", \"nodb.person.ssn\", \"dbb.person.ssn\"]\n",
        &[("a.p", "")],
    );
    let output = oxabl(&dir, &["check", "--no-format", "a.p"]);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let warnings: Vec<&str> = stderr
        .lines()
        .filter(|line| line.contains("[workspace.schema.classes]"))
        .collect();
    assert_eq!(warnings.len(), 2, "{stderr}");
    assert!(
        warnings[0].contains("`dba.vault.apikey` matches no field"),
        "{stderr}"
    );
    assert!(
        warnings[1].contains("`nodb.person.ssn` matches no field"),
        "{stderr}"
    );
}

/// `classify` writes one pattern for a table and field, and names the database
/// only where not each table of the name has the class.
#[test]
fn classify_names_the_database_only_where_one_of_two_tables_is_sensitive() {
    let dir = workspace("pii = [\"dba.person.ssn\"]\n", &[]);
    let dbb = DBB.replace(
        "ADD FIELD \"email\" OF \"person\" AS character",
        "ADD FIELD \"email\" OF \"person\" AS logical",
    );
    fs::write(dir.path().join("dbb.df"), dbb).unwrap();
    let output = oxabl(&dir, &["db", "classify"]);
    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "# Suggested from the names and descriptions of the fields. Check each one.\n\
         [workspace.schema.classes]\n\
         pii = [\n  \
         \"dba.person.email\",  # name\n  \
         \"person.ssn\",  # name\n\
         ]\n\
         secret = [\n  \
         \"vault.apikey\",  # name\n\
         ]\n\
         credential = [\n  \
         \"person.password\",  # name\n\
         ]\n"
    );
}
