//! The `security` group through `oxabl check`: a statement that sits in an
//! include file is reported once, in the include, and the policy of
//! `[workspace.lint.security]` judges the file that holds it. All input is
//! synthetic.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

use crate::common::parity::MULTI_DATABASE;

const SCHEMA: &str = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  \
                      TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wr.p\" CRC \"?\"\n\n\
                      ADD FIELD \"f\" OF \"t\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  \
                      POSITION 2\n  ORDER 10\n\n.\n";

/// `lint` follows the `[workspace.lint]` header. `files` are the sources.
fn workspace(lint: &str, files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
             [workspace.schema]\nfiles = [\"schema.df\"]\n\n[workspace.lint]\n{lint}\n"
        ),
    )
    .unwrap();
    fs::write(root.join("schema.df"), SCHEMA).unwrap();
    for (name, text) in files {
        let path = root.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

/// `code path` of each finding of `oxabl check --json` over `dir`, sorted, and
/// what the run wrote to stderr.
fn check(dir: &Path) -> (Vec<String>, String) {
    check_with(dir, &[])
}

fn check_with(dir: &Path, env: &[(&str, &str)]) -> (Vec<String>, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "--json", "."])
        .envs(env.iter().copied())
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
    let report: serde_json::Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("{e}\nstdout:\n{stdout}\nstderr:\n{stderr}"));
    assert!(
        report["failures"].as_array().is_none_or(|f| f.is_empty()),
        "{stdout}\n{stderr}"
    );
    let mut found: Vec<String> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            let path = d["path"].as_str().unwrap().replace('\\', "/");
            let path = path.trim_start_matches("./");
            format!("{} {path}", d["code"].as_str().unwrap())
        })
        .collect();
    found.sort();
    (found, stderr)
}

const ENABLE: &str = "enable = [\"security\"]";
const OFF: &str = "DISABLE TRIGGERS FOR LOAD OF t.\n";

#[test]
fn a_disable_in_an_include_is_reported_once_in_the_include() {
    let dir = workspace(
        ENABLE,
        &[
            ("inc/off.i", OFF),
            ("a.p", "{inc/off.i}\n"),
            ("b.p", "{inc/off.i}\n"),
        ],
    );
    let (found, _) = check(dir.path());
    assert_eq!(found, ["ABLSEC017 inc/off.i"]);
}

#[test]
fn a_table_that_only_the_includer_names_is_reported_at_the_include_site() {
    let dir = workspace(
        ENABLE,
        &[
            ("inc/off.i", "DISABLE TRIGGERS FOR LOAD OF {1}.\n"),
            ("a.p", "{inc/off.i t}\n"),
        ],
    );
    let (found, _) = check(dir.path());
    assert_eq!(found, ["ABLSEC017 a.p"]);
}

#[test]
fn a_metaschema_write_in_an_include_is_reported_once_in_the_include() {
    let dir = workspace(
        ENABLE,
        &[
            ("inc/add.i", "CREATE _User.\n"),
            ("a.p", "{inc/add.i}\n"),
            ("b.p", "{inc/add.i}\n"),
        ],
    );
    let (found, _) = check(dir.path());
    assert_eq!(found, ["ABLSEC018 inc/add.i"]);
}

#[test]
fn a_metaschema_table_that_only_the_includer_names_is_reported_at_the_include_site() {
    let dir = workspace(
        ENABLE,
        &[
            ("inc/add.i", "CREATE {1}.\n"),
            ("a.p", "{inc/add.i _User}\n"),
        ],
    );
    let (found, _) = check(dir.path());
    assert_eq!(found, ["ABLSEC018 a.p"]);
}

const WRITERS: &str = "enable = [\"security\"]\n\n[workspace.lint.security.writers]\n\
                       T = [\"ledger/**\"]\n";

#[test]
fn a_write_in_an_include_is_judged_by_the_include() {
    let dir = workspace(
        WRITERS,
        &[
            ("inc/add.i", "CREATE t.\n"),
            ("ledger/add.i", "CREATE t.\n"),
            ("ledger/a.p", "{inc/add.i}\n"),
            ("b.p", "{inc/add.i}\n{ledger/add.i}\n"),
        ],
    );
    let (found, stderr) = check(dir.path());
    assert_eq!(found, ["ABLSEC019 inc/add.i"]);
    assert!(!stderr.contains("matches no table"), "{stderr}");
}

/// `{1}.t` with no argument reads as an assignment to the table `t`.
#[test]
fn an_argument_that_qualifies_a_name_is_judged_by_the_includer() {
    let copy = "ASSIGN\n  {1}.f = {2}.f\n  {1}.t = {2}.t.\n";
    let temp = "DEFINE TEMP-TABLE a NO-UNDO FIELD f AS CHARACTER FIELD t AS CHARACTER.\n\
                DEFINE TEMP-TABLE b NO-UNDO LIKE a.\n{inc/copy.i a b}\n";
    let dir = workspace(WRITERS, &[("inc/copy.i", copy), ("a.p", temp)]);
    let (found, _) = check(dir.path());
    assert!(found.is_empty(), "{found:?}");

    let dir = workspace(
        WRITERS,
        &[("inc/copy.i", copy), ("a.p", "{inc/copy.i t t}\n")],
    );
    let (found, _) = check(dir.path());
    assert_eq!(found, ["ABLSEC019 a.p"]);

    // In a program, a name with no value leaves the same text.
    let dir = workspace(WRITERS, &[("a.p", "ASSIGN\n  {&q}.f = 1\n  {&q}.t = 2.\n")]);
    let (found, _) = check(dir.path());
    assert!(!found.iter().any(|f| f.starts_with("ABLSEC")), "{found:?}");
}

#[test]
fn a_writers_key_that_matches_no_table_is_a_warning_once() {
    let lint = format!("{WRITERS}absent = []\n\"db.t\" = []\n");
    let dir = workspace(&lint, &[("a.p", "CREATE t.\n"), ("b.p", "CREATE t.\n")]);
    let (found, stderr) = check(dir.path());
    assert_eq!(found, ["ABLSEC019 a.p", "ABLSEC019 b.p"]);
    assert_eq!(
        stderr
            .matches("`absent` matches no table of the schema")
            .count(),
        1,
        "{stderr}"
    );
    assert_eq!(
        stderr
            .matches("`db.t`: name the table without its database")
            .count(),
        1,
        "{stderr}"
    );
}

#[test]
fn the_group_is_off_until_enabled() {
    for lint in ["", "enable = [\"strict\"]"] {
        let dir = workspace(lint, &[("a.p", OFF)]);
        let (found, _) = check(dir.path());
        assert!(found.is_empty(), "{lint}: {found:?}");
    }
}

#[test]
fn the_allowed_paths_name_the_file_that_holds_the_statement() {
    for (allowed, reported) in [("inc", false), ("a.p", true)] {
        let lint =
            format!("{ENABLE}\n\n[workspace.lint.security]\ndisable-triggers = [\"{allowed}\"]");
        let dir = workspace(&lint, &[("inc/off.i", OFF), ("a.p", "{inc/off.i}\n")]);
        let (found, _) = check(dir.path());
        assert_eq!(!found.is_empty(), reported, "{allowed}: {found:?}");
    }
}

#[test]
fn a_pattern_that_is_not_a_glob_is_a_config_warning() {
    let lint = format!("{ENABLE}\n\n[workspace.lint.security]\ndisable-triggers = [\"a/[\"]");
    let dir = workspace(&lint, &[("a.p", OFF)]);
    let (found, stderr) = check(dir.path());
    assert_eq!(found, ["ABLSEC017 a.p"]);
    assert_eq!(
        stderr
            .matches("ignoring `[workspace.lint.security]` `disable-triggers` pattern `a/[`")
            .count(),
        1,
        "{stderr}"
    );
}

#[test]
fn a_writers_key_with_a_database_applies_with_two_databases() {
    let dir = TempDir::new().unwrap();
    let table = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n";
    for (name, text) in [
        (
            "oxabl.toml",
            "[workspace]\nname = \"two\"\n\n\
             [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\n\
             [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\n\
             [workspace.lint]\nenable = [\"security\"]\n\n\
             [workspace.lint.security.writers]\n\"dbb.t\" = []\n\"dbc.t\" = []\n",
        ),
        ("dba.df", table),
        ("dbb.df", table),
        ("a.p", "CREATE dba.t.\n"),
        ("b.p", "CREATE dbb.t.\n"),
    ] {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let (found, stderr) = check_with(dir.path(), &[(MULTI_DATABASE, "1")]);
    assert_eq!(found, ["ABLSEC019 b.p"], "{stderr}");
    assert!(!stderr.contains("without its database"), "{stderr}");
    assert_eq!(
        stderr
            .matches("`dbc.t` matches no table of the schema")
            .count(),
        1,
        "{stderr}"
    );
    assert!(!stderr.contains("`dbb.t`"), "{stderr}");
}
