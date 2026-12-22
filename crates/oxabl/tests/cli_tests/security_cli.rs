//! The `security` group through `oxabl check`: a statement that sits in an
//! include file is reported once, in the include, and the policy of
//! `[workspace.lint.security]` judges the file that holds it. All input is
//! synthetic.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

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
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "--json", "."])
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
