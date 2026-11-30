//! `oxabl check` on `PUBLISH ... FROM handle (parameters)`: the parameters
//! belong to the statement, so a handle given to the subscribers escapes.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"pub\"\n\
     [workspace.lint]\nenable = [\"strict.handles\"]\n";

fn codes(dir: &Path) -> Vec<String> {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "--json", "."])
        .output()
        .unwrap();
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["code"].as_str().unwrap().to_string())
        .collect()
}

fn check(source: &str) -> Vec<String> {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("oxabl.toml"), CONFIG).unwrap();
    fs::write(dir.path().join("leak.p"), source).unwrap();
    codes(dir.path())
}

#[test]
fn a_query_published_from_a_handle_escapes() {
    for from in ["", " FROM THIS-PROCEDURE"] {
        let source = format!(
            "DEFINE VARIABLE hq AS HANDLE NO-UNDO.\nCREATE QUERY hq.\nPUBLISH \"evt\"{from} (INPUT hq).\n"
        );
        let found = check(&source);
        assert!(found.is_empty(), "{from:?}: {found:?}");
    }
}

#[test]
fn a_query_that_is_not_published_still_leaks() {
    let found = check(
        "DEFINE VARIABLE hq AS HANDLE NO-UNDO.\nCREATE QUERY hq.\nPUBLISH \"evt\" FROM THIS-PROCEDURE.\n",
    );
    assert!(found.iter().any(|c| c == "HD001"), "{found:?}");
}
