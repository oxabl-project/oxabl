//! `INPUT FRAME f name` in an expression, through `oxabl check` and `oxabl
//! rename`: the frame is no variable, and the name after it is.

use std::path::Path;
use std::process::{Command, Output};

const PROGRAM: &str = "\
DEFINE VARIABLE total AS CHARACTER NO-UNDO LABEL \"x\".
IF INPUT FRAME f total = \"a\" THEN MESSAGE INPUT BROWSE br total.
total = INPUT FRAME {&FRAME-NAME} total + INPUT total + (total).
RUN p.p(INPUT FRAME f total, INPUT FRAME f:HANDLE, FRAME f:HANDLE).
MESSAGE STRING(INPUT FRAME f total) INPUT FRAME f customer.city.
IF INPUT FRAME {&unset} total NE \"b\" AND INPUT FRAME {&unset} total THEN MESSAGE total.
total = INPUT FRAME {&FRAME-NAME} total + \"c\".
";

fn oxabl(root: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(arguments)
        .env_remove("OXABL_DLC_SOURCES")
        .current_dir(root)
        .output()
        .unwrap()
}

fn workspace() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let config = "[workspace]\nname = \"w\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";
    std::fs::write(dir.path().join("oxabl.toml"), config).unwrap();
    std::fs::write(dir.path().join("a.p"), PROGRAM).unwrap();
    std::fs::write(dir.path().join("p.p"), "\n").unwrap();
    dir
}

#[test]
fn a_value_of_a_named_frame_or_browse_parses_and_resolves() {
    let dir = workspace();
    let output = oxabl(dir.path(), &["check", "--no-format", "--json", "a.p"]);
    let stdout = String::from_utf8_lossy(&output.stdout);
    let report: serde_json::Value = serde_json::from_str(&stdout).unwrap();
    let codes: Vec<&str> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|found| found["code"].as_str().unwrap())
        .collect();
    assert_eq!(codes, [] as [&str; 0], "{stdout}");
}

#[test]
fn rename_changes_the_name_and_leaves_the_frame() {
    let dir = workspace();
    let output = oxabl(dir.path(), &["rename", "a.p:1:17", "amount"]);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let renamed = std::fs::read_to_string(dir.path().join("a.p")).unwrap();
    assert_eq!(renamed, PROGRAM.replace("total", "amount"));
}
