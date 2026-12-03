//! `oxabl-codegen builtin-reflect` against a real OpenEdge installation. Opt-in: the test is
//! `#[ignore]` and fails, never skips, when its variables are missing
//! (`docs/overview.md`, "Testing against a real AVM"):
//!
//! - `OXABL_OPENEDGE_EXEC`, the prefix that runs a program where OpenEdge is, as a JSON array
//!   (`["docker","exec","-i","<container>"]`), or `DLC`, an installation on this machine.
//! - `OXABL_OPENEDGE_SCRATCH`, a directory where OpenEdge runs. It exists.
//! - `OXABL_OPENEDGE_DLC`, the installation as the prefix sees it (default `/psc/dlc`).
//!
//! The test runs the reflection and compares the catalog byte for byte with the committed
//! `resources/progress_builtin_reflected.json`. The committed file is the result of the same
//! command, so a difference means that the runtime or the filter changed.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const BIN: &str = env!("CARGO_BIN_EXE_oxabl-codegen");
/// The lines of a difference that the failure shows.
const SHOWN_LINES: usize = 20;

fn variable(name: &str) -> Option<String> {
    std::env::var(name).ok().filter(|value| !value.is_empty())
}

/// The failure of a test that has no installation to run on. Never a skip.
fn require_variables() {
    let mut missing = Vec::new();
    if variable("OXABL_OPENEDGE_EXEC").is_none() && variable("DLC").is_none() {
        missing.push("OXABL_OPENEDGE_EXEC (or DLC)");
    }
    if variable("OXABL_OPENEDGE_SCRATCH").is_none() {
        missing.push("OXABL_OPENEDGE_SCRATCH");
    }
    assert!(
        missing.is_empty(),
        "this test needs an OpenEdge installation and fails without it: set {}",
        missing.join(", ")
    );
}

fn committed() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../resources/progress_builtin_reflected.json")
}

/// The first lines that differ, with their numbers.
fn difference(expected: &str, actual: &str) -> String {
    let (expected, actual): (Vec<&str>, Vec<&str>) =
        (expected.lines().collect(), actual.lines().collect());
    let mut shown = Vec::new();
    for number in 0..expected.len().max(actual.len()) {
        let (want, got) = (expected.get(number), actual.get(number));
        if want != got {
            shown.push(format!(
                "line {}:\n  committed: {}\n  runtime:   {}",
                number + 1,
                want.copied().unwrap_or("<no line>"),
                got.copied().unwrap_or("<no line>")
            ));
            if shown.len() == SHOWN_LINES {
                break;
            }
        }
    }
    shown.join("\n")
}

#[test]
#[ignore = "needs an OpenEdge installation: OXABL_OPENEDGE_EXEC or DLC, OXABL_OPENEDGE_SCRATCH"]
fn the_runtime_reflects_the_committed_catalog() {
    require_variables();
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("reflect_openedge");
    if dir.exists() {
        fs::remove_dir_all(&dir).expect("clean the test directory");
    }
    fs::create_dir_all(&dir).expect("make the test directory");
    let out = dir.join("catalog.json");
    let result = Command::new(BIN)
        .arg("builtin-reflect")
        .arg("--out")
        .arg(&out)
        .output()
        .expect("run oxabl-codegen");
    assert_eq!(
        result.status.code(),
        Some(0),
        "builtin-reflect failed: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    let actual = fs::read(&out).expect("the run wrote no catalog");
    let expected = fs::read(committed()).expect("read the committed catalog");
    if actual != expected {
        let (expected, actual) = (
            String::from_utf8_lossy(&expected),
            String::from_utf8_lossy(&actual),
        );
        panic!(
            "the catalog of the runtime differs from the committed catalog:\n{}",
            difference(&expected, &actual)
        );
    }
}
