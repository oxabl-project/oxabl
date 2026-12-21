//! Forms that OpenEdge accepts and that `oxabl check` must read without a
//! finding, and what it must still see inside them.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The findings of `check` for `source`, as `line CODE message`.
fn findings(source: &str) -> Vec<String> {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("t.p"), source).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["check", "--json", "--no-format", "t.p"])
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(
        report["failures"].as_array().is_some_and(|f| f.is_empty()),
        "{report}"
    );
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            format!(
                "{} {} {}",
                d["start"]["line"],
                d["code"].as_str().unwrap(),
                d["message"].as_str().unwrap()
            )
        })
        .collect()
}

#[track_caller]
fn no_findings(source: &str) {
    let found = findings(source);
    assert!(found.is_empty(), "{source}\n{found:#?}");
}

#[test]
fn message_reads_its_title_and_its_window() {
    no_findings(
        "define variable cTitle as character no-undo.\n\
         define variable lAnswer as logical no-undo.\n\
         define variable hWin as handle no-undo.\n\
         cTitle = \"Confirm\".\n\
         if true then\n\
         \x20 message \"Continue?\" view-as alert-box question buttons yes-no title cTitle update lAnswer in window hWin.\n\
         else\n\
         \x20 lAnswer = false.\n\
         message lAnswer.\n",
    );
    for tail in [
        "in window hWin",
        "view-as alert-box in window hWin",
        "view-as alert-box title \"x\" in window hWin",
        "set lAnswer format \"yes/no\" in window hWin:handle",
    ] {
        no_findings(&format!(
            "define variable lAnswer as logical no-undo.\n\
             define variable hWin as handle no-undo.\n\
             lAnswer = true.\n\
             message lAnswer {tail}.\n\
             message lAnswer.\n"
        ));
    }
}

#[test]
fn the_window_state_constants_are_values() {
    no_findings(
        "define variable hWin as handle no-undo.\n\
         hWin = current-window.\n\
         if hWin:window-state = window-minimized\n\
         \x20 or hWin:window-state = WINDOW-MAXIM\n\
         \x20 or hWin:window-state = window-normal then\n\
         \x20 hWin:window-state = window-maximized.\n",
    );
}
