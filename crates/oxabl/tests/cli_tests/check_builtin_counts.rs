//! A file that names no built-in type does no built-in work: its resolve pass makes no
//! `BuiltinRun`, the boxed state that a pass makes at its first built-in answer
//! (`docs/design/builtin-data-layout.md`, "The resolve pass"). The cost of every file
//! that has no built-in class depends on it.
//!
//! A test build of the binary counts each `BuiltinRun` it makes and prints the count when
//! `OXABL_TEST_TALLY` is set (`oxabl_common::test_tally`). The count has no file name, so
//! each case checks one file.
//! All fixtures are synthetic ABL written for this file.

use std::fs;
use std::process::Command;

use tempfile::TempDir;

/// The `BuiltinRun`s that `oxabl check` of `source` makes, as a test build counts them.
fn runs(source: &str) -> usize {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("x.p"), source).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .env("OXABL_TEST_TALLY", "1")
        .args(["check", "--no-format", "-j", "1", "x.p"])
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.code().is_some_and(|code| code <= 1),
        "oxabl check failed: {:?}\nstderr:\n{stderr}",
        out.status
    );
    stderr
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally builtin.run "))
        .map(|line| line.split(' ').next().unwrap().parse::<usize>().unwrap())
        .sum()
}

#[test]
fn a_file_with_no_built_in_type_makes_no_built_in_state() {
    let files = [
        "DEFINE VARIABLE n AS INTEGER NO-UNDO.\nn = 1.\nMESSAGE n.\n",
        // A class name that no built-in type has: the catalog is asked and says no.
        "DEFINE VARIABLE c AS Customer NO-UNDO.\nMESSAGE c.\n",
        "USING acme.*.\nDEFINE VARIABLE c AS Customer NO-UNDO.\nc = NEW Customer().\nMESSAGE c.\n",
        // A wildcard that a file does not use.
        "USING Progress.Lang.*.\nDEFINE VARIABLE n AS INTEGER NO-UNDO.\nMESSAGE n.\n",
        "CLASS acme.Thing:\n    METHOD PUBLIC VOID Run():\n        MESSAGE 1.\n    END METHOD.\nEND CLASS.\n",
    ];
    for source in files {
        assert_eq!(runs(source), 0, "{source}");
    }
}

#[test]
fn a_file_with_built_in_types_makes_one_state_for_each_pass() {
    let one = runs("DEFINE VARIABLE e AS Progress.Lang.AppError NO-UNDO.\nMESSAGE e.\n");
    assert!(one > 0, "a file with a built-in type makes the state");
    // The state is made once for a pass, whatever the number of types: not once for each
    // type or for each use.
    let many = runs(
        "USING Progress.Lang.*.\n\
         DEFINE VARIABLE a AS AppError NO-UNDO.\n\
         DEFINE VARIABLE b AS Progress.Lang.SysError NO-UNDO.\n\
         DEFINE VARIABLE c AS OpenEdge.Core.String NO-UNDO.\n\
         a = NEW AppError().\n\
         b = NEW Progress.Lang.SysError().\n\
         MESSAGE a b c.\n",
    );
    assert_eq!(many, one);
}

#[test]
fn the_catch_variable_of_a_built_in_class_makes_the_state() {
    let counted = runs(
        "DO ON ERROR UNDO, LEAVE:\n    MESSAGE 1.\n    CATCH e AS Progress.Lang.Error:\n        MESSAGE 2.\n    END CATCH.\nEND.\n",
    );
    assert!(counted > 0);
}
