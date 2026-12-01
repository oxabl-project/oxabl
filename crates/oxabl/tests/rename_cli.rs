//! `oxabl rename` through the built binary (`docs/design/rename.md`): the edits
//! across files and includes, the refusals that write nothing, and that
//! `oxabl check` of the workspace finds the same findings before and after.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

const DEFS: &str = "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n\
    PROCEDURE useShared:\n\
    \x20   gcShared = \"y\".\n\
    END PROCEDURE.\n";
const ONE: &str = "DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\n{defs.i}\ngcShared = \"x\".\nRUN useShared.\nMESSAGE gcShared.\n";
const TWO: &str = "{defs.i}\nMESSAGE gcShared.\n";
const LIB: &str = "PROCEDURE doWork:\n    RUN helper.\nEND PROCEDURE.\n\
    PROCEDURE helper:\nEND PROCEDURE.\n";
const MAIN: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN lib.p PERSISTENT SET hLib.\nRUN doWork IN hLib.\n";

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

fn project(files: &[(&str, &[u8])]) -> (TempDir, PathBuf) {
    let dir = TempDir::new().unwrap();
    let root = dir.path().canonicalize().unwrap();
    fs::write(root.join("oxabl.toml"), CONFIG).unwrap();
    for (name, bytes) in files {
        fs::write(root.join(name), bytes).unwrap();
    }
    (dir, root)
}

fn rename(root: &Path, place: &str, new_name: &str, extra: &[&str]) -> Output {
    oxabl()
        .args(["rename", place, new_name])
        .args(extra)
        .current_dir(root)
        .output()
        .unwrap()
}

fn check(root: &Path) -> String {
    let out = oxabl()
        .args(["check", "--json", "--no-format", "."])
        .current_dir(root)
        .output()
        .unwrap();
    let json: serde_json::Value = serde_json::from_slice(&out.stdout)
        .unwrap_or_else(|_| panic!("{}", String::from_utf8_lossy(&out.stdout)));
    let mut rows: Vec<String> = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| format!("{} {}", row["code"], row["message"]))
        .collect();
    rows.sort();
    rows.join("\n")
}

#[test]
fn a_rename_writes_every_file_and_leaves_the_findings_of_check_as_they_were() {
    let (_dir, root) = project(&[
        ("defs.i", DEFS.as_bytes()),
        ("one.p", ONE.as_bytes()),
        ("two.p", TWO.as_bytes()),
    ]);
    let before = check(&root);
    assert!(
        before.contains("iUnused"),
        "the comparison needs a finding: {before:?}"
    );
    let out = rename(&root, "one.p:3:1", "gcCommon", &[]);
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let defs = fs::read_to_string(root.join("defs.i")).unwrap();
    assert_eq!(defs.matches("gcCommon").count(), 2, "{defs}");
    assert!(
        fs::read_to_string(root.join("one.p"))
            .unwrap()
            .contains("gcCommon = \"x\".")
    );
    assert!(
        fs::read_to_string(root.join("two.p"))
            .unwrap()
            .contains("MESSAGE gcCommon.")
    );
    for name in ["defs.i", "one.p", "two.p"] {
        assert!(
            !fs::read_to_string(root.join(name))
                .unwrap()
                .contains("gcShared"),
            "{name}"
        );
    }
    assert_eq!(check(&root), before.replace("gcShared", "gcCommon"));
    assert!(
        fs::read_dir(&root).unwrap().all(|e| !e
            .unwrap()
            .file_name()
            .to_string_lossy()
            .ends_with(".tmp"))
    );
}

#[test]
fn a_procedure_is_renamed_in_each_program_that_runs_it() {
    let (_dir, root) = project(&[("lib.p", LIB.as_bytes()), ("main.p", MAIN.as_bytes())]);
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(
        fs::read_to_string(root.join("lib.p"))
            .unwrap()
            .contains("PROCEDURE doTask:")
    );
    assert!(
        fs::read_to_string(root.join("main.p"))
            .unwrap()
            .contains("RUN doTask IN hLib.")
    );
}

#[test]
fn check_writes_nothing() {
    let (_dir, root) = project(&[("lib.p", LIB.as_bytes()), ("main.p", MAIN.as_bytes())]);
    let out = rename(&root, "main.p:3:5", "doTask", &["--check"]);
    assert_eq!(out.status.code(), Some(0));
    assert_eq!(String::from_utf8_lossy(&out.stdout).lines().count(), 2);
    assert_eq!(fs::read_to_string(root.join("lib.p")).unwrap(), LIB);
    assert_eq!(fs::read_to_string(root.join("main.p")).unwrap(), MAIN);
}

#[test]
fn a_refusal_exits_1_names_the_reason_and_writes_nothing() {
    // `lib.p` runs persistently in `main.p`: a computed call through a handle
    // can reach `doWork`.
    let dynamic = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\nRUN VALUE(c) IN h.\n";
    let (_dir, root) = project(&[
        ("lib.p", LIB.as_bytes()),
        ("main.p", MAIN.as_bytes()),
        ("dyn.p", dynamic.as_bytes()),
    ]);
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("RUN VALUE"));
    assert_eq!(fs::read_to_string(root.join("lib.p")).unwrap(), LIB);
    assert_eq!(fs::read_to_string(root.join("main.p")).unwrap(), MAIN);
    let out = rename(&root, "main.p:1:21", "DEFINE", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("keyword"));
}

#[test]
fn a_bad_place_is_a_usage_error() {
    let (_dir, root) = project(&[("main.p", MAIN.as_bytes())]);
    assert_eq!(rename(&root, "main.p", "x", &[]).status.code(), Some(2));
    assert_eq!(
        rename(&root, "main.p:99:1", "x", &[]).status.code(),
        Some(2)
    );
    assert_eq!(rename(&root, "nope.p:1:1", "x", &[]).status.code(), Some(2));
}

#[test]
fn crlf_line_ends_and_non_ascii_text_are_kept() {
    let crlf =
        "DEFINE VARIABLE iNum AS INTEGER NO-UNDO.\r\niNum = 1.\r\nMESSAGE \"caf\u{e9}\" iNum.\r\n";
    let (_dir, root) = project(&[("a.p", crlf.as_bytes())]);
    let out = rename(&root, "a.p:2:1", "iTotal", &[]);
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(
        fs::read_to_string(root.join("a.p")).unwrap(),
        crlf.replace("iNum", "iTotal")
    );
}

#[test]
fn a_file_that_cannot_be_written_leaves_every_file_as_it_was() {
    use std::os::unix::fs::PermissionsExt;
    let (_dir, root) = project(&[("lib.p", LIB.as_bytes()), ("main.p", MAIN.as_bytes())]);
    // No file can be created in a directory that is not writable, and the
    // user of the tests is not root.
    fs::create_dir(root.join("locked")).unwrap();
    fs::write(root.join("locked/third.p"), MAIN).unwrap();
    fs::set_permissions(root.join("locked"), fs::Permissions::from_mode(0o555)).unwrap();
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    fs::set_permissions(root.join("locked"), fs::Permissions::from_mode(0o755)).unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(2), "{stderr}");
    assert!(stderr.contains("nothing was changed"), "{stderr}");
    assert_eq!(fs::read_to_string(root.join("lib.p")).unwrap(), LIB);
    assert_eq!(fs::read_to_string(root.join("main.p")).unwrap(), MAIN);
    let mut left: Vec<String> = fs::read_dir(&root)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    left.sort();
    assert_eq!(
        left,
        ["lib.p", "locked", "main.p", "oxabl.toml"],
        "a temporary file was left behind"
    );
}

#[test]
fn an_include_that_another_unit_binds_to_another_declaration_is_refused_and_writes_nothing() {
    let a = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\nMESSAGE iCount.\n";
    let b = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n{x.i}\nDISPLAY iCount.\n";
    let x = "iCount = iCount + 1.\n";
    let (_dir, root) = project(&[
        ("a.p", a.as_bytes()),
        ("b.p", b.as_bytes()),
        ("x.i", x.as_bytes()),
    ]);
    let out = rename(&root, "a.p:1:20", "nTotal", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    assert!(stderr.contains("another declaration"), "{stderr}");
    assert_eq!(fs::read_to_string(root.join("a.p")).unwrap(), a);
    assert_eq!(fs::read_to_string(root.join("b.p")).unwrap(), b);
    assert_eq!(fs::read_to_string(root.join("x.i")).unwrap(), x);
}
