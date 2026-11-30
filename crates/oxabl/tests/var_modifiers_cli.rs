//! The `VAR` statement with an access mode, `STATIC` and an extent in a class,
//! through `oxabl check`. It declares the same member as the `DEFINE VARIABLE`
//! it abbreviates: another file reads its type through the class name.
//!
//! The tests drive the built binary over a temporary workspace. All fixtures
//! are synthetic ABL written for this file.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The `(code, line, message)` of every finding of `oxabl check` for `file`
/// below `dir`.
fn findings(dir: &TempDir, file: &str) -> Vec<(String, u64, String)> {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "--no-format", file])
        .current_dir(dir.path())
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    let report: Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}"));
    report["diagnostics"]
        .as_array()
        .expect("diagnostics array")
        .iter()
        .map(|d| {
            (
                d["code"].as_str().unwrap().to_string(),
                d["start"]["line"].as_u64().unwrap(),
                d["message"].as_str().unwrap().to_string(),
            )
        })
        .collect()
}

fn workspace(files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"vars\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    for (name, text) in files {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

/// Findings that mean the statement was not understood.
fn not_understood(found: &[(String, u64, String)]) -> Vec<&(String, u64, String)> {
    found
        .iter()
        .filter(|(code, _, _)| code.starts_with("PARSE") || code == "LINT0001")
        .collect()
}

#[test]
fn a_var_statement_with_an_access_mode_and_static_is_understood() {
    let dir = workspace(&[(
        "Box.cls",
        "CLASS Box:\n  VAR PUBLIC STATIC INTEGER v.\nEND CLASS.\n",
    )]);
    let found = findings(&dir, "Box.cls");
    assert_eq!(not_understood(&found), Vec::<&(String, u64, String)>::new());
}

const VAR_MEMBERS: &str = "CLASS app.Vb:\n\
    \x20 VAR PUBLIC STATIC INTEGER xS.\n\
    \x20 VAR STATIC PUBLIC INTEGER[3] xA.\n\
    \x20 VAR PUBLIC CHARACTER xI.\n\
    \x20 VAR PRIVATE STATIC INTEGER hidden.\n\
END CLASS.\n";

const DEFINE_MEMBERS: &str = "CLASS app.Db:\n\
    \x20 DEFINE PUBLIC STATIC VARIABLE xS AS INTEGER NO-UNDO.\n\
    \x20 DEFINE PUBLIC STATIC VARIABLE xA AS INTEGER EXTENT 3 NO-UNDO.\n\
    \x20 DEFINE PUBLIC VARIABLE xI AS CHARACTER NO-UNDO.\n\
    \x20 DEFINE PRIVATE STATIC VARIABLE hidden AS INTEGER NO-UNDO.\n\
END CLASS.\n";

fn user(class: &str) -> String {
    format!(
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE o AS app.{class} NO-UNDO.\n\
         c = app.{class}:xS.\n\
         c = app.{class}:xA[1].\n\
         n = o:xI.\n\
         c = o:xI.\n\
         MESSAGE c n o.\n"
    )
}

/// The findings of `user.p`, which reads the members of the class in `class_file`.
fn read_through(class_file: &str, class: &str, text: &str) -> Vec<(String, u64, String)> {
    let dir = workspace(&[(class_file, text), ("user.p", &user(class))]);
    findings(&dir, "user.p")
}

#[test]
fn a_var_member_is_typed_as_the_define_variable_it_abbreviates() {
    let from_var = read_through("app/Vb.cls", "Vb", VAR_MEMBERS);
    let from_define = read_through("app/Db.cls", "Db", DEFINE_MEMBERS);
    assert_eq!(from_var, from_define);
    // The class name is the only difference, so the answer is not empty by chance.
    let lines: Vec<u64> = from_var
        .iter()
        .filter(|(code, _, _)| code == "LINT0004")
        .map(|(_, line, _)| *line)
        .collect();
    assert_eq!(lines, [4, 5, 6], "{from_var:?}");
}
