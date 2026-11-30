//! End-to-end tests for `oxabl fix`: the keyword fixes of the source actions,
//! applied to files. Fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

fn write(path: &Path, contents: &str) {
    fs::write(path, contents).unwrap();
}

/// A project with the given `[workspace.style]` and a program `a.p`.
fn project(style: &str, program: &str) -> (TempDir, std::path::PathBuf) {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        &format!("[workspace]\nname = \"t\"\n{style}"),
    );
    let file = dir.path().join("a.p");
    write(&file, program);
    (dir, file)
}

const UPPER: &str = "[workspace.style]\nkeyword_case = \"Uppercase\"\n";

const SOURCE: &str = "\
def var term as char no-undo.
def var n as int no-undo.
{inc.i}
&SCOPED-DEFINE body def var x as int.
n = int(term) + log(10). /* def var */
if n eq 1 then message \"def var\" view-as alert-box.
";

const CASED: &str = "\
DEF VAR term AS CHAR NO-UNDO.
DEF VAR n AS INT NO-UNDO.
{inc.i}
&SCOPED-DEFINE body def var x as int.
n = INT(term) + LOG(10). /* def var */
IF n EQ 1 THEN MESSAGE \"def var\" VIEW-AS alert-box.
";

const EXPANDED: &str = "\
DEFINE VARIABLE term as CHARACTER no-undo.
DEFINE VARIABLE n as INTEGER no-undo.
{inc.i}
&SCOPED-DEFINE body def var x as int.
n = int(term) + log(10). /* def var */
if n eq 1 then message \"def var\" view-as alert-box.
";

#[test]
fn keyword_case_rewrites_the_file_and_is_idempotent() {
    let (_dir, file) = project(UPPER, SOURCE);
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), CASED);
    // The second run changes nothing, and `--check` agrees.
    let out = oxabl()
        .args(["fix", "--keyword-case", "--check"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), CASED);
}

#[test]
fn expand_abbreviations_rewrites_the_file() {
    let (_dir, file) = project(UPPER, SOURCE);
    let out = oxabl()
        .args(["fix", "--expand-abbreviations"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), EXPANDED);
}

#[test]
fn both_fixes_together_give_one_pass() {
    let (_dir, file) = project(UPPER, "def var a as char no-undo.\n");
    let out = oxabl()
        .args(["fix", "--keyword-case", "--expand-abbreviations"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(
        fs::read_to_string(&file).unwrap(),
        "DEFINE VARIABLE a AS CHARACTER NO-UNDO.\n"
    );
}

#[test]
fn check_exits_1_and_writes_nothing_when_a_fix_applies() {
    let (_dir, file) = project(UPPER, SOURCE);
    let out = oxabl()
        .args(["fix", "--keyword-case", "--check"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1), "{out:?}");
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("would fix"),
        "{out:?}"
    );
    assert!(out.stdout.is_empty());
    assert_eq!(fs::read_to_string(&file).unwrap(), SOURCE);
}

#[test]
fn stdout_prints_the_result_and_leaves_the_file() {
    let (_dir, file) = project(UPPER, SOURCE);
    let out = oxabl()
        .args(["fix", "--keyword-case", "--stdout"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(String::from_utf8(out.stdout).unwrap(), CASED);
    assert_eq!(fs::read_to_string(&file).unwrap(), SOURCE);
}

#[test]
fn the_case_fix_needs_a_case_in_the_style() {
    let (_dir, file) = project("", SOURCE);
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "{out:?}");
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("Preserve"),
        "{out:?}"
    );
    assert_eq!(fs::read_to_string(&file).unwrap(), SOURCE);
}

#[test]
fn expansion_under_preserve_follows_the_case_of_each_word() {
    let (_dir, file) = project("", "def var a as int.\nDEF VAR b AS INT.\n");
    let out = oxabl()
        .args(["fix", "--expand-abbreviations"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(
        fs::read_to_string(&file).unwrap(),
        "define variable a as integer.\nDEFINE VARIABLE b AS INTEGER.\n"
    );
}

#[test]
fn a_style_option_replaces_the_project_style() {
    let (_dir, file) = project("", "def var a as int.\n");
    let out = oxabl()
        .args(["fix", "--keyword-case", "--style", "oestandards"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), "DEF VAR a AS INT.\n");
}

#[test]
fn a_file_that_does_not_parse_is_left_alone_with_its_reason() {
    let (_dir, file) = project(UPPER, "def var a as .\nDO:\n");
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "a refusal is neutral: {out:?}");
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("parse errors"),
        "{out:?}"
    );
    assert_eq!(fs::read_to_string(&file).unwrap(), "def var a as .\nDO:\n");
}

#[test]
fn a_directory_fixes_each_program_and_leaves_includes() {
    let (dir, a) = project(UPPER, "def var a as int.\n");
    let b = dir.path().join("b.p");
    write(&b, "if true then message \"x\".\n");
    let include = dir.path().join("inc.i");
    write(&include, "def var fromInclude as int.\n");
    let out = oxabl()
        .args(["fix", "--keyword-case", "-j", "2"])
        .arg(dir.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&a).unwrap(), "DEF VAR a AS INT.\n");
    assert_eq!(
        fs::read_to_string(&b).unwrap(),
        "IF TRUE THEN MESSAGE \"x\".\n"
    );
    assert_eq!(
        fs::read_to_string(&include).unwrap(),
        "def var fromInclude as int.\n"
    );
}

#[test]
fn a_fix_is_required() {
    let (_dir, file) = project(UPPER, SOURCE);
    let out = oxabl().arg("fix").arg(&file).output().unwrap();
    assert_eq!(out.status.code(), Some(2), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), SOURCE);
}

#[test]
fn the_format_switch_turns_the_command_off() {
    let (_dir, file) = project(
        &format!("{UPPER}[workspace.features]\nformat = false\n"),
        SOURCE,
    );
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "{out:?}");
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("nothing was fixed"),
        "{out:?}"
    );
    assert_eq!(fs::read_to_string(&file).unwrap(), SOURCE);
}
