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

/// `program` after `oxabl fix` with both fixes, under the upper case style.
#[track_caller]
fn fixed(program: &str) -> String {
    let (_dir, file) = project(UPPER, program);
    let out = oxabl()
        .args([
            "fix",
            "--keyword-case",
            "--expand-abbreviations",
            "--stdout",
        ])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    String::from_utf8(out.stdout).unwrap()
}

/// A file name is found by its spelling, so no word of an unquoted file name is
/// respelled: `run src/init.p` must not run `src/INITIAL.p`.
#[test]
fn no_word_of_an_unquoted_file_name_is_respelled() {
    let paths = [
        "run src/init.p.",
        "run lib/init.p persistent set h.",
        "run app/var/load.p.",
        "run sys/disp.r.",
        "run proc/term.p on server h.",
        "run util/def.p.",
        "run input/load.p (input \"x\").",
        "run init.p.",
        "run input.p.",
        "input from data/input.txt.",
        "input from input.txt.",
        "output to report/output.txt.",
        "output to output.txt.",
        "input from d:\\data\\input.txt.",
        "input through ls def/x.",
        "input-output through lib/init.sh.",
        "compile util/def.p save.",
        "os-copy a/disp.txt b.txt.",
        "input stream s from init.txt.",
        "output stream s to var.txt append.",
        "input from init.",
        "os-copy init.txt var.txt.",
    ];
    for path in paths {
        let out = fixed(&format!("{path}\n"));
        // Only the words that touch no part of the name change.
        let name = path
            .split_whitespace()
            .find(|w| w.contains('/') || w.contains('\\') || w.contains('.'))
            .unwrap()
            .trim_end_matches('.');
        let name = name.trim_start_matches('(');
        assert!(out.contains(name), "`{path}` became `{out}`");
    }
}

/// The type of an object is a file name too: on UNIX `Variable.cls` is not
/// `VARIABLE.cls`, and the compiler reads `AS Variable` as the class.
#[test]
fn class_names_are_not_recased_or_expanded() {
    let source = "\
using acme.* from propath.
o = cast(p, Variable).
if type-of(o, Session) then x = 1.
o = Format:Instance.
o = new Log().
def var a as Log no-undo.
def var b as Int no-undo.
def var d as int no-undo.
x = session:date-format.
";
    assert_eq!(
        fixed(source),
        "\
USING acme.* FROM PROPATH.
o = CAST(p, Variable).
IF TYPE-OF(o, Session) THEN x = 1.
o = Format:Instance.
o = NEW Log().
DEFINE VARIABLE a AS Log NO-UNDO.
DEFINE VARIABLE b AS Int NO-UNDO.
DEFINE VARIABLE d AS INTEGER NO-UNDO.
x = SESSION:date-format.
"
    );
}

/// A member after `:` keeps its spelling: `o:Init()` is not `o:INITIAL()`, and
/// `JsonObject:Add` is not `:ADD`.
#[test]
fn a_member_keeps_its_spelling() {
    assert_eq!(
        fixed("o:init().\nh:term = 1.\no:Add(\"a\", 1).\n"),
        "o:init().\nh:term = 1.\no:Add(\"a\", 1).\n"
    );
}

/// The compiler keeps the spelling of a declared name at run time, so a name
/// spelled like a keyword stays at its declaration and at every use.
#[test]
fn a_declared_name_spelled_like_a_keyword_keeps_its_spelling() {
    let source = "\
Def var Procedure as charact format \"x(76)\" Label \"L\".
def var Term as int no-undo.
def temp-table tt no-undo field Init as int field Input as char.
procedure p1:
  def input param Image as char no-undo.
  message Image.
end.
procedure Input:
  message \"a\".
end.
Update Procedure.
if Procedure matches \"*.p\" then message Term.
run Input.
";
    // A word that is a declared name stays everywhere, also where it is a keyword
    // (`procedure p1:`, `def input param`): no token tells the two apart.
    assert_eq!(
        fixed(source),
        "\
DEFINE VARIABLE Procedure AS CHARACTER FORMAT \"x(76)\" LABEL \"L\".
DEFINE VARIABLE Term AS INTEGER NO-UNDO.
DEFINE TEMP-TABLE tt NO-UNDO FIELD Init AS INTEGER FIELD Input AS CHARACTER.
procedure p1:
  DEFINE input PARAMETER Image AS CHARACTER NO-UNDO.
  MESSAGE Image.
END.
procedure Input:
  MESSAGE \"a\".
END.
UPDATE Procedure.
IF Procedure MATCHES \"*.p\" THEN MESSAGE Term.
RUN Input.
"
    );
}

#[test]
fn check_exits_3_for_a_file_it_could_not_check() {
    let (_dir, file) = project(UPPER, "def var a as .\nDO:\n");
    let check = |extra: &[&str]| {
        oxabl()
            .args(["fix", "--keyword-case", "--check"])
            .args(extra)
            .arg(&file)
            .output()
            .unwrap()
    };
    let out = check(&[]);
    assert_eq!(out.status.code(), Some(3), "{out:?}");
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("parse errors"),
        "{out:?}"
    );
    let out = check(&["--allow-unparsed"]);
    assert_eq!(out.status.code(), Some(0), "{out:?}");
    // A file that does not parse never moves in write mode, and the flag has no
    // meaning there.
    let out = oxabl()
        .args(["fix", "--keyword-case", "--allow-unparsed"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "{out:?}");
}

/// A defect of oxabl is never excused: a gate that crashed has not passed.
#[test]
fn check_exits_3_after_a_defect_also_with_allow_unparsed() {
    let (_dir, file) = project(UPPER, "/* OXABL-TEST-PANIC:format */\ndef var a as int.\n");
    for extra in [&[][..], &["--allow-unparsed"][..]] {
        let out = oxabl()
            .args(["fix", "--keyword-case", "--check"])
            .args(extra)
            .arg(&file)
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(3), "{out:?}");
        assert!(
            String::from_utf8_lossy(&out.stderr).contains("injected test panic"),
            "{out:?}"
        );
    }
}

/// One file that cannot be checked fails the run, whatever the others say.
#[test]
fn check_fails_a_directory_with_one_unchecked_file() {
    let (dir, _a) = project(UPPER, "DEF VAR a AS INT.\n");
    write(&dir.path().join("b.p"), "def var a as .\nDO:\n");
    let out = oxabl()
        .args(["fix", "--keyword-case", "--check"])
        .arg(dir.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(3), "{out:?}");
}

/// The file is replaced through a temporary file, so a reader holding another
/// name for the old inode never sees a half-written file.
#[test]
fn a_file_is_replaced_and_not_rewritten_in_place() {
    let (dir, file) = project(UPPER, "def var a as int.\n");
    let other_name = dir.path().join("link.p");
    fs::hard_link(&file, &other_name).unwrap();
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), "DEF VAR a AS INT.\n");
    assert_eq!(
        fs::read_to_string(&other_name).unwrap(),
        "def var a as int.\n"
    );
    let left: Vec<_> = fs::read_dir(dir.path())
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|n| n.ends_with(".tmp"))
        .collect();
    assert!(left.is_empty(), "temporary files left: {left:?}");
}

#[cfg(unix)]
#[test]
fn a_symlink_stays_a_link_and_the_mode_is_kept() {
    use std::os::unix::fs::PermissionsExt;
    let (dir, file) = project(UPPER, "def var a as int.\n");
    fs::set_permissions(&file, fs::Permissions::from_mode(0o640)).unwrap();
    let link = dir.path().join("sym.p");
    std::os::unix::fs::symlink(&file, &link).unwrap();
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&link)
        .output()
        .unwrap();
    assert!(out.status.success(), "{out:?}");
    assert!(fs::symlink_metadata(&link).unwrap().is_symlink());
    assert_eq!(fs::read_to_string(&file).unwrap(), "DEF VAR a AS INT.\n");
    let mode = fs::metadata(&file).unwrap().permissions().mode() & 0o777;
    assert_eq!(mode, 0o640);
}

/// A read-only file is refused, as a write in place would refuse it: a rename
/// does not look at the write bit of the file it replaces.
#[cfg(unix)]
#[test]
fn a_read_only_file_is_not_written() {
    use std::os::unix::fs::PermissionsExt;
    let (_dir, file) = project(UPPER, "def var a as int.\n");
    fs::set_permissions(&file, fs::Permissions::from_mode(0o444)).unwrap();
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&file)
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1), "{out:?}");
    assert_eq!(fs::read_to_string(&file).unwrap(), "def var a as int.\n");
    let mode = fs::metadata(&file).unwrap().permissions().mode() & 0o777;
    assert_eq!(mode, 0o444);
}

/// A write that fails leaves the file as it was, and the run exits 1.
#[cfg(unix)]
#[test]
fn a_failed_write_leaves_the_file_whole() {
    use std::os::unix::fs::PermissionsExt;
    let (dir, file) = project(UPPER, "def var a as int.\n");
    let sub = dir.path().join("locked");
    fs::create_dir(&sub).unwrap();
    let target = sub.join("b.p");
    write(&target, "def var b as int.\n");
    fs::set_permissions(&sub, fs::Permissions::from_mode(0o555)).unwrap();
    let out = oxabl()
        .args(["fix", "--keyword-case"])
        .arg(&target)
        .output()
        .unwrap();
    fs::set_permissions(&sub, fs::Permissions::from_mode(0o755)).unwrap();
    assert_eq!(out.status.code(), Some(1), "{out:?}");
    assert_eq!(fs::read_to_string(&target).unwrap(), "def var b as int.\n");
    assert_eq!(fs::read_to_string(&file).unwrap(), "def var a as int.\n");
}

/// `VAR CHARACTER c.` is not valid ABL: the `VAR` statement keeps its head.
#[test]
fn the_var_statement_is_never_expanded() {
    assert_eq!(
        fixed("var logical a, b.\nvar char c = \"x\".\ndef var d as int.\n"),
        "VAR LOGICAL a, b.\nVAR CHARACTER c = \"x\".\nDEFINE VARIABLE d AS INTEGER.\n"
    );
}
