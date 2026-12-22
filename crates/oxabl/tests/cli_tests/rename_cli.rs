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
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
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
    let dynamic = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nRUN VALUE(c).\n";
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

#[cfg(unix)]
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

fn synthetic_encrypted_bytes(seed: u64) -> Vec<u8> {
    let mut bytes = vec![0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];
    let mut state = seed;
    for _ in 0..512 {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        bytes.push((state >> 24) as u8);
    }
    bytes
}

#[test]
fn a_rename_with_a_place_in_an_include_ignores_parse_recovered_and_unmodelled_files() {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";
    let (_dir, root) = project(&[
        ("test.p", program.as_bytes()),
        ("broken.p", b"DO:\n  MESSAGE \"unclosed\".\n"),
        ("unmod.p", b"UNDERLINE orders.nothere:two().\n"),
    ]);
    fs::create_dir_all(root.join("sub")).unwrap();
    fs::write(root.join("sub/test.i"), include).unwrap();
    let out = rename(&root, "test.p:1:17", "cNameZ", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(
        fs::read_to_string(root.join("test.p"))
            .unwrap()
            .contains("cNameZ AS")
    );
    assert!(
        fs::read_to_string(root.join("sub/test.i"))
            .unwrap()
            .contains("cNameZ = \"ok\".")
    );
}

#[test]
fn a_rename_refusal_names_the_blocking_files_and_prints_the_full_list_when_more_than_three() {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";
    let enc_a = synthetic_encrypted_bytes(0x2545_f491_4f6c_dd1d);
    let enc_i = synthetic_encrypted_bytes(0x9e37_79b9_7f4a_7c15);
    let (_dir, root) = project(&[
        ("test.p", program.as_bytes()),
        ("a-enc.p", &enc_a),
        ("b-dyn.p", b"{{&name}.i}\nMESSAGE \"b\".\n"),
        ("c-bare.p", b"{test.i}\nMESSAGE \"c\".\n"),
        ("d-loss.p", b"&IF TRUE &THEN\nMESSAGE \"d\".\n"),
        ("e-unreadable.p", b"{enc.i}\nMESSAGE \"e\".\n"),
        ("enc.i", &enc_i),
        ("f-dyn.p", b"{{&other}.i}\nMESSAGE \"f\".\n"),
        ("g-loss.p", b"&IF TRUE &THEN\nMESSAGE \"g\".\n"),
    ]);
    fs::create_dir_all(root.join("sub")).unwrap();
    fs::write(root.join("sub/test.i"), include).unwrap();
    let out = rename(&root, "test.p:1:17", "cNameZ", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    for expected in [
        "b-dyn.p: include `{&name}.i` did not resolve",
        "d-loss.p: preprocessing was incomplete",
        "f-dyn.p: include `{&other}.i` did not resolve",
        "and 1 more",
        "blocking workspace files (4):",
        "g-loss.p: preprocessing was incomplete",
    ] {
        assert!(
            stderr.contains(expected),
            "missing `{expected}` in {stderr}"
        );
    }
    // The files that oxabl cannot read are no reason.
    for skipped in ["a-enc.p", "c-bare.p", "e-unreadable.p"] {
        assert!(!stderr.contains(skipped), "{stderr}");
    }
    assert_eq!(fs::read_to_string(root.join("test.p")).unwrap(), program);
    assert_eq!(
        fs::read_to_string(root.join("sub/test.i")).unwrap(),
        include
    );
}

#[test]
fn a_rename_skips_the_files_that_oxabl_cannot_read_and_prints_them() {
    let program = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{sub/test.i}\nMESSAGE cName.\n";
    let include = "cName = \"ok\".\n";
    let enc_a = synthetic_encrypted_bytes(0x2545_f491_4f6c_dd1d);
    let enc_i = synthetic_encrypted_bytes(0x9e37_79b9_7f4a_7c15);
    let (_dir, root) = project(&[
        ("test.p", program.as_bytes()),
        ("a-enc.p", &enc_a),
        ("c-bare.p", b"{test.i}\nMESSAGE \"c\".\n"),
        ("e-unreadable.p", b"{enc.i}\nMESSAGE \"e\".\n"),
        ("enc.i", &enc_i),
    ]);
    fs::create_dir_all(root.join("sub")).unwrap();
    fs::write(root.join("sub/test.i"), include).unwrap();
    let out = rename(&root, "test.p:1:17", "cNameZ", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    for expected in [
        "skipped 3 file(s) that oxabl cannot read in full",
        "a-enc.p: could not be analysed (encrypted)",
        "c-bare.p: include `test.i` did not resolve",
        "e-unreadable.p: include `enc.i` could not be read",
    ] {
        assert!(
            stderr.contains(expected),
            "missing `{expected}` in {stderr}"
        );
    }
    assert!(
        fs::read_to_string(root.join("sub/test.i"))
            .unwrap()
            .contains("cNameZ = \"ok\".")
    );
    assert_eq!(
        fs::read(root.join("a-enc.p")).unwrap(),
        enc_a,
        "a skipped file is not written"
    );
}

const HIDDEN_CONFIG: &str =
    "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n";

/// A project whose `y.p` includes `sub/mid.i`, a file outside the include
/// paths that includes the edited `test.i`.
fn hidden_includer(unresolved_name: &str) -> (TempDir, PathBuf) {
    let dir = TempDir::new().unwrap();
    let root = dir.path().canonicalize().unwrap();
    let files = [
        ("oxabl.toml", HIDDEN_CONFIG.to_string()),
        (
            "src/test.p",
            "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{test.i}\nMESSAGE cName.\n".to_string(),
        ),
        ("src/test.i", "cName = \"x\".\n".to_string()),
        (
            "src/y.p",
            format!("{{{unresolved_name}}}\nMESSAGE cName.\n"),
        ),
        (
            "hidden/sub/mid.i",
            "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{test.i}\n".to_string(),
        ),
    ];
    for (name, text) in files {
        let path = root.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    (dir, root)
}

#[test]
fn an_include_that_no_include_path_holds_is_skipped_by_a_rename_with_a_place_in_an_include() {
    // `sub/mid.i` is not on the include paths, so `y.p` does not compile with
    // them: oxabl cannot read it in full, skips it and names it.
    let (_dir, root) = hidden_includer("sub/mid.i");
    let before = fs::read_to_string(root.join("src/test.i")).unwrap();
    let out = rename(&root, "src/test.p:1:17", "cNameZ", &["--check"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(
        stderr.contains("src/y.p: include `sub/mid.i` did not resolve"),
        "{stderr}"
    );
    assert_eq!(fs::read_to_string(root.join("src/test.i")).unwrap(), before);
    let out = rename(&root, "src/test.p:1:17", "cNameZ", &[]);
    assert_eq!(out.status.code(), Some(0));
    assert!(
        fs::read_to_string(root.join("src/test.i"))
            .unwrap()
            .contains("cNameZ")
    );
}

#[test]
fn a_computed_call_in_a_trigger_or_an_editing_block_refuses_a_routine_rename() {
    let lib: &[u8] = b"PROCEDURE total:\nEND PROCEDURE.\n";
    let head = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        DEFINE VARIABLE h AS HANDLE NO-UNDO.\n";
    let widget = |action: &str| format!("CREATE BUTTON h TRIGGERS:\n{action}\nEND TRIGGERS.\n");
    let editing = |body: &str| format!("PROMPT-FOR c EDITING:\n  {body}\nEND.\n");
    let computed = "a RUN VALUE can run it";
    let handle = "a call through a handle that oxabl cannot follow";
    for (call, reason) in [
        (widget("ON CHOOSE DO: RUN VALUE(c). END."), computed),
        (widget("ON CHOOSE PERSISTENT RUN VALUE(c)."), computed),
        (widget("ON CHOOSE DO: RUN total IN h. END."), handle),
        (widget("ON CHOOSE PERSISTENT RUN total IN h."), handle),
        (editing("RUN VALUE(c)."), computed),
        (editing("RUN total IN h."), handle),
        (editing("RUN SUPER."), handle),
    ] {
        let main = format!("{head}{call}");
        let (_dir, root) = project(&[("lib.p", lib), ("main.p", main.as_bytes())]);
        let out = rename(&root, "lib.p:1:11", "sum2", &["--check"]);
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(1), "{call}: {err}");
        assert!(err.contains(reason), "{call}: {err}");
    }
}

#[test]
fn a_method_call_and_a_superclass_call_leave_a_routine_free_to_rename() {
    let lib: &[u8] = b"PROCEDURE total:\nEND PROCEDURE.\n";
    let main: &[u8] = b"DEFINE VARIABLE o AS Base NO-UNDO.\no:total().\n";
    let base: &[u8] =
        b"CLASS Base:\n    METHOD PUBLIC VOID total():\n    END METHOD.\nEND CLASS.\n";
    let child: &[u8] = b"CLASS Child INHERITS Base:\n\
        \x20   CONSTRUCTOR PUBLIC Child():\n        SUPER().\n    END CONSTRUCTOR.\n\
        \x20   METHOD PUBLIC VOID again():\n        SUPER:total().\n    END METHOD.\n\
        END CLASS.\n";
    let (_dir, root) = project(&[
        ("lib.p", lib),
        ("main.p", main),
        ("Base.cls", base),
        ("Child.cls", child),
    ]);
    let out = rename(&root, "lib.p:1:11", "sum2", &["--check"]);
    let err = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{err}");
}
