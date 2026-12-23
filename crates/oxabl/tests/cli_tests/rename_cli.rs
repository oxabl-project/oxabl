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
    let unfollowed = "DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\nRUN doWork IN h.\n";
    let (_dir, root) = project(&[
        ("lib.p", LIB.as_bytes()),
        ("main.p", MAIN.as_bytes()),
        ("by-handle.p", unfollowed.as_bytes()),
    ]);
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("cannot follow"));
    assert_eq!(fs::read_to_string(root.join("lib.p")).unwrap(), LIB);
    assert_eq!(fs::read_to_string(root.join("main.p")).unwrap(), MAIN);
    let out = rename(&root, "main.p:1:21", "DEFINE", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("keyword"));
}

#[test]
fn a_computed_call_is_warned_of_on_stderr_with_its_first_places_and_the_whole_count() {
    let calls =
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n".to_string() + &"RUN VALUE(c).\n".repeat(12);
    let (_dir, root) = project(&[
        ("lib.p", LIB.as_bytes()),
        ("main.p", MAIN.as_bytes()),
        ("dyn.p", calls.as_bytes()),
    ]);
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    let err = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{err}");
    assert!(
        fs::read_to_string(root.join("lib.p"))
            .unwrap()
            .contains("PROCEDURE doTask:"),
        "{err}"
    );
    assert!(
        err.contains("12 call(s) with a computed name can reach `doWork`"),
        "{err}"
    );
    assert!(
        err.contains("dyn.p:2: RUN VALUE with a computed name"),
        "{err}"
    );
    assert!(
        err.contains("dyn.p:11:") && !err.contains("dyn.p:12:"),
        "{err}"
    );
    assert!(err.contains("and 2 more"), "{err}");
}

#[test]
fn strings_and_computed_calls_are_one_warning_with_one_limit_and_the_whole_counts() {
    let dynamic = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nRUN VALUE(c).\n".to_string()
        + &"MESSAGE \"doWork\".\n".repeat(11);
    let (_dir, root) = project(&[
        ("lib.p", LIB.as_bytes()),
        ("main.p", MAIN.as_bytes()),
        ("dyn.p", dynamic.as_bytes()),
    ]);
    let out = rename(&root, "main.p:3:5", "doTask", &[]);
    let err = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{err}");
    assert_eq!(
        fs::read_to_string(root.join("dyn.p")).unwrap(),
        dynamic,
        "{err}"
    );
    assert_eq!(err.matches("warning:").count(), 1, "{err}");
    assert!(
        err.contains("1 call(s) with a computed name and 11 string(s) can reach `doWork`"),
        "{err}"
    );
    assert!(
        err.contains("dyn.p:2: RUN VALUE with a computed name"),
        "{err}"
    );
    assert!(err.contains("dyn.p:3: a string holds `doWork`"), "{err}");
    let listed = err.lines().filter(|line| line.contains("dyn.p:")).count();
    assert_eq!(listed, 10, "{err}");
    assert!(err.contains("and 2 more"), "{err}");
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
fn a_member_that_a_subclass_implements_an_interface_with_is_renamed_in_every_file() {
    let files: [(&str, &[u8]); 4] = [
        (
            "Base.cls",
            b"CLASS Base:\n    METHOD PUBLIC VOID Foo():\n    END METHOD.\nEND CLASS.\n",
        ),
        (
            "IFoo.cls",
            b"INTERFACE IFoo:\n    METHOD PUBLIC VOID Foo().\nEND INTERFACE.\n",
        ),
        (
            "Sub.cls",
            b"CLASS Sub INHERITS Base IMPLEMENTS IFoo:\nEND CLASS.\n",
        ),
        (
            "use.p",
            b"DEFINE VARIABLE i AS CLASS IFoo NO-UNDO.\ni = NEW Sub().\ni:Foo().\n",
        ),
    ];
    let (_dir, root) = project(&files);
    let before = check(&root);
    let out = rename(&root, "Base.cls:2:24", "Bar", &[]);
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    for name in ["Base.cls", "IFoo.cls", "use.p"] {
        let text = fs::read_to_string(root.join(name)).unwrap();
        assert!(text.contains("Bar()") && !text.contains("Foo()"), "{text}");
    }
    assert_eq!(check(&root), before);
}

#[test]
fn a_data_member_of_a_serializable_class_is_refused_and_nothing_is_written() {
    let class = "CLASS Base SERIALIZABLE:\n    DEFINE PUBLIC VARIABLE total AS INTEGER NO-UNDO.\n\
        END CLASS.\n";
    let (_dir, root) = project(&[("Base.cls", class.as_bytes())]);
    let out = rename(&root, "Base.cls:2:28", "amount", &[]);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        String::from_utf8_lossy(&out.stderr).contains("SERIALIZABLE"),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert_eq!(fs::read_to_string(root.join("Base.cls")).unwrap(), class);
}

#[test]
fn a_computed_call_in_a_trigger_or_an_editing_block_warns_a_routine_rename() {
    let lib: &[u8] = b"PROCEDURE total:\nEND PROCEDURE.\n";
    let head = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        DEFINE VARIABLE h AS HANDLE NO-UNDO.\n";
    let widget = |action: &str| format!("CREATE BUTTON h TRIGGERS:\n{action}\nEND TRIGGERS.\n");
    let editing = |body: &str| format!("PROMPT-FOR c EDITING:\n  {body}\nEND.\n");
    let handle = "a call through a handle that oxabl cannot follow";
    let cases = [
        (
            widget("ON CHOOSE DO: RUN VALUE(c). END."),
            0,
            "main.p:4: RUN VALUE",
        ),
        (
            widget("ON CHOOSE PERSISTENT RUN VALUE(c)."),
            0,
            "main.p:4: RUN VALUE",
        ),
        (widget("ON CHOOSE DO: RUN total IN h. END."), 1, handle),
        (widget("ON CHOOSE PERSISTENT RUN total IN h."), 1, handle),
        (editing("RUN VALUE(c)."), 0, "main.p:4: RUN VALUE"),
        (editing("RUN total IN h."), 1, handle),
        (editing("RUN SUPER."), 1, handle),
    ];
    for (call, code, said) in cases {
        let main = format!("{head}{call}");
        let (_dir, root) = project(&[("lib.p", lib), ("main.p", main.as_bytes())]);
        let out = rename(&root, "lib.p:1:11", "sum2", &["--check"]);
        let err = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(code), "{call}: {err}");
        assert!(err.contains(said), "{call}: {err}");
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

const CART: &str = "CLASS shop.Cart:\n\
    \x20   METHOD PUBLIC INTEGER Count():\n\
    \x20       RETURN 1.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const CART_USER: &str = "DEFINE VARIABLE oCart AS shop.Cart NO-UNDO.\n\
    oCart = NEW shop.Cart().\n\
    MESSAGE oCart:Count().\n";

fn shop() -> (TempDir, PathBuf) {
    let dir = TempDir::new().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    fs::write(root.join("oxabl.toml"), CONFIG).unwrap();
    fs::create_dir(root.join("shop")).unwrap();
    fs::write(root.join("shop/Cart.cls"), CART).unwrap();
    fs::write(root.join("use.p"), CART_USER).unwrap();
    (dir, root)
}

#[track_caller]
fn assert_shop_unchanged(root: &Path) {
    assert_eq!(
        fs::read_to_string(root.join("shop/Cart.cls")).unwrap(),
        CART
    );
    assert_eq!(fs::read_to_string(root.join("use.p")).unwrap(), CART_USER);
    let names: Vec<_> = fs::read_dir(root.join("shop"))
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect();
    assert_eq!(names, ["Cart.cls"], "a file was left behind");
}

#[test]
fn a_class_is_renamed_and_its_file_moves() {
    let (_dir, root) = shop();
    let before = check(&root);
    let out = rename(&root, "use.p:2:18", "Trolley", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(stderr.contains("moved "), "{stderr}");
    assert!(!root.join("shop/Cart.cls").exists());
    assert_eq!(
        fs::read_to_string(root.join("shop/Trolley.cls")).unwrap(),
        CART.replace("Cart", "Trolley")
    );
    assert_eq!(
        fs::read_to_string(root.join("use.p")).unwrap(),
        CART_USER.replace("shop.Cart", "shop.Trolley")
    );
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("Trolley.cls"), "{stdout}");
    assert!(!stdout.contains("Cart.cls"), "{stdout}");
    assert_eq!(check(&root), before.replace("Cart", "Trolley"));
}

#[test]
fn check_of_a_class_rename_moves_nothing() {
    let (_dir, root) = shop();
    let out = rename(&root, "use.p:2:18", "Trolley", &["--check"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(stderr.contains("would move "), "{stderr}");
    assert_shop_unchanged(&root);
}

#[test]
#[cfg(unix)]
fn a_class_file_that_cannot_move_leaves_every_file_as_it_was() {
    let (_dir, root) = shop();
    // A name that is valid ABL and too long for a file name, so only the move fails.
    let long = "T".repeat(260);
    let out = rename(&root, "use.p:2:18", &long, &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(2), "{stderr}");
    assert!(stderr.contains("cannot rename"), "{stderr}");
    assert_shop_unchanged(&root);
}

const RUNNER: &str = "RUN lib/worker.p (1).\n{lib/worker.p}\n";

fn programs() -> (TempDir, PathBuf) {
    let (dir, root) = project(&[("main.p", RUNNER.as_bytes())]);
    fs::create_dir(root.join("lib")).unwrap();
    let worker = "DEFINE INPUT PARAMETER i AS INTEGER NO-UNDO.\nMESSAGE i.\n";
    fs::write(root.join("lib/worker.p"), worker).unwrap();
    (dir, root)
}

#[test]
fn a_program_rename_writes_each_place_and_moves_the_file() {
    let (_dir, root) = programs();
    let out = rename(&root, "main.p:1:9", "helper", &["--check"]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(stderr.contains("would move "), "{stderr}");
    assert!(root.join("lib/worker.p").exists());
    assert_eq!(fs::read_to_string(root.join("main.p")).unwrap(), RUNNER);

    let out = rename(&root, "main.p:1:9", "helper", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert!(!root.join("lib/worker.p").exists());
    assert!(root.join("lib/helper.p").exists());
    assert_eq!(
        fs::read_to_string(root.join("main.p")).unwrap(),
        RUNNER.replace("worker", "helper")
    );
}

/// One unit for each way to write a type, so that the form is the first place
/// of its unit that names the class.
const TYPE_FORMS: &[(&str, &str)] = &[
    (
        "generic.p",
        "DEFINE VARIABLE a AS Progress.Collections.List<shop.Cart> NO-UNDO.\n",
    ),
    (
        "nested.p",
        "DEFINE VARIABLE a AS Progress.Collections.IList<Progress.Collections.IList<shop.Cart>> NO-UNDO.\n",
    ),
    (
        "newGeneric.p",
        "DEFINE VARIABLE a AS Progress.Lang.Object NO-UNDO.\n\
         a = NEW Progress.Collections.List<shop.Cart>().\n",
    ),
    ("var.p", "VAR shop.Cart a.\n"),
    ("varArray.p", "VAR shop.Cart[2] a, b.\n"),
    (
        "varGeneric.p",
        "VAR Progress.Collections.List<shop.Cart> a.\n",
    ),
    (
        "commentBeforeNew.p",
        "DEFINE VARIABLE a AS Progress.Lang.Object NO-UNDO.\n\
         a = NEW /* shop.Cart */ shop.Cart().\n",
    ),
    (
        "commentBeforeType.p",
        "DEFINE VARIABLE a /* shop.Cart */ AS shop.Cart NO-UNDO.\n",
    ),
    (
        "Holder.cls",
        "CLASS Holder:\n\
         \x20   DEFINE PUBLIC EVENT Filled SIGNATURE VOID (p AS Progress.Collections.List<shop.Cart>).\n\
         \x20   METHOD PUBLIC shop.Cart Make():\n\
         \x20       RETURN NEW shop.Cart().\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    ),
];

#[test]
fn a_class_rename_edits_every_place_that_writes_a_type() {
    let (_dir, root) = shop();
    for (name, text) in TYPE_FORMS {
        fs::write(root.join(name), text).unwrap();
    }
    let before = check(&root);
    let out = rename(&root, "use.p:2:18", "Trolley", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    for (name, text) in TYPE_FORMS {
        let expected = text
            .replace("shop.Cart", "shop.Trolley")
            .replace("/* shop.Trolley */", "/* shop.Cart */");
        assert_eq!(
            fs::read_to_string(root.join(name)).unwrap(),
            expected,
            "{name}"
        );
    }
    assert_eq!(check(&root), before.replace("Cart", "Trolley"));
}

/// `A` and `B` have members of the same names. Only those of `A` are renamed.
const TWIN: &str = "CLASS NAME:\n\
    \x20   DEFINE PUBLIC PROPERTY Bar AS A NO-UNDO GET. SET.\n\
    \x20   METHOD PUBLIC A Foo(p AS A):\n\
    \x20       RETURN p.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_member_rename_in_a_chain_leaves_the_member_of_the_same_name_of_another_class() {
    const HEAD: &str = "DEFINE VARIABLE oa AS A NO-UNDO.\nDEFINE VARIABLE ob AS B NO-UNDO.\n";
    let (a, b) = (TWIN.replace("NAME", "A"), TWIN.replace("NAME", "B"));
    let main = format!("{HEAD}MESSAGE ob:Bar:Bar:Foo(ob:Foo(oa):Bar).\n");
    let (_dir, root) = project(&[
        ("A.cls", a.as_bytes()),
        ("B.cls", b.as_bytes()),
        ("main.p", main.as_bytes()),
    ]);
    let out = rename(&root, "A.cls:2:28", "Qux", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert_eq!(
        fs::read_to_string(root.join("main.p")).unwrap(),
        format!("{HEAD}MESSAGE ob:Bar:Qux:Foo(ob:Foo(oa):Qux).\n")
    );
    assert_eq!(fs::read_to_string(root.join("B.cls")).unwrap(), b);
}

#[test]
fn a_class_rename_leaves_a_member_of_the_same_name_in_the_arguments_of_new() {
    let holder = "CLASS Holder:\n\
        \x20   DEFINE PUBLIC PROPERTY Cart AS CHARACTER NO-UNDO GET. SET.\n\
        END CLASS.\n";
    let cart = "CLASS Cart:\n\
        \x20   CONSTRUCTOR PUBLIC Cart(p AS CHARACTER):\n\
        \x20   END CONSTRUCTOR.\n\
        END CLASS.\n";
    let main = "DEFINE VARIABLE h AS Holder NO-UNDO.\n\
        DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\n\
        o = NEW Cart(h:Cart).\n";
    let (_dir, root) = project(&[
        ("Holder.cls", holder.as_bytes()),
        ("Cart.cls", cart.as_bytes()),
        ("main.p", main.as_bytes()),
    ]);
    let out = rename(&root, "Cart.cls:1:7", "Trolley", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(0), "{stderr}");
    assert_eq!(
        fs::read_to_string(root.join("main.p")).unwrap(),
        main.replace("NEW Cart", "NEW Trolley")
    );
}

#[test]
fn a_configuration_that_cannot_be_used_is_printed_and_nothing_is_written() {
    let (_dir, root) = shop();
    for config in [
        "[workspace\n",
        "[workspace]\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    ] {
        fs::write(root.join("oxabl.toml"), config).unwrap();
        let out = rename(&root, "use.p:2:18", "Trolley", &[]);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{stderr}");
        assert!(stderr.starts_with("error: "), "{stderr}");
        assert!(stderr.contains("oxabl.toml"), "{stderr}");
        assert!(!stderr.contains("ask again"), "{stderr}");
        assert_shop_unchanged(&root);
    }
}

// `Y.p` and `y.p` are one program to a Windows AVM, and one file to a checkout
// that does not tell upper and lower case apart.
#[test]
fn a_new_name_that_only_case_tells_from_another_file_is_refused() {
    let program = "MESSAGE \"hello\".\n";
    let class = "CLASS Basket:\nEND CLASS.\n";
    let user = "DEFINE VARIABLE o AS CLASS Basket NO-UNDO.\nRUN worker.p.\n";
    let (_dir, root) = project(&[
        ("worker.p", program.as_bytes()),
        ("Helper.p", program.as_bytes()),
        ("Basket.cls", class.as_bytes()),
        ("TROLLEY.cls", b"CLASS TROLLEY:\nEND CLASS.\n"),
        ("use.p", user.as_bytes()),
    ]);
    for (place, new_name) in [("use.p:2:5", "helper"), ("use.p:1:28", "Trolley")] {
        let out = rename(&root, place, new_name, &[]);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(1), "{new_name}: {stderr}");
        assert!(stderr.contains("upper and lower case"), "{stderr}");
        assert_eq!(fs::read_to_string(root.join("use.p")).unwrap(), user);
        assert!(root.join("worker.p").exists() && root.join("Basket.cls").exists());
    }
}

#[test]
fn a_buffer_that_a_block_header_names_is_renamed_there() {
    let source = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.\n\
        DEFINE BUFFER bbuf FOR tt.\n\
        DO FOR bbuf:\n    FIND FIRST bbuf NO-ERROR.\nEND.\n\
        REPEAT FOR bbuf TRANSACTION:\n    LEAVE.\nEND.\n";
    let (_dir, root) = project(&[("use.p", source.as_bytes())]);
    let out = rename(&root, "use.p:2:15", "other", &[]);
    assert_eq!(out.status.code(), Some(0), "{out:?}");
    assert_eq!(
        fs::read_to_string(root.join("use.p")).unwrap(),
        source.replace("bbuf", "other")
    );
}

#[test]
fn a_frame_name_that_is_not_read_refuses_the_rename() {
    let head = "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n\
        DEFINE BUTTON b.\n\
        DEFINE FRAME frm x b.\n";
    for statement in [
        "APPLY \"ENTRY\" TO b IN FRAME frm.",
        "ON CHOOSE OF b IN FRAME frm DO: END.",
        "WAIT-FOR CHOOSE OF b IN FRAME frm.",
        "x = INPUT FRAME frm x.",
        "x:SCREEN-VALUE IN FRAME frm = \"a\".",
        "IF x:SCREEN-VALUE IN FRAME frm = \"a\" THEN x = \"\".",
        "x = STRING(x:HANDLE IN FRAME frm).",
        "ASSIGN x:SCREEN-VALUE IN FRAME frm = \"a\".",
        "ASSIGN x = \"a\" IN FRAME frm.",
        "RUN a.p (x:HANDLE IN FRAME frm).",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO. DO i = 1 TO 2 IN FRAME frm: END.",
    ] {
        let source = format!("{head}{statement}\n");
        let (_dir, root) = project(&[("use.p", source.as_bytes())]);
        let out = rename(&root, "use.p:3:14", "other", &[]);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(1), "{statement}: {out:?}");
        assert!(stderr.contains("does not model"), "{statement}: {stderr}");
        assert_eq!(fs::read_to_string(root.join("use.p")).unwrap(), source);
    }
}

#[test]
fn a_stream_is_renamed_in_the_functions_that_take_it() {
    let source = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n\
        DEFINE STREAM strm.\n\
        x = SEEK(strm) + PAGE-NUMBER(strm) + LINE-COUNTER(strm) + PAGE-SIZE(strm).\n";
    let (_dir, root) = project(&[("use.p", source.as_bytes())]);
    let out = rename(&root, "use.p:2:15", "other", &[]);
    assert_eq!(out.status.code(), Some(0), "{out:?}");
    assert_eq!(
        fs::read_to_string(root.join("use.p")).unwrap(),
        source.replace("strm", "other")
    );
}

// The tree does not hold these parts of a statement, so a rename cannot edit a
// name in one.
#[test]
fn a_name_in_a_part_of_a_statement_that_is_not_modelled_refuses_the_rename() {
    let head = "DEFINE VARIABLE cnt AS INTEGER NO-UNDO.\n\
        FUNCTION one RETURNS INTEGER ():\n    RETURN 1.\nEND FUNCTION.\n\
        DEFINE TEMP-TABLE tt FIELD f AS INTEGER.\n";
    for statement in [
        "VAR INT[2] a = [cnt, one()].\n",
        "DO WITH FRAME fr DOWN WIDTH cnt ROW one():\nEND.\n",
        "FOR EACH tt ON ERROR UNDO, LEAVE WITH WIDTH cnt ROW one():\nEND.\n",
        "REPEAT cnt = one() TO 5:\n    LEAVE.\nEND.\n",
        "RUN a.p ON SERVER cnt.\n",
        "RUN a.p (1) ON cnt.\n",
        "RUN a.p SET cnt.\n",
        "RUN a.p (1) SET cnt.\n",
    ] {
        let source = format!("{head}{statement}");
        let (_dir, root) = project(&[("use.p", source.as_bytes())]);
        for (name, place, new_name) in [
            ("cnt", "use.p:1:17", "amount"),
            ("one()", "use.p:2:10", "two"),
        ] {
            if !statement.contains(name) {
                continue;
            }
            let out = rename(&root, place, new_name, &[]);
            let stderr = String::from_utf8_lossy(&out.stderr);
            assert_eq!(out.status.code(), Some(1), "{statement}: {stderr}");
            assert!(stderr.contains("does not model"), "{statement}: {stderr}");
            assert_eq!(fs::read_to_string(root.join("use.p")).unwrap(), source);
        }
    }
}

#[cfg(unix)]
#[test]
fn a_file_that_the_code_names_through_a_link_and_without_it_is_not_renamed_in() {
    let shared = "DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n";
    let one = "{a.i}\niTotal = 1.\n";
    let two = "{b.i}\niTotal = 2.\n";
    let (_dir, root) = project(&[
        ("a.i", shared.as_bytes()),
        ("one.p", one.as_bytes()),
        ("two.p", two.as_bytes()),
    ]);
    std::os::unix::fs::symlink("a.i", root.join("b.i")).unwrap();
    for place in ["one.p:2:1", "two.p:2:1"] {
        let out = rename(&root, place, "iSum", &[]);
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(1), "{place}: {stderr}");
        assert!(stderr.contains("are one file"), "{place}: {stderr}");
    }
    assert_eq!(fs::read_to_string(root.join("a.i")).unwrap(), shared);
    assert_eq!(fs::read_to_string(root.join("one.p")).unwrap(), one);
    assert_eq!(fs::read_to_string(root.join("two.p")).unwrap(), two);
}

#[cfg(unix)]
#[test]
fn a_link_that_the_code_names_one_way_is_renamed_in_and_stays_a_link() {
    let (_dir, root) = project(&[("one.p", b"{z.i}\niTotal = 1.\n")]);
    fs::create_dir(root.join("store")).unwrap();
    fs::write(
        root.join("store/real.i"),
        "DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n",
    )
    .unwrap();
    std::os::unix::fs::symlink("store/real.i", root.join("z.i")).unwrap();
    let out = rename(&root, "one.p:2:1", "iSum", &[]);
    assert_eq!(
        out.status.code(),
        Some(0),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(root.join("z.i").symlink_metadata().unwrap().is_symlink());
    assert_eq!(
        fs::read_to_string(root.join("store/real.i")).unwrap(),
        "DEFINE VARIABLE iSum AS INTEGER NO-UNDO.\n"
    );
}

#[cfg(unix)]
#[test]
fn a_class_whose_file_is_a_link_is_not_moved() {
    let class = "CLASS Cart:\nEND CLASS.\n";
    let used = "DEFINE VARIABLE o AS Cart NO-UNDO.\no = NEW Cart().\n";
    let (_dir, root) = project(&[("use.p", used.as_bytes())]);
    fs::create_dir(root.join("store")).unwrap();
    fs::write(root.join("store/Cart.cls"), class).unwrap();
    std::os::unix::fs::symlink("store/Cart.cls", root.join("Cart.cls")).unwrap();
    let out = rename(&root, "use.p:1:22", "Trolley", &[]);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    assert!(stderr.contains("symbolic link"), "{stderr}");
    assert_eq!(
        fs::read_to_string(root.join("store/Cart.cls")).unwrap(),
        class
    );
    assert_eq!(fs::read_to_string(root.join("use.p")).unwrap(), used);
    assert!(!root.join("Trolley.cls").exists());
}
