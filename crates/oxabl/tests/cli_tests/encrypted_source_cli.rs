//! XCODE-encrypted source through the CLI: `check` reports it once as
//! "encrypted, not checked" with no other finding, `format` never writes to it,
//! and an include that is encrypted gives its includer one message. Fixtures are
//! synthetic: a 10-byte header and random bytes made here.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use serde_json::Value;
use tempfile::TempDir;

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

/// 10 header bytes and 400 pseudo-random bytes.
fn encrypted_bytes() -> Vec<u8> {
    let mut bytes = vec![0x13, 0x59, 0x2f, 0x25, 0x07, 0x09, 0x31, 0x49, 0x3b, 0x25];
    let mut state = 0x9e37_79b9_7f4a_7c15_u64;
    for _ in 0..400 {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        bytes.push((state >> 24) as u8);
    }
    bytes
}

/// 1 KiB of pseudo-random bytes with no header: only its density names it.
fn headerless_bytes() -> Vec<u8> {
    let mut state = 0x2545_f491_4f6c_dd1d_u64;
    let mut bytes: Vec<u8> = (0..1024)
        .map(|_| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state >> 24) as u8
        })
        .collect();
    bytes[0] = b'/';
    bytes
}

fn tree(encoding: &str) -> TempDir {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n{encoding}"
        ),
    )
    .unwrap();
    fs::write(tmp.path().join("enc.p"), encrypted_bytes()).unwrap();
    fs::write(tmp.path().join("enc.i"), encrypted_bytes()).unwrap();
    fs::write(tmp.path().join("root.p"), "{enc.i}\nMESSAGE \"x\".\n").unwrap();
    tmp
}

fn run(dir: &Path, args: &[&str]) -> Output {
    oxabl().args(args).current_dir(dir).output().unwrap()
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

/// Every setting under which the issue's file was once reported as garbage.
const ENCODINGS: [&str; 2] = ["", "encoding = \"windows-1252\"\n"];

#[track_caller]
fn assert_no_garbage_findings(text: &str) {
    for code in ["PARSE", "PREPROC", "LINT", "cannot read", "Invalid"] {
        assert!(!text.contains(code), "unexpected `{code}` in:\n{text}");
    }
}

#[test]
fn check_reports_an_encrypted_root_once_and_nothing_else() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        let out = run(tmp.path(), &["check", "enc.p"]);
        let err = stderr(&out);
        assert_eq!(out.status.code(), Some(0), "{encoding}: {err}");
        assert_eq!(err.matches("SOURCE001").count(), 1, "{encoding}: {err}");
        assert!(err.contains("encrypted, not checked"), "{err}");
        assert_no_garbage_findings(&err);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(stdout.contains("1 encrypted, not checked"), "{stdout}");
    }
}

#[test]
fn check_json_lists_the_encrypted_file_as_a_warning_not_a_failure() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        let out = run(tmp.path(), &["check", "--json", "enc.p"]);
        assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
        let report: Value = serde_json::from_slice(&out.stdout).unwrap();
        assert_eq!(report["diagnostics"], serde_json::json!([]));
        assert_eq!(report["failures"], serde_json::json!([]));
        assert_eq!(report["encrypted_files"], 1);
        let preproc = report["preproc"].as_array().unwrap();
        assert_eq!(preproc.len(), 1, "{report}");
        assert_eq!(preproc[0]["code"], "SOURCE001");
        assert_eq!(preproc[0]["severity"], "warning");
        assert_eq!(preproc[0]["path"], "enc.p");
    }
}

#[test]
fn check_of_a_walk_reports_each_encrypted_file_once_and_keeps_going() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("plain.p"),
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n",
    )
    .unwrap();
    let out = run(tmp.path(), &["check", "--json", "."]);
    let report: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(report["encrypted_files"], 1, "{report}");
    let codes: Vec<&str> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|d| d["code"].as_str())
        .collect();
    assert!(
        codes.contains(&"LINT0002"),
        "the plain file is still checked: {codes:?}"
    );
    assert!(!codes.iter().any(|c| c.starts_with("PARSE")), "{codes:?}");
}

#[test]
fn check_of_an_encrypted_include_file_reports_it_once() {
    let tmp = tree("");
    let out = run(tmp.path(), &["check", "enc.i"]);
    let err = stderr(&out);
    assert_eq!(out.status.code(), Some(0), "{err}");
    assert_eq!(err.matches("SOURCE001").count(), 1, "{err}");
    assert_no_garbage_findings(&err);
}

#[test]
fn an_encrypted_include_gives_its_includer_one_clear_message() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        let out = run(tmp.path(), &["check", "root.p"]);
        let err = stderr(&out);
        assert_eq!(out.status.code(), Some(0), "{encoding}: {err}");
        assert_eq!(err.matches("SOURCE001").count(), 1, "{encoding}: {err}");
        assert!(
            err.contains("root.p:1:1") && err.contains("include 'enc.i' is encrypted, not checked"),
            "{err}"
        );
        assert_no_garbage_findings(&err);
    }
}

#[test]
fn format_never_writes_to_an_encrypted_file() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        let before = fs::read(tmp.path().join("enc.p")).unwrap();
        for args in [
            &["format", "enc.p"][..],
            &["format", "--check", "enc.p"][..],
        ] {
            let out = run(tmp.path(), args);
            let err = stderr(&out);
            assert_eq!(out.status.code(), Some(0), "{args:?}: {err}");
            assert!(err.contains("enc.p: encrypted, not checked"), "{err}");
            assert_no_garbage_findings(&err);
            assert_eq!(
                fs::read(tmp.path().join("enc.p")).unwrap(),
                before,
                "{args:?}"
            );
        }
    }
}

#[test]
fn format_stdout_hands_back_the_encrypted_bytes_unchanged() {
    let tmp = tree("");
    let out = run(tmp.path(), &["format", "--stdout", "enc.p"]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(out.stdout, encrypted_bytes());
}

#[test]
fn a_command_that_needs_the_text_says_the_file_is_encrypted() {
    let tmp = tree("");
    let out = run(tmp.path(), &["analyze", "enc.p"]);
    let err = stderr(&out);
    assert_eq!(out.status.code(), Some(2), "{err}");
    assert!(
        err.contains("cannot read enc.p: encrypted, not checked"),
        "{err}"
    );
    assert_no_garbage_findings(&err.replace("cannot read", ""));
}

#[test]
fn text_with_a_utf_16_byte_order_mark_is_not_taken_for_encrypted() {
    let tmp = tree("");
    let mut utf16 = vec![0xFF, 0xFE];
    for unit in "MESSAGE 1.\n".encode_utf16() {
        utf16.extend(unit.to_le_bytes());
    }
    fs::write(tmp.path().join("wide.p"), utf16).unwrap();
    let out = run(tmp.path(), &["check", "--no-format", "wide.p"]);
    assert!(!stderr(&out).contains("SOURCE001"), "{}", stderr(&out));
}

/// Random bytes without the header are not called encrypted: when in doubt the
/// file is read, and its problems are reported as for any unreadable source.
#[test]
fn a_file_without_the_header_is_read_normally() {
    let tmp = tree("");
    fs::write(tmp.path().join("bare.p"), headerless_bytes()).unwrap();
    let out = run(tmp.path(), &["check", "--json", "bare.p"]);
    assert!(!stderr(&out).contains("SOURCE001"), "{}", stderr(&out));
    let report: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(report.get("encrypted_files").is_none(), "{report}");
    assert_eq!(out.status.code(), Some(1), "an unreadable file still fails");
}

/// A short include of raw printer escapes is readable: its names reach the
/// includer, and it is checked as source.
#[test]
fn an_include_of_printer_escapes_is_not_taken_for_encrypted() {
    let tmp = tree("");
    let prn: Vec<u8> = (0..8)
        .flat_map(|i| format!("&GLOBAL-DEFINE P{i} \"\x1b{}\"\n", char::from(65 + i)).into_bytes())
        .collect();
    fs::write(tmp.path().join("prn.i"), prn).unwrap();
    fs::write(
        tmp.path().join("c.p"),
        "{prn.i}\nDEFINE VARIABLE q AS CHARACTER NO-UNDO.\nq = {&P1}.\nMESSAGE q.\n",
    )
    .unwrap();
    for target in ["prn.i", "c.p"] {
        let out = run(tmp.path(), &["check", "--no-format", target]);
        let all = format!("{}{}", stderr(&out), String::from_utf8_lossy(&out.stdout));
        assert!(!all.contains("SOURCE001"), "{target}: {all}");
        assert!(!all.contains("PARSE"), "{target}: {all}");
        assert_eq!(out.status.code(), Some(0), "{target}: {all}");
    }
}

/// Readable source with a printer escape in a string is not encrypted: it is
/// checked, and a finding in it still fails the run.
#[test]
fn source_with_a_stray_control_byte_is_still_checked() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        fs::write(
            tmp.path().join("esc.p"),
            b"DEFINE VARIABLE x AS CHARACTER NO-UNDO.\nx = \"\x1bE\".\nPUT CONTROL x.\nDISPLAY y.\n",
        )
        .unwrap();
        let out = run(tmp.path(), &["check", "--json", "--no-format", "esc.p"]);
        let report: Value = serde_json::from_slice(&out.stdout).unwrap();
        assert!(report.get("encrypted_files").is_none(), "{report}");
        assert_eq!(report["files_checked"], 1);
        let codes: Vec<&str> = report["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|d| d["code"].as_str())
            .collect();
        assert!(codes.contains(&"LINT0001"), "{codes:?}");
        assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    }
}

#[test]
fn an_encrypted_file_is_not_counted_as_checked() {
    let tmp = tree("");
    fs::write(tmp.path().join("plain.p"), "MESSAGE 1.\n").unwrap();
    let plain = run(tmp.path(), &["check", "--no-format", "plain.p"]);
    assert!(
        String::from_utf8_lossy(&plain.stdout).contains("checked 1 file:"),
        "{}",
        String::from_utf8_lossy(&plain.stdout)
    );
    let only = run(tmp.path(), &["check", "enc.p"]);
    assert!(
        String::from_utf8_lossy(&only.stdout)
            .contains("checked 0 files (1 encrypted, not checked)"),
        "{}",
        String::from_utf8_lossy(&only.stdout)
    );
    let json = run(tmp.path(), &["check", "--json", "enc.p"]);
    let report: Value = serde_json::from_slice(&json.stdout).unwrap();
    assert_eq!(report["files_checked"], 0, "{report}");
}

#[test]
fn fail_on_encrypted_makes_a_skipped_root_fail_the_run() {
    let tmp = tree("");
    let out = run(tmp.path(), &["check", "--fail-on-encrypted", "enc.p"]);
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(
        stderr(&out).contains("--fail-on-encrypted"),
        "{}",
        stderr(&out)
    );
    let json = run(
        tmp.path(),
        &["check", "--json", "--fail-on-encrypted", "enc.p"],
    );
    let report: Value = serde_json::from_slice(&json.stdout).unwrap();
    assert_eq!(report["failures"][0]["reason"], "encrypted, not checked");
    assert_eq!(json.status.code(), Some(1));
}

#[test]
fn the_root_warning_does_not_depend_on_no_preprocess() {
    let tmp = tree("");
    let out = run(tmp.path(), &["check", "--no-preprocess", "enc.p"]);
    assert_eq!(
        stderr(&out).matches("SOURCE001").count(),
        1,
        "{}",
        stderr(&out)
    );
}

/// The include may declare any name, so no name is called undefined.
#[test]
fn an_encrypted_include_does_not_make_the_includer_report_undefined_symbols() {
    let tmp = tree("");
    fs::write(tmp.path().join("uses.p"), "{enc.i}\nMESSAGE some-name.\n").unwrap();
    let out = run(tmp.path(), &["check", "--no-format", "uses.p"]);
    let err = stderr(&out);
    let all = format!("{err}{}", String::from_utf8_lossy(&out.stdout));
    assert_eq!(out.status.code(), Some(0), "{all}");
    assert!(err.contains("SOURCE001"), "{all}");
    assert!(!all.contains("LINT0001"), "{all}");
    // Without the encrypted include the same name is undefined.
    fs::write(tmp.path().join("plain-uses.p"), "MESSAGE some-name.\n").unwrap();
    let plain = run(tmp.path(), &["check", "--no-format", "plain-uses.p"]);
    let plain_all = format!(
        "{}{}",
        stderr(&plain),
        String::from_utf8_lossy(&plain.stdout)
    );
    assert!(plain_all.contains("LINT0001"), "{plain_all}");
}

fn strict_walk(roots: &[(&str, &str)], includes: &[&str]) -> TempDir {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\"src\"]\n\
         [workspace.lint]\nenable = [\"strict\"]\n",
    )
    .unwrap();
    fs::create_dir(tmp.path().join("src")).unwrap();
    for (name, text) in roots {
        fs::write(tmp.path().join("src").join(name), text).unwrap();
    }
    for name in includes {
        fs::write(tmp.path().join("src").join(name), encrypted_bytes()).unwrap();
    }
    tmp
}

/// Encrypted include files of a walk are warned about once each. They are not
/// roots: they are not counted, and they do not fail the run.
#[test]
fn encrypted_include_files_of_a_walk_are_warned_about_and_not_counted() {
    for fail_flag in [false, true] {
        let tmp = strict_walk(&[("r.p", "MESSAGE 1.\n")], &["a.i", "b.i"]);
        let mut args = vec!["check", "--json", "--no-format"];
        if fail_flag {
            args.push("--fail-on-encrypted");
        }
        args.push("src");
        let out = run(tmp.path(), &args);
        assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
        let report: Value = serde_json::from_slice(&out.stdout).unwrap();
        assert_eq!(report["files_checked"], 1, "{report}");
        assert!(report.get("encrypted_files").is_none(), "{report}");
        let rows = report["preproc"].as_array().unwrap();
        assert_eq!(rows.len(), 2, "{report}");
        assert!(rows.iter().all(|r| r["code"] == "SOURCE001"));
        assert_eq!(report["failures"], serde_json::json!([]));
    }
    let tmp = strict_walk(&[("r.p", "MESSAGE 1.\n")], &["a.i", "b.i"]);
    let out = run(tmp.path(), &["check", "--no-format", "src"]);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("checked 1 file"), "{stdout}");
    assert!(!stdout.contains("encrypted, not checked)"), "{stdout}");
}

/// Roots and include files together: only the roots are counted.
#[test]
fn a_walk_counts_encrypted_roots_apart_from_encrypted_include_files() {
    let tmp = strict_walk(&[("r.p", "MESSAGE 1.\n")], &["a.i"]);
    fs::write(tmp.path().join("src/e.p"), encrypted_bytes()).unwrap();
    let out = run(tmp.path(), &["check", "--json", "--no-format", "src"]);
    let report: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(report["files_checked"], 1, "{report}");
    assert_eq!(report["encrypted_files"], 1, "{report}");
    assert_eq!(report["preproc"].as_array().unwrap().len(), 2, "{report}");
}

#[test]
fn the_warning_of_an_encrypted_root_shows_no_empty_source_line() {
    let tmp = tree("");
    let err = stderr(&run(tmp.path(), &["check", "enc.p"]));
    assert!(err.contains("enc.p:1:1: warning[SOURCE001]"), "{err}");
    assert!(!err.contains(" | "), "{err}");
}

fn check_text(dir: &Path, file: &str) -> (Option<i32>, String) {
    let out = run(dir, &["check", "--no-format", file]);
    let all = format!("{}{}", stderr(&out), String::from_utf8_lossy(&out.stdout));
    (out.status.code(), all)
}

/// The encrypted bytes of a one-line include: the header and 30 random bytes,
/// too few to show a profile.
fn short_encrypted_bytes() -> Vec<u8> {
    encrypted_bytes()[..40].to_vec()
}

/// What `file` gives when `enc.i` is readable (the control: it has findings) and
/// when it is encrypted: one `SOURCE001`, no other finding, exit 0.
#[track_caller]
fn assert_withheld(dir: &Path, file: &str, extra: &[&str]) -> String {
    let check = |dir: &Path| {
        let mut args = vec!["check", "--no-format"];
        args.extend_from_slice(extra);
        args.push(file);
        let out = run(dir, &args);
        let all = format!("{}{}", stderr(&out), String::from_utf8_lossy(&out.stdout));
        (out.status.code(), all)
    };
    let encrypted = fs::read(dir.join("enc.i")).unwrap();
    fs::write(dir.join("enc.i"), "/* x */\n").unwrap();
    let (code, control) = check(dir);
    assert_eq!(code, Some(1), "the control has findings: {control}");
    fs::write(dir.join("enc.i"), encrypted).unwrap();
    let (code, all) = check(dir);
    assert_eq!(code, Some(0), "{all}");
    assert_eq!(all.matches("SOURCE001").count(), 1, "{all}");
    assert_no_garbage_findings(&all);
    all
}

/// The include may read the variables of its includer and write to them, so
/// nothing is called unused or never read.
#[test]
fn an_encrypted_include_makes_no_unused_or_never_read_claim() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("d.p"),
        "DEFINE VARIABLE v AS CHARACTER NO-UNDO.\nDEFINE VARIABLE w AS CHARACTER NO-UNDO.\n\
         w = \"x\".\n{enc.i}\n",
    )
    .unwrap();
    assert_withheld(tmp.path(), "d.p", &[]);
}

/// Findings before and after the include are withheld alike: the include
/// may define any name, and the unit is not fully checked.
#[test]
fn an_encrypted_include_withholds_the_names_before_it_too() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("b.p"),
        "MESSAGE before-name.\n{enc.i}\nMESSAGE after-name.\n",
    )
    .unwrap();
    assert_withheld(tmp.path(), "b.p", &[]);
}

/// An include of an include: one `SOURCE001` at the root's own `{...}`.
#[test]
fn a_nested_encrypted_include_is_reported_once_at_the_root_reference() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        fs::write(tmp.path().join("mid.i"), "{enc.i}\n").unwrap();
        fs::write(
            tmp.path().join("nest.p"),
            "DEFINE VARIABLE v AS CHARACTER NO-UNDO.\n{mid.i}\nMESSAGE typo.\n",
        )
        .unwrap();
        let all = assert_withheld(tmp.path(), "nest.p", &[]);
        assert!(
            all.contains("nest.p:2:1")
                && all.contains("include 'enc.i' is encrypted, not checked")
                && all.contains("reached through this include"),
            "{all}"
        );

        let out = run(tmp.path(), &["check", "--json", "--no-format", "nest.p"]);
        assert_eq!(out.status.code(), Some(0));
        let report: Value = serde_json::from_slice(&out.stdout).unwrap();
        assert_eq!(report["diagnostics"], serde_json::json!([]), "{report}");
        let preproc = report["preproc"].as_array().unwrap();
        assert_eq!(preproc.len(), 1, "{report}");
        assert_eq!(preproc[0]["code"], "SOURCE001");
        assert_eq!(preproc[0]["path"], "nest.p");
    }
}

/// A class member may be defined in the include, after the method that uses it.
#[test]
fn a_class_with_an_encrypted_include_reports_no_undefined_symbol() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("cls.cls"),
        "CLASS cls:\n  METHOD PUBLIC VOID m():\n    x = 1.\n  END METHOD.\n  {enc.i}\nEND CLASS.\n",
    )
    .unwrap();
    assert_withheld(tmp.path(), "cls.cls", &[]);
}

/// A temp-table definition include, when encrypted, gives no unknown field.
#[test]
fn an_encrypted_table_definition_include_reports_no_unknown_field() {
    let tmp = tree("");
    fs::create_dir(tmp.path().join("schema")).unwrap();
    fs::write(
        tmp.path().join("schema/s.df"),
        "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
    )
    .unwrap();
    fs::write(
        tmp.path().join("tt.p"),
        "{enc.i}\nFIND FIRST ttCust NO-ERROR.\nDISPLAY ttCust.name.\n\
         FIND FIRST Customer NO-LOCK NO-ERROR.\nDISPLAY Customer.Nme.\n",
    )
    .unwrap();
    let all = assert_withheld(tmp.path(), "tt.p", &["--schema", "schema"]);
    assert!(!all.contains("LINT0003"), "{all}");
}

/// A preprocessor name that the include defines is empty for the preprocessor.
#[test]
fn an_encrypted_include_that_may_define_a_preprocessor_name_gives_no_parse_error() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("pp.p"),
        "{enc.i}\nDEFINE VARIABLE v AS CHARACTER NO-UNDO.\nv = {&GREETING}.\nMESSAGE v.\n",
    )
    .unwrap();
    assert_withheld(tmp.path(), "pp.p", &[]);
}

/// A one-line encrypted include has too few bytes for a profile. It is still
/// named, not spliced into the includer.
#[test]
fn a_short_encrypted_include_is_named_and_not_spliced_in() {
    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        fs::write(tmp.path().join("enc.i"), short_encrypted_bytes()).unwrap();
        fs::write(tmp.path().join("sm.p"), "{enc.i}\nMESSAGE \"x\".\n").unwrap();
        let (code, all) = check_text(tmp.path(), "sm.p");
        assert_eq!(code, Some(0), "{encoding}: {all}");
        assert_eq!(all.matches("SOURCE001").count(), 1, "{encoding}: {all}");
        assert_no_garbage_findings(&all);
        let (code, all) = check_text(tmp.path(), "enc.i");
        assert_eq!(code, Some(0), "{all}");
        assert_eq!(all.matches("SOURCE001").count(), 1, "{all}");
    }
}

/// The formatter reads no include, so an encrypted include changes nothing for it.
#[test]
fn format_of_a_root_does_not_depend_on_an_encrypted_include() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("f.p"),
        "{enc.i}\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\nIF TRUE THEN DO:\nx=1.\nEND.\nMESSAGE x.\n",
    )
    .unwrap();
    let encrypted = run(tmp.path(), &["format", "--stdout", "f.p"]);
    assert_eq!(encrypted.status.code(), Some(0), "{}", stderr(&encrypted));
    fs::write(tmp.path().join("enc.i"), "/* x */\n").unwrap();
    let readable = run(tmp.path(), &["format", "--stdout", "f.p"]);
    assert_eq!(encrypted.stdout, readable.stdout);
    assert!(String::from_utf8_lossy(&encrypted.stdout).contains("\n    x=1."));
}

/// A unit that cannot be preprocessed at all, and also reaches encrypted
/// source, is still reported as that alone.
#[test]
fn an_encrypted_include_beside_a_fatal_preprocessor_error_is_reported_alone() {
    let tmp = tree("");
    fs::write(tmp.path().join("bad.i"), b"\xff\xfe\xfa abc").unwrap();
    fs::write(tmp.path().join("fatal.p"), "{enc.i}{bad.i}").unwrap();
    let (code, all) = check_text(tmp.path(), "fatal.p");
    assert_eq!(code, Some(0), "{all}");
    assert_eq!(all.matches("SOURCE001").count(), 1, "{all}");
    assert_no_garbage_findings(&all);
}

fn json_report(dir: &Path, args: &[&str]) -> (Option<i32>, Value) {
    let mut all = vec!["check", "--json", "--no-format"];
    all.extend_from_slice(args);
    let out = run(dir, &all);
    let report = serde_json::from_slice(&out.stdout).unwrap_or_else(|e| {
        panic!(
            "{e}: {}{}",
            stderr(&out),
            String::from_utf8_lossy(&out.stdout)
        )
    });
    (out.status.code(), report)
}

/// A baselined finding of a unit is not judged while an include of it is
/// encrypted, so it is neither fixed nor removed by an update.
#[test]
fn a_baseline_entry_of_a_withheld_unit_is_kept() {
    let tmp = tree("");
    fs::write(tmp.path().join("inc.i"), "/* x */\n").unwrap();
    fs::write(tmp.path().join("bl.p"), "MESSAGE typo.\n{inc.i}\n").unwrap();
    let base = tmp.path().join("base.json");
    let out = run(
        tmp.path(),
        &[
            "check",
            "--no-format",
            "--baseline",
            "base.json",
            "--update-baseline",
            "bl.p",
        ],
    );
    assert!(stderr(&out).contains("1 added"), "{}", stderr(&out));
    let recorded = fs::read_to_string(&base).unwrap();
    assert!(recorded.contains("LINT0001"), "{recorded}");

    fs::write(tmp.path().join("inc.i"), encrypted_bytes()).unwrap();
    for update in [false, true] {
        let mut args = vec!["check", "--no-format", "--baseline", "base.json"];
        if update {
            args.push("--update-baseline");
        }
        args.push("bl.p");
        let out = run(tmp.path(), &args);
        let expected = if update { "0 removed" } else { "0 stale" };
        assert!(stderr(&out).contains(expected), "{}", stderr(&out));
        assert!(!stderr(&out).contains("fixed"), "{}", stderr(&out));
        assert_eq!(fs::read_to_string(&base).unwrap(), recorded);
    }

    fs::write(tmp.path().join("inc.i"), "/* x */\n").unwrap();
    let out = run(
        tmp.path(),
        &["check", "--no-format", "--baseline", "base.json", "bl.p"],
    );
    assert!(
        stderr(&out).contains("0 new, 1 baselined"),
        "{}",
        stderr(&out)
    );
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

/// An include file of a walk that includes an encrypted file gets the note in
/// the preprocessor channel, like a root does: no finding, no exit code, no
/// baseline entry.
#[test]
fn a_walked_include_file_that_includes_encrypted_source_gets_only_the_note() {
    let tmp = strict_walk(
        &[
            ("r.p", "MESSAGE 1.\n"),
            (
                "frag.i",
                "{enc.i}\nDEFINE VARIABLE d AS DATE NO-UNDO.\nd = ?.\nIF d < TODAY THEN MESSAGE \"old\".\n",
            ),
        ],
        &["enc.i"],
    );
    let (code, report) = json_report(tmp.path(), &["src"]);
    assert_eq!(code, Some(0), "{report}");
    assert_eq!(report["diagnostics"], serde_json::json!([]), "{report}");
    let notes: Vec<&str> = report["preproc"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| r["path"].as_str().unwrap())
        .collect();
    assert!(notes.iter().any(|p| p.ends_with("frag.i")), "{report}");
    assert!(
        report["preproc"]
            .as_array()
            .unwrap()
            .iter()
            .all(|r| r["code"] == "SOURCE001")
    );
    assert!(report.get("include_files_checked").is_none(), "{report}");
    let out = run(tmp.path(), &["check", "--no-format", "src"]);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

/// A root that only reaches encrypted source is not checked: the summary and
/// the report say so, and `--fail-on-encrypted` fails it.
#[test]
fn a_root_that_reaches_encrypted_source_is_not_counted_as_checked() {
    let tmp = tree("");
    fs::write(
        tmp.path().join("syn.p"),
        "{enc.i}\nMESSAGE \"a\" \"b\nDISPLAY x y z.\nIF THEN.\n",
    )
    .unwrap();
    let out = run(tmp.path(), &["check", "--no-format", "syn.p"]);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(
        stdout.contains("checked 0 files (1 reaching encrypted source, not checked)"),
        "{stdout}"
    );
    let (code, report) = json_report(tmp.path(), &["syn.p"]);
    assert_eq!(code, Some(0), "{report}");
    assert_eq!(report["files_checked"], 0, "{report}");
    assert_eq!(report["withheld_files"], 1, "{report}");
    assert!(report.get("encrypted_files").is_none(), "{report}");

    let out = run(
        tmp.path(),
        &["check", "--no-format", "--fail-on-encrypted", "syn.p"],
    );
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(
        stderr(&out).contains("reaches encrypted source, not checked (--fail-on-encrypted)"),
        "{}",
        stderr(&out)
    );
    let (code, report) = json_report(tmp.path(), &["--fail-on-encrypted", "syn.p"]);
    assert_eq!(code, Some(1), "{report}");
    assert_eq!(
        report["failures"][0]["reason"], "reaches encrypted source, not checked",
        "{report}"
    );
}

/// A walked include file that is withheld is not a root: it neither counts
/// nor fails the run.
#[test]
fn a_withheld_include_file_of_a_walk_does_not_fail_the_run() {
    let tmp = strict_walk(
        &[("r.p", "MESSAGE 1.\n"), ("frag.i", "{enc.i}\nMESSAGE 2.\n")],
        &["enc.i"],
    );
    let (code, report) = json_report(tmp.path(), &["--fail-on-encrypted", "src"]);
    assert_eq!(code, Some(0), "{report}");
    assert_eq!(report["files_checked"], 1, "{report}");
    assert!(report.get("withheld_files").is_none(), "{report}");
}

/// A nested encrypted include beside a preprocessor error is reported alone,
/// at the reference of the root.
#[test]
fn a_nested_encrypted_include_beside_a_fatal_preprocessor_error_is_reported_alone() {
    let tmp = tree("");
    fs::write(tmp.path().join("bad.i"), b"\xff\xfe\xfa abc").unwrap();
    fs::write(tmp.path().join("mid.i"), "{enc.i}{bad.i}").unwrap();
    fs::write(tmp.path().join("fatal2.p"), "{mid.i}").unwrap();
    let (code, all) = check_text(tmp.path(), "fatal2.p");
    assert_eq!(code, Some(0), "{all}");
    assert_eq!(all.matches("SOURCE001").count(), 1, "{all}");
    assert!(all.contains("reached through this include"), "{all}");
    assert_no_garbage_findings(&all);
}

fn xcode_fixture_dir() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../oxabl_workspace/tests/fixtures/xcode")
}

/// Every real OpenEdge 12.8 XCODE fixture (each key, each length including the
/// 25-byte file, and the `0x11` older format byte) is skipped as a root with
/// `SOURCE001` and no `PARSE001`.
#[test]
fn check_skips_every_real_xcode_fixture_root_with_source001() {
    let dir = xcode_fixture_dir();
    let keys = ["enc-default", "enc-alpha", "enc-k2-longer-key-123", "enc-Z"];
    let files = ["short.i", "main.p", "Sample.cls", "long.i"];

    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        for key in keys {
            for file in files {
                let bytes = fs::read(dir.join(key).join(file)).unwrap();
                fs::write(tmp.path().join("fixture.p"), &bytes).unwrap();
                let (code, report) = json_report(tmp.path(), &["fixture.p"]);
                assert_eq!(code, Some(0), "{encoding} {key}/{file}: {report}");
                assert_eq!(
                    report["encrypted_files"], 1,
                    "{encoding} {key}/{file}: {report}"
                );
                assert_eq!(
                    report["files_checked"], 0,
                    "{encoding} {key}/{file}: {report}"
                );
                assert_eq!(report["diagnostics"], serde_json::json!([]), "{report}");
                assert_eq!(report["failures"], serde_json::json!([]), "{report}");
                let preproc = report["preproc"].as_array().unwrap();
                assert_eq!(preproc.len(), 1, "{report}");
                assert_eq!(preproc[0]["code"], "SOURCE001");
            }
        }

        let mut v11 = fs::read(dir.join("enc-alpha/short.i")).unwrap();
        v11[0] = 0x11;
        fs::write(tmp.path().join("v11.p"), &v11).unwrap();
        let (code, report) = json_report(tmp.path(), &["v11.p"]);
        assert_eq!(code, Some(0), "{encoding} v11: {report}");
        assert_eq!(report["encrypted_files"], 1, "{encoding} v11: {report}");
        assert_eq!(report["diagnostics"], serde_json::json!([]), "{report}");
        assert_eq!(report["preproc"][0]["code"], "SOURCE001", "{report}");
    }
}

/// A unit that includes a real XCODE fixture gets one `SOURCE001` at the
/// include reference and no `PARSE001` from the include's bytes.
#[test]
fn check_reports_source001_at_include_reference_for_real_xcode_fixture() {
    let dir = xcode_fixture_dir();
    let cases = [
        ("enc-default", "short.i", false),
        ("enc-alpha", "short.i", false),
        ("enc-k2-longer-key-123", "short.i", false),
        ("enc-Z", "short.i", false),
        ("enc-alpha", "long.i", false),
        ("enc-k2-longer-key-123", "short.i", true),
    ];

    for encoding in ENCODINGS {
        let tmp = tree(encoding);
        fs::write(
            tmp.path().join("uses_fixture.p"),
            "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n{enc.i}\nMESSAGE cName.\n",
        )
        .unwrap();
        for (key, file, as_v11) in cases {
            let mut bytes = fs::read(dir.join(key).join(file)).unwrap();
            if as_v11 {
                bytes[0] = 0x11;
            }
            fs::write(tmp.path().join("enc.i"), &bytes).unwrap();
            let (code, all) = check_text(tmp.path(), "uses_fixture.p");
            assert_eq!(code, Some(0), "{encoding} {key}/{file} v11={as_v11}: {all}");
            assert_eq!(
                all.matches("SOURCE001").count(),
                1,
                "{encoding} {key}/{file} v11={as_v11}: {all}"
            );
            assert!(
                all.contains("uses_fixture.p:2:1")
                    && all.contains("include 'enc.i' is encrypted, not checked"),
                "{encoding} {key}/{file} v11={as_v11}: {all}"
            );
            assert_no_garbage_findings(&all);
        }
    }
}
