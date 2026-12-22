//! An include reference in a quoted string is expanded, as the compiler does,
//! and a brace that names no file stays text.

use std::path::Path;
use std::process::Command;

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");

const CONFIG: &str = "[workspace]\nname = \"strings\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

/// The output of `oxabl` with `args` in a directory that holds `files`.
#[track_caller]
fn run(args: &[&str], files: &[(&str, &str)]) -> (tempfile::TempDir, String) {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG)].iter().chain(files) {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let output = Command::new(OXABL_BIN)
        .args(args)
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{:?}: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    (dir, text)
}

/// The `t.p` lines of `oxabl check`, and every preprocessor code.
#[track_caller]
fn findings(files: &[(&str, &str)]) -> Vec<String> {
    let (_dir, text) = run(&["check", "--no-format", "t.p"], files);
    text.lines()
        .filter(|line| line.starts_with("t.p:") || line.contains("PREPROC"))
        .map(str::to_owned)
        .collect()
}

#[test]
fn the_program_an_include_in_a_string_builds_is_analysed() {
    let include = "a\". DEFINE VARIABLE zz AS INTEGER NO-UNDO. MESSAGE \"b";
    let source = "MESSAGE \"{x.i}\".\nMESSAGE zz.\n";
    assert_eq!(
        findings(&[("x.i", include), ("t.p", source)]),
        Vec::<String>::new()
    );
}

#[test]
fn a_string_with_braces_that_name_no_file_gives_no_finding() {
    let source = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        c = '{\"a\":1}'.\n\
        c = '{\"\":1}'.\n\
        c = \"{.}\" + \"{/}\" + \"{..}\" + \"{}\".\n\
        c = \"body { color: red; }\" + \"[a-z]{2,3}\".\n\
        c = \"{nosuch.i}\" + \"a { b\".\n\
        MESSAGE c.\n";
    assert_eq!(findings(&[("t.p", source)]), Vec::<String>::new());
}

#[test]
fn a_finding_after_an_expanded_string_is_where_it_is_written() {
    let found = findings(&[
        ("x.i", "a text that is much longer than the reference to it"),
        ("t.p", "MESSAGE \"{x.i}\" nosuchname.\n"),
    ]);
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(found[0].starts_with("t.p:1:17: "), "{found:?}");
}

#[test]
fn the_formatter_keeps_the_reference_as_written() {
    let source = "message   \"<{x.i}>\".\n";
    let (dir, output) = run(&["format", "t.p"], &[("x.i", "abc"), ("t.p", source)]);
    let formatted = std::fs::read_to_string(dir.path().join(Path::new("t.p"))).unwrap();
    assert!(formatted.contains("\"<{x.i}>\""), "{formatted:?} {output}");
    assert!(!formatted.contains("abc"), "{formatted:?}");
}
