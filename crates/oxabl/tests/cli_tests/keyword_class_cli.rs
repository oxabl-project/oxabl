//! LINT0001 for a class named like a keyword, through `oxabl check`.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The code and the text under each diagnostic that `code` selects for
/// `source`, in a project that holds the classes `Map` and `Method`.
fn reported(source: &str, code: &str) -> Vec<String> {
    let dir = TempDir::new().unwrap();
    for (file, text) in [
        (
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        ),
        ("Map.cls", "CLASS Map:\nEND CLASS.\n"),
        ("Method.cls", "CLASS Method:\nEND CLASS.\n"),
        ("main.p", source),
    ] {
        fs::write(dir.path().join(file), text).unwrap();
    }
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--json", "--no-format", "main.p"])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    let report: Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}"));
    report["diagnostics"]
        .as_array()
        .expect("diagnostics array")
        .iter()
        .filter(|d| d["code"] == code)
        .map(|d| {
            let start = d["span"]["start"].as_u64().unwrap() as usize;
            let end = d["span"]["end"].as_u64().unwrap() as usize;
            source[start..end].to_string()
        })
        .collect()
}

#[test]
fn a_keyword_class_that_no_file_declares_is_undefined() {
    let source = "DEFINE VARIABLE a AS Do NO-UNDO.\n\
                  DEFINE VARIABLE b AS CLASS Frame NO-UNDO.\n\
                  DEFINE VARIABLE c AS Map NO-UNDO.\n\
                  VAR Method d.\n\
                  MESSAGE a b c d.\n";
    assert_eq!(reported(source, "LINT0001"), ["Do", "Frame"]);
}

#[test]
fn a_type_that_is_not_typed_yet_is_reported_at_the_next_statement() {
    let source = "DEFINE VARIABLE a AS\nMESSAGE \"x\".\n";
    assert_eq!(reported(source, "PARSE001"), ["MESSAGE"]);
}
