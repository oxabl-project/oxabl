//! A class named like a keyword, through `oxabl check`, `fix` and `format`.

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

/// Every place that names a class, with classes spelled like keywords.
const CLASS_PLACES: &str = "define variable a as Add no-undo.\n\
define variable b as class Add extent 2 no-undo.\n\
var Add c.\n\
var protected class Add[] d.\n\
var progress.collections.list<Add> e.\n\
e = new progress.collections.list<Add, list<Map>>().\n\
function f returns Map (input q as Add, input Map, Add) in h.\n\
a = new Add().\n\
message cast(a, Add) type-of(a, Add) get-class(Add) Add:Of().\n\
catch g as Add:\n\
end catch.\n\
class Add inherits Map implements Frame:\n\
  method public Add m(input a as Add):\n\
  end method.\n\
  constructor public Add():\n\
  end constructor.\n\
end class.\n";

/// The text that `oxabl` with `args` writes for [`CLASS_PLACES`] with
/// keywords in upper case.
fn rewritten(args: &[&str]) -> String {
    let dir = TempDir::new().unwrap();
    fs::write(dir.path().join("main.p"), CLASS_PLACES).unwrap();
    fs::write(
        dir.path().join("style.toml"),
        "keyword_case = \"Uppercase\"\n",
    )
    .unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(args)
        .args(["main.p", "--style", "style.toml", "--stdout"])
        .output()
        .unwrap();
    String::from_utf8(out.stdout).unwrap()
}

#[test]
fn the_keyword_case_leaves_a_class_name_as_written() {
    for args in [&["fix", "--keyword-case"][..], &["format"][..]] {
        let text = rewritten(args);
        assert!(
            text.contains("DEFINE VARIABLE a AS Add"),
            "{args:?}:\n{text}"
        );
        for word in ["ADD", "MAP", "FRAME", "PROGRESS"] {
            let changed: Vec<&str> = text
                .lines()
                .filter(|line| {
                    line.split(|c: char| !c.is_ascii_alphanumeric())
                        .any(|part| part == word)
                })
                .collect();
            assert!(changed.is_empty(), "{args:?} wrote {word}: {changed:#?}");
        }
    }
}
