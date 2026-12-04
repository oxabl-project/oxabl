//! `oxabl check --json` gives one answer for one workspace on every system: a source with CRLF
//! line ends and Windows-1252 bytes, whose include is found on an include path. The same
//! expectations run on Linux and on Windows, so a difference between the two is a failure of
//! the one that differs. On Windows the include path and the include reference are also spelled
//! with backslashes, and the answer is the same for each spelling.

use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The source of `main.p`, with `reference` in its include braces. `é` is the byte 0xE9 in
/// Windows-1252, in a comment and in a string: a reader that took the file for UTF-8 would stop
/// at it.
fn main_source(reference: &str) -> Vec<u8> {
    let mut source = b"/* caf\xe9 */\r\n{".to_vec();
    source.extend(reference.as_bytes());
    source.extend(
        b"}\r\n\
          DEFINE VARIABLE v-main AS INTEGER NO-UNDO.\r\n\
          MESSAGE \"caf\xe9\" v-inc.\r\n",
    );
    source
}

/// Declares `v-inc`, which `MAIN` reads: with no include found, the finding list would hold an
/// unresolved name and a preprocessor note.
const DEFS: &[u8] = b"DEFINE VARIABLE v-inc AS CHARACTER NO-UNDO. /* caf\xe9 */\r\n";

/// The include path as `oxabl.toml` spells it, and the include reference as the source spells
/// it. Both name `inc/sub/defs.i`.
fn spellings() -> Vec<(&'static str, &'static str)> {
    let mut spellings = vec![("inc/sub", "defs.i")];
    if cfg!(windows) {
        spellings.push((r"inc\\sub", "defs.i"));
        spellings.push(("inc", r"sub\defs.i"));
        spellings.push(("inc", "sub/defs.i"));
    } else {
        spellings.push(("inc", "sub/defs.i"));
    }
    spellings
}

fn workspace(include_path: &str, reference: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"parity\"\n[workspace.sources]\n\
             include_paths = [\"{include_path}\"]\nencoding = \"windows-1252\"\n"
        ),
    )
    .unwrap();
    let main = main_source(reference);
    fs::write(root.join("main.p"), main).unwrap();
    fs::create_dir_all(root.join("inc").join("sub")).unwrap();
    fs::write(root.join("inc").join("sub").join("defs.i"), DEFS).unwrap();
    dir
}

fn check_json(root: &Path, args: &[&str]) -> (Option<i32>, Value) {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .arg("check")
        .arg("--json")
        .args(args)
        .arg("main.p")
        .current_dir(root)
        .env("OXABL_NO_SELF_UPDATE", "1")
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let json = serde_json::from_str(&stdout).unwrap_or_else(|error| {
        panic!(
            "no JSON ({error}): {stdout}{}",
            String::from_utf8_lossy(&output.stderr)
        )
    });
    (output.status.code(), json)
}

#[test]
fn crlf_and_windows_1252_sources_with_an_include_give_one_answer_for_each_spelling() {
    for (include_path, reference) in spellings() {
        let dir = workspace(include_path, reference);
        let spelled = format!("{include_path} + {reference}");

        let (code, json) = check_json(dir.path(), &[]);

        assert_eq!(code, Some(1), "{spelled}: {json}");
        assert_eq!(json["files_checked"], 1, "{spelled}: {json}");
        assert_eq!(json["failures"], serde_json::json!([]), "{spelled}: {json}");
        assert_eq!(json["preproc"], serde_json::json!([]), "{spelled}: {json}");
        let found = json["diagnostics"].as_array().expect("a list");
        assert_eq!(found.len(), 1, "{spelled}: only `v-main` is unused: {json}");
        let finding = &found[0];
        assert_eq!(finding["code"], "LINT0002", "{spelled}");
        assert_eq!(finding["path"], "main.p", "{spelled}");
        assert_eq!(finding["message"], "unused variable `v-main`", "{spelled}");
        // The line and column are the same on every system. The byte offsets are those of the
        // text the reader decoded: `é` is two bytes in it, and each CRLF pair is two. Line 1
        // is 13 bytes with its line end, line 2 is the reference in braces with its line end,
        // and the name starts 16 bytes into line 3.
        assert_eq!(finding["start"]["line"], 3, "{spelled}");
        assert_eq!(finding["start"]["column"], 17, "{spelled}");
        let line_two = reference.len() + 2 + 2;
        assert_eq!(
            finding["start"]["byte"],
            13 + line_two + 16,
            "{spelled}: the offset counts every CRLF pair and two bytes for `é`"
        );
        // The format channel reads the same bytes: the source is formatted and the drift list
        // is empty, as it is for the same text with LF line ends.
        assert_eq!(json["format"]["drifted_count"], 0, "{spelled}: {json}");
    }
}

#[test]
fn a_missing_include_is_reported_the_same_way_on_every_system() {
    let dir = workspace("inc/sub", "defs.i");
    fs::remove_file(dir.path().join("inc").join("sub").join("defs.i")).unwrap();

    let (code, json) = check_json(dir.path(), &["--no-format"]);

    assert_eq!(code, Some(1), "{json}");
    let text = json.to_string();
    assert!(
        text.contains("defs.i"),
        "the finding names the include that is missing: {text}"
    );
}
