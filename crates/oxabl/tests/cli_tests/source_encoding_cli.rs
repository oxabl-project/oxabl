//! End-to-end tests for `[workspace.sources] encoding`: a single-byte source
//! tree is read by `check`, `analyze` and the include path, and `format` writes
//! it back in the encoding it was stored in. All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::TempDir;

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

fn config(tmp: &Path, sources: &str) {
    fs::write(
        tmp.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n{sources}"
        ),
    )
    .unwrap();
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

/// Windows-1252 bytes: `é` is 0xE9 and the curly quotes are 0x93 / 0x94.
const LATIN_ROOT: &[u8] =
    b"DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\nMESSAGE \"caf\xe9 \x93x\x94\" v-total.\n";

#[test]
fn a_single_byte_root_is_unreadable_by_default_and_checks_clean_when_configured() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("a.p"), LATIN_ROOT).unwrap();
    config(tmp.path(), "");

    let default = oxabl()
        .args(["check", "--no-format", "."])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(default.status.code(), Some(1), "{}", stderr(&default));
    assert!(
        stderr(&default).contains("cannot read"),
        "{}",
        stderr(&default)
    );
    assert!(
        stderr(&default).contains("encoding"),
        "{}",
        stderr(&default)
    );

    config(tmp.path(), "encoding = \"windows-1252\"\n");
    let configured = oxabl()
        .args(["check", "--no-format", "."])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(configured.status.code(), Some(0), "{}", stderr(&configured));
}

#[test]
fn a_single_byte_include_resolves_when_configured() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("inc.i"),
        b"DEFINE VARIABLE v-inc AS CHARACTER NO-UNDO. /* caf\xe9 */\n",
    )
    .unwrap();
    fs::write(tmp.path().join("root.p"), "{inc.i}\nMESSAGE v-inc.\n").unwrap();
    config(tmp.path(), "");

    let default = oxabl()
        .args(["check", "--no-format", "root.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(default.status.code(), Some(1), "{}", stderr(&default));

    config(tmp.path(), "encoding = \"iso-8859-1\"\n");
    let configured = oxabl()
        .args(["check", "--no-format", "root.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(configured.status.code(), Some(0), "{}", stderr(&configured));
}

#[test]
fn a_fallback_encoding_reads_a_tree_that_mixes_utf8_and_single_byte() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("latin.p"), LATIN_ROOT).unwrap();
    fs::write(
        tmp.path().join("utf8.p"),
        "DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\nMESSAGE \"caf\u{e9}\" v-total.\n",
    )
    .unwrap();
    config(tmp.path(), "fallback_encoding = \"windows-1252\"\n");

    let out = oxabl()
        .args(["check", "--no-format", "."])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

#[test]
fn a_utf8_byte_order_mark_is_not_part_of_the_source() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("bom.p"), b"\xef\xbb\xbfMESSAGE \"hi\".\n").unwrap();
    config(tmp.path(), "");

    let out = oxabl()
        .args(["check", "--no-format", "."])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

#[test]
fn format_writes_the_file_back_in_its_own_encoding() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, b"DO:\nMESSAGE \"caf\xe9\".\nEND.\n").unwrap();
    config(tmp.path(), "encoding = \"windows-1252\"\n");

    let out = oxabl()
        .args(["format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(
        fs::read(&file).unwrap(),
        b"DO:\n    MESSAGE \"caf\xe9\".\nEND.\n"
    );
}

#[test]
fn format_keeps_a_byte_order_mark_and_stdout_matches_the_file() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, b"\xef\xbb\xbfDO:\nMESSAGE \"x\".\nEND.\n").unwrap();
    config(tmp.path(), "");

    let printed = oxabl()
        .args(["format", "--stdout", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(printed.status.success(), "{}", stderr(&printed));
    assert_eq!(
        printed.stdout,
        b"\xef\xbb\xbfDO:\n    MESSAGE \"x\".\nEND.\n"
    );

    let out = oxabl()
        .args(["format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(fs::read(&file).unwrap(), printed.stdout);
}

#[test]
fn analyze_reads_a_single_byte_file_when_configured() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("a.p"), LATIN_ROOT).unwrap();
    config(tmp.path(), "encoding = \"windows-1252\"\n");

    let out = oxabl()
        .args(["analyze", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", stderr(&out));
}

/// The values `oxabl schema` offers for an encoding.
fn schema_encodings() -> Vec<String> {
    let out = oxabl().arg("schema").output().unwrap();
    let schema: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let mut values: Vec<String> = schema["definitions"]["SourceEncoding"]["oneOf"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|variant| variant["enum"].as_array().unwrap().iter())
        .map(|v| v.as_str().unwrap().to_string())
        .collect();
    values.sort();
    values
}

fn accepted(key: &str, value: &str) -> bool {
    let tmp = TempDir::new().unwrap();
    config(tmp.path(), &format!("{key} = \"{value}\"\n"));
    fs::write(tmp.path().join("a.p"), b"MESSAGE \"x\".\n").unwrap();
    let out = oxabl()
        .args(["check", "--no-format"])
        .arg(tmp.path().join("a.p"))
        .output()
        .unwrap();
    out.status.code() != Some(2) && !stderr(&out).contains("oxabl.toml")
}

/// The schema lists exactly the values the binary accepts: every listed value
/// is accepted for both keys, and the values a user might guess are refused.
#[test]
fn the_schema_lists_exactly_the_accepted_encodings() {
    let mut expected = vec![
        "cp1250",
        "cp1251",
        "cp1252",
        "cp1253",
        "cp1254",
        "cp1255",
        "cp1256",
        "cp1257",
        "cp1258",
        "cp437",
        "cp850",
        "cp852",
        "cp866",
        "ibm437",
        "ibm850",
        "ibm852",
        "ibm866",
        "iso-8859-1",
        "iso-8859-10",
        "iso-8859-15",
        "iso-8859-2",
        "iso-8859-3",
        "iso-8859-4",
        "iso-8859-5",
        "iso-8859-6",
        "iso-8859-7",
        "iso-8859-8",
        "iso-8859-9",
        "koi8-r",
        "koi8-u",
        "latin1",
        "latin2",
        "latin3",
        "latin4",
        "latin5",
        "latin6",
        "latin9",
        "utf-8",
        "utf8",
        "windows-1250",
        "windows-1251",
        "windows-1252",
        "windows-1253",
        "windows-1254",
        "windows-1255",
        "windows-1256",
        "windows-1257",
        "windows-1258",
    ];
    expected.sort();
    assert_eq!(schema_encodings(), expected);
    for value in schema_encodings() {
        for key in ["encoding", "fallback_encoding"] {
            assert!(accepted(key, &value), "{key} = {value} is listed");
        }
    }
    for value in [
        "UTF-8",
        "latin-1",
        "ascii",
        "ebcdic",
        "windows1252",
        "CP866",
        "1251",
        "big5",
    ] {
        assert!(!accepted("encoding", value), "{value} is not listed");
    }
}

/// IBM866 bytes: `Привет` is 8F E0 A8 A2 A5 E2 and `мир` is AC A8 E0.
const CP866_ROOT: &[u8] = b"/* \xac\xa8\xe0 */\nDO:\nMESSAGE \"\x8f\xe0\xa8\xa2\xa5\xe2\".\nEND.\n";

/// A Cyrillic DOS tree (OpenEdge `-cpstream IBM866`) checks clean with
/// `encoding = "cp866"`, and `format` writes it back in the same code page.
#[test]
fn a_cyrillic_dos_tree_checks_and_formats_in_its_own_code_page() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, CP866_ROOT).unwrap();
    config(tmp.path(), "encoding = \"cp866\"\n");

    let checked = oxabl()
        .args(["check", "--no-format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(checked.status.code(), Some(0), "{}", stderr(&checked));

    let formatted = oxabl()
        .args(["format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(formatted.status.success(), "{}", stderr(&formatted));
    assert_eq!(
        fs::read(&file).unwrap(),
        b"/* \xac\xa8\xe0 */\nDO:\n    MESSAGE \"\x8f\xe0\xa8\xa2\xa5\xe2\".\nEND.\n"
    );
}

/// One byte of each code page, the letter the code page gives it, and no other
/// code page gives the same letter. The parser names the first character of an
/// unknown type in its message, so the JSON output of `check` shows the text
/// that the decoder made, as UTF-8.
const DECODED_LETTERS: &[(&str, u8, char)] = &[
    ("cp866", 0x8f, '\u{41f}'),
    ("ibm852", 0x8f, '\u{106}'),
    ("ibm437", 0x8f, '\u{c5}'),
    ("koi8-r", 0xd0, '\u{43f}'),
];

/// The bytes of a source are read with the code page that the configuration
/// names: the decoded letter reaches the output of `check` as UTF-8.
#[test]
fn a_configured_code_page_decodes_its_own_letters() {
    for &(name, byte, letter) in DECODED_LETTERS {
        let tmp = TempDir::new().unwrap();
        let mut source = b"DEFINE VARIABLE h AS ".to_vec();
        source.push(byte);
        source.extend_from_slice(b".\n");
        fs::write(tmp.path().join("a.p"), source).unwrap();
        config(tmp.path(), &format!("encoding = \"{name}\"\n"));

        let out = oxabl()
            .args(["check", "--no-format", "--json", "a.p"])
            .current_dir(tmp.path())
            .output()
            .unwrap();
        let json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
        let messages: Vec<&str> = json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .filter_map(|d| d["message"].as_str())
            .collect();
        assert_eq!(
            messages,
            [format!("Unknown data type: {letter}")],
            "{name}: {}",
            stderr(&out)
        );
    }
}

/// An OpenEdge spelling of a code page is refused with the name to write.
#[test]
fn an_openedge_code_page_name_is_refused_with_the_name_to_write() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("a.p"), b"MESSAGE \"x\".\n").unwrap();
    config(tmp.path(), "encoding = \"1251\"\n");

    let out = oxabl()
        .args(["check", "--no-format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "{}", stderr(&out));
    assert!(
        stderr(&out).contains("write it as `windows-1251`"),
        "{}",
        stderr(&out)
    );
}
