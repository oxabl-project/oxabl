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

/// The `anyOf` alternatives of the encoding in `oxabl schema`.
fn schema_alternatives() -> Vec<serde_json::Value> {
    let out = oxabl().arg("schema").output().unwrap();
    let schema: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    schema["definitions"]["SourceEncoding"]["anyOf"]
        .as_array()
        .unwrap()
        .clone()
}

/// The values `oxabl schema` offers for an encoding: the listed names.
fn schema_encodings() -> Vec<String> {
    let mut values: Vec<String> = schema_alternatives()
        .iter()
        .filter_map(|variant| variant.get("enum"))
        .flat_map(|names| names.as_array().unwrap().iter())
        .map(|v| v.as_str().unwrap().to_string())
        .collect();
    values.sort();
    values
}

/// Whether the schema accepts `value`: a listed name, or a string that the
/// pattern of the other spellings matches.
fn schema_accepts(value: &str) -> bool {
    schema_alternatives().iter().any(|variant| {
        if let Some(names) = variant.get("enum") {
            return names.as_array().unwrap().iter().any(|n| n == value);
        }
        let pattern = variant["pattern"]
            .as_str()
            .expect("an alternative with no enum has a pattern");
        regex::Regex::new(pattern).unwrap().is_match(value)
    })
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

/// The schema lists exactly the names that `oxabl` writes and accepts: every
/// listed value is accepted for both keys.
#[test]
fn the_schema_lists_exactly_the_accepted_encodings() {
    let mut expected = vec![
        "620-2533",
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
        "cp775",
        "cp850",
        "cp852",
        "cp855",
        "cp857",
        "cp858",
        "cp860",
        "cp861",
        "cp862",
        "cp863",
        "cp865",
        "cp866",
        "cp874",
        "hp-roman8",
        "ibm437",
        "ibm775",
        "ibm850",
        "ibm852",
        "ibm855",
        "ibm857",
        "ibm858",
        "ibm860",
        "ibm861",
        "ibm862",
        "ibm863",
        "ibm865",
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
        "roman8",
        "tis-620",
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
        "windows-874",
    ];
    expected.sort();
    assert_eq!(schema_encodings(), expected);
    for value in schema_encodings() {
        for key in ["encoding", "fallback_encoding"] {
            assert!(accepted(key, &value), "{key} = {value} is listed");
        }
    }
}

/// Spellings of a code page that the binary accepts or refuses, and so the
/// schema must not flag or accept.
const SPELLINGS: &[(&str, bool)] = &[
    // The canonical names and their aliases.
    ("utf-8", true),
    ("windows-1251", true),
    ("cp866", true),
    ("tis-620", true),
    ("hp-roman8", true),
    // OpenEdge writes them in upper case.
    ("UTF-8", true),
    ("IBM866", true),
    ("ISO8859-5", true),
    ("ISO8859-15", true),
    ("KOI8-R", true),
    ("ROMAN-8", true),
    ("620-2533", true),
    ("WINDOWS-1252", true),
    // Lower and mixed case, `_` and spaces, and a name with no `-`.
    ("ibm866", true),
    ("Latin1", true),
    ("iso_8859_5", true),
    ("windows_1251", true),
    ("windows1251", true),
    ("koi8r", true),
    ("tis620", true),
    ("roman_8", true),
    (" ibm 866 ", true),
    ("-cp-866-", true),
    // A bare number is a Windows or an IBM code page.
    ("1251", true),
    ("866", true),
    ("437", true),
    ("775", true),
    ("857", true),
    ("858", true),
    ("874", true),
    ("6202533", true),
    // A name that no encoding has.
    ("ebcdic", false),
    ("big5", false),
    ("8859", false),
    ("ascii", false),
    ("utf-16", false),
    ("iso-8859-11", false),
    ("windows-1259", false),
    ("latin 7", false),
    ("620", false),
    ("2533", false),
    ("0", false),
    ("ibm", false),
    ("windows", false),
    ("874x", false),
    ("", false),
];

/// The schema flags exactly the spellings that the binary refuses: for each
/// one, the schema and `oxabl check` give the same answer, for both keys.
#[test]
fn the_schema_and_the_binary_agree_on_every_spelling() {
    for &(value, expected) in SPELLINGS {
        assert_eq!(schema_accepts(value), expected, "schema: {value:?}");
        for key in ["encoding", "fallback_encoding"] {
            assert_eq!(accepted(key, value), expected, "{key} = {value:?}");
        }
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
    ("ibm857", 0x98, '\u{130}'),
    ("ibm862", 0x80, '\u{5d0}'),
    ("ibm775", 0xa5, '\u{17a}'),
    ("roman8", 0xd0, '\u{c5}'),
    ("tis-620", 0xa1, '\u{e01}'),
    ("windows-874", 0xa1, '\u{e01}'),
    // The spellings of OpenEdge name the same code pages.
    ("ROMAN-8", 0xd0, '\u{c5}'),
    ("620-2533", 0xa1, '\u{e01}'),
    ("874", 0xa1, '\u{e01}'),
    ("IBM866", 0x8f, '\u{41f}'),
    ("857", 0x98, '\u{130}'),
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

/// An OpenEdge spelling of a code page is read as the code page, and `format`
/// writes the file back in it.
#[test]
fn an_openedge_code_page_name_is_accepted() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, CP866_ROOT).unwrap();
    config(
        tmp.path(),
        "encoding = \"IBM866\"\nfallback_encoding = \"1251\"\n",
    );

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

/// A name that no encoding has is an error that lists the canonical names.
#[test]
fn an_unknown_code_page_name_lists_the_names_to_write() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("a.p"), b"MESSAGE \"x\".\n").unwrap();
    config(tmp.path(), "encoding = \"ebcdic\"\n");

    let out = oxabl()
        .args(["check", "--no-format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2), "{}", stderr(&out));
    let message = stderr(&out);
    assert!(message.contains("unknown encoding `ebcdic`"), "{message}");
    assert!(message.contains("`windows-1251`"), "{message}");
    assert!(message.contains("`roman8`"), "{message}");
    assert!(!message.contains("write it as"), "{message}");
}
