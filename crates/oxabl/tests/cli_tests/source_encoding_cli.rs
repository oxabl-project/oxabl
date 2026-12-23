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
    let sources = &schema["properties"]["workspace"]["properties"]["sources"];
    sources["properties"]["encoding"]["anyOf"]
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
    // Only ASCII white space is ignored, at the ends and inside. The binary
    // and the schema both leave out U+FEFF and U+0085, which a regular
    // expression engine and `str::trim` each count as white space or not.
    ("\tcp866\t", true),
    ("cp\t866", true),
    ("\u{feff}cp866", false),
    ("cp866\u{feff}", false),
    ("\u{85}cp866", false),
    ("cp866\u{85}", false),
    ("\u{a0}cp866", false),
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

/// A long run of spaces is only separators: the schema pattern takes it in one
/// pass, and the binary reads the name.
#[test]
fn a_long_run_of_spaces_around_a_name_is_accepted_by_both() {
    let spaces = " ".repeat(20_000);
    for value in [
        format!("{spaces}cp866{spaces}"),
        format!("{spaces}cp866{spaces}x"),
    ] {
        let expected = !value.ends_with('x');
        assert_eq!(schema_accepts(&value), expected);
        assert_eq!(accepted("encoding", &value), expected);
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

/// `ibm857` leaves 0xD5 undefined, so the file reads as U+FFFD there and no
/// code page can write it back.
const IBM857_UNDEFINED: &[u8] = b"DO:\nMESSAGE \"a\xd5b\".\nEND.\n";

/// `format` refuses a file with an undefined byte, says which byte, where and
/// in which code page, and leaves the bytes as they were.
#[test]
fn format_names_the_undefined_byte_it_will_not_write() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, IBM857_UNDEFINED).unwrap();
    config(tmp.path(), "encoding = \"ibm857\"\n");

    let out = oxabl()
        .args(["format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    let message = stderr(&out);
    assert!(message.contains("cannot write a.p"), "{message}");
    assert!(message.contains("byte 0xD5 at line 2"), "{message}");
    assert!(message.contains("undefined in ibm857"), "{message}");
    assert_eq!(fs::read(&file).unwrap(), IBM857_UNDEFINED);

    let printed = oxabl()
        .args(["format", "--stdout", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(printed.status.code(), Some(1), "{}", stderr(&printed));
    assert!(stderr(&printed).contains("byte 0xD5 at line 2"));
}

/// `check` does not send a person to `oxabl format` for a file that it cannot
/// write: the file is a failure with the same reason, and not drift.
#[test]
fn check_does_not_call_an_unwritable_file_reformattable() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, IBM857_UNDEFINED).unwrap();
    config(tmp.path(), "encoding = \"ibm857\"\n");

    let out = oxabl()
        .args(["check", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    let message = stderr(&out);
    assert!(message.contains("byte 0xD5 at line 2"), "{message}");
    assert!(
        !String::from_utf8_lossy(&out.stdout).contains("would be reformatted"),
        "{}",
        String::from_utf8_lossy(&out.stdout)
    );

    let json = oxabl()
        .args(["check", "--json", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    let report: serde_json::Value = serde_json::from_slice(&json.stdout).unwrap();
    assert_eq!(report["format"]["drifted_count"], 0);
    let failures = report["failures"].as_array().unwrap();
    assert_eq!(failures.len(), 1, "{report}");
    assert!(
        failures[0]["reason"]
            .as_str()
            .unwrap()
            .contains("undefined in ibm857")
    );

    let formatted = oxabl()
        .args(["format", "--check", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert_eq!(formatted.status.code(), Some(1), "{}", stderr(&formatted));
    assert!(!stderr(&formatted).contains("would reformat"));
    assert!(stderr(&formatted).contains("byte 0xD5 at line 2"));
    assert_eq!(fs::read(&file).unwrap(), IBM857_UNDEFINED);
}

/// 0xA0 of `tis-620` is the no-break space, as in OpenEdge: a Thai file that
/// holds it is read and written back unchanged.
#[test]
fn a_tis_620_file_keeps_its_no_break_space() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, b"DO:\nMESSAGE \"\xa1\xa0\xa2\".\nEND.\n").unwrap();
    config(tmp.path(), "encoding = \"620-2533\"\n");

    let out = oxabl()
        .args(["format", "a.p"])
        .current_dir(tmp.path())
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(
        fs::read(&file).unwrap(),
        b"DO:\n    MESSAGE \"\xa1\xa0\xa2\".\nEND.\n"
    );
}

/// `explain` reads the file and its includes as `check` does. The line of
/// `FILE:LINE` is a line of the decoded text: the selected procedure follows a
/// comment whose letters are two bytes each as UTF-8.
#[test]
fn explain_reads_a_single_byte_file_and_its_include_when_configured() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("inc.i"),
        b"DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER. /* \xac\xa8\xe0 */\n",
    )
    .unwrap();
    let mut root = b"{inc.i}\n/* ".to_vec();
    root.extend_from_slice(&[0x8f; 200]);
    root.extend_from_slice(
        b" */\nPROCEDURE first:\n  FIND FIRST tt.\nEND PROCEDURE.\n\
          PROCEDURE second:\n  FIND LAST tt.\nEND PROCEDURE.\n",
    );
    fs::write(tmp.path().join("a.p"), root).unwrap();
    config(tmp.path(), "encoding = \"cp866\"\n");

    let explain = |args: &[&str]| {
        let out = oxabl()
            .arg("explain")
            .args(args)
            .current_dir(tmp.path())
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(0), "{args:?}: {}", stderr(&out));
        String::from_utf8(out.stdout).unwrap()
    };
    let at_line = explain(&["a.p:7"]);
    assert!(at_line.contains("unit procedure second"), "{at_line}");
    assert!(!at_line.contains("unit procedure first"), "{at_line}");
    let calls = explain(&["a.p", "--calls"]);
    assert!(calls.contains("temp-table tt"), "{calls}");

    // A fallback reads the same files.
    config(tmp.path(), "fallback_encoding = \"cp866\"\n");
    assert_eq!(explain(&["a.p:7"]), at_line);
}

/// The stderr of `check` and of `format --check` for `file`, run from `cwd`.
fn unreadable(cwd: &Path, file: &Path) -> [String; 2] {
    [&["check"][..], &["format", "--check"]].map(|command| {
        let out = oxabl()
            .args(command)
            .arg(file)
            .current_dir(cwd)
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
        stderr(&out)
    })
}

#[test]
fn an_invalid_utf8_error_says_which_oxabl_toml_applied() {
    let tmp = TempDir::new().unwrap();
    let workspace = tmp.path().join("ws");
    let other = tmp.path().join("other");
    fs::create_dir_all(&workspace).unwrap();
    fs::create_dir_all(&other).unwrap();
    config(&workspace, "encoding = \"ibm866\"\n");
    config(&other, "");
    fs::write(other.join("a.p"), LATIN_ROOT).unwrap();

    // The configuration of the file applies, not the one of the directory.
    let applied = format!(
        "`{}` applied, with `encoding = \"utf-8\"`",
        other.join("oxabl.toml").display()
    );
    for said in unreadable(&workspace, &other.join("a.p")) {
        assert!(said.contains(&applied), "{said}");
    }

    let mut marked = b"\xEF\xBB\xBF".to_vec();
    marked.extend_from_slice(LATIN_ROOT);
    fs::write(workspace.join("bom.p"), marked).unwrap();
    config(&workspace, "fallback_encoding = \"windows-1252\"\n");
    let applied = format!(
        "after a byte order mark, which always means UTF-8; `{}` applied, with \
         `encoding = \"utf-8\"` and `fallback_encoding = \"windows-1252\"`",
        workspace.join("oxabl.toml").display()
    );
    for said in unreadable(&workspace, &workspace.join("bom.p")) {
        assert!(said.contains(&applied), "{said}");
    }
}

#[test]
fn an_invalid_utf8_error_says_that_no_oxabl_toml_was_found() {
    let tmp = TempDir::new().unwrap();
    let file = tmp.path().join("a.p");
    fs::write(&file, LATIN_ROOT).unwrap();

    let none = format!(
        "no oxabl.toml was found at or above `{}`, so UTF-8 was used",
        tmp.path().display()
    );
    for said in unreadable(tmp.path(), &file) {
        assert!(said.contains(&none), "{said}");
    }
}
