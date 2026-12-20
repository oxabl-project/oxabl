//! End-to-end tests of `oxabl format` on a `.df` file (`docs/design/schema-edit.md`,
//! "Format"): write, `--check`, `--stdout`, the encoding of the file, a text
//! that does not parse, and a directory walk, which never takes a `.df` file.
//! All fixtures are synthetic.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::TempDir;

fn oxabl() -> Command {
    Command::new(env!("CARGO_BIN_EXE_oxabl"))
}

fn run(args: &[&str], dir: &Path) -> Output {
    oxabl().args(args).current_dir(dir).output().unwrap()
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

/// A messy schema, and its formatted text.
const MESSY: &str = "# the shop\nadd table \"Customer\"\n  label \"Cust\"   area \"Schema Area\"\n\n\nadd field \"Id\" of \"Customer\" as integer\n  order 10\n  format \"->>>9\"\n";
const FORMATTED: &str = "# the shop\nADD TABLE \"Customer\"\n  AREA \"Schema Area\"\n  LABEL \"Cust\"\n\nADD FIELD \"Id\" OF \"Customer\" AS integer \n  FORMAT \"->>>9\"\n  ORDER 10\n\n";

/// A directory with `schema.df` holding `text`.
fn tree(text: &[u8]) -> TempDir {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("schema.df"), text).unwrap();
    tmp
}

#[test]
fn a_df_file_named_on_the_command_line_is_formatted_in_place_and_again_changes_nothing() {
    let tmp = tree(MESSY.as_bytes());
    let out = run(&["format", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    let file = tmp.path().join("schema.df");
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED);
    let out = run(&["format", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(fs::read_to_string(&file).unwrap(), FORMATTED);
}

#[test]
fn check_exits_one_for_a_df_file_that_would_change_and_zero_once_it_is_formatted() {
    let tmp = tree(MESSY.as_bytes());
    let out = run(&["format", "--check", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(1), "{}", stderr(&out));
    assert!(stderr(&out).contains("would reformat"), "{}", stderr(&out));
    assert_eq!(
        fs::read_to_string(tmp.path().join("schema.df")).unwrap(),
        MESSY,
        "--check writes nothing"
    );
    run(&["format", "schema.df"], tmp.path());
    let out = run(&["format", "--check", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

#[test]
fn stdout_prints_the_formatted_text_and_leaves_the_file_alone() {
    let tmp = tree(MESSY.as_bytes());
    let out = run(&["format", "--stdout", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(String::from_utf8(out.stdout).unwrap(), FORMATTED);
    assert_eq!(
        fs::read_to_string(tmp.path().join("schema.df")).unwrap(),
        MESSY
    );
}

#[test]
fn the_extension_is_read_in_any_case_and_a_crlf_file_keeps_its_line_ends() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("SCHEMA.DF"),
        MESSY.replace('\n', "\r\n").as_bytes(),
    )
    .unwrap();
    let out = run(&["format", "SCHEMA.DF"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(
        fs::read_to_string(tmp.path().join("SCHEMA.DF")).unwrap(),
        FORMATTED.replace('\n', "\r\n")
    );
}

/// The same schema in ISO 8859-1, with `é` as the one byte `0xE9`.
#[test]
fn a_file_in_a_single_byte_encoding_keeps_its_bytes_outside_the_changed_layout() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.sources]\nencoding = \"iso-8859-1\"\n",
    )
    .unwrap();
    let messy = [
        b"add table \"Caf".as_slice(),
        &[0xE9],
        b"\"\n  label \"Caf",
        &[0xE9],
        b"\"  area \"Schema Area\"\n",
    ]
    .concat();
    fs::write(tmp.path().join("schema.df"), &messy).unwrap();
    let out = run(&["format", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    let expected = [
        b"ADD TABLE \"Caf".as_slice(),
        &[0xE9],
        b"\"\n  AREA \"Schema Area\"\n  LABEL \"Caf",
        &[0xE9],
        b"\"\n\n",
    ]
    .concat();
    assert_eq!(fs::read(tmp.path().join("schema.df")).unwrap(), expected);
}

/// The count of the trailer is of the bytes of the file as written: in a
/// single-byte encoding a character is one byte, not the two of UTF-8.
#[test]
fn the_trailer_count_of_a_single_byte_file_is_of_the_bytes_written() {
    let tmp = TempDir::new().unwrap();
    fs::write(
        tmp.path().join("oxabl.toml"),
        "[workspace]\nname = \"t\"\n[workspace.sources]\nencoding = \"iso-8859-1\"\n",
    )
    .unwrap();
    let messy = [
        b"add table \"Caf".as_slice(),
        &[0xE9],
        b"\"\n  label \"Caf",
        &[0xE9],
        b"\"  area \"Schema Area\"\n.\nPSC\ncpstream=ISO8859-1\n.\n0000000001\n",
    ]
    .concat();
    fs::write(tmp.path().join("schema.df"), &messy).unwrap();
    let out = run(&["format", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    let bytes = fs::read(tmp.path().join("schema.df")).unwrap();
    let marker = b".\nPSC\n";
    let at = bytes
        .windows(marker.len())
        .position(|w| w == marker)
        .expect("a trailer");
    // The bytes through the first `.` of the trailer and its line feed.
    let count = format!("{:010}\n", at + 2);
    assert!(bytes.ends_with(count.as_bytes()), "{bytes:?} wants {count}");
    // A formatted file is formatted: the count that it has is the right one.
    let out = run(&["format", "--check", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
}

#[test]
fn a_df_file_with_a_parse_error_is_left_as_it_is_and_says_why() {
    let text = "ADD TABLE \"t\"\n  LABEL\nADD TABLE \"u\"\n";
    let tmp = tree(text.as_bytes());
    let out = run(&["format", "schema.df"], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert!(stderr(&out).contains("not formatted"), "{}", stderr(&out));
    assert!(stderr(&out).contains("LABEL"), "{}", stderr(&out));
    assert_eq!(
        fs::read_to_string(tmp.path().join("schema.df")).unwrap(),
        text
    );
    // `--stdout` hands the original bytes back, so a pipeline never loses them.
    let out = run(&["format", "--stdout", "schema.df"], tmp.path());
    assert_eq!(String::from_utf8(out.stdout).unwrap(), text);
}

#[test]
fn a_directory_walk_does_not_take_a_df_file() {
    let tmp = tree(MESSY.as_bytes());
    // An ABL file that is already formatted, so that only the `.df` file could
    // make the run fail.
    fs::write(tmp.path().join("a.p"), "DO:\n    MESSAGE \"x\".\nEND.\n").unwrap();
    let out = run(&["format", "--check", "."], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    let out = run(&["format", "."], tmp.path());
    assert_eq!(out.status.code(), Some(0), "{}", stderr(&out));
    assert_eq!(
        fs::read_to_string(tmp.path().join("schema.df")).unwrap(),
        MESSY,
        "the walk leaves the .df file as it is"
    );
}
