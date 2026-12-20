//! The primary index of a table, as OpenEdge 12.8.9 keeps it (steps PI01 to
//! PI06 of `docs/design/schema-print.md`): the first index that a table gets
//! is primary when the text names none, and dropping the primary index makes
//! the first of the others primary. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::Severity;
use oxabl_schema::{
    PrintOptions, RenameHints, Schema, SchemaLoader, Table, diff, print_schema, write_delta,
};
use oxabl_workspace::InMemoryFileSystem;

fn load_all(texts: &[&str]) -> (Schema, Vec<oxabl_common::Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    let mut paths = Vec::new();
    for (at, text) in texts.iter().enumerate() {
        let path = PathBuf::from(format!("/f{at}.df"));
        fs.insert(path.clone(), (*text).to_string());
        paths.push(path);
    }
    SchemaLoader::load_files_without_metaschema(&paths, &fs)
}

fn load(texts: &[&str]) -> Schema {
    let (schema, diagnostics) = load_all(texts);
    assert_eq!(diagnostics, [], "unexpected diagnostics");
    schema
}

/// `ADD TABLE "t"` with two fields. `indexes` are `(name, attributes)`.
fn table_text(indexes: &[(&str, &str)]) -> String {
    let mut text = String::from(
        "ADD TABLE \"t\"\n\nADD FIELD \"f1\" OF \"t\" AS character\n  FORMAT \"x(8)\"\n\n\
         ADD FIELD \"f2\" OF \"t\" AS character\n  FORMAT \"x(8)\"\n\n",
    );
    text.push_str(&indexes_text(indexes));
    text
}

fn indexes_text(indexes: &[(&str, &str)]) -> String {
    indexes
        .iter()
        .map(|(name, attributes)| {
            format!("ADD INDEX \"{name}\" ON \"t\"\n{attributes}  INDEX-FIELD \"f1\" ASCENDING\n\n")
        })
        .collect()
}

fn primary_of(table: &Table) -> Vec<&str> {
    table
        .indexes
        .iter()
        .filter(|i| i.primary)
        .map(|i| i.display_name.as_str())
        .collect()
}

#[test]
fn the_first_index_of_a_table_is_primary_when_the_text_names_none() {
    // OpenEdge dumps `zz`, the first one added, as `PRIMARY` (not `aa`, the first by name).
    let schema = load(&[&table_text(&[("zz", ""), ("aa", "")])]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["zz"]);
}

#[test]
fn an_index_that_names_primary_takes_it_from_the_first() {
    let schema = load(&[&table_text(&[("zz", ""), ("aa", "  PRIMARY\n")])]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["aa"]);
}

#[test]
fn a_word_index_is_never_the_one_that_becomes_primary() {
    let schema = load(&[&table_text(&[("w", "  WORD\n"), ("n", "")])]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["n"]);
}

#[test]
fn an_index_added_by_a_later_file_is_primary_only_in_a_table_that_has_none() {
    let empty = table_text(&[]);
    let schema = load(&[&empty, &indexes_text(&[("i1", ""), ("i2", "")])]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["i1"]);
    let with_primary = table_text(&[("p", "  PRIMARY\n"), ("a", "")]);
    let schema = load(&[&with_primary, &indexes_text(&[("z", "")])]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["p"]);
}

#[test]
fn dropping_the_primary_index_makes_the_first_of_the_others_by_name_primary() {
    // Added as z, a, m, `_x`: OpenEdge picks `a`. A name folds to upper case
    // for the order (`Z` comes before `_x`).
    let base = table_text(&[
        ("p", "  PRIMARY\n"),
        ("z", ""),
        ("_x", ""),
        ("a", ""),
        ("m", ""),
    ]);
    let schema = load(&[&base, "DROP INDEX \"p\" ON \"t\"\n"]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["a"]);
    let base = table_text(&[("p", "  PRIMARY\n"), ("_x", ""), ("Z", "")]);
    let schema = load(&[&base, "DROP INDEX \"p\" ON \"t\"\n"]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["Z"]);
}

#[test]
fn dropping_a_primary_index_skips_a_word_index() {
    let base = table_text(&[("p", "  PRIMARY\n"), ("a", "  WORD\n"), ("z", "")]);
    let schema = load(&[&base, "DROP INDEX \"p\" ON \"t\"\n"]);
    assert_eq!(primary_of(schema.table("t").expect("t")), ["z"]);
}

#[test]
fn the_last_index_that_is_not_a_word_index_cannot_be_dropped() {
    // OpenEdge: "Cannot remove last non-word index".
    let base = table_text(&[("only", "  PRIMARY\n"), ("w", "  WORD\n")]);
    let (schema, diagnostics) = load_all(&[&base, "DROP INDEX \"only\" ON \"t\"\n"]);
    assert!(
        diagnostics.iter().any(|d| d.code.0 == "SCHEMA0020"),
        "{diagnostics:?}"
    );
    assert_eq!(primary_of(schema.table("t").expect("t")), ["only"]);
}

#[test]
fn a_file_with_no_primary_line_has_no_difference_from_the_dump_of_it() {
    // `pr08`: a file with no `PRIMARY` and the dump that OpenEdge made of it.
    let text = table_text(&[("Zi", ""), ("ai", ""), ("Bi", ""), ("a2i", "")]);
    let dump = table_text(&[("Zi", "  PRIMARY\n"), ("a2i", ""), ("ai", ""), ("Bi", "")]);
    let (a, b) = (load(&[&text]), load(&[&dump]));
    let found = diff(&a, &b, &RenameHints::default());
    assert!(found.is_empty(), "{}", found.to_text());
}

#[test]
fn the_printer_and_the_delta_write_primary_on_the_index_that_openedge_picks() {
    let text = table_text(&[("zz", ""), ("aa", "")]);
    let schema = load(&[&text]);
    let printed = print_schema(&schema, &PrintOptions::default());
    let zz = printed.find("ADD INDEX \"zz\"").expect("zz");
    let aa = printed.find("ADD INDEX \"aa\"").expect("aa");
    assert!(zz < aa, "the primary index comes first:\n{printed}");
    assert!(
        printed[zz..aa].contains("PRIMARY"),
        "zz is primary:\n{printed}"
    );
    let empty = load(&[""]);
    let delta = write_delta(
        &diff(&empty, &schema, &RenameHints::default()),
        &empty,
        &schema,
        &PrintOptions::default(),
    )
    .unwrap_or_else(|e| panic!("{e}"));
    let (applied, diagnostics) = load_all(&[&delta.text]);
    assert_eq!(diagnostics, [], "{}", delta.text);
    assert_eq!(
        primary_of(applied.table("t").expect("t")),
        ["zz"],
        "{}",
        delta.text
    );
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:?}"
    );
}
