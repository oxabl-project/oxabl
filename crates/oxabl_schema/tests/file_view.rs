//! `SchemaLoader::load_file_after`: the view of one `.df` file over the files
//! before it. All inputs are synthetic.

use oxabl_common::FileId;
use oxabl_schema::{FileSchema, Schema, SchemaLoader};

const A: &str = "ADD TABLE \"t\"\n\
ADD FIELD \"a\" OF \"t\" AS integer\n\
ADD INDEX \"ia\" ON \"t\"\n\
  INDEX-FIELD \"a\" ASCENDING\n\
ADD SEQUENCE \"s1\"\n";

/// Folds `files` in order and gives the view of the last one.
fn after(files: &[&str]) -> FileSchema {
    let mut earlier = Schema::empty();
    let mut last = None;
    for (at, text) in files.iter().enumerate() {
        let file = FileId::new(u32::try_from(at).unwrap() + 1);
        let view = SchemaLoader::load_file_after(text, file, earlier);
        earlier = view.folded.clone();
        last = Some(view);
    }
    last.expect("a file")
}

/// Each table of the view: its name, the names of its fields and indexes, and
/// where its name is in the file.
type Tables = Vec<(String, Vec<String>, Vec<String>, u32)>;

fn tables(view: &FileSchema) -> Tables {
    view.schema
        .tables()
        .map(|(_, t)| {
            (
                t.display_name.clone(),
                t.fields.iter().map(|f| f.display_name.clone()).collect(),
                t.indexes.iter().map(|i| i.display_name.clone()).collect(),
                t.source.span.start,
            )
        })
        .collect()
}

fn table(
    name: &str,
    fields: &[&str],
    indexes: &[&str],
    at: u32,
) -> (String, Vec<String>, Vec<String>, u32) {
    (
        name.to_string(),
        fields.iter().map(|s| (*s).to_string()).collect(),
        indexes.iter().map(|s| (*s).to_string()).collect(),
        at,
    )
}

/// The names of the tables that the file extends.
fn extended(view: &FileSchema) -> Vec<String> {
    view.extended
        .iter()
        .map(|id| {
            view.schema
                .get_by_id(*id)
                .expect("a table")
                .display_name
                .clone()
        })
        .collect()
}

fn codes(view: &FileSchema) -> Vec<&'static str> {
    view.diagnostics.iter().map(|d| d.code.0).collect()
}

#[test]
fn a_file_that_declares_a_table_has_no_extended_table() {
    let view = after(&[A, "ADD TABLE \"u\"\n"]);
    assert_eq!(tables(&view), [table("u", &[], &[], 10)]);
    assert_eq!(extended(&view), Vec::<String>::new());
    assert!(!view.needs_earlier);
}

#[test]
fn a_field_of_an_earlier_table_extends_it() {
    let view = after(&[A, "ADD FIELD \"x\" OF \"t\" AS integer\n"]);
    assert_eq!(tables(&view), [table("t", &["x"], &[], 10)]);
    assert_eq!(extended(&view), ["t"]);
    assert_eq!(codes(&view), Vec::<&str>::new());
}

#[test]
fn an_extended_table_is_placed_at_the_first_directive_that_names_it() {
    // The index comes first in the file and is merged after the field.
    let view = after(&[
        A,
        "ADD INDEX \"ib\" ON \"t\"\n  INDEX-FIELD \"x\" ASCENDING\nADD FIELD \"x\" OF \"t\" AS integer\n",
    ]);
    assert_eq!(tables(&view), [table("t", &["x"], &["ib"], 10)]);
    assert_eq!(extended(&view), ["t"]);
}

#[test]
fn a_view_keeps_only_the_fields_indexes_and_sequences_of_its_file() {
    let view = after(&[
        A,
        "ADD SEQUENCE \"s2\"\nADD FIELD \"x\" OF \"t\" AS integer\n",
    ]);
    assert_eq!(tables(&view), [table("t", &["x"], &[], 28)]);
    let sequences: Vec<_> = view
        .schema
        .sequences()
        .map(|s| s.display_name.clone())
        .collect();
    assert_eq!(sequences, ["s2"]);
    let view = after(&[
        A,
        "ADD INDEX \"ib\" ON \"t\"\n  INDEX-FIELD \"a\" DESCENDING\n",
    ]);
    assert_eq!(tables(&view), [table("t", &[], &["ib"], 10)]);
}

#[test]
fn a_change_names_the_table_it_changes() {
    let view = after(&[A, "UPDATE TABLE \"t\"\n  LABEL \"x\"\n"]);
    assert_eq!(tables(&view), [table("t", &[], &[], 0)]);
    assert_eq!(extended(&view), ["t"]);
}

#[test]
fn a_declaration_after_a_change_makes_the_table_declared() {
    let view = after(&[A, "UPDATE TABLE \"t\"\n  LABEL \"x\"\nADD TABLE \"t\"\n"]);
    assert_eq!(tables(&view), [table("t", &[], &[], 39)]);
    assert_eq!(extended(&view), Vec::<String>::new());
}

#[test]
fn a_change_after_a_declaration_leaves_the_table_declared() {
    let view = after(&[A, "ADD TABLE \"t\"\nUPDATE TABLE \"t\"\n  LABEL \"x\"\n"]);
    assert_eq!(tables(&view), [table("t", &[], &[], 10)]);
    assert_eq!(extended(&view), Vec::<String>::new());
}

#[test]
fn a_table_that_a_change_renames_keeps_its_standing() {
    let view = after(&[A, "ADD TABLE \"n\"\nRENAME TABLE \"n\" TO \"m\"\n"]);
    assert_eq!(tables(&view), [table("m", &[], &[], 10)]);
    assert_eq!(extended(&view), Vec::<String>::new());
    let view = after(&[A, "RENAME TABLE \"t\" TO \"b\"\n"]);
    assert_eq!(tables(&view), [table("b", &[], &[], 0)]);
    assert_eq!(extended(&view), ["b"]);
}

#[test]
fn a_file_needs_the_files_before_it_when_it_changes_or_names_a_table_nobody_has() {
    assert!(!after(&[A, "ADD TABLE \"u\"\n"]).needs_earlier);
    assert!(!after(&[A, "ADD FIELD \"x\" OF \"t\" AS integer\n"]).needs_earlier);
    assert!(after(&[A, "UPDATE TABLE \"t\"\n  LABEL \"x\"\n"]).needs_earlier);
    assert!(after(&[A, "ADD FIELD \"x\" OF \"nope\" AS integer\n"]).needs_earlier);
    assert!(after(&[A, "CHANGE TABLE \"t\"\n"]).needs_earlier);
    let skipped = after(&[A, "CHANGE TABLE \"t\"\n"]);
    assert_eq!(skipped.skipped.len(), 1);
    assert_eq!(codes(&skipped), ["SCHEMA0020"]);
}

#[test]
fn a_view_reports_only_what_its_file_does_to_itself() {
    // A table of an earlier file that this file declares again is a fact of
    // the whole schema, not of the file.
    assert_eq!(codes(&after(&[A, "ADD TABLE \"t\"\n"])), Vec::<&str>::new());
    assert_eq!(
        codes(&after(&["ADD TABLE \"t\"\nADD TABLE \"t\"\n"])),
        ["SCHEMA0010"]
    );
}

#[test]
fn a_renamed_table_is_declared_by_the_file_only_when_the_file_declares_what_it_renames() {
    // The file declares `x` and renames `t`, which an earlier file declares:
    // `z` is an extended table, and `x` the only one that the file declares.
    let view = after(&[A, "ADD TABLE \"x\"\nRENAME TABLE \"t\" TO \"z\"\n"]);
    assert_eq!(extended(&view), ["z"]);
    let names: Vec<_> = tables(&view).into_iter().map(|t| t.0).collect();
    assert_eq!(names.len(), 2, "{names:?}");
    assert!(names.contains(&"x".to_string()) && names.contains(&"z".to_string()));

    // The file declares what it renames: the new name is declared where the
    // old one was.
    let view = after(&[A, "ADD TABLE \"x\"\nRENAME TABLE \"x\" TO \"z\"\n"]);
    assert_eq!(extended(&view), Vec::<String>::new());
    assert_eq!(tables(&view), [table("z", &[], &[], 10)]);
}

#[test]
fn an_extended_table_is_where_the_file_names_it_first() {
    // The index is folded after the field, and is written before it.
    let view = after(&[
        A,
        "ADD INDEX \"ix\" ON \"t\"\n  INDEX-FIELD \"a\"\nADD FIELD \"x\" OF \"t\" AS integer\n",
    ]);
    assert_eq!(tables(&view), [table("t", &["x"], &["ix"], 10)]);
}

#[test]
fn a_declared_table_is_where_its_add_table_is() {
    let view = after(&["ADD FIELD \"x\" OF \"t\" AS integer\nADD TABLE \"t\"\n"]);
    assert_eq!(tables(&view), [table("t", &["x"], &[], 42)]);
}
