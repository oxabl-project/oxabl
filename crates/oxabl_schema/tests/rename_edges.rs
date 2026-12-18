//! `RENAME SEQUENCE` and `RENAME INDEX`: a new name that another object of the
//! same kind has is refused, and a change of case alone is a rename. All
//! inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::Diagnostic;
use oxabl_schema::{Schema, SchemaLoader};
use oxabl_workspace::InMemoryFileSystem;

fn load(text: &str) -> (Schema, Vec<Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), text.to_string());
    SchemaLoader::load_files(&[PathBuf::from("/a.df")], &fs)
}

fn codes(diagnostics: &[Diagnostic]) -> Vec<&'static str> {
    diagnostics.iter().map(|d| d.code.0).collect()
}

#[test]
fn a_sequence_is_not_renamed_to_the_name_of_another() {
    let (schema, diagnostics) =
        load("ADD SEQUENCE \"a\"\nADD SEQUENCE \"b\"\nRENAME SEQUENCE \"a\" TO \"B\"\n");
    assert_eq!(codes(&diagnostics), ["SCHEMA0020"]);
    assert_eq!(schema.sequence("a").expect("a").display_name, "a");
    assert_eq!(schema.sequence("b").expect("b").display_name, "b");
    assert_eq!(schema.sequence_count(), 2);
}

#[test]
fn a_sequence_changes_the_case_of_its_own_name() {
    let (schema, diagnostics) = load("ADD SEQUENCE \"seq\"\nRENAME SEQUENCE \"seq\" TO \"SEQ\"\n");
    assert_eq!(codes(&diagnostics), Vec::<&str>::new());
    assert_eq!(schema.sequence("seq").expect("seq").display_name, "SEQ");
}

#[test]
fn an_index_is_not_renamed_to_the_name_of_another_and_may_change_its_case() {
    let base = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n\
                ADD INDEX \"ia\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n\
                ADD INDEX \"ib\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let (schema, diagnostics) = load(&format!("{base}RENAME INDEX \"ia\" TO \"IB\" ON \"t\"\n"));
    assert_eq!(codes(&diagnostics), ["SCHEMA0020"]);
    assert!(
        schema
            .table("t")
            .expect("t")
            .indexes
            .iter()
            .any(|i| i.display_name == "ia")
    );

    let (schema, diagnostics) = load(&format!("{base}RENAME INDEX \"ia\" TO \"IA\" ON \"t\"\n"));
    assert_eq!(codes(&diagnostics), Vec::<&str>::new());
    assert!(
        schema
            .table("t")
            .expect("t")
            .indexes
            .iter()
            .any(|i| i.display_name == "IA")
    );
}
