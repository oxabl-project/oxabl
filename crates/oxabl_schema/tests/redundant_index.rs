//! `redundant_to`: which index makes another redundant, one case for each rule
//! of its definition. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_schema::{Index, Schema, SchemaLoader, Table, redundant_to};
use oxabl_workspace::InMemoryFileSystem;

/// A table `t` with the indexes of `specs`: a name, the flag keywords that
/// the index carries and its fields (`a` ascending, `a-` descending, `a~`
/// ascending and abbreviated). The first index of a table is primary, and a
/// primary index is never redundant, so a table that names no primary index
/// gets one on a field of its own that no spec uses.
fn table(specs: &[(&str, &str, &str)]) -> Table {
    let mut text = String::from("ADD TABLE \"t\"\n");
    for field in ["a", "b", "c", "d"] {
        text.push_str(&format!("ADD FIELD \"{field}\" OF \"t\" AS integer\n"));
    }
    let primary = ("primary-d", "PRIMARY", "d");
    let has_primary = specs.iter().any(|(_, flags, _)| flags.contains("PRIMARY"));
    let leading = (!has_primary).then_some(primary);
    for (name, flags, fields) in leading.iter().chain(specs) {
        text.push_str(&format!("ADD INDEX \"{name}\" ON \"t\"\n"));
        for flag in flags.split_whitespace() {
            text.push_str(&format!("  {flag}\n"));
        }
        for field in fields.split_whitespace() {
            let (field, extra) = if let Some(field) = field.strip_suffix('-') {
                (field, "DESCENDING")
            } else if let Some(field) = field.strip_suffix('~') {
                (field, "ASCENDING ABBREVIATED")
            } else {
                (field, "ASCENDING")
            };
            text.push_str(&format!("  INDEX-FIELD \"{field}\" {extra}\n"));
        }
    }
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/t.df");
    fs.insert(path.clone(), text.clone());
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    assert_eq!(diagnostics, [], "{text}");
    let schema: Schema = schema;
    schema.table("t").expect("table t").clone()
}

fn index<'t>(table: &'t Table, name: &str) -> &'t Index {
    table
        .indexes
        .iter()
        .find(|index| index.display_name == name)
        .expect("the index")
}

/// The name of the index that makes `name` redundant and whether both have the
/// same fields.
fn cover(table: &Table, name: &str) -> Option<(String, bool)> {
    redundant_to(table, index(table, name)).map(|(other, same)| (other.display_name.clone(), same))
}

fn some(name: &str, same: bool) -> Option<(String, bool)> {
    Some((name.to_string(), same))
}

#[test]
fn an_index_that_is_a_leading_prefix_of_another_is_redundant_to_it() {
    let t = table(&[("x", "", "a"), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), some("y", false));
    assert_eq!(cover(&t, "y"), None);
    let t = table(&[("x", "", "a b"), ("y", "", "a b c")]);
    assert_eq!(cover(&t, "x"), some("y", false));
}

#[test]
fn an_index_that_is_no_prefix_is_not_redundant() {
    for (x, y) in [
        ("b", "a b"),
        ("a-", "a b"),
        ("a~", "a b"),
        ("a b", "a c"),
        ("a b", "a b-"),
        ("a b", "a b~"),
        ("a b c", "a b"),
    ] {
        let t = table(&[("x", "", x), ("y", "", y)]);
        assert_eq!(cover(&t, "x"), None, "{x} against {y}");
    }
}

#[test]
fn the_direction_and_the_abbreviated_flag_must_match() {
    let t = table(&[("x", "", "a-"), ("y", "", "a- b")]);
    assert_eq!(cover(&t, "x"), some("y", false));
    let t = table(&[("x", "", "a~"), ("y", "", "a~ b")]);
    assert_eq!(cover(&t, "x"), some("y", false));
}

#[test]
fn a_primary_index_is_never_redundant() {
    let t = table(&[("x", "PRIMARY", "a"), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), None);
}

#[test]
fn a_primary_index_can_make_another_redundant() {
    let t = table(&[("x", "", "a"), ("y", "PRIMARY", "a b")]);
    assert_eq!(cover(&t, "x"), some("y", false));
}

#[test]
fn an_inactive_or_word_index_is_neither_redundant_nor_covering() {
    for flag in ["INACTIVE", "WORD"] {
        let t = table(&[("x", flag, "a"), ("y", "", "a b")]);
        assert_eq!(cover(&t, "x"), None, "{flag} as the redundant one");
        let t = table(&[("x", "", "a"), ("y", flag, "a b")]);
        assert_eq!(cover(&t, "x"), None, "{flag} as the covering one");
    }
}

#[test]
fn an_index_with_no_field_is_neither_redundant_nor_covering() {
    let t = table(&[("x", "", ""), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), None);
    assert_eq!(cover(&t, "y"), None);
}

#[test]
fn a_unique_index_that_is_a_proper_prefix_is_not_redundant() {
    let t = table(&[("x", "UNIQUE", "a"), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), None);
    let t = table(&[("x", "UNIQUE", "a"), ("y", "UNIQUE", "a b")]);
    assert_eq!(cover(&t, "x"), None);
}

#[test]
fn of_two_equal_indexes_the_later_one_is_redundant() {
    let t = table(&[("x", "", "a b"), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), None);
    assert_eq!(cover(&t, "y"), some("x", true));
    let t = table(&[("x", "UNIQUE", "a b"), ("y", "UNIQUE", "a b")]);
    assert_eq!(cover(&t, "x"), None);
    assert_eq!(cover(&t, "y"), some("x", true));
}

#[test]
fn a_plain_index_is_redundant_to_a_unique_one_with_the_same_fields() {
    let t = table(&[("x", "", "a b"), ("y", "UNIQUE", "a b")]);
    assert_eq!(cover(&t, "x"), some("y", true));
    let t = table(&[("x", "UNIQUE", "a b"), ("y", "", "a b")]);
    assert_eq!(cover(&t, "x"), None, "it still enforces uniqueness");
    assert_eq!(cover(&t, "y"), some("x", true));
}

#[test]
fn the_first_index_that_covers_is_the_answer() {
    let t = table(&[("x", "", "a"), ("y", "", "a b"), ("z", "", "a c")]);
    assert_eq!(cover(&t, "x"), some("y", false));
}

#[test]
fn a_table_with_one_index_has_no_redundant_one() {
    let t = table(&[("x", "", "a")]);
    assert_eq!(cover(&t, "x"), None);
}

#[test]
fn an_index_that_is_not_of_the_table_has_no_answer() {
    let t = table(&[("x", "", "a"), ("y", "", "a b")]);
    let copy = index(&t, "x").clone();
    assert_eq!(
        redundant_to(&t, &copy).map(|(i, _)| i.display_name.clone()),
        None
    );
}
