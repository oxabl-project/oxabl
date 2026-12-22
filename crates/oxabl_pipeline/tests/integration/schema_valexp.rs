//! The `VALEXP` of a `.df` table or field read as one ABL expression of its
//! table, through `parse_df_tree` and `SchemaLoader`.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_pipeline::schema_valexp::{
    ValexpProblem, ValexpProblemKind, check_tree_valexps, check_valexp,
};
use oxabl_schema::{Schema, SchemaLoader, parse_df_tree};
use oxabl_workspace::InMemoryFileSystem;

const SP2K: &str = include_str!("../../../oxabl_schema/fixtures/sp2k.df");

fn load(df: &str) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/schema.df"), df.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&[PathBuf::from("/schema.df")], &fs);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != oxabl_common::Severity::Error),
        "{diagnostics:#?}"
    );
    schema
}

fn problems(df: &str) -> Vec<ValexpProblem> {
    let tree = parse_df_tree(df, FileId::new(1));
    let schema = load(df);
    check_tree_valexps(&tree, &schema, &schema)
}

fn text_at<'a>(df: &'a str, problem: &ValexpProblem) -> &'a str {
    &df[problem.span.start as usize..problem.span.end as usize]
}

fn unknown(text: &str) -> Vec<ValexpProblem> {
    let schema = load(
        "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n\
         ADD FIELD \"Name\" OF \"Customer\" AS character\n\
         ADD TABLE \"Other\"\nADD FIELD \"x\" OF \"Other\" AS integer\n",
    );
    let table = schema.table("Customer").expect("Customer");
    check_valexp(&schema, table, text)
}

#[test]
fn every_valexp_of_sp2k_has_no_problem() {
    let tree = parse_df_tree(SP2K, FileId::new(1));
    let schema = load(SP2K);
    let count = tree
        .directives()
        .iter()
        .flat_map(|directive| &directive.attributes)
        .filter(|attribute| attribute.name(&tree).eq_ignore_ascii_case("VALEXP"))
        .count();
    assert_eq!(count, 37, "the VALEXP attributes of sp2k");
    let found = check_tree_valexps(&tree, &schema, &schema);
    assert!(found.is_empty(), "{found:#?}");
}

#[test]
fn a_syntax_error_is_placed_at_its_byte_of_the_df() {
    let df = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n  VALEXP \"custnum >\"\n";
    let found = problems(df);
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::Syntax);
    let at = df.find("\"custnum >\"").expect("the value") + "\"custnum >".len();
    assert_eq!(found[0].span.start as usize, at, "{found:#?}");
    assert_eq!(found[0].span.end as usize, at, "{found:#?}");
}

#[test]
fn a_syntax_error_after_a_doubled_quote_and_a_line_break_is_placed_in_the_df() {
    let df = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  VALEXP \"custnum = \"\"x\"\" AND\n   > 1\"\n";
    let found = problems(df);
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::Syntax);
    assert_eq!(text_at(df, &found[0]), ">");
}

#[test]
fn an_unknown_field_of_the_table_is_a_problem() {
    let found = unknown("custnumx > 0");
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert_eq!(text_at("custnumx > 0", &found[0]), "custnumx");
    assert!(
        found[0].message.contains("custnumx"),
        "{}",
        found[0].message
    );
}

#[test]
fn an_unknown_field_qualified_by_its_own_table_is_a_problem() {
    let found = unknown("Customer.Nope > 0");
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert_eq!(text_at("Customer.Nope > 0", &found[0]), "Nope");
}

#[test]
fn names_qualified_by_another_table_are_not_checked() {
    assert!(unknown("Other.x > 0").is_empty());
}

#[test]
fn the_record_operands_of_can_find_are_not_checked() {
    assert!(unknown("CAN-FIND(Other WHERE Other.x = 1)").is_empty());
    // A record that the schema does not hold is not checked either.
    assert!(unknown("CAN-FIND(Missing WHERE Missing.x = 1)").is_empty());
}

#[test]
fn an_abbreviation_of_a_field_is_accepted() {
    assert!(unknown("custn > 0").is_empty());
}

#[test]
fn a_system_handle_is_not_an_unknown_field() {
    // V06 to V14: OpenEdge compiles each of these.
    for (id, text) in [
        ("V06", "SESSION:DATE-FORMAT = \"mdy\""),
        ("V07", "VALID-HANDLE(SESSION)"),
        ("V08", "SELF:SCREEN-VALUE <> \"\""),
        ("V09", "ERROR-STATUS:ERROR = FALSE"),
        ("V10", "CURRENT-WINDOW:TITLE <> \"\""),
        ("V11", "VALID-HANDLE(THIS-PROCEDURE)"),
        ("V12", "VALID-HANDLE(FOCUS)"),
        ("V13", "LAST-EVENT:LABEL <> ?"),
        ("V14", "VALID-HANDLE(SOURCE-PROCEDURE)"),
        ("V06 case", "session:date-format = \"mdy\""),
    ] {
        assert!(unknown(text).is_empty(), "{id}: {:#?}", unknown(text));
    }
}

#[test]
fn a_name_that_is_not_a_handle_is_still_an_unknown_field() {
    // V15: the object of a member access is checked when it is no handle.
    let found = unknown("nosuch:x = 1");
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert!(found[0].message.contains("nosuch"), "{}", found[0].message);
    // A handle in one place does not excuse an unknown name beside it.
    let found = unknown("SESSION:DATE-FORMAT = nosuch");
    assert_eq!(found.len(), 1, "{found:#?}");
}

#[test]
fn a_built_in_function_is_accepted() {
    assert!(unknown("TRIM(Name) = \"x\"").is_empty());
}

#[test]
fn an_unknown_field_after_a_doubled_quote_is_placed_in_the_df() {
    let df = concat!(
        "ADD TABLE \"Customer\"\n",
        "ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n",
        "  VALEXP \"Customer.CustNum = \"\"x\"\" AND Customer.Nope > 1\"\n",
    );
    let found = problems(df);
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert_eq!(text_at(df, &found[0]), "Nope");
}

#[test]
fn a_table_valexp_is_checked() {
    let df = "ADD TABLE \"Customer\"\n  VALEXP \"custnumx > 0\"\n\
              ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n";
    let found = problems(df);
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert_eq!(text_at(df, &found[0]), "custnumx");
}

#[test]
fn an_update_field_valexp_is_checked_against_its_table() {
    let df = "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\n\
              UPDATE FIELD \"CustNum\" OF \"Customer\"\n  VALEXP \"nope > 0\"\n";
    let found = problems(df);
    assert_eq!(found.len(), 1, "{found:#?}");
    assert_eq!(found[0].kind, ValexpProblemKind::UnknownField);
    assert_eq!(text_at(df, &found[0]), "nope");
}
