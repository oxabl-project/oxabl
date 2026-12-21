//! `find-not-unique` (DB005).

use oxabl_lint::find_not_unique::run;

use super::{
    ACCESS_SCHEMA, check_no_schema, check_with, check_with_fragment, check_with_recovered, help,
    lines,
};

fn check(src: &str) -> Vec<oxabl_common::Diagnostic> {
    check_with(run, ACCESS_SCHEMA, src)
}

#[test]
fn a_find_that_can_match_many_records_is_reported() {
    let src = "\
FIND Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND OrderLine WHERE OrderLine.OrderNum = 1 NO-LOCK NO-ERROR.
FIND Customer NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = 1 OR Customer.CustNum = 2 NO-LOCK NO-ERROR.
FIND Order OF Customer NO-LOCK NO-ERROR.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 2, 3, 4, 5]);
    assert!(
        diags[0]
            .message
            .contains("`FIND` of `Customer` can match more than one record"),
        "{}",
        diags[0].message
    );
    assert!(help(&diags[0]).contains("`FIND FIRST`"));
}

#[test]
fn a_full_match_of_a_unique_index_is_not_reported() {
    let src = "\
DEFINE VARIABLE n AS INTEGER NO-UNDO.
FIND Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = n AND Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND OrderLine WHERE OrderLine.OrderNum = 1 AND OrderLine.LineNum = 2 NO-LOCK NO-ERROR.
FIND Item WHERE Item.ItemNum = n NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_key_value_and_an_of_join_on_a_unique_index_are_not_reported() {
    let src = "\
FIND Customer 10 NO-LOCK NO-ERROR.
FIND Customer OF Order NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn the_other_find_forms_are_not_reported() {
    let src = "\
FIND FIRST Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND LAST Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND NEXT Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND PREV Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND CURRENT Customer NO-LOCK.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_can_find_and_a_find_by_rowid_are_not_reported() {
    let src = "\
DEFINE VARIABLE r AS ROWID NO-UNDO.
IF CAN-FIND(Customer WHERE Customer.Name = \"x\") THEN.
IF CAN-FIND(Customer WHERE Customer.Name = \"x\" NO-LOCK) THEN.
FIND Customer WHERE ROWID(Customer) = r NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_phrase_the_analysis_cannot_read_is_not_reported() {
    let src = "\
DEFINE VARIABLE n AS INTEGER NO-UNDO.
FIND Customer WHERE {&where} NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.CustNum = n USE-INDEX Nope NO-LOCK NO-ERROR.
FIND Nothing WHERE Nothing.Name = \"x\" NO-LOCK NO-ERROR.
";
    let diags = check(src);
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn a_temp_table_is_not_reported() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER
    INDEX ik IS UNIQUE PRIMARY k.
FIND tt WHERE tt.v = \"x\" NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "\
FIND Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert!(check_no_schema(run, src).is_empty());
    let broken = "\
FIND Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
DISPLAY (.
";
    assert!(check_with_recovered(run, ACCESS_SCHEMA, broken).is_empty());
}

#[test]
fn an_include_file_with_a_bare_name_that_is_also_a_field_is_not_reported() {
    // `CustNum` may be a variable of the file that includes this one.
    let src = "\
FIND Customer WHERE Customer.CustNum = CustNum NO-LOCK NO-ERROR.
FIND Customer WHERE CustNum = 1 NO-LOCK NO-ERROR.
";
    assert!(check_with_fragment(run, ACCESS_SCHEMA, src).is_empty());
    assert_eq!(lines(src, &check(src)), [1]);

    // The same file with the names written out is judged.
    let judged = "\
FIND Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert_eq!(
        lines(judged, &check_with_fragment(run, ACCESS_SCHEMA, judged)),
        [2]
    );
}

#[test]
fn an_abbreviated_table_qualifier_is_not_reported() {
    // `Custome.CustNum` may be `Customer.CustNum`: it would match the unique
    // index.
    let src = "\
FIND Customer WHERE Custome.CustNum = 1 NO-LOCK NO-ERROR.
FIND Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert_eq!(lines(src, &check(src)), [2]);
}

#[test]
fn a_class_with_a_base_class_may_use_a_member_named_like_a_field() {
    let inherited = "\
CLASS Inherited INHERITS Base:
    METHOD PUBLIC VOID Run():
        FIND Customer WHERE Customer.CustNum = CustNum NO-LOCK NO-ERROR.
    END METHOD.
END CLASS.
";
    assert!(check(inherited).is_empty());
    let plain = inherited
        .replace(" INHERITS Base", "")
        .replace("Inherited", "Plain");
    assert_eq!(lines(&plain, &check(&plain)), [3]);
}
