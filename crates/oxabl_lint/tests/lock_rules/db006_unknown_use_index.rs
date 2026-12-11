//! `unknown-use-index` (DB006).

use oxabl_lint::unknown_use_index::run;

use super::{ACCESS_SCHEMA, check_no_schema, check_with, check_with_recovered, help, lines};

fn check(src: &str) -> Vec<oxabl_common::Diagnostic> {
    check_with(run, ACCESS_SCHEMA, src)
}

#[test]
fn a_name_that_is_no_index_of_the_table_is_reported() {
    let src = "\
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.
FOR EACH Customer USE-INDEX Order NO-LOCK:
END.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 2]);
    assert!(
        diags[0]
            .message
            .contains("`USE-INDEX Nope` names no index of `Item`"),
        "{}",
        diags[0].message
    );
    assert!(help(&diags[0]).contains("error 229"));
    assert!(help(&diags[0]).contains("renamed or dropped"));
}

#[test]
fn an_inactive_index_is_reported() {
    let src = "\
FIND FIRST Item WHERE Item.Price = 1 USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FOR EACH Item USE-INDEX itemprice NO-LOCK:
END.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 2]);
    assert!(
        diags[0]
            .message
            .contains("`USE-INDEX ItemPrice` names an inactive index of `Item`"),
        "{}",
        diags[0].message
    );
    assert!(
        diags[1].message.contains("`USE-INDEX itemprice`"),
        "the name is as written: {}",
        diags[1].message
    );
    assert!(diags[0].message.contains("error 995"));
    assert!(help(&diags[0]).contains("`FOR EACH` stops the session"));
}

#[test]
fn an_active_index_is_not_reported() {
    let src = "\
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemNum NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.Name = \"x\" USE-INDEX region NO-LOCK NO-ERROR.
FOR EACH Order USE-INDEX CustNum NO-LOCK:
END.
FIND FIRST Item WHERE Item.ItemNum = 1 NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn an_abbreviation_of_one_index_is_that_index() {
    let src = "\
FIND FIRST Customer WHERE Customer.Region = \"NL\" USE-INDEX Reg NO-LOCK NO-ERROR.
FOR EACH Customer USE-INDEX cust NO-LOCK:
END.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemNum NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemN NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn an_abbreviation_of_several_indexes_is_not_reported() {
    let src = "\
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX I NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Item NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn an_abbreviation_of_an_inactive_index_is_reported_as_inactive() {
    let src = "\
FIND FIRST Item WHERE Item.Price = 1 USE-INDEX ItemPr NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX NumItem NO-LOCK NO-ERROR.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 2]);
    assert!(
        diags[0].message.contains("an inactive index"),
        "{}",
        diags[0].message
    );
    assert!(
        diags[1].message.contains("names no index"),
        "{}",
        diags[1].message
    );
}

#[test]
fn an_undecided_criterion_does_not_hide_the_use_index_name() {
    let src = "\
FIND FIRST Customer WHERE Customer.Name = someMember USE-INDEX Nope NO-LOCK NO-ERROR.
FOR EACH Account WHERE NOT Account.Active USE-INDEX Nope NO-LOCK:
END.
FIND FIRST Item WHERE Item.Price = someMember USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FOR EACH Account WHERE NOT Account.Active USE-INDEX AcctNum NO-LOCK:
END.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 2, 4], "{diags:?}");
    assert!(
        diags[0].message.contains("names no index"),
        "{}",
        diags[0].message
    );
    assert!(
        diags[1].message.contains("names no index"),
        "{}",
        diags[1].message
    );
    assert!(
        diags[2].message.contains("an inactive index"),
        "{}",
        diags[2].message
    );
}

#[test]
fn a_temp_table_and_an_unknown_table_are_not_reported() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER INDEX ik IS UNIQUE PRIMARY k.
FIND FIRST tt USE-INDEX Nope NO-ERROR.
FIND FIRST Nothing USE-INDEX Nope NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "\
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.
";
    assert!(check_no_schema(run, src).is_empty());
    let broken = "\
FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.
DISPLAY (.
";
    assert!(check_with_recovered(run, ACCESS_SCHEMA, broken).is_empty());
}

#[test]
fn the_access_does_not_hide_the_use_index_name() {
    let src = "\
DEFINE VARIABLE r AS ROWID NO-UNDO.
FIND Item WHERE ROWID(Item) = r USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FIND FIRST Item WHERE ROWID(Item) = r USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FIND Item WHERE ROWID(Item) = r USE-INDEX Nope NO-LOCK NO-ERROR.
FIND Item WHERE ROWID(Item) = r USE-INDEX I NO-LOCK NO-ERROR.
FIND Item WHERE ROWID(Item) = r USE-INDEX ItemNum NO-LOCK NO-ERROR.
FIND FIRST Item OF Customer USE-INDEX Nope NO-LOCK NO-ERROR.
FIND FIRST Item OF Customer USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FIND FIRST Order OF Customer USE-INDEX Nope NO-LOCK NO-ERROR.
FIND FIRST Item OF Customer USE-INDEX ItemNum NO-LOCK NO-ERROR.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [2, 3, 4, 7, 8, 9], "{diags:?}");
    assert!(diags[0].message.contains("an inactive index"));
    assert!(diags[2].message.contains("names no index"));
    assert!(diags[3].message.contains("names no index"));
    assert!(diags[4].message.contains("an inactive index"));
}
