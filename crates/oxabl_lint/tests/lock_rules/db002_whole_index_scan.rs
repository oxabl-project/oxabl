//! `whole-index-scan` (DB002).

use oxabl_lint::whole_index_scan::run;

use super::{
    ACCESS_SCHEMA, check_no_schema, check_with, check_with_fragment, check_with_recovered, help,
    lines,
};

fn check(src: &str) -> Vec<oxabl_common::Diagnostic> {
    check_with(run, ACCESS_SCHEMA, src)
}

#[test]
fn a_condition_on_a_field_no_index_starts_with_is_reported() {
    let src = "\
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
FIND FIRST Customer WHERE Customer.Name <> \"x\" NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.Name MATCHES \"*x*\" NO-LOCK NO-ERROR.
FOR EACH Order WHERE Order.OrderNum + 1 = 5 NO-LOCK:
END.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1, 3, 4, 5]);
    assert!(
        diags[0]
            .message
            .contains("the whole index `CustNum` of `Customer`"),
        "{}",
        diags[0].message
    );
    assert!(diags[0].message.contains("no condition brackets it"));
    assert!(help(&diags[0]).contains("leading field of an index"));
}

#[test]
fn a_can_find_with_such_a_condition_is_reported() {
    let src = "\
IF CAN-FIND(FIRST Customer WHERE Customer.Name = \"x\") THEN.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1]);
    assert!(diags[0].message.contains("`CAN-FIND` of `Customer`"));
}

#[test]
fn a_forced_index_that_no_condition_brackets_is_reported() {
    let src = "\
FIND FIRST Customer WHERE Customer.CustNum = 1 USE-INDEX Region NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.Region = \"x\" USE-INDEX Region NO-LOCK NO-ERROR.
";
    let diags = check(src);
    assert_eq!(lines(src, &diags), [1]);
    assert!(diags[0].message.contains("forced to the index `Region`"));
    assert!(diags[0].message.contains("`USE-INDEX`"));
}

#[test]
fn a_bracketing_condition_is_not_reported() {
    let src = "\
DEFINE VARIABLE n AS INTEGER NO-UNDO.
FOR EACH Customer WHERE Customer.CustNum = 10 NO-LOCK:
END.
FOR EACH Customer WHERE Customer.CustNum > 10 NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region BEGINS \"N\" AND Customer.Name <> \"x\" NO-LOCK:
END.
FOR EACH Order WHERE Order.CustNum = n NO-LOCK:
END.
FOR EACH Order NO-LOCK, EACH OrderLine OF Order NO-LOCK:
END.
";
    assert!(check(src).is_empty());
}

// The names below are abbreviations of fields of `Customer` (`Reg` is
// `Region`, `Na` is `Name`, `Cust` is `CustNum`, `Nam` is `Name`), so only a
// declaration tells a value from a field.

#[test]
fn a_name_the_file_declares_is_a_value_and_brackets_the_index() {
    let src = "\
DEFINE VARIABLE Reg AS CHARACTER NO-UNDO.
DEFINE SHARED VARIABLE Na AS CHARACTER NO-UNDO.
DEFINE INPUT PARAMETER Cust AS CHARACTER NO-UNDO.
VAR INTEGER Nam.
FOR EACH Customer WHERE Customer.CustNum = Reg NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region = Na NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region = Cust NO-LOCK:
END.
FIND FIRST Customer WHERE Customer.CustNum = Nam NO-LOCK NO-ERROR.
/* `Name` has no index, so the value does not bracket: the search is
   reported, which shows that the name was read as a value and not as
   unknown. */
FOR EACH Customer WHERE Customer.Name = Reg NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name = Nam NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [15, 17]);
}

#[test]
fn a_property_a_data_member_and_a_method_parameter_are_values() {
    let src = "\
CLASS Members:
    DEFINE PRIVATE VARIABLE Na AS CHARACTER NO-UNDO.
    DEFINE PUBLIC PROPERTY Reg AS CHARACTER NO-UNDO GET. SET.

    METHOD PUBLIC VOID Run(INPUT Cust AS CHARACTER):
        FOR EACH Customer WHERE Customer.Region = Na NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.CustNum = Reg NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.Region = Cust NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.Name = Na NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.Name = Reg NO-LOCK:
        END.
        FOR EACH Customer WHERE Customer.Name = Cust NO-LOCK:
        END.
    END METHOD.
END CLASS.
";
    // Only the three searches on `Name` are reported: no index starts with it.
    assert_eq!(lines(src, &check(src)), [12, 14, 16]);
}

#[test]
fn a_name_the_file_does_not_resolve_makes_the_index_unknown() {
    // `Reg` is declared nowhere here (it may be a member of a base class),
    // and `noSuchName` is no field. The control line is reported.
    let src = "\
FOR EACH Customer WHERE Customer.CustNum = Reg NO-LOCK:
END.
FOR EACH Customer WHERE Customer.CustNum = noSuchName NO-LOCK:
END.
FIND FIRST Customer WHERE Customer.Region = Cust NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name = Reg NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [6]);
}

#[test]
fn a_field_of_the_phrases_own_table_stays_a_field() {
    let src = "\
DEFINE VARIABLE Reg AS CHARACTER NO-UNDO.
FOR EACH Customer WHERE Customer.Region = Name NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region = Customer.Name NO-LOCK:
END.
FOR EACH Customer WHERE Customer.CustNum = Reg NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [2, 4]);
}

#[test]
fn recid_and_rowid_of_another_buffer_are_values() {
    // `Nam` is a buffer that is also an abbreviation of a field of `Customer`.
    let src = "\
DEFINE BUFFER Nam FOR Customer.
FOR EACH Customer WHERE Customer.CustNum = RECID(Nam) NO-LOCK:
END.
FOR EACH Customer WHERE RECID(Nam) = Customer.CustNum NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region = STRING(ROWID(Nam)) NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Region = STRING(RECID(Customer)) NO-LOCK:
END.
";
    // The last one names the phrase's own record: it brackets nothing.
    assert_eq!(lines(src, &check(src)), [8]);
}

#[test]
fn a_variable_named_like_the_buffer_is_a_value() {
    // The variable wins over the field and over the buffer of the same name,
    // so both searches compare a field with a value.
    let src = "\
DEFINE VARIABLE Order AS INTEGER NO-UNDO.
FIND Order WHERE Order.OrderNum = Order NO-LOCK NO-ERROR.
FOR EACH Order WHERE Order.CustNum = Order NO-LOCK:
END.
FOR EACH Order WHERE Order.OrderNum + 1 = Order NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [5]);
}

#[test]
fn a_buffer_that_is_a_field_of_the_table_is_the_field() {
    // Without a variable, `CustNum` in the first search is the field of
    // `Order`: no value, no bracket. In the argument of `RECID` it is the
    // buffer of `Customer`.
    let src = "\
DEFINE BUFFER CustNum FOR Customer.
FOR EACH Order WHERE Order.CustNum = CustNum NO-LOCK:
END.
FOR EACH Order WHERE Order.CustNum = RECID(CustNum) NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [2]);
}

#[test]
fn a_member_of_a_buffer_handle_is_a_value_whatever_it_is_called() {
    // `hb::CustNum` is a value although `Customer` has a field of that name.
    // `hx` is not declared: the index is not known.
    let src = "\
DEFINE VARIABLE hb AS HANDLE NO-UNDO.
FIND Customer WHERE Customer.CustNum = hb::CustNum NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Region = hb::Region NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name = hb::Name NO-LOCK:
END.
FIND Customer WHERE Customer.CustNum = hx::CustNum NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Name = hx::Name NO-LOCK:
END.
";
    // Only the search on `Name` with a declared handle: no index starts with it.
    assert_eq!(lines(src, &check(src)), [5]);
}

#[test]
fn a_search_by_recid_of_its_own_buffer_with_a_database_name_is_not_reported() {
    let src = "\
FIND sports.Customer WHERE RECID(sports.Customer) = 5 NO-LOCK NO-ERROR.
FIND sports.Customer WHERE ROWID(sports.Customer) = ROWID(Order) NO-LOCK NO-ERROR.
FIND sports.Customer WHERE sports.Customer.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert_eq!(lines(src, &check(src)), [3]);
}

#[test]
fn a_bare_logical_field_brackets_its_index() {
    // `WHERE f` is `f = TRUE`. `NOT f` brackets nothing, and `not-on-indexed-
    // logical` (DB017) speaks of it when an index starts with the field, so
    // DB002 says nothing. The last search is the control.
    let src = "\
FOR EACH Account WHERE Account.Active NO-LOCK:
END.
FOR EACH Account WHERE Account.Active AND Account.AcctNum > 0 NO-LOCK:
END.
FOR EACH Account WHERE NOT Account.Active NO-LOCK:
END.
FOR EACH Account WHERE NOT (Account.AcctNum = 1) NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [7]);
}

#[test]
fn a_search_with_no_condition_is_not_reported() {
    let src = "\
FOR EACH Customer NO-LOCK:
END.
FIND FIRST Customer NO-LOCK NO-ERROR.
FIND LAST Order NO-LOCK NO-ERROR.
FOR EACH Customer NO-LOCK BY Customer.Name:
END.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_table_scan_a_rowid_and_a_key_value_are_not_reported() {
    let src = "\
DEFINE VARIABLE r AS ROWID NO-UNDO.
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK TABLE-SCAN:
END.
FIND Customer WHERE ROWID(Customer) = r NO-LOCK NO-ERROR.
FIND Customer 10 NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_search_whose_index_is_unknown_is_not_reported() {
    // Every branch of the OR brackets an index: a FOR may use several.
    let src = "\
FOR EACH Customer WHERE Customer.CustNum = 1 OR Customer.Region = \"x\" NO-LOCK:
END.
FIND FIRST Customer WHERE Customer.Name = \"x\" USE-INDEX Nope NO-LOCK NO-ERROR.
FIND FIRST Item WHERE Item.Price = 1 USE-INDEX ItemPrice NO-LOCK NO-ERROR.
FIND FIRST Nothing WHERE Nothing.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert!(check(src).is_empty());
}

#[test]
fn a_temp_table_is_not_reported() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER
    INDEX ik IS UNIQUE PRIMARY k.
FOR EACH tt WHERE tt.v = \"x\":
END.
";
    assert!(check(src).is_empty());
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "\
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
";
    assert!(check_no_schema(run, src).is_empty());
    let broken = "\
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
DISPLAY (.
";
    assert!(check_with_recovered(run, ACCESS_SCHEMA, broken).is_empty());
}

#[test]
fn an_include_file_with_a_bare_name_that_is_also_a_field_is_not_reported() {
    // `CustNum` may be a variable of the file that includes this one: it
    // would bracket the index.
    let src = "\
FIND Customer WHERE Customer.CustNum = CustNum NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.CustNum EQ CustNum NO-LOCK:
END.
";
    assert!(check_with_fragment(run, ACCESS_SCHEMA, src).is_empty());
    assert_eq!(lines(src, &check(src)), [1, 2]);

    // A search that no name decides is still reported.
    let judged = "\
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
";
    assert_eq!(
        lines(judged, &check_with_fragment(run, ACCESS_SCHEMA, judged)),
        [1]
    );
}

#[test]
fn an_abbreviated_table_qualifier_is_not_reported() {
    // `Custome.CustNum` may be `Customer.CustNum`: it would bracket the index.
    let src = "\
FIND FIRST Customer WHERE Custome.CustNum = 1 AND Customer.Name = \"x\" NO-LOCK NO-ERROR.
FIND FIRST Customer WHERE Customer.Name = \"x\" NO-LOCK NO-ERROR.
";
    assert_eq!(lines(src, &check(src)), [2]);
}

#[test]
fn a_class_with_a_base_class_may_use_a_member_named_like_a_field() {
    let inherited = "\
CLASS Inherited INHERITS Base:
    METHOD PUBLIC VOID Run():
        FOR EACH Customer WHERE Customer.CustNum = CustNum NO-LOCK:
        END.
    END METHOD.
END CLASS.
";
    assert!(check(inherited).is_empty());
    let plain = inherited
        .replace(" INHERITS Base", "")
        .replace("Inherited", "Plain");
    assert_eq!(lines(&plain, &check(&plain)), [3]);
}

#[test]
fn a_where_with_no_expression_is_no_condition() {
    let src = "\
FOR EACH Customer WHERE NO-LOCK:
END.
FIND FIRST Customer WHERE NO-LOCK NO-ERROR.
FOR EACH Customer WHERE Customer.Name = \"x\" NO-LOCK:
END.
";
    assert_eq!(lines(src, &check(src)), [4]);
}
