//! `find-in-loop` (DB001).

use oxabl_lint::find_in_loop::run;

use super::{ACCESS_SCHEMA, check, check_no_schema, check_recovered, check_with, help, lines};

#[test]
fn a_find_per_row_of_a_for_each_is_reported() {
    let src = "\
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
    IF CAN-FIND(FIRST Item WHERE Item.ItemNum = 1) THEN.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [2, 3]);
    assert!(diags[0].message.contains("`FIND` of `Customer`"));
    assert!(diags[0].message.contains("`FOR EACH Order NO-LOCK`"));
    assert!(diags[1].message.contains("`CAN-FIND` of `Item`"));
    assert!(help(&diags[0]).contains("FIRST b WHERE"));
}

#[test]
fn a_find_per_row_of_a_query_loop_is_reported() {
    let src = "\
DEFINE QUERY q FOR Order.
OPEN QUERY q FOR EACH Order NO-LOCK.
REPEAT:
    GET NEXT q.
    IF NOT AVAILABLE Order THEN LEAVE.
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
END.
FIND FIRST Item NO-LOCK NO-ERROR.
DO WHILE AVAILABLE Item:
    FIND FIRST Order WHERE Order.OrderNum = Item.ItemNum NO-LOCK NO-ERROR.
    FIND NEXT Item NO-LOCK NO-ERROR.
END.
";
    assert_eq!(lines(src, &check(run, src)), [6, 10]);
}

#[test]
fn nested_loops_name_the_innermost() {
    let src = "\
FOR EACH Customer NO-LOCK:
    FOR EACH Order WHERE Order.CustNum = Customer.CustNum NO-LOCK:
        FIND Item WHERE Item.ItemNum = Order.OrderNum NO-LOCK NO-ERROR.
    END.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [3]);
    assert!(diags[0].message.contains("`FOR EACH Order WHERE"));
}

#[test]
fn reads_that_are_not_per_row_are_not_reported() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.
FIND FIRST Customer NO-LOCK NO-ERROR.
FOR FIRST Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
END.
REPEAT:
    FIND NEXT Customer NO-LOCK NO-ERROR.
    IF NOT AVAILABLE Customer THEN LEAVE.
END.
FOR EACH Order NO-LOCK WHERE CAN-FIND(Customer WHERE Customer.CustNum = Order.CustNum):
    FIND CURRENT Order NO-LOCK.
    FIND FIRST tt WHERE tt.k = Order.OrderNum NO-ERROR.
    RUN lookup (Order.CustNum).
END.
PROCEDURE lookup:
    DEFINE INPUT PARAMETER n AS INTEGER NO-UNDO.
    FIND Customer WHERE Customer.CustNum = n NO-LOCK NO-ERROR.
END PROCEDURE.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_temp_table_loop_with_a_database_find_is_reported() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.
FOR EACH tt:
    FIND Customer WHERE Customer.CustNum = tt.k NO-LOCK NO-ERROR.
END.
";
    assert_eq!(lines(src, &check(run, src)), [3]);
}

#[test]
fn a_joined_phrase_is_not_reported() {
    let src = "\
FOR EACH Order NO-LOCK, FIRST Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK:
END.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "\
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
END.
";
    assert!(check_no_schema(run, src).is_empty());
    let broken = "\
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
    DISPLAY (.
END.
";
    assert!(check_recovered(run, broken).is_empty());
}

#[test]
fn a_find_by_rowid_is_not_reported() {
    let src = "\
DEFINE BUFFER bOrder FOR Order.
FOR EACH Order NO-LOCK:
    DO TRANSACTION:
        FIND bOrder WHERE ROWID(bOrder) = ROWID(Order) EXCLUSIVE-LOCK NO-ERROR.
    END.
END.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_find_whose_record_id_is_a_field_of_another_table_is_reported() {
    let src = "\
FOR EACH Order NO-LOCK:
    FIND Customer WHERE RECID(Customer) = Order.CustNum NO-LOCK NO-ERROR.
    FIND sports.Customer WHERE RECID(sports.Customer) = Order.CustNum NO-LOCK NO-ERROR.
    FIND Customer WHERE Order.CustNum = RECID(Customer) NO-LOCK NO-ERROR.
END.
";
    assert_eq!(lines(src, &check(run, src)), [2, 3, 4]);
}

#[test]
fn a_find_by_the_record_id_of_a_held_record_is_not_reported() {
    let src = "\
DEFINE VARIABLE r AS ROWID NO-UNDO.
DEFINE TEMP-TABLE tt NO-UNDO FIELD rid AS RECID.
DEFINE BUFFER bCust FOR Customer.
FOR EACH Order NO-LOCK:
    FIND Customer WHERE RECID(Customer) = tt.rid NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = OrderNum NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = RECID(bCust) NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = Customer.CustNum NO-LOCK NO-ERROR.
    FIND Customer WHERE ROWID(Customer) = r NO-LOCK NO-ERROR.
    FIND Customer WHERE RECID(Customer) = 5 NO-LOCK NO-ERROR.
END.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_header_that_ends_with_a_period_is_quoted_alone() {
    let src = "\
FOR EACH Order NO-LOCK.
    FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [2]);
    assert!(diags[0].message.contains("of `FOR EACH Order NO-LOCK`:"));
}

#[test]
fn a_re_find_by_rowid_stays_silent_whatever_its_use_index_is() {
    let src = "\
DEFINE VARIABLE r AS ROWID NO-UNDO.
FOR EACH Order NO-LOCK:
    FIND Item WHERE ROWID(Item) = r USE-INDEX I NO-LOCK NO-ERROR.
    FIND Item WHERE ROWID(Item) = r USE-INDEX ItemPrice NO-LOCK NO-ERROR.
    FIND FIRST Item WHERE ROWID(Item) = r USE-INDEX ItemPrice NO-LOCK NO-ERROR.
    FIND Item WHERE ROWID(Item) = r USE-INDEX Nope NO-LOCK NO-ERROR.
    FIND Item WHERE ROWID(Item) = r NO-LOCK NO-ERROR.
END.
";
    assert!(check_with(run, ACCESS_SCHEMA, src).is_empty());
}

#[test]
fn a_search_by_a_field_with_an_inactive_use_index_is_still_reported() {
    let src = "\
FOR EACH Order NO-LOCK:
    FIND Item WHERE Item.ItemNum = Order.OrderNum USE-INDEX ItemPrice NO-LOCK NO-ERROR.
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [2]);
}

#[test]
fn a_search_by_the_counter_of_a_counted_loop_is_reported() {
    let src = "\
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
DO i = 1 TO 999:
    IF NOT CAN-FIND(Item WHERE Item.ItemNum = i) THEN LEAVE.
END.
DO i = n TO 1 BY -1:
    FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
END.
REPEAT i = 1 TO n:
    FIND Item WHERE Item.ItemNum = INTEGER(ENTRY(i, c)) NO-LOCK NO-ERROR.
END.
DO TRANSACTION i = 1 TO n WHILE c <> \"\":
    FIND FIRST Item WHERE Item.ItemNum > n AND i = Item.ItemNum NO-LOCK NO-ERROR.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [5, 8, 11, 14]);
    assert!(
        diags[0]
            .message
            .contains("once per iteration of `DO i = 1 TO 999`")
    );
    assert!(diags[0].message.contains("for every iteration"));
    assert!(help(&diags[0]).contains("temp-table"));
}

#[test]
fn a_counted_loop_that_repeats_one_search_is_not_reported() {
    let src = "\
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
DEFINE VARIABLE k AS INTEGER NO-UNDO.
/* A retry. */
DO i = 1 TO 10:
    FIND Item WHERE Item.ItemNum = n EXCLUSIVE-LOCK NO-WAIT NO-ERROR.
    IF AVAILABLE Item THEN LEAVE.
END.
/* A variable set from the counter is not followed. */
DO i = 1 TO n:
    k = i + 1.
    FIND Item WHERE Item.ItemNum = k NO-LOCK NO-ERROR.
END.
/* One pass, or none. */
DO i = 1 TO 1:
    FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
END.
DO i = 5 TO 1:
    FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
END.
DO i = 1 TO 5 BY 10:
    FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
END.
/* No counter. */
DO WHILE k = n:
    FIND Item WHERE Item.ItemNum = k NO-LOCK NO-ERROR.
END.
";
    let diags = check(run, src);
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn a_field_named_like_the_counter_is_not_the_counter() {
    let src = "\
DEFINE VARIABLE ItemNum AS INTEGER NO-UNDO.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
DO ItemNum = 1 TO n:
    FIND Item WHERE Item.ItemNum = n NO-LOCK NO-ERROR.
END.
/* Nor is a table of that name. */
DEFINE VARIABLE Item AS INTEGER NO-UNDO.
DO Item = 1 TO n:
    FIND Item WHERE Item.ItemNum = n NO-LOCK NO-ERROR.
END.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_counted_loop_inside_a_record_loop_keeps_the_record_loop() {
    let src = "\
DEFINE VARIABLE i AS INTEGER NO-UNDO.
FOR EACH Order NO-LOCK:
    DO i = 1 TO 3:
        FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
        FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
    END.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [4, 5]);
    assert!(
        diags[0]
            .message
            .contains("once per row of `FOR EACH Order NO-LOCK`")
    );
    assert!(
        diags[1]
            .message
            .contains("once per iteration of `DO i = 1 TO 3`")
    );
}

#[test]
fn nested_counted_loops_name_the_one_whose_counter_the_search_uses() {
    let src = "\
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE VARIABLE j AS INTEGER NO-UNDO.
DO i = 1 TO 9:
    DO j = 1 TO 3:
        FIND Item WHERE Item.ItemNum = i EXCLUSIVE-LOCK NO-WAIT NO-ERROR.
    END.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [5]);
    assert!(diags[0].message.contains("`DO i = 1 TO 9`"), "{diags:?}");
}

/// How DB001 classified the finding on the line that holds `find`.
fn key_of(src: &str, find: &str) -> String {
    let diags = check(run, src);
    let at = src.find(find).expect("the read is in the source") as u32;
    let d = diags
        .iter()
        .find(|d| d.span.span.start >= at && d.span.span.start < at + find.len() as u32)
        .unwrap_or_else(|| panic!("no finding on `{find}`: {diags:?}"));
    if d.message.contains("does not depend on any") {
        assert_eq!(help(d), "Read the record once before the loop.");
        return "invariant".to_string();
    }
    match d.message.split_once("keyed on ") {
        Some((_, rest)) => rest
            .rsplit_once(", ")
            .map_or(rest, |(on, _)| on)
            .replace('`', ""),
        None => "unclassified".to_string(),
    }
}

#[test]
fn a_find_says_whether_its_key_depends_on_the_row() {
    let src = "\
DEFINE VARIABLE iNum AS INTEGER NO-UNDO.
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.
    FIND Item WHERE Item.ItemNum = Order.OrderNum NO-LOCK NO-ERROR.
    IF CAN-FIND(FIRST Customer WHERE Customer.CustNum = iNum) THEN.
    IF CAN-FIND(FIRST Item WHERE Item.ItemNum = Order.CustNum + iNum) THEN.
END.
";
    assert_eq!(
        key_of(src, "Customer WHERE Customer.CustNum = 1"),
        "invariant"
    );
    assert_eq!(
        key_of(src, "Item WHERE Item.ItemNum = Order.OrderNum"),
        "Order.OrderNum"
    );
    assert_eq!(
        key_of(src, "Customer WHERE Customer.CustNum = iNum"),
        "invariant"
    );
    assert_eq!(
        key_of(src, "Item WHERE Item.ItemNum = Order.CustNum"),
        "Order.CustNum"
    );
}

#[test]
fn a_key_from_another_loop_is_invariant_in_the_inner_one() {
    let src = "\
FOR EACH Customer NO-LOCK:
    FOR EACH Order WHERE Order.CustNum = Customer.CustNum NO-LOCK:
        FIND Item WHERE Item.ItemNum = Customer.CustNum NO-LOCK NO-ERROR.
    END.
END.
";
    assert_eq!(key_of(src, "Item WHERE"), "invariant");
}

#[test]
fn a_key_from_a_record_or_a_counter_of_the_loop_names_it() {
    let src = "\
DEFINE VARIABLE i AS INTEGER NO-UNDO.
FOR EACH Order NO-LOCK:
    FIND Customer OF Order NO-LOCK NO-ERROR.
    FIND Item WHERE Item.ItemNum = Customer.CustNum NO-LOCK NO-ERROR.
END.
DO i = 1 TO 100:
    FIND Item WHERE Item.ItemNum = i NO-LOCK NO-ERROR.
END.
";
    assert_eq!(key_of(src, "Customer OF Order"), "Order");
    assert_eq!(
        key_of(src, "Item WHERE Item.ItemNum = Customer"),
        "Customer.CustNum"
    );
    assert_eq!(key_of(src, "Item WHERE Item.ItemNum = i "), "i");
}

/// The key of the find depends on no row, but each case changes, or may
/// change, what the search returns.
#[test]
fn a_read_that_the_loop_may_change_is_not_called_invariant() {
    let find = "Customer WHERE Customer.CustNum = iNum";
    let looped = |lock: &str, body: &str| {
        format!(
            "DEFINE VARIABLE iNum AS INTEGER NO-UNDO.\n\
             DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
             DEFINE BUFFER bNew FOR Customer.\n\
             FOR EACH Order NO-LOCK:\n    \
             FIND {find} {lock} NO-ERROR.\n    {body}\nEND.\n"
        )
    };
    assert_eq!(key_of(&looped("NO-LOCK", ""), find), "invariant");
    for (lock, body) in [
        ("EXCLUSIVE-LOCK", ""),
        ("", ""),
        ("NO-LOCK", "iNum = iNum + 1."),
        ("NO-LOCK", "DISPLAY iNum."),
        ("NO-LOCK", "RUN next-number (OUTPUT iNum)."),
        ("NO-LOCK", "RUN refresh."),
        ("NO-LOCK", "Customer.Name = \"x\"."),
        ("NO-LOCK", "CREATE Customer."),
        ("NO-LOCK", "CREATE bNew."),
        ("NO-LOCK", "CREATE Nowhere."),
        ("NO-LOCK", "FIND FIRST Customer NO-LOCK NO-ERROR."),
        ("NO-LOCK", "h:QUERY-PREPARE(\"FOR EACH Customer\")."),
        (
            "NO-LOCK",
            "DO TRANSACTION: FIND CURRENT Customer EXCLUSIVE-LOCK. END.",
        ),
    ] {
        let src = looped(lock, body);
        assert_eq!(key_of(&src, find), "unclassified", "{lock} {body}");
    }
}

#[test]
fn a_key_from_a_held_record_is_invariant_only_while_the_loop_leaves_it() {
    let looped = |body: &str| {
        format!(
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n\
             FIND FIRST tt NO-ERROR.\n\
             FOR EACH Order NO-LOCK:\n    \
             FIND Customer WHERE Customer.CustNum = tt.k NO-LOCK NO-ERROR.\n    {body}\nEND.\n"
        )
    };
    assert_eq!(key_of(&looped(""), "Customer WHERE"), "invariant");
    assert_eq!(
        key_of(&looped("tt.k = tt.k + 1."), "Customer WHERE"),
        "unclassified"
    );
}

#[test]
fn a_search_that_moves_on_each_pass_is_not_called_invariant() {
    let src = "\
FOR EACH Order NO-LOCK:
    FIND NEXT Customer WHERE Customer.CustNum > 1 NO-LOCK NO-ERROR.
END.
";
    assert_eq!(key_of(src, "Customer WHERE"), "unclassified");
}

#[test]
fn an_operand_that_is_not_followed_leaves_the_read_unclassified() {
    for operand in ["TODAY", "next-number()", "h:BUFFER-VALUE"] {
        let src = format!(
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
             FOR EACH Order NO-LOCK:\n    \
             FIND Customer WHERE Customer.CustNum = {operand} NO-LOCK NO-ERROR.\nEND.\n"
        );
        assert_eq!(key_of(&src, "Customer WHERE"), "unclassified", "{operand}");
    }
}

#[test]
fn a_variable_that_hides_a_field_is_read_as_the_variable() {
    let src = "\
DEFINE VARIABLE CustNum AS INTEGER NO-UNDO.
FOR EACH Order NO-LOCK:
    FIND Customer WHERE Customer.CustNum = CustNum NO-LOCK NO-ERROR.
    CustNum = Order.OrderNum.
END.
";
    assert_eq!(key_of(src, "Customer WHERE"), "unclassified");
}
