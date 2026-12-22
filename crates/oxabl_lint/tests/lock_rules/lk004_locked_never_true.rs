//! `locked-never-true` (LK004).

use oxabl_lint::locked_never_true::run;

use super::{check, check_no_schema, check_recovered, help, labels, lines};

#[test]
fn locked_after_a_waiting_find_is_reported() {
    let src = "\
DEFINE BUFFER bCust FOR Customer.
DO TRANSACTION:
    FIND bCust EXCLUSIVE-LOCK WHERE bCust.CustNum = 1 NO-ERROR.
    IF LOCKED bCust THEN MESSAGE \"try again\".
    IF AVAILABLE bCust THEN bCust.Name = \"x\".
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [4]);
    assert!(
        diags[0]
            .message
            .starts_with("`LOCKED bCust` is always false here: `FIND bCust"),
        "{}",
        diags[0].message
    );
    assert!(diags[0].message.contains("has no NO-WAIT"));
    assert!(help(&diags[0]).contains("Add `NO-WAIT`"));
    assert_eq!(
        labels(src, &diags[0]),
        [(3, "this `FIND` waits for the lock".to_string())]
    );
}

#[test]
fn every_waiting_form_is_reported() {
    let src = "\
FIND FIRST Customer SHARE-LOCK NO-ERROR.
IF LOCKED Customer THEN.
FIND FIRST Customer NO-ERROR.
IF LOCKED(Customer) THEN.
FIND CURRENT Customer EXCLUSIVE-LOCK NO-ERROR.
IF NOT AVAILABLE Customer AND LOCKED Customer THEN.
PROCEDURE p:
    DEFINE BUFFER bOrder FOR Order.
    FIND FIRST bOrder EXCLUSIVE-LOCK.
    DO WHILE LOCKED bOrder:
    END.
END PROCEDURE.
";
    assert_eq!(lines(src, &check(run, src)), [2, 4, 6, 10]);
}

#[test]
fn either_of_two_waiting_finds_is_reported() {
    let src = "\
DEFINE VARIABLE l AS LOGICAL NO-UNDO.
IF l THEN FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.
ELSE FIND LAST Customer EXCLUSIVE-LOCK NO-ERROR.
IF LOCKED Customer THEN.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [4]);
    assert!(
        diags[0].message.contains("(or 1 other)"),
        "{}",
        diags[0].message
    );
}

/// Each case can leave `LOCKED` true, or the rule cannot tell.
#[test]
fn a_test_that_may_be_true_is_not_reported() {
    let wait = "FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.";
    let no_wait = "FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR NO-WAIT.";
    let test = "IF LOCKED Customer THEN.";
    for body in [
        format!("{no_wait}\n{test}"),
        format!("{wait}\n{no_wait}\n{test}"),
        format!("IF TRUE THEN {wait}\n{test}"),
        format!("{test}\n{wait}"),
        format!("FIND FIRST Customer NO-LOCK NO-ERROR.\n{test}"),
        format!("{wait}\nFOR EACH Customer NO-LOCK: {test} END."),
        format!("REPEAT:\n    {test}\n    {wait}\nEND."),
        format!("{wait}\n{test}\n{no_wait}\nRUN p (BUFFER Customer)."),
        format!(
            "{wait}\nDEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER Customer:HANDLE.\n{test}"
        ),
        format!("{wait}\n{test}\nFROBNICATE Customer."),
        format!(
            "DEFINE QUERY q FOR Customer.\nOPEN QUERY q FOR EACH Customer.\n{wait}\n\
             GET NEXT q EXCLUSIVE-LOCK.\n{test}"
        ),
        format!("{wait}\nDEFINE VARIABLE h AS HANDLE NO-UNDO.\nMESSAGE h:LOCKED Customer.Name."),
        format!("{wait}\n{test}\nRUN p (BUFFER /* theirs */ Customer)."),
        format!("{wait}\nRUN again.\n{test}\nPROCEDURE again:\n    {no_wait}\nEND PROCEDURE."),
        format!(
            "DEFINE QUERY q FOR Customer.\nOPEN QUERY q FOR EACH Customer.\n{wait}\n\
             GET NEXT q EXCLUSIVE-LOCK NO-WAIT.\n{test}"
        ),
        format!("DO ON ERROR UNDO, LEAVE:\n    {wait}\nEND.\n{test}").replace(" NO-ERROR", ""),
    ] {
        let diags = check(run, &body);
        assert!(diags.is_empty(), "{body}\n{diags:?}");
    }
}

#[test]
fn a_record_that_other_code_positions_is_not_reported() {
    for src in [
        "DEFINE SHARED BUFFER bCust FOR Customer.
FIND FIRST bCust EXCLUSIVE-LOCK NO-ERROR.
IF LOCKED bCust THEN.
",
        "PROCEDURE p:
    DEFINE PARAMETER BUFFER bCust FOR Customer.
    FIND FIRST bCust EXCLUSIVE-LOCK NO-ERROR.
    IF LOCKED bCust THEN.
END PROCEDURE.
",
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.
FIND FIRST tt NO-ERROR.
IF LOCKED tt THEN.
",
    ] {
        assert!(check(run, src).is_empty(), "{src}");
    }
}

#[test]
fn a_handle_attribute_and_an_unjudged_file_are_not_reported() {
    let attribute = "\
DEFINE VARIABLE h AS HANDLE NO-UNDO.
FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.
IF h:LOCKED THEN.
";
    assert!(check(run, attribute).is_empty());
    let src = "FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.\nIF LOCKED Customer THEN.\n";
    assert!(check_no_schema(run, src).is_empty());
    assert!(check_recovered(run, &format!("{src}DISPLAY (.\n")).is_empty());
}
