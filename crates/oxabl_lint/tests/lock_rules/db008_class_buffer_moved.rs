//! `class-buffer-moved` (DB008).

use oxabl_lint::class_buffer_moved::run;

use super::{
    ACCESS_SCHEMA, check_indexed, check_lost_include, check_with, check_with_recovered, help,
    labels, lines,
};

/// Methods that position the class default buffer of `OrderLine` or not.
const CALLEES: &str = "\
    METHOD PUBLIC INTEGER moveIt():
        FIND LAST OrderLine NO-LOCK NO-ERROR.
        RETURN 1.
    END METHOD.
    METHOD PUBLIC INTEGER moveThrough():
        RETURN THIS-OBJECT:moveIt().
    END METHOD.
    METHOD PUBLIC INTEGER moveFurther():
        RETURN moveThrough().
    END METHOD.
    METHOD PUBLIC INTEGER loadOnce():
        IF NOT AVAILABLE OrderLine THEN FIND FIRST OrderLine NO-LOCK NO-ERROR.
        RETURN 1.
    END METHOD.
    METHOD PUBLIC INTEGER readAgain():
        FIND CURRENT OrderLine EXCLUSIVE-LOCK.
        RETURN 1.
    END METHOD.
    METHOD PUBLIC INTEGER keepsPlace():
        DEFINE VARIABLE r AS ROWID NO-UNDO.
        r = ROWID(OrderLine).
        FIND LAST OrderLine NO-LOCK NO-ERROR.
        FIND OrderLine WHERE ROWID(OrderLine) = r NO-LOCK NO-ERROR.
        RETURN 1.
    END METHOD.
    METHOD PUBLIC INTEGER ownBuffer():
        DEFINE BUFFER OrderLine FOR OrderLine.
        FIND LAST OrderLine NO-LOCK NO-ERROR.
        RETURN 1.
    END METHOD.
";
const HEAD: &str = "CLASS Shared:\n    DEFINE VARIABLE n AS INTEGER NO-UNDO.\n";

fn program(body: &str) -> String {
    format!("{HEAD}{CALLEES}    METHOD PUBLIC VOID work():\n{body}\n    END METHOD.\nEND CLASS.\n")
}

/// The lines of the findings, counted in `body` from 1.
fn found(body: &str) -> Vec<usize> {
    let src = program(body);
    let offset = HEAD.lines().count() + CALLEES.lines().count() + 1;
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - offset)
        .collect()
}

#[test]
fn a_read_after_a_call_that_finds_is_reported() {
    let src = program(
        "        FOR EACH OrderLine NO-LOCK:\n            n = moveIt().\n            \
         MESSAGE OrderLine.LineNum.\n        END.",
    );
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`OrderLine` is the class default buffer and `moveIt` positions it, so this reads the \
         record `moveIt` left, not the one this method found"
    );
    assert!(help(&diags[0]).contains("DEFINE BUFFER"));
    let labels = labels(&src, &diags[0]);
    assert_eq!(labels[0].1, "`moveIt` is called here");
    assert_eq!(labels[1], (4, "and positions the buffer here".to_string()));
}

#[test]
fn calls_are_followed_through_other_methods() {
    for call in ["THIS-OBJECT:moveThrough()", "moveFurther()"] {
        let body = format!(
            "        FIND FIRST OrderLine NO-LOCK.\n        n = {call}.\n        \
             MESSAGE OrderLine.LineNum."
        );
        assert_eq!(found(&body), [3], "{call}");
    }
}

#[test]
fn a_write_after_the_call_is_reported_as_a_write() {
    // OpenEdge writes the target after it evaluates the call.
    for body in [
        "        FIND FIRST OrderLine EXCLUSIVE-LOCK.\n        OrderLine.LineNum = moveIt().",
        "        FIND FIRST OrderLine EXCLUSIVE-LOCK.\n        ASSIGN OrderLine.LineNum = 1 + moveIt().",
    ] {
        let src = program(body);
        let diags = check_with(run, ACCESS_SCHEMA, &src);
        assert_eq!(diags.len(), 1, "{body}: {diags:?}");
        assert!(diags[0].message.contains("this writes the record"));
    }
}

#[test]
fn one_finding_for_each_call() {
    assert_eq!(
        found(
            "        FIND FIRST OrderLine NO-LOCK.\n        n = moveIt().\n        \
             MESSAGE OrderLine.LineNum.\n        MESSAGE OrderLine.OrderNum."
        ),
        [3]
    );
}

#[test]
fn a_callee_that_leaves_the_record_is_silent() {
    for call in ["loadOnce", "readAgain", "keepsPlace", "ownBuffer"] {
        let body = format!(
            "        FIND FIRST OrderLine NO-LOCK.\n        n = {call}().\n        \
             MESSAGE OrderLine.LineNum."
        );
        assert_eq!(found(&body), [0usize; 0], "{call}");
    }
}

#[test]
fn a_call_that_leaves_the_class_is_silent() {
    for call in [
        "n = oOther:moveIt().",
        "n = SUPER:moveIt().",
        "n = inherited().",
        "RUN moveIt.p.",
    ] {
        let body = format!(
            "        DEFINE VARIABLE oOther AS Progress.Lang.Object NO-UNDO.\n        \
             FIND FIRST OrderLine NO-LOCK.\n        {call}\n        MESSAGE OrderLine.LineNum."
        );
        assert_eq!(found(&body), [0usize; 0], "{call}");
    }
}

#[test]
fn a_caller_that_does_not_read_the_moved_record_is_silent() {
    for body in [
        // Finds again first.
        "FIND FIRST OrderLine NO-LOCK. n = moveIt(). FIND FIRST OrderLine NO-LOCK. \
         MESSAGE OrderLine.LineNum.",
        // Asks what the call left.
        "FIND FIRST OrderLine NO-LOCK. n = moveIt(). IF AVAILABLE OrderLine THEN \
         MESSAGE OrderLine.LineNum.",
        // Has no record of its own at the call.
        "n = moveIt(). MESSAGE OrderLine.LineNum.",
        // Reads before the call.
        "FIND FIRST OrderLine NO-LOCK. MESSAGE OrderLine.LineNum. n = moveIt().",
        // The call is on another path.
        "FIND FIRST OrderLine NO-LOCK. IF n = 0 THEN n = moveIt(). \
         ELSE MESSAGE OrderLine.LineNum.",
        // The record is released.
        "FIND FIRST OrderLine NO-LOCK. RELEASE OrderLine. n = moveIt(). \
         MESSAGE OrderLine.LineNum.",
    ] {
        assert_eq!(found(body), [0usize; 0], "{body}");
    }
}

#[test]
fn a_named_buffer_and_a_temp_table_are_silent() {
    let src = "\
CLASS Shared:
    DEFINE TEMP-TABLE ttRow NO-UNDO FIELD seq AS INTEGER.
    DEFINE BUFFER bLine FOR OrderLine.
    METHOD PUBLIC VOID moveIt():
        FIND LAST bLine NO-LOCK.
        FIND LAST ttRow.
    END METHOD.
    METHOD PUBLIC VOID work():
        FIND FIRST bLine NO-LOCK.
        FIND FIRST ttRow.
        moveIt().
        MESSAGE bLine.LineNum ttRow.seq.
    END METHOD.
END CLASS.
";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src), []);
}

#[test]
fn a_buffer_that_other_code_can_move_is_silent() {
    for other in [
        "DEFINE QUERY q FOR OrderLine.",
        "DEFINE DATA-SOURCE src FOR OrderLine.",
        "METHOD PUBLIC VOID wire(): ON \"ready\" ANYWHERE DO: FIND FIRST OrderLine NO-LOCK. END. \
         END METHOD.",
        "METHOD PUBLIC HANDLE give(): RETURN BUFFER OrderLine:HANDLE. END METHOD.",
        "DEFINE PUBLIC PROPERTY num AS INTEGER NO-UNDO GET(): FIND FIRST OrderLine NO-LOCK. \
         RETURN 1. END GET.",
    ] {
        let src = format!(
            "CLASS Shared:\n    {other}\n    METHOD PUBLIC VOID moveIt():\n        \
             FIND LAST OrderLine NO-LOCK.\n    END METHOD.\n    METHOD PUBLIC VOID work():\n        \
             FIND FIRST OrderLine NO-LOCK.\n        moveIt().\n        \
             MESSAGE OrderLine.LineNum.\n    END METHOD.\nEND CLASS.\n"
        );
        assert_eq!(check_with(run, ACCESS_SCHEMA, &src), [], "{other}");
    }
}

#[test]
fn a_procedure_file_is_silent() {
    let src = "\
PROCEDURE moveIt:
    FIND LAST OrderLine NO-LOCK.
END PROCEDURE.
FIND FIRST OrderLine NO-LOCK.
RUN moveIt.
MESSAGE OrderLine.LineNum.
";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src), []);
}

#[test]
fn an_unjudged_file_is_silent() {
    let body = "        FIND FIRST OrderLine NO-LOCK.\n        n = moveIt().\n        \
                MESSAGE OrderLine.LineNum.";
    assert_eq!(found(body), [3]);
    let recovered = program(&format!("{body}\n        n = ."));
    assert_eq!(check_with_recovered(run, ACCESS_SCHEMA, &recovered), []);
    let lost = program(&format!("{body}\n        @"));
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, &lost), []);
}

#[test]
fn a_class_whose_base_class_is_not_read_is_silent() {
    let body = program(
        "        FIND FIRST OrderLine NO-LOCK.\n        n = moveIt().\n        \
         MESSAGE OrderLine.LineNum.",
    );
    assert_eq!(check_indexed(run, ACCESS_SCHEMA, &body).len(), 1);
    let unread = body.replace("CLASS Shared:", "CLASS Shared INHERITS Base:");
    assert_eq!(check_indexed(run, ACCESS_SCHEMA, &unread), []);
}
