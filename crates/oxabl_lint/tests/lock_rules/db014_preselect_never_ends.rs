//! `preselect-never-ends` (DB014).
//!
//! The reported rows ran on OpenEdge 12.8.9 (see the module docs of the rule):
//! two records, and a counter that left the loop at 50 passes, which shows the
//! loop would not end by itself.

use oxabl_lint::preselect_never_ends::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, check_with_recovered, labels, lines};

const HEAD: &str = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER.
DEFINE TEMP-TABLE uu NO-UNDO FIELD a AS INTEGER.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
";

/// The lines of the findings in `body`, counted from its first line.
fn found(body: &str) -> Vec<usize> {
    let src = format!("{HEAD}{body}\n");
    let skip = HEAD.lines().count();
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - skip)
        .collect()
}

#[test]
fn a_repeat_over_a_preselect_with_find_next_no_error_is_reported() {
    // Past 50 passes over two records. Without `NO-ERROR` it ran twice.
    for body in [
        "REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.",
        "DO PRESELECT EACH tt:\n  REPEAT:\n    FIND NEXT tt NO-ERROR.\n    n = n + 1.\n  END.\nEND.",
        "REPEAT PRESELECT EACH tt:\n  IF n > 0 THEN FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.",
        "REPEAT PRESELECT EACH tt BY tt.a:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.",
    ] {
        assert_eq!(found(body).len(), 1, "{body}");
    }
    // The finding is on the FIND, not on the header.
    assert_eq!(
        found("REPEAT PRESELECT EACH tt:\n  n = n + 1.\n  FIND NEXT tt NO-ERROR.\nEND."),
        [3]
    );
}

#[test]
fn the_message_names_the_find_and_labels_the_preselect() {
    let src =
        format!("{HEAD}REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`FIND NEXT tt NO-ERROR` does not end this loop: at the end of the `PRESELECT` list this \
         `FIND` finds no record and raises nothing"
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(4, "the list of this `PRESELECT`".to_string())]
    );
}

#[test]
fn a_database_table_is_judged_like_a_temp_table() {
    let src = "\
REPEAT PRESELECT EACH Customer:
  FIND NEXT Customer NO-ERROR.
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [2]);
}

#[test]
fn a_way_out_makes_the_loop_silent() {
    // Each of these holds a test or a statement that can end the loop. The
    // first ended after 2 passes. A test of `ERROR-STATUS` did not end it in
    // the run, and the rule is silent for it all the same.
    for exit in [
        "IF NOT AVAILABLE tt THEN LEAVE.",
        "IF AVAILABLE tt THEN n = n + 1.",
        "IF n > 50 THEN LEAVE.",
        "IF n > 50 THEN RETURN.",
        "IF n > 50 THEN UNDO, LEAVE.",
        "IF n > 50 THEN UNDO.",
        "IF n > 50 THEN THROW NEW Progress.Lang.AppError(\"x\", 1).",
        "DO WHILE n < 3:\n    n = n + 1.\n  END.",
        "IF n > 50 THEN QUIT.",
        "IF n > 50 THEN STOP.",
        "IF n > 50 THEN UNDO, RETRY.",
        "IF ERROR-STATUS:ERROR THEN n = 1.",
        "RUN other.p.",
        "n = DYNAMIC-FUNCTION(\"f\").",
        "FIND NEXT tt.",
    ] {
        let body = format!("REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  {exit}\nEND.");
        assert!(found(&body).is_empty(), "{exit}");
    }
    // The header can end it too: `WHILE` ended the loop at 5 passes.
    assert!(
        found(
            "REPEAT PRESELECT EACH tt WHILE n < 5:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND."
        )
        .is_empty()
    );
    assert!(found("REPEAT PRESELECT EACH tt ON ERROR UNDO, LEAVE:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.").is_empty());
    // The control for all of them.
    assert_eq!(
        found("REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND."),
        [2]
    );
}

#[test]
fn a_find_of_another_buffer_or_form_is_silent() {
    // `FIND NEXT uu` and `FIND FIRST tt` ran past 50 passes too; the rule reads
    // only the `NEXT` of the buffer that the loop preselects.
    for find in [
        "FIND NEXT uu NO-ERROR.",
        "FIND FIRST tt NO-ERROR.",
        "FIND PREV tt NO-ERROR.",
    ] {
        let body = format!("REPEAT PRESELECT EACH tt:\n  {find}\n  n = n + 1.\nEND.");
        assert!(found(&body).is_empty(), "{find}");
    }
}

#[test]
fn a_find_in_another_loop_is_silent() {
    // The `FIND NEXT` belongs to the inner loop, which ends its own way.
    for inner in [
        "FOR EACH uu:\n    FIND NEXT tt NO-ERROR.\n  END.",
        "DO WHILE n < 5:\n    FIND NEXT tt NO-ERROR.\n    n = n + 1.\n  END.",
        "DO n = 1 TO 3:\n    FIND NEXT tt NO-ERROR.\n  END.",
    ] {
        let body = format!("REPEAT PRESELECT EACH tt:\n  {inner}\n  n = n + 1.\nEND.");
        assert!(found(&body).is_empty(), "{inner}");
    }
    // A plain `DO` block is no loop: the `REPEAT` around it is.
    assert_eq!(
        found(
            "REPEAT PRESELECT EACH tt:\n  DO:\n    FIND NEXT tt NO-ERROR.\n  END.\n  n = n + 1.\nEND."
        ),
        [3]
    );
}

#[test]
fn a_preselect_that_no_block_around_the_find_has_is_silent() {
    assert!(found("REPEAT:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.").is_empty());
    assert!(found("DO PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\nEND.").is_empty());
    assert!(
        found("REPEAT PRESELECT EACH uu:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.").is_empty()
    );
}

#[test]
fn nothing_is_reported_after_a_recovered_parse_or_a_lost_include() {
    let body = "REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  n = n + 1.\nEND.\n";
    let src = format!("{HEAD}{body}");
    assert_eq!(check_with(run, ACCESS_SCHEMA, &src).len(), 1);
    let broken = format!("{src}DEFINE .\n");
    assert!(check_with_recovered(run, ACCESS_SCHEMA, &broken).is_empty());
    let lost = format!("@\n{src}");
    assert!(check_lost_include(run, ACCESS_SCHEMA, &lost).is_empty());
}

#[test]
fn a_statement_that_waits_for_the_user_is_a_way_out() {
    // END-ERROR raises ENDKEY in these, and a `REPEAT` leaves on ENDKEY.
    let looped = |statement: &str| {
        format!("REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  {statement}\nEND.")
    };
    assert_eq!(found(&looped("n = n + 1.")), [2], "the control reports");
    for statement in [
        "UPDATE tt.a.",
        "SET tt.a.",
        "PROMPT-FOR tt.a.",
        "WAIT-FOR GO OF FRAME f1.",
        "PAUSE.",
        "READKEY.",
        "CHOOSE ROW tt.a.",
        "INSERT tt.",
        "MESSAGE \"go on?\" UPDATE ok AS LOGICAL.",
        "MESSAGE \"go on?\" SET ok AS LOGICAL.",
    ] {
        assert!(found(&looped(statement)).is_empty(), "{statement}");
    }
}

#[test]
fn a_read_or_an_assignment_of_the_buffer_after_the_find_does_not_end_the_loop() {
    // OpenEdge 12.8.9: `tt.s = "q"` gave error 142 and `MESSAGE tt.a` gave
    // error 91 on each pass, and the loop ran past the cap of 50 passes. The
    // finding speaks about the `FIND` only.
    for statement in ["tt.a = 5.", "MESSAGE tt.a."] {
        let body =
            format!("REPEAT PRESELECT EACH tt:\n  FIND NEXT tt NO-ERROR.\n  {statement}\nEND.");
        assert_eq!(found(&body), [2], "{statement}");
    }
}
