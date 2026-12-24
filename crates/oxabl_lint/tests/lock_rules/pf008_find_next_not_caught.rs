//! `find-next-not-caught` (PF008).
//!
//! OpenEdge 12.8.9 ran each case in a procedure after `FIND LAST tt`, in
//! `DO ON ERROR UNDO, THROW: ... CATCH e AS Progress.Lang.Error: ... END
//! CATCH. END.`: `FIND NEXT tt` and `FIND PREV tt` run neither the `CATCH` nor
//! the statements after them, and the procedure ends silently, also in a
//! `DO TRANSACTION`, in `DO i = 1 TO 3`, in a nested `DO` with the `CATCH` in
//! the outer one, and at procedure level with the `CATCH` of the procedure.
//! `FIND FIRST tt WHERE k = 99` and `FIND tt WHERE k = 99` run the `CATCH`.
//! A `REPEAT` in the `DO` ends normally and so does a `FOR EACH` that holds a
//! `FIND NEXT` of another buffer. `FIND NEXT tt NO-ERROR` leaves `tt`
//! unavailable. `ON ENDKEY UNDO, LEAVE` runs the statement after the block;
//! `ON ENDKEY UNDO, RETURN` returns. `ON ENDKEY UNDO, THROW` is refused with
//! error 14131.

use oxabl_lint::find_next_not_caught::run;

use super::{check, labels};

const CATCH: &str = "CATCH e AS Progress.Lang.Error:\n      MESSAGE \"caught\".\n    END CATCH.";

fn procedure(body: &str) -> String {
    format!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n\
         DEFINE BUFFER b2 FOR tt.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         PROCEDURE p:\n{body}\nEND PROCEDURE.\n"
    )
}

/// The text of each finding span, in order.
fn found(source: &str) -> Vec<String> {
    check(run, source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

fn in_do(statement: &str) -> String {
    procedure(&format!(
        "  DO ON ERROR UNDO, THROW:\n    {statement}\n    {CATCH}\n  END.\n  MESSAGE \"after\"."
    ))
}

#[test]
fn a_find_next_in_a_do_with_a_catch_is_reported_with_the_catch() {
    let source = in_do("FIND NEXT tt.");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "at the end of the records this FIND raises ENDKEY, which no CATCH sees: the routine ends silently"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "FIND NEXT tt"
    );
    assert_eq!(
        labels(&source, &diags[0]),
        [(7, "this CATCH takes errors, not ENDKEY".to_string())]
    );
}

#[test]
fn every_confirmed_place_is_reported() {
    let sources = [
        in_do("FIND NEXT tt."),
        in_do("FIND PREV tt."),
        in_do("find next tt."),
        procedure(&format!(
            "  DO TRANSACTION ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        )),
        procedure(&format!(
            "  DO i = 1 TO 3 ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        )),
        procedure(&format!(
            "  DO ON ERROR UNDO, THROW:\n    DO ON ERROR UNDO, THROW:\n      FIND NEXT tt.\n    END.\n    {CATCH}\n  END."
        )),
        procedure(&format!("  FIND NEXT tt.\n  {CATCH}")),
        procedure(&format!(
            "  DO ON ERROR UNDO, THROW:\n    IF i = 0 THEN FIND NEXT tt.\n    {CATCH}\n  END."
        )),
    ];
    for source in &sources {
        assert_eq!(found(source).len(), 1, "{source}");
    }
}

#[test]
fn a_find_that_ends_a_loop_or_raises_error_or_is_covered_is_silent() {
    assert_eq!(found(&in_do("FIND NEXT tt.")).len(), 1);
    for source in [
        // ERROR, caught.
        in_do("FIND FIRST tt WHERE tt.k = 99."),
        in_do("FIND LAST tt WHERE tt.k = 99."),
        in_do("FIND tt WHERE tt.k = 99."),
        in_do("FIND CURRENT tt."),
        // NO-ERROR leaves the record unavailable.
        in_do("FIND NEXT tt NO-ERROR."),
        in_do("FIND PREV tt NO-ERROR."),
        // The end of the records ends the loop.
        procedure(&format!(
            "  DO ON ERROR UNDO, THROW:\n    REPEAT:\n      FIND NEXT tt.\n    END.\n    {CATCH}\n  END."
        )),
        procedure(&format!(
            "  DO ON ERROR UNDO, THROW:\n    FOR EACH tt:\n      FIND NEXT b2.\n    END.\n    {CATCH}\n  END."
        )),
        procedure(&format!(
            "  REPEAT ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        )),
        // An ON ENDKEY phrase covers it.
        procedure(&format!(
            "  DO ON ENDKEY UNDO, LEAVE ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        )),
        procedure(&format!(
            "  DO ON ENDKEY UNDO, RETURN ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        )),
        // No CATCH in the routine.
        procedure("  DO ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n  END."),
        procedure("  FIND NEXT tt."),
        // A handler is another matter.
        procedure(
            "  DO ON ERROR UNDO, THROW:\n    FIND tt WHERE tt.k = 99.\n    CATCH e AS Progress.Lang.Error:\n      FIND NEXT tt.\n    END CATCH.\n  END.",
        ),
    ] {
        assert_eq!(found(&source), Vec::<String>::new(), "{source}");
    }
}

#[test]
fn a_catch_of_another_routine_does_not_count() {
    let source = format!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n\
         PROCEDURE a:\n  FIND NEXT tt.\nEND PROCEDURE.\n\
         PROCEDURE b:\n  DO ON ERROR UNDO, THROW:\n    FIND tt WHERE tt.k = 1.\n    {CATCH}\n  END.\nEND PROCEDURE.\n"
    );
    assert_eq!(found(&source), Vec::<String>::new());
}

#[test]
fn the_catch_of_the_main_block_does_not_count_in_a_procedure() {
    let source = format!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\n\
         PROCEDURE a:\n  FIND NEXT tt.\nEND PROCEDURE.\n\
         {CATCH}\n"
    );
    assert_eq!(found(&source), Vec::<String>::new());
    // The main block with the same FIND is reported.
    let source =
        format!("DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\nFIND NEXT tt.\n{CATCH}\n");
    assert_eq!(found(&source), ["FIND NEXT tt"]);
}

#[test]
fn a_method_of_a_class_is_a_routine() {
    let source = format!(
        "CLASS C:\n  METHOD PUBLIC VOID m():\n    DO ON ERROR UNDO, THROW:\n      FIND NEXT tt.\n      {CATCH}\n    END.\n  END METHOD.\nEND CLASS.\n"
    );
    assert_eq!(found(&source), ["FIND NEXT tt"]);
}

#[test]
fn a_trigger_is_a_block_of_its_own_with_no_catch_around_it() {
    // The control: the same `FIND NEXT` in the routine, with its `CATCH`.
    assert_eq!(found(&in_do("FIND NEXT tt.")).len(), 1);
    let trigger = procedure(&format!(
        "  ON CHOOSE OF b DO:\n    FIND NEXT tt.\n  END.\n  {CATCH}"
    ));
    assert_eq!(found(&trigger), Vec::<String>::new(), "{trigger}");
    let bare = procedure(&format!("  ON CHOOSE OF b FIND NEXT tt.\n  {CATCH}"));
    assert_eq!(found(&bare), Vec::<String>::new(), "{bare}");
    // A trigger with a block and a `CATCH` of its own is judged by them.
    let own = procedure(&format!(
        "  ON CHOOSE OF b DO ON ERROR UNDO, THROW:\n    FIND NEXT tt.\n    {CATCH}\n  END."
    ));
    assert_eq!(found(&own).len(), 1, "{own}");
}

#[test]
fn a_comment_in_the_header_does_not_hide_the_endkey_phrase() {
    let covered = |header: &str| {
        procedure(&format!(
            "  DO {header}:\n    FIND NEXT tt.\n    {CATCH}\n  END."
        ))
    };
    // The control: no `ENDKEY` phrase, and the finding.
    assert_eq!(
        found(&covered("ON ERROR UNDO, THROW")).len(),
        1,
        "the control reports"
    );
    for header in [
        "ON ERROR UNDO, THROW ON ENDKEY UNDO, LEAVE",
        "ON ERROR UNDO, THROW ON /* keys */ ENDKEY UNDO, LEAVE",
        "ON ERROR UNDO, THROW ON // keys\n ENDKEY UNDO, LEAVE",
    ] {
        assert_eq!(found(&covered(header)), Vec::<String>::new(), "{header}");
    }
}
