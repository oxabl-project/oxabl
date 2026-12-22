//! `condition-always-false` (DB010).

use oxabl_lint::condition_false::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, check_with_recovered, labels, lines};

/// A method with a buffer of its own that found a record.
const HEAD: &str = "\
CLASS Flow:
    METHOD PUBLIC VOID work(n AS INTEGER):
        DEFINE BUFFER bLine FOR OrderLine.
        FIND FIRST bLine NO-LOCK NO-ERROR.
";

fn program(body: &str) -> String {
    format!("{HEAD}{body}\n    END METHOD.\nEND CLASS.\n")
}

/// The lines of the findings, counted from the first line of `body`.
fn found_in(source: &str, body_starts: usize) -> Vec<usize> {
    lines(source, &check_with(run, ACCESS_SCHEMA, source))
        .into_iter()
        .map(|line| line - body_starts)
        .collect()
}

fn found(body: &str) -> Vec<usize> {
    found_in(&program(body), HEAD.lines().count())
}

#[test]
fn available_after_release_is_reported_with_the_release() {
    let src = program("        RELEASE bLine.\n        IF AVAILABLE bLine THEN MESSAGE n.");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`bLine` was released, so AVAILABLE is always false"
    );
    assert_eq!(labels(&src, &diags[0]), [(5, "released here".to_string())]);
}

#[test]
fn the_label_is_not_on_a_release_that_can_keep_the_record() {
    let src = program(
        "        RELEASE bLine.\n        IF n > 0 THEN DO:\n            \
         RELEASE bLine NO-ERROR.\n            RETURN.\n        END.\n        \
         IF AVAILABLE bLine THEN MESSAGE n.",
    );
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(labels(&src, &diags[0]), [(5, "released here".to_string())]);
}

#[test]
fn a_literal_false_is_reported() {
    for condition in [
        "FALSE",
        "NO",
        "(FALSE)",
        "n > 0 AND FALSE",
        "FALSE AND n > 0",
        "FALSE OR NO",
        "NOT TRUE",
        "n > 0 AND (FALSE OR FALSE)",
        "AVAILABLE bLine AND FALSE",
    ] {
        let src = program(&format!("        IF {condition} THEN MESSAGE n."));
        let diags = check_with(run, ACCESS_SCHEMA, &src);
        assert_eq!(diags.len(), 1, "{condition}: {diags:?}");
        assert_eq!(
            diags[0].message, "this condition is always false",
            "{condition}"
        );
    }
}

#[test]
fn a_loop_condition_is_read_as_well() {
    assert_eq!(
        found("        DO WHILE FALSE:\n            MESSAGE n.\n        END."),
        [1]
    );
    assert_eq!(
        found(
            "        RELEASE bLine.\n        DO WHILE AVAILABLE bLine:\n            \
             FIND NEXT bLine NO-LOCK NO-ERROR.\n        END."
        ),
        Vec::<usize>::new(),
        "the body finds a record, so a second test can be true"
    );
    assert_eq!(
        found(
            "        RELEASE bLine.\n        DO WHILE AVAILABLE bLine:\n            \
             MESSAGE n.\n        END."
        ),
        [2]
    );
}

#[test]
fn a_condition_that_something_else_decides_is_silent() {
    for condition in [
        "TRUE",
        "n > 0",
        "n > 0 OR FALSE",
        "n > 0 OR TRUE",
        "NOT FALSE",
        "n = 1 AND TRUE",
    ] {
        assert_eq!(
            found(&format!("        IF {condition} THEN MESSAGE n.")),
            Vec::<usize>::new(),
            "{condition}"
        );
    }
    for condition in ["NOT AVAILABLE bLine", "AVAILABLE bLine OR n > 0"] {
        assert_eq!(
            found(&format!(
                "        RELEASE bLine.\n        IF {condition} THEN MESSAGE n."
            )),
            Vec::<usize>::new(),
            "{condition}"
        );
    }
}

#[test]
fn available_and_something_else_is_reported() {
    assert_eq!(
        found("        RELEASE bLine.\n        IF n > 0 AND AVAILABLE bLine THEN MESSAGE n."),
        [2]
    );
}

#[test]
fn every_path_must_release() {
    assert_eq!(
        found(
            "        IF n > 0 THEN RELEASE bLine.\n        \
             IF AVAILABLE bLine THEN MESSAGE n."
        ),
        Vec::<usize>::new()
    );
    assert_eq!(
        found(
            "        IF n > 0 THEN RELEASE bLine.\n        ELSE RELEASE bLine.\n        \
             IF AVAILABLE bLine THEN MESSAGE n."
        ),
        [3]
    );
    assert_eq!(
        found(
            "        DO n = 1 TO 3:\n            IF AVAILABLE bLine THEN MESSAGE n.\n            \
             RELEASE bLine.\n        END."
        ),
        Vec::<usize>::new(),
        "the first pass holds the record"
    );
}

#[test]
fn a_release_that_can_keep_the_record_is_silent() {
    for release in ["RELEASE bLine NO-ERROR.", "DELETE bLine."] {
        assert_eq!(
            found(&format!(
                "        {release}\n        IF AVAILABLE bLine THEN MESSAGE n."
            )),
            Vec::<usize>::new(),
            "{release}"
        );
    }
    assert_eq!(
        found(
            "        IF n > 0 THEN RELEASE bLine.\n        ELSE RELEASE bLine NO-ERROR.\n        \
             IF AVAILABLE bLine THEN MESSAGE n."
        ),
        Vec::<usize>::new()
    );
    // What an undo does to a released buffer is not confirmed.
    assert_eq!(
        found(
            "        DO TRANSACTION ON ERROR UNDO, THROW:\n            RELEASE bLine.\n            UNDO, LEAVE.\n        \
             END.\n        IF AVAILABLE bLine THEN MESSAGE n."
        ),
        Vec::<usize>::new()
    );
    assert_eq!(
        found(
            "        DO ON ERROR UNDO, LEAVE:\n            RELEASE bLine.\n        END.\n        \
             IF AVAILABLE bLine THEN MESSAGE n."
        ),
        Vec::<usize>::new(),
        "a failed RELEASE leaves the block with the record"
    );
}

#[test]
fn a_statement_that_names_the_buffer_again_ends_the_release() {
    for between in [
        "FIND LAST bLine NO-LOCK NO-ERROR.",
        "CREATE bLine.",
        "RUN fill.p (BUFFER bLine).",
        "THIS-OBJECT:fill(BUFFER bLine).",
        "bLine.LineNum = 1.",
        "MESSAGE bLine.LineNum.",
        "UNDO, LEAVE.",
    ] {
        assert_eq!(
            found(&format!(
                "        RELEASE bLine.\n        {between}\n        \
                 IF AVAILABLE bLine THEN MESSAGE n."
            )),
            Vec::<usize>::new(),
            "{between}"
        );
    }
}

#[test]
fn a_call_cannot_move_a_buffer_of_the_method() {
    for between in [
        "RUN other.p.",
        "THIS-OBJECT:other().",
        "WAIT-FOR CLOSE OF THIS-PROCEDURE.",
    ] {
        assert_eq!(
            found(&format!(
                "        RELEASE bLine.\n        {between}\n        \
                 IF AVAILABLE bLine THEN MESSAGE n."
            )),
            [3],
            "{between}"
        );
    }
}

#[test]
fn a_call_can_move_a_buffer_of_the_class() {
    let head = "CLASS Flow:\n    METHOD PUBLIC VOID work(h AS HANDLE):\n";
    let case = |between: &str| {
        let src = format!(
            "{head}        RELEASE OrderLine.\n        {between}\n        \
             IF AVAILABLE OrderLine THEN MESSAGE 1.\n    END METHOD.\n    \
             METHOD PUBLIC VOID other():\n        FIND FIRST OrderLine NO-LOCK.\n    \
             END METHOD.\nEND CLASS.\n"
        );
        found_in(&src, head.lines().count())
    };
    assert_eq!(case("MESSAGE 2."), [3]);
    for between in [
        "other().",
        "THIS-OBJECT:other().",
        "RUN other.p.",
        "SUPER().",
        "h:QUERY-OPEN().",
        "DYNAMIC-FUNCTION(\"other\").",
        "APPLY \"CHOOSE\" TO h.",
        "PROCESS EVENTS.",
        "UPDATE h.",
    ] {
        assert_eq!(case(between), Vec::<usize>::new(), "{between}");
    }
}

#[test]
fn an_internal_procedure_shares_the_buffers_of_its_file() {
    let shared = "\
DEFINE BUFFER bLine FOR OrderLine.
RELEASE bLine.
RUN load.
IF AVAILABLE bLine THEN MESSAGE 1.
PROCEDURE load:
    FIND FIRST bLine NO-LOCK.
END PROCEDURE.
";
    assert_eq!(check_with(run, ACCESS_SCHEMA, shared), []);
    let own = "\
PROCEDURE work:
    DEFINE BUFFER bLine FOR OrderLine.
    RELEASE bLine.
    RUN other.p.
    IF AVAILABLE bLine THEN MESSAGE 1.
END PROCEDURE.
";
    assert_eq!(found_in(own, 0), [5]);
}

#[test]
fn a_buffer_that_a_query_or_a_handle_moves_is_silent() {
    for definition in [
        "DEFINE QUERY q FOR bLine.",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER bLine:HANDLE.",
        "DEFINE DATA-SOURCE src FOR bLine.",
        "ON \"ready\" ANYWHERE DO:\n    FIND FIRST bLine NO-LOCK.\nEND.",
    ] {
        let src = format!(
            "DEFINE BUFFER bLine FOR OrderLine.\n{definition}\nRELEASE bLine.\n\
             IF AVAILABLE bLine THEN MESSAGE 1.\n"
        );
        assert_eq!(check_with(run, ACCESS_SCHEMA, &src), [], "{definition}");
    }
}

#[test]
fn an_unjudged_file_keeps_the_literal_finding_only() {
    let body = "        RELEASE bLine.\n        IF AVAILABLE bLine THEN MESSAGE n.";
    assert_eq!(check_with(run, ACCESS_SCHEMA, &program(body)).len(), 1);
    let recovered = program(&format!("{body}\n        n = ."));
    assert_eq!(check_with_recovered(run, ACCESS_SCHEMA, &recovered), []);
    let lost = program(&format!("@{body}"));
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, &lost), []);
}

#[test]
fn a_reference_that_gave_no_text_is_silent() {
    // The preprocessor leaves nothing for a name with no value.
    let lost = program("        IF FALSE @ THEN MESSAGE n.");
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, &lost), []);
}
