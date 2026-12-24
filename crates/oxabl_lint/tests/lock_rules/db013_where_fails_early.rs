//! `where-fails-early` (DB013).
//!
//! Each reported row ran on OpenEdge 12.8.9 (see the module docs of the rule):
//! the statement raised the error that the finding names, with `c` = "abc",
//! `n` = 0, an unknown object `o` and one record in `tt` (and with none).

use oxabl_lint::where_fails_early::run;

use super::{check, check_lost_include, check_with_recovered, help, labels, lines};

const HEAD: &str = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER FIELD s AS CHARACTER FIELD d AS DATE
    FIELD lg AS LOGICAL FIELD h AS HANDLE FIELD h2 AS HANDLE.
DEFINE TEMP-TABLE uu NO-UNDO FIELD a AS INTEGER.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
DEFINE VARIABLE i AS INTEGER NO-UNDO.
DEFINE VARIABLE d AS CHARACTER NO-UNDO.
DEFINE VARIABLE ex AS INTEGER EXTENT 3 NO-UNDO.
DEFINE VARIABLE hv AS HANDLE NO-UNDO.
DEFINE VARIABLE dec AS DECIMAL NO-UNDO.
DEFINE VARIABLE lf AS LOGICAL NO-UNDO.
DEFINE VARIABLE o AS Progress.Json.ObjectModel.JsonObject NO-UNDO.
";

/// The findings of `body` after the declarations, as (line, message).
fn found(body: &str) -> Vec<(usize, String)> {
    let src = format!("{HEAD}{body}\n");
    let skip = HEAD.lines().count();
    let diags = check(run, &src);
    lines(&src, &diags)
        .into_iter()
        .zip(diags)
        .map(|(line, d)| (line - skip, d.message))
        .collect()
}

fn lines_of(body: &str) -> Vec<usize> {
    found(body).into_iter().map(|f| f.0).collect()
}

#[test]
fn a_conversion_behind_a_test_of_the_same_variable_is_reported() {
    // Error 76 with `c` = "abc", with one row and with none.
    for call in ["INTEGER(c)", "INT(c)", "INT64(c)", "DECIMAL(c)", "DEC(c)"] {
        for op in ["OR", "AND"] {
            let body = format!("FOR EACH tt WHERE c = \"abc\" {op} tt.a = {call}:\nEND.");
            assert_eq!(lines_of(&body), [1], "{body}");
        }
    }
}

#[test]
fn each_record_phrase_of_an_open_query_is_read() {
    // Each raised at the OPEN QUERY, the second phrase also when the first one
    // finds no record. The plain test opened the query.
    const QUERIES: &str = "DEFINE QUERY q FOR tt.\nDEFINE QUERY q2 FOR tt, uu.\n";
    for (query, count) in [
        ("q FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(c)", 1),
        ("q FOR EACH tt WHERE c = \"abc\" OR tt.lg = LOGICAL(c)", 1),
        ("q FOR EACH tt WHERE n > 3 OR tt.s = ENTRY(n, \"a,b\")", 1),
        ("q FOR EACH tt WHERE n = 0 OR tt.a = ex[n]", 1),
        (
            "q2 FOR EACH tt WHERE tt.a = 99, EACH uu WHERE c = \"abc\" OR uu.a = INTEGER(c)",
            1,
        ),
        ("q FOR EACH tt WHERE c = \"abc\" OR tt.a = 1", 0),
    ] {
        let body = format!("{QUERIES}OPEN QUERY {query}.");
        assert_eq!(lines_of(&body), vec![3; count], "{body}");
    }
}

#[test]
fn the_message_names_the_call_the_test_and_the_error() {
    let src = format!("{HEAD}FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(c):\nEND.\n");
    let diags = check(run, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`INTEGER(c)` is computed once, before the search, whatever the test of `c` before it \
         says: it raises error 76 when the text is not a number"
    );
    assert_eq!(
        help(&diags[0]),
        "Compute the value before the query, or test `c` in the block with `IF`."
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(13, "`c` is tested here".to_string())]
    );
    let at = diags[0].span.span;
    assert_eq!(&src[at.start as usize..at.end as usize], "INTEGER(c)");
}

#[test]
fn the_other_raising_calls_are_reported() {
    for (body, what) in [
        (
            "FOR EACH tt WHERE c = \"abc\" OR tt.lg = LOGICAL(c):\nEND.",
            "87",
        ),
        (
            "FOR EACH tt WHERE c = \"\" OR tt.lg = LOGICAL(c):\nEND.",
            "87",
        ),
        (
            "FOR EACH tt WHERE n > 3 OR STRING(tt.a) = ENTRY(n, \"a,b\"):\nEND.",
            "560",
        ),
        (
            "FOR EACH tt WHERE c = \"\" OR STRING(tt.a) = ENTRY(2, c):\nEND.",
            "560",
        ),
        ("FOR EACH tt WHERE n = 0 OR tt.a = ex[n]:\nEND.", "26"),
        (
            "FOR EACH tt WHERE NOT VALID-OBJECT(o) OR tt.a = o:GetInteger(\"x\"):\nEND.",
            "3135",
        ),
        (
            "FOR EACH tt WHERE VALID-OBJECT(o) AND tt.a = o:GetInteger(\"x\"):\nEND.",
            "3135",
        ),
        (
            "FOR EACH tt WHERE VALID-HANDLE(tt.h) AND tt.h:PRIVATE-DATA = \"x\":\nEND.",
            "3135",
        ),
    ] {
        let found = found(body);
        assert_eq!(found.len(), 1, "{body}");
        assert!(
            found[0].1.contains(&format!("raises error {what} ")),
            "{body}: {found:?}"
        );
    }
}

#[test]
fn every_statement_that_searches_with_a_where_is_read() {
    // `FOR FIRST`, `FOR EACH ... NO-LOCK` and `FIND` raised the same way; the
    // `FIND ... NO-ERROR` found nothing and set the error status.
    for body in [
        "FOR FIRST tt WHERE c = \"abc\" OR tt.a = INTEGER(c):\nEND.",
        "FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(c) NO-LOCK:\nEND.",
        "FIND FIRST tt WHERE c = \"abc\" OR tt.a = INTEGER(c) NO-ERROR.",
    ] {
        assert_eq!(lines_of(body), [1], "{body}");
    }
}

#[test]
fn the_call_may_be_nested_in_the_term() {
    // Each of these raised error 76: the call reads no field, so it is
    // computed before the search wherever it stands in the term.
    for term in [
        "tt.a = INTEGER(c) + 1",
        "tt.s = c + STRING(INTEGER(c))",
        "INTEGER(c) * tt.a = 5",
        "SUBSTRING(tt.s, 1, INTEGER(c)) = \"x\"",
        "(tt.a = INTEGER(c))",
    ] {
        let body = format!("FOR EACH tt WHERE c = \"abc\" OR {term}:\nEND.");
        assert_eq!(lines_of(&body), [1], "{term}");
    }
    // `AND` binds tighter than `OR`: the test and the call are on one `AND`.
    assert_eq!(
        lines_of("FOR EACH tt WHERE tt.a = 1 OR c = \"x\" AND tt.a = INTEGER(c):\nEND."),
        [1]
    );
    assert_eq!(
        lines_of("FOR EACH tt WHERE tt.a = 1 AND (c = \"x\" OR tt.a = INTEGER(c)):\nEND."),
        [1]
    );
}

#[test]
fn one_call_gets_one_finding_however_many_tests_stand_before_it() {
    let body = "FOR EACH tt WHERE c = \"x\" OR c = \"y\" OR tt.a = INTEGER(c):\nEND.";
    assert_eq!(lines_of(body), [1]);
}

#[test]
fn a_call_under_two_pairs_gets_one_finding() {
    let body = "FOR EACH tt WHERE c = \"x\" OR (c = \"y\" OR tt.a = INTEGER(c)):\nEND.";
    assert_eq!(lines_of(body), [1]);
}

#[test]
fn a_function_is_known_by_its_name_in_full_or_by_three_letters_at_least() {
    // `de` and `i` are names of the file's own, not `DECIMAL` and `INTEGER`.
    assert!(lines_of("FOR EACH tt WHERE c = \"x\" OR tt.a = de(c):\nEND.").is_empty());
    assert!(lines_of("FOR EACH tt WHERE c = \"x\" OR tt.a = i(c):\nEND.").is_empty());
}

#[test]
fn an_unresolved_name_in_the_call_makes_it_unjudged() {
    // `q` may be an abbreviated field: the call may read a field.
    assert!(lines_of("FOR EACH tt WHERE c = \"x\" OR tt.a = INTEGER(c + q):\nEND.").is_empty());
}

#[test]
fn a_test_of_another_handle_field_does_not_guard() {
    assert!(
        lines_of("FOR EACH tt WHERE VALID-HANDLE(tt.h2) AND tt.h:PRIVATE-DATA = \"x\":\nEND.")
            .is_empty()
    );
    assert_eq!(
        lines_of("FOR EACH tt WHERE VALID-HANDLE(tt.h2) AND tt.h2:PRIVATE-DATA = \"x\":\nEND."),
        [1]
    );
}

#[test]
fn an_unguarded_call_is_a_normal_program() {
    // `INTEGER(c)` alone in a WHERE, and with a test of another variable.
    assert!(lines_of("FOR EACH tt WHERE tt.a = INTEGER(c):\nEND.").is_empty());
    assert!(lines_of("FOR EACH tt WHERE n = 1 OR tt.a = INTEGER(c):\nEND.").is_empty());
    assert!(lines_of("FOR EACH tt WHERE tt.s = c OR tt.a = INTEGER(c):\nEND.").is_empty());
    // A left that reads a field tests the record, and guards nothing.
    assert!(
        lines_of("FOR EACH tt WHERE (c = \"x\" OR tt.a > 0) AND tt.a = INTEGER(c):\nEND.")
            .is_empty()
    );
    // The test stands on the right: nothing guards the call there, and the
    // author wrote no guard.
    assert!(lines_of("FOR EACH tt WHERE tt.a = INTEGER(c) OR c = \"abc\":\nEND.").is_empty());
    // The controls.
    assert_eq!(
        lines_of("FOR EACH tt WHERE c = \"x\" OR tt.a = INTEGER(c):\nEND."),
        [1]
    );
}

#[test]
fn a_call_that_reads_a_field_is_computed_for_each_record() {
    // `INTEGER(c + STRING(tt.a))` raised nothing.
    assert!(
        lines_of("FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(c + STRING(tt.a)):\nEND.")
            .is_empty()
    );
    assert!(lines_of("FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(tt.s):\nEND.").is_empty());
}

#[test]
fn calls_that_did_not_raise_are_silent() {
    // `INTEGER("")`, `DATE("abc")`, division by zero and a handle variable
    // raised nothing; `CAN-FIND` and an `IF` are guarded.
    for body in [
        "FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(\"\"):\nEND.",
        "FOR EACH tt WHERE c = \"abc\" OR tt.d = DATE(c):\nEND.",
        "FOR EACH tt WHERE n = 0 OR tt.a = 10 / n:\nEND.",
        "FOR EACH tt WHERE NOT VALID-HANDLE(hv) OR hv:PRIVATE-DATA = \"x\":\nEND.",
        "FOR EACH tt WHERE VALID-HANDLE(hv) AND hv:NAME = \"x\":\nEND.",
        "FOR EACH tt WHERE hv <> ? AND hv:GET-BUFFER-HANDLE(1):NAME = \"x\":\nEND.",
        "FOR EACH tt WHERE tt.a = 1 AND CAN-FIND(FIRST uu WHERE c = \"abc\" OR uu.a = INTEGER(c)):\nEND.",
        "DEFINE VARIABLE ok AS LOGICAL NO-UNDO.\nok = CAN-FIND(FIRST tt WHERE c = \"abc\" OR tt.a = INTEGER(c)).",
        "IF c = \"abc\" OR 1 = INTEGER(c) THEN MESSAGE \"x\".",
        "DO WHILE c = \"abc\" OR 1 = INTEGER(c):\nEND.",
    ] {
        assert!(lines_of(body).is_empty(), "{body}");
    }
}

#[test]
fn a_test_for_a_blank_value_does_not_guard_a_number_conversion() {
    // `INTEGER("")` and `DECIMAL("")` raised nothing, so a test for a blank
    // value keeps nothing out; `LOGICAL("")` raised error 87 and `ENTRY(2, "")`
    // error 560.
    for body in [
        "FOR EACH tt WHERE c = \"\" OR tt.a = INTEGER(c):\nEND.",
        "FOR EACH tt WHERE c <> \"\" AND tt.a = INTEGER(c):\nEND.",
        "FOR EACH tt WHERE c = ? OR tt.a = INT64(c):\nEND.",
        "FOR EACH tt WHERE \"\" = c OR tt.a = DECIMAL(c):\nEND.",
    ] {
        assert!(lines_of(body).is_empty(), "{body}");
    }
    // A test of the value as well as of blank is a guard.
    assert_eq!(
        lines_of("FOR EACH tt WHERE c = \"\" OR c = \"x\" OR tt.a = INTEGER(c):\nEND."),
        [1]
    );
    assert_eq!(
        lines_of("FOR EACH tt WHERE c = \"\" OR tt.lg = LOGICAL(c):\nEND."),
        [1]
    );
}

#[test]
fn a_handle_variable_and_an_untested_object_are_silent() {
    // A handle variable raised nothing, and a handle field is judged by the
    // test of the same field.
    assert!(lines_of("FOR EACH tt WHERE VALID-HANDLE(tt.h) AND tt.a = 1:\nEND.").is_empty());
    assert!(
        lines_of("FOR EACH tt WHERE VALID-HANDLE(hv) AND tt.h:PRIVATE-DATA = \"x\":\nEND.")
            .is_empty()
    );
    assert!(lines_of("FOR EACH tt WHERE tt.a = 1 AND o:GetInteger(\"x\") = 2:\nEND.").is_empty());
}

#[test]
fn a_name_that_is_not_a_variable_makes_the_term_unjudged() {
    // `q` is declared nowhere: it may be an abbreviated field.
    assert!(lines_of("FOR EACH tt WHERE q = \"abc\" OR tt.a = INTEGER(q):\nEND.").is_empty());
}

#[test]
fn nothing_is_reported_after_a_recovered_parse_or_a_lost_include() {
    let body = "FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(c):\nEND.\n";
    let src = format!("{HEAD}{body}");
    assert_eq!(check(run, &src).len(), 1);
    let broken = format!("{src}DEFINE .\n");
    assert!(check_with_recovered(run, super::ACCESS_SCHEMA, &broken).is_empty());
    let lost = format!("@\n{HEAD}{body}");
    assert!(check_lost_include(run, super::ACCESS_SCHEMA, &lost).is_empty());
}

#[test]
fn a_position_is_guarded_by_a_test_that_names_it_or_the_list_blank() {
    // OpenEdge 12.8.9: `i > 2 OR ... ENTRY(i, list)` raised 560 for `i` = 3 and
    // the list `a,b`; `c = "" OR ... ENTRY(2, c)` raised 560 too (blank list).
    for left in [
        "i > 2",
        "i = 0",
        "c = \"\"",
        "c <> \"\"",
        "NUM-ENTRIES(c) = 0",
        "NUM-ENTRIES(c) < i",
    ] {
        let body = format!("FOR EACH tt WHERE {left} OR tt.s = ENTRY(i, c):\nEND.");
        assert_eq!(lines_of(&body), [1], "{left}");
    }
}

#[test]
fn a_test_of_the_list_for_anything_else_does_not_guard_a_position() {
    // `DO i = 1 TO NUM-ENTRIES(c): FOR EACH tt WHERE c = "*" OR ... ENTRY(i, c)`
    // raised nothing: the position is in the list, and `c = "*"` says nothing
    // about it.
    for left in ["c = \"*\"", "c BEGINS \"a\"", "d = \"x\"", "n = 1"] {
        let body = format!("FOR EACH tt WHERE {left} OR tt.s = ENTRY(i, c):\nEND.");
        assert!(lines_of(&body).is_empty(), "{left}");
    }
}

#[test]
fn a_counter_that_ends_at_num_entries_of_the_list_is_silent() {
    // The same loop with the position named in the test: nothing raised for a
    // list of one entry or of two.
    let inside = |header: &str| {
        format!("{header}\n  FOR EACH tt WHERE i > 1 OR tt.s = ENTRY(i, c):\n  END.\nEND.")
    };
    assert!(lines_of(&inside("DO i = 1 TO NUM-ENTRIES(c):")).is_empty());
    assert!(lines_of(&inside("DO i = 2 TO NUM-ENTRIES(c):")).is_empty());
    // The controls: another end, another list, a start below 1, a step, a
    // block that is not around the statement.
    for header in [
        "DO i = 1 TO 5:",
        "DO i = 1 TO NUM-ENTRIES(d):",
        "DO i = 0 TO NUM-ENTRIES(c):",
        "DO i = 1 TO NUM-ENTRIES(c) BY 2:",
        "DO i = n TO NUM-ENTRIES(c):",
    ] {
        assert_eq!(lines_of(&inside(header)), [2], "{header}");
    }
    let after = "DO i = 1 TO NUM-ENTRIES(c):\n  n = n + 1.\nEND.\n\
                 FOR EACH tt WHERE i > 1 OR tt.s = ENTRY(i, c):\nEND.";
    assert_eq!(lines_of(after), [4]);
    // A `FIND` inside the block is silent too, and a nested block is around.
    assert!(lines_of("DO i = 1 TO NUM-ENTRIES(c):\n  DO n = 1 TO 2:\n    FIND FIRST tt WHERE i > 1 OR tt.s = ENTRY(i, c) NO-ERROR.\n  END.\nEND.").is_empty());
}

#[test]
fn a_subscript_needs_a_test_that_names_it() {
    // `n = 0 OR ... ex[n]` raised 26; a test of anything else did not guard.
    assert_eq!(
        lines_of("FOR EACH tt WHERE n = 0 OR tt.a = ex[n]:\nEND."),
        [1]
    );
    assert!(lines_of("FOR EACH tt WHERE c = \"x\" OR tt.a = ex[n]:\nEND.").is_empty());
    assert!(lines_of("FOR EACH tt WHERE i = 1 OR tt.a = ex[n]:\nEND.").is_empty());
}

#[test]
fn a_conversion_of_a_value_that_is_not_text_raises_nothing() {
    // OpenEdge 12.8.9: `INTEGER(d)` of a DECIMAL 3.7, `DECIMAL(n)` of an INTEGER
    // and `LOGICAL(lf)` of a LOGICAL raised nothing.
    for body in [
        "FOR EACH tt WHERE dec = 0 OR tt.a <= INTEGER(dec):\nEND.",
        "FOR EACH tt WHERE n = 0 OR tt.a <= DECIMAL(n):\nEND.",
        "FOR EACH tt WHERE lf = ? OR tt.lg = LOGICAL(lf):\nEND.",
    ] {
        assert!(lines_of(body).is_empty(), "{body}");
    }
    // The model gives no type to the result of a built-in function, so a
    // conversion of one is not judged.
    assert!(lines_of("FOR EACH tt WHERE c = \"abc\" OR tt.a = INTEGER(TRIM(c)):\nEND.").is_empty());
    // The controls: the same shapes over text.
    for body in [
        "FOR EACH tt WHERE c = \"x\" OR tt.a <= INTEGER(c):\nEND.",
        "FOR EACH tt WHERE c = \"x\" OR tt.a <= DECIMAL(c):\nEND.",
        "FOR EACH tt WHERE c = \"x\" OR tt.lg = LOGICAL(c):\nEND.",
    ] {
        assert_eq!(lines_of(body), [1], "{body}");
    }
}

#[test]
fn the_first_entry_of_a_blank_or_unknown_list_raises_nothing() {
    // OpenEdge 12.8.9: `ENTRY(1, c)` with a blank `c` raised nothing, and
    // `ENTRY(1, c)` and `ENTRY(2, c)` with `c = ?` raised nothing.
    for body in [
        "FOR EACH tt WHERE c = \"\" OR tt.s = ENTRY(1, c):\nEND.",
        "FOR EACH tt WHERE c <> \"\" AND tt.s = ENTRY(1, c):\nEND.",
        "FOR EACH tt WHERE NUM-ENTRIES(c) = 0 OR tt.s = ENTRY(1, c):\nEND.",
        "FOR EACH tt WHERE c = ? OR tt.s = ENTRY(1, c):\nEND.",
        "FOR EACH tt WHERE c = ? OR tt.s = ENTRY(2, c):\nEND.",
    ] {
        assert!(lines_of(body).is_empty(), "{body}");
    }
    // The controls: the second entry of a blank list raised error 560.
    for body in [
        "FOR EACH tt WHERE c = \"\" OR tt.s = ENTRY(2, c):\nEND.",
        "FOR EACH tt WHERE NUM-ENTRIES(c) = 0 OR tt.s = ENTRY(2, c):\nEND.",
    ] {
        assert_eq!(lines_of(body), [1], "{body}");
    }
}

#[test]
fn a_handle_field_is_not_said_to_be_computed_once() {
    // The call reads a field of the table: it is computed for each record, and
    // both sides of the `AND` are computed.
    let found = found("FOR EACH tt WHERE VALID-HANDLE(tt.h) AND tt.h:PRIVATE-DATA = \"x\":\nEND.");
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(
        found[0].1,
        "`tt.h:PRIVATE-DATA` is computed even when the test of `tt.h` before it fails: a \
         `WHERE` computes both sides, and it raises error 3135 when the handle is not valid"
    );
    assert!(!found[0].1.contains("once"));
}
