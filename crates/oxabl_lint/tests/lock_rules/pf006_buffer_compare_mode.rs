//! `buffer-compare-mode` (PF006).
//!
//! OpenEdge 12.8.9 confirmed, for two records that differ only in `k`:
//! `BUFFER-COMPARE(BUFFER t2:HANDLE, "k")` returns NO and writes message 20921;
//! `"foo"` and `" "` in the mode place write message 20921; `"case-sensitive"`,
//! `"CASE-SENSITIVE"`, `"binary"`, `"Binary"`, `?` and `""` before `"k"` return
//! YES with no message. The forms hold for a `BUFFER name` and for a `HANDLE`
//! variable.

use oxabl_lint::buffer_compare_mode::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "DEFINE TEMP-TABLE t1 NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.\n\
         DEFINE TEMP-TABLE t2 NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.\n\
         DEFINE VARIABLE h1 AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE h2 AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE r AS LOGICAL NO-UNDO.\n\
         DEFINE VARIABLE m AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE x AS Some.Thing NO-UNDO.\n\
         {body}\n"
    )
}

/// The text of each finding span, in order.
fn found(body: &str) -> Vec<String> {
    let source = program(body);
    check(run, &source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn the_except_list_in_the_place_of_the_mode_is_reported_on_it() {
    let source = program("r = BUFFER t1:BUFFER-COMPARE(BUFFER t2:HANDLE, \"k\").");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`\"k\"` is no mode of BUFFER-COMPARE: it stands where the mode goes"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "\"k\""
    );
}

#[test]
fn every_confirmed_form_is_reported() {
    for (body, text) in [
        (
            "r = BUFFER t1:BUFFER-COMPARE(BUFFER t2:HANDLE, \"k\").",
            "\"k\"",
        ),
        (
            "r = BUFFER t1:BUFFER-COMPARE(BUFFER t2:HANDLE, \"foo\").",
            "\"foo\"",
        ),
        (
            "r = BUFFER t1:BUFFER-COMPARE(BUFFER t2:HANDLE, \" \").",
            "\" \"",
        ),
        ("r = h1:BUFFER-COMPARE(h2, \"k\").", "\"k\""),
        ("r = h1:BUFFER-COMPARE(h2, \"k,v\").", "\"k,v\""),
        ("r = h1:buffer-compare(h2, \"k\") NO-ERROR.", "\"k\""),
    ] {
        assert_eq!(found(body), [text], "{body}");
    }
}

#[test]
fn a_mode_or_a_form_that_is_not_judged_is_silent() {
    assert_eq!(found("r = h1:BUFFER-COMPARE(h2, \"k\").").len(), 1);
    for body in [
        "r = h1:BUFFER-COMPARE(h2, \"case-sensitive\", \"k\").",
        "r = h1:BUFFER-COMPARE(h2, \"CASE-SENSITIVE\", \"k\").",
        "r = h1:BUFFER-COMPARE(h2, \"binary\", \"k\").",
        "r = h1:BUFFER-COMPARE(h2, \"Binary\", \"k\").",
        "r = h1:BUFFER-COMPARE(h2, ?, \"k\").",
        "r = h1:BUFFER-COMPARE(h2, \"\", \"k\").",
        "r = h1:BUFFER-COMPARE(h2).",
        // A mode that the program computes.
        "r = h1:BUFFER-COMPARE(h2, m, \"k\").",
        // Another type of receiver.
        "r = x:BUFFER-COMPARE(h2, \"k\").",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
}
