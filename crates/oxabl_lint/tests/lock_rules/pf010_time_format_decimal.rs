//! `time-format-decimal` (PF010).
//!
//! OpenEdge 12.8.9 confirmed, with `NO-ERROR` and the number of the first
//! message: error 148 and a blank result for a `DECIMAL` variable of 3661 with
//! `"HH:MM:SS"`, `"HH:MM"`, `"HH:MM AM"`, `"hh:mm:ss"` and `"HH:MM:SS.SSS"`; for
//! `i / 1` and `i / 2` with an `INTEGER` `i`; for `i + 0.5`; for the literal
//! decimal; for `m / 1000` and `MTIME(dt) / 1000`. No error, and `01:01:01`: for
//! an `INTEGER`, an `INT64`, the literal `3661`, `i * 2`, `i MODULO 86400`,
//! `INTEGER(d)`, `INTEGER(TRUNCATE(d, 0))`, `INTEGER(i / 1)` and `TIME`.

use oxabl_lint::time_format_decimal::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "DEFINE VARIABLE d AS DECIMAL NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE n AS INT64 NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE f AS CHARACTER NO-UNDO.\n\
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
fn a_decimal_with_a_time_format_is_reported_on_the_value() {
    let source = program("c = STRING(d, \"HH:MM:SS\").");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, oxabl_common::Severity::Error);
    assert_eq!(
        diags[0].message,
        "a DECIMAL with the format `HH:MM:SS` raises error 148 and gives a blank"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "d"
    );
}

#[test]
fn every_confirmed_format_and_decimal_is_reported() {
    for (body, value) in [
        ("c = STRING(d, \"HH:MM:SS\").", "d"),
        ("c = STRING(d, \"HH:MM\").", "d"),
        ("c = STRING(d, \"HH:MM AM\").", "d"),
        ("c = STRING(d, \"hh:mm:ss\").", "d"),
        ("c = STRING(d, \"HH:MM:SS.SSS\").", "d"),
        ("c = STRING(i / 1, \"HH:MM:SS\").", "i / 1"),
        ("c = STRING(i / 2, \"HH:MM:SS\").", "i / 2"),
        ("c = STRING(i + 0.5, \"HH:MM:SS\").", "i + 0.5"),
        ("c = STRING(3661.0, \"HH:MM:SS\").", "3661.0"),
    ] {
        assert_eq!(found(body), [value], "{body}");
    }
}

#[test]
fn an_integer_a_conversion_or_another_format_is_silent() {
    assert_eq!(found("c = STRING(d, \"HH:MM:SS\").").len(), 1);
    for body in [
        "c = STRING(i, \"HH:MM:SS\").",
        "c = STRING(n, \"HH:MM:SS\").",
        "c = STRING(3661, \"HH:MM:SS\").",
        "c = STRING(i * 2, \"HH:MM:SS\").",
        "c = STRING(i MODULO 86400, \"HH:MM:SS\").",
        "c = STRING(INTEGER(d), \"HH:MM:SS\").",
        "c = STRING(INTEGER(TRUNCATE(d, 0)), \"HH:MM:SS\").",
        "c = STRING(INTEGER(i / 1), \"HH:MM:SS\").",
        "c = STRING(TIME, \"HH:MM:SS\").",
        // A format that is no time format, or that the program computes.
        "c = STRING(d, \"999\").",
        "c = STRING(d, f).",
        "c = STRING(d).",
        // Another function with the same kind of arguments.
        "c = format-time(d, \"HH:MM:SS\").",
        // The type of a call that the model does not give.
        "c = STRING(TRUNCATE(d, 0), \"HH:MM:SS\").",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
}
