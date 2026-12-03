//! A name after `EXCEPT` in a `DISPLAY` must be a field of the displayed
//! record. OpenEdge 12.8.9 refuses `DISPLAY lobt EXCEPT lobt.nosuch.` and
//! `DISPLAY lobt EXCEPT nosuch.` with error 442 ("Field nosuch does not exist
//! in table lobt"), and compiles the forms that name a real field, also before
//! `NO-ERROR` and `IN WINDOW`.
//!
//! The bare form is judged only when the semantic pass found the record. With
//! no record it stays silent: no finding is better than a guess.

use crate::support::{LOB_DF, finding_lines, rule_findings};
use oxabl_common::Diagnostic;
use oxabl_lint::unknown_table_or_field;

fn findings(source: &str) -> Vec<Diagnostic> {
    rule_findings(unknown_table_or_field::run, source, Some(LOB_DF))
}

fn messages(source: &str) -> Vec<String> {
    findings(source).into_iter().map(|d| d.message).collect()
}

fn assert_silent(source: &str) {
    let diags = findings(source);
    assert!(diags.is_empty(), "{source}\n{diags:?}");
}

#[test]
fn a_qualified_entry_that_is_not_a_field_is_reported() {
    let source = "DISPLAY lobt EXCEPT lobt.nosuch.\n";
    let diags = findings(source);
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let span = diags[0].span.span;
    assert_eq!(&source[span.start as usize..span.end as usize], "nosuch");
}

#[test]
fn a_bare_entry_that_is_not_a_field_is_reported() {
    let source = "DISPLAY lobt EXCEPT nosuch.\n";
    let diags = findings(source);
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let span = diags[0].span.span;
    assert_eq!(&source[span.start as usize..span.end as usize], "nosuch");
}

#[test]
fn only_the_entries_that_are_not_fields_are_reported() {
    let source = "DISPLAY lobt EXCEPT cl nosuch lobt.b lobt.ghost arr[2].\n";
    assert_eq!(
        messages(source),
        ["unknown field `nosuch`", "unknown field `ghost`"]
    );
    let source = "DISPLAY lobt EXCEPT nosuch[1].\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
}

#[test]
fn an_entry_before_a_clause_is_judged() {
    for tail in [
        "NO-ERROR",
        "IN WINDOW CURRENT-WINDOW",
        "WITH FRAME f1",
        "FRAME f2",
    ] {
        let source = format!("DISPLAY lobt EXCEPT cl nosuch {tail}.\n");
        assert_eq!(messages(&source), ["unknown field `nosuch`"], "{source}");
        let source = format!("DISPLAY lobt EXCEPT lobt.cl lobt.nosuch {tail}.\n");
        assert_eq!(messages(&source), ["unknown field `nosuch`"], "{source}");
    }
}

#[test]
fn an_entry_of_a_buffer_is_judged_against_its_table() {
    let source = "DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT b2.nosuch.\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let source = "DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT nosuch.\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
}

/// The forms OpenEdge 12.8.9 compiles stay silent.
#[test]
fn the_forms_that_compile_are_silent() {
    for source in [
        "DISPLAY lobt EXCEPT cl b NO-ERROR.\n",
        "DISPLAY lobt EXCEPT cl b IN WINDOW CURRENT-WINDOW.\n",
        "DISPLAY lobt EXCEPT lobt.cl lobt.b NO-ERROR.\n",
        "DISPLAY lobt EXCEPT lobt.cl lobt.b.\n",
        "DISPLAY lobt EXCEPT arr[2] lobt.arr[1].\n",
        "DISPLAY lobt NO-ERROR.\n",
    ] {
        assert_silent(source);
    }
}

/// No displayed record, no judgement of a bare name.
#[test]
fn a_bare_entry_with_no_resolved_record_is_silent() {
    for source in [
        "DISPLAY \"x\" EXCEPT nosuch.\n",
        "DISPLAY ghost EXCEPT nosuch.\n",
        "DEFINE VARIABLE v AS CHARACTER NO-UNDO.\nDISPLAY v EXCEPT nosuch.\n",
    ] {
        assert_silent(source);
    }
}

#[test]
fn a_temp_table_record_is_not_judged() {
    assert_silent(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS CHARACTER.\nDISPLAY tt EXCEPT nosuch tt.ghost.\n",
    );
}

#[test]
fn with_no_schema_the_rule_stays_silent() {
    let diags = rule_findings(
        unknown_table_or_field::run,
        "DISPLAY lobt EXCEPT nosuch lobt.ghost.\n",
        None,
    );
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn the_finding_is_on_its_own_line() {
    let source = "DISPLAY lobt EXCEPT cl.\nDISPLAY lobt EXCEPT nosuch.\n";
    assert_eq!(finding_lines(source, &findings(source)), [2]);
}
