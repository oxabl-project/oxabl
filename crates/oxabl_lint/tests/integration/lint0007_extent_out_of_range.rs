//! `extent-out-of-range` (LINT0007): a constant subscript of a database field
//! outside the field's `EXTENT`.

use crate::support::{LOB_DF, finding_lines, rule_findings};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lint::{LINT0007, extent_out_of_range};

fn lint(source: &str) -> Vec<Diagnostic> {
    rule_findings(extent_out_of_range::run, source, Some(LOB_DF))
}

fn lint_no_schema(source: &str) -> Vec<Diagnostic> {
    rule_findings(extent_out_of_range::run, source, None)
}

#[test]
fn subscript_zero_is_reported() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.arr[0].\n";
    let diags = lint(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].code.0, LINT0007);
    assert_eq!(diags[0].severity, Severity::Error);
    assert!(diags[0].message.contains("arr"), "{}", diags[0].message);
    assert!(diags[0].help.is_some());
    assert_eq!(finding_lines(src, &diags), [2]);
}

#[test]
fn subscript_above_the_extent_is_reported() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.arr[4].\n";
    let diags = lint(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("EXTENT of 3"),
        "{}",
        diags[0].message
    );
}

#[test]
fn negative_subscript_is_reported() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.arr[-1].\n";
    let diags = lint(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(diags[0].message.contains("`-1`"), "{}", diags[0].message);
}

#[test]
fn subscript_on_a_field_with_no_extent_is_reported() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.k[1].\n";
    let diags = lint(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("no EXTENT"),
        "{}",
        diags[0].message
    );
}

#[test]
fn an_assignment_target_is_reported() {
    let src = "lobt.arr[4] = 1.\nASSIGN lobt.arr[0] = 1.\n";
    let diags = lint(src);
    assert_eq!(finding_lines(src, &diags), [1, 2], "{diags:?}");
}

#[test]
fn a_condition_is_reported() {
    let src = "IF lobt.arr[0] = 1 THEN MESSAGE \"x\".\nIF lobt.k[1] = 1 THEN MESSAGE \"x\".\n";
    let diags = lint(src);
    assert_eq!(finding_lines(src, &diags), [1, 2], "{diags:?}");
}

#[test]
fn a_subscript_inside_the_extent_is_clean() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
               i = lobt.arr[1].\ni = lobt.arr[2].\ni = lobt.arr[3].\n";
    assert!(lint(src).is_empty());
}

#[test]
fn a_non_constant_subscript_is_clean() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.arr[i].\ni = lobt.arr[i + 5].\n";
    assert!(lint(src).is_empty());
}

#[test]
fn a_temp_table_field_with_an_extent_is_clean() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER EXTENT 3.\n\
               DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
               i = tt.a[0].\ni = tt.a[4].\n";
    assert!(lint(src).is_empty());
}

#[test]
fn a_temp_table_field_written_bare_in_a_record_block_is_clean() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER EXTENT 3.\n\
               FOR EACH tt:\n  a[4] = 1.\n  tt.a[0] = 1.\nEND.\n";
    assert!(lint(src).is_empty());
}

#[test]
fn a_bare_field_of_a_like_temp_table_is_judged() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO LIKE lobt.\n\
               FOR EACH tt:\n  arr[4] = 1.\nEND.\n";
    let diags = lint(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("EXTENT of 3"),
        "{}",
        diags[0].message
    );
}

#[test]
fn a_qualified_field_of_a_like_temp_table_is_not_judged_yet() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO LIKE lobt.\n\
               FOR EACH tt:\n  tt.arr[4] = 1.\nEND.\n";
    assert!(lint(src).is_empty());
}

#[test]
fn a_buffer_of_a_database_table_is_judged() {
    let src = "DEFINE BUFFER b FOR lobt.\nb.arr[4] = 1.\n";
    assert_eq!(lint(src).len(), 1);
}

#[test]
fn a_bare_field_name_in_a_record_block_is_judged() {
    let src = "FOR EACH lobt NO-LOCK:\n  arr[4] = 1.\nEND.\n";
    assert_eq!(lint(src).len(), 1);
}

#[test]
fn a_variable_with_an_extent_is_clean() {
    let src = "DEFINE VARIABLE a AS INTEGER NO-UNDO EXTENT 3.\n\
               DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
               i = a[0].\ni = a[4].\n";
    assert!(lint(src).is_empty());
}

#[test]
fn no_schema_gives_no_finding() {
    let src = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.arr[0].\ni = lobt.k[1].\n";
    assert!(lint_no_schema(src).is_empty());
}
