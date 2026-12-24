//! `import-dynamic-extent` (PF009).
//!
//! OpenEdge 12.8.9 read the line `A B C` with `IMPORT` into: a variable with
//! `EXTENT` and no number set to size 3 with `EXTENT(v) = 3` (`A A A`), the
//! same with `DELIMITER " "` and with `STREAM s` (`A A A`), a procedure
//! parameter (`INPUT-OUTPUT` and `OUTPUT`) with `EXTENT`, a class property with
//! `EXTENT` and a method parameter with `EXTENT` (all `A A A`). A variable with
//! `EXTENT 3` and `IMPORT w[1] w[2] w[3]` gave `A B C`. `SET v` and `UPDATE v` of
//! a dynamic array do not compile (error 11433), and neither does `EXPORT v`
//! (error 361).

use oxabl_lint::import_dynamic_extent::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "DEFINE VARIABLE v AS CHARACTER NO-UNDO EXTENT.\n\
         DEFINE VARIABLE f AS CHARACTER NO-UNDO EXTENT 3.\n\
         DEFINE VARIABLE s AS CHARACTER NO-UNDO.\n\
         DEFINE STREAM st.\n\
         {body}\n"
    )
}

/// The text of each finding span, in order.
fn found(source: &str) -> Vec<String> {
    check(run, source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn a_whole_dynamic_array_is_reported_on_its_name() {
    let source = program("EXTENT(v) = 3.\nINPUT FROM in.txt.\nIMPORT v.\nINPUT CLOSE.");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, oxabl_common::Severity::Error);
    assert_eq!(
        diags[0].message,
        "IMPORT of an array with no fixed extent gives every element the first value"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "v"
    );
}

#[test]
fn every_confirmed_form_is_reported() {
    for body in [
        "IMPORT v.",
        "IMPORT DELIMITER \" \" v.",
        "IMPORT STREAM st DELIMITER \" \" v.",
        "IMPORT STREAM st v.",
        "import v.",
        "IMPORT s v.",
    ] {
        assert_eq!(found(&program(body)), ["v"], "{body}");
    }
}

#[test]
fn parameters_and_properties_with_a_dynamic_extent_are_reported() {
    let procedure = "PROCEDURE p:\n  DEFINE INPUT-OUTPUT PARAMETER a AS CHARACTER NO-UNDO EXTENT.\n  IMPORT a.\nEND PROCEDURE.\n";
    assert_eq!(found(procedure), ["a"]);
    let procedure = "PROCEDURE p:\n  DEFINE OUTPUT PARAMETER a AS CHARACTER NO-UNDO EXTENT.\n  IMPORT a.\nEND PROCEDURE.\n";
    assert_eq!(found(procedure), ["a"]);
    let class = "CLASS C:\n  DEFINE PUBLIC PROPERTY P AS CHARACTER NO-UNDO EXTENT GET. SET.\n  METHOD PUBLIC VOID Go():\n    IMPORT P.\n  END METHOD.\n  METHOD PUBLIC VOID Go2(INPUT-OUTPUT a AS CHARACTER EXTENT):\n    IMPORT a.\n  END METHOD.\nEND CLASS.\n";
    assert_eq!(found(class), ["P", "a"]);
}

#[test]
fn a_fixed_extent_an_element_or_a_scalar_is_silent() {
    assert_eq!(found(&program("IMPORT v.")).len(), 1);
    for body in [
        "IMPORT f.",
        "IMPORT STREAM st DELIMITER \" \" f.",
        "IMPORT v[1] v[2] v[3].",
        "IMPORT s.",
        "IMPORT UNFORMATTED v.",
        "IMPORT STREAM st UNFORMATTED v.",
        "IMPORT ^ s.",
    ] {
        assert_eq!(found(&program(body)), Vec::<String>::new(), "{body}");
    }
}

#[test]
fn a_declaration_beside_a_dynamic_one_is_not_read_as_dynamic() {
    let source = "DEFINE VARIABLE s AS CHARACTER NO-UNDO.\nDEFINE VARIABLE d AS CHARACTER NO-UNDO EXTENT.\nIMPORT s.\nIMPORT d.\n";
    assert_eq!(found(source), ["d"]);
    let class = "CLASS C:\n  DEFINE PUBLIC PROPERTY P AS CHARACTER NO-UNDO EXTENT 3 GET. SET.\n  DEFINE PUBLIC PROPERTY Q AS CHARACTER NO-UNDO EXTENT GET. SET.\n  METHOD PUBLIC VOID Go():\n    IMPORT P.\n    IMPORT Q.\n  END METHOD.\nEND CLASS.\n";
    assert_eq!(found(class), ["Q"]);
}

#[test]
fn a_comment_between_extent_and_its_number_does_not_make_it_dynamic() {
    let with =
        |extent: &str| format!("DEFINE VARIABLE w AS CHARACTER {extent} NO-UNDO.\nIMPORT w.\n");
    // The control: no number, and the finding.
    assert_eq!(found(&with("EXTENT")), ["w"]);
    for extent in ["EXTENT 3", "EXTENT /* c */ 3", "EXTENT // c\n 3"] {
        assert_eq!(found(&with(extent)), Vec::<String>::new(), "{extent}");
    }
}
