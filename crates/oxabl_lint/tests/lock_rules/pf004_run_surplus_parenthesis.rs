//! `run-surplus-parenthesis` (PF004).
//!
//! OpenEdge 12.8.9 confirmed each reported row: `RUN abc("x"))).` and the
//! forms with one extra `)`, a spaced `)`, a `)` after `NO-ERROR`, `RUN VALUE(n)
//! ("x"))` compile, and an internal procedure stops with error 5534 (nothing
//! after the `RUN` runs); `RUN b_x.p ("a")))` and `RUN ... PERSISTENT SET h
//! ("a"))` run the external program. `RUN abc ("x") "y" )` stops with 5534 as
//! well.

use oxabl_lint::run_surplus_parenthesis::run;

use super::{ACCESS_SCHEMA, check, check_lost_include};

/// The text of each finding span, in order.
fn found(source: &str) -> Vec<String> {
    check(run, source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn a_surplus_parenthesis_after_the_arguments_is_reported_once() {
    let source = "RUN abc(\"x\")))).\n";
    let diags = check(run, source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].span.span.start, 12);
    assert_eq!(diags[0].span.span.end, 13);
    assert_eq!(diags[0].severity, oxabl_common::Severity::Error);
}

#[test]
fn every_confirmed_form_is_reported() {
    for source in [
        "RUN abc(\"x\"))).",
        "RUN abc(\"x\")).",
        "RUN abc(\"x\") ).",
        "RUN abc(\"x\") NO-ERROR).",
        "RUN abc (\"x\")) NO-ERROR.",
        "RUN VALUE(n) (\"x\")).",
        "RUN b_x.p (\"a\"))).",
        "RUN b_x.p PERSISTENT SET h (\"a\")).",
        "RUN abc (\"x\") \"y\" ).",
        "IF TRUE THEN RUN abc(\"x\")).",
    ] {
        let source = format!("{source}\n");
        let words = found(&source);
        assert_eq!(words, [")"], "{source}");
    }
}

#[test]
fn real_compile_time_arguments_and_balanced_parentheses_are_silent() {
    assert_eq!(found("RUN abc(\"x\")).\n").len(), 1);
    for source in [
        "RUN abc(\"x\").",
        "RUN x.p (\"a\") arg1 arg2.",
        "RUN x.p (\"a\") NO-ERROR.",
        "RUN abc((1 + 2)).",
        "RUN abc(foo(1)).",
        "RUN abc.",
        // A parenthesis in a string or a comment closes nothing.
        "RUN abc(\"x)\").",
        "RUN abc(\"x\") /* ) */.",
    ] {
        let source = format!("{source}\n");
        assert_eq!(found(&source), Vec::<String>::new(), "{source}");
    }
}

#[test]
fn a_statement_with_text_that_did_not_arrive_is_silent() {
    let source = "RUN abc(\"x\")) @.\n";
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, source).len(), 0);
    assert_eq!(found("RUN abc(\"x\")) .\n").len(), 1);
}
