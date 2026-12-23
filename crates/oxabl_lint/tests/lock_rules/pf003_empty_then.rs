//! `empty-then` (PF003).
//!
//! OpenEdge 12.8.9 confirmed that each reported form compiles and that the
//! `END` closes the enclosing block: `DO: IF i = 1 THEN END.`,
//! `DO: IF i = 1 THEN MESSAGE "x". ELSE END.` and, in a procedure,
//! `IF i = 1 THEN END PROCEDURE.`. A lone period or `DO: END.` after `THEN`
//! compiles and leaves the next statement in the block.

use oxabl_lint::empty_then::run;

use super::{ACCESS_SCHEMA, check, check_lost_include, check_with_recovered, labels};

/// `(keyword text, label line)` of each finding.
fn found(source: &str) -> Vec<(String, usize)> {
    check(run, source)
        .iter()
        .map(|d| {
            let text = &source[d.span.span.start as usize..d.span.span.end as usize];
            (text.to_string(), labels(source, d)[0].0)
        })
        .collect()
}

#[test]
fn a_then_with_no_statement_before_end_is_reported_with_the_end() {
    let source = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO:\n  IF i = 1 THEN\nEND.\n";
    let diags = check(run, source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "nothing follows THEN: the END after it closes the enclosing block"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "THEN"
    );
    assert_eq!(
        labels(source, &diags[0]),
        [(4, "this END ends the block that holds the IF".to_string())]
    );
}

#[test]
fn every_confirmed_form_is_reported() {
    for (source, keyword) in [
        (
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN END.\n",
            "THEN",
        ),
        (
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: if i = 1 then end.\n",
            "then",
        ),
        (
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN MESSAGE \"x\". ELSE END.\n",
            "ELSE",
        ),
        (
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nPROCEDURE p:\n  IF i = 1 THEN END PROCEDURE.\n",
            "THEN",
        ),
        (
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nREPEAT:\n  IF i = 1 THEN /* later */ END.\n",
            "THEN",
        ),
        (
            "CLASS C:\n  METHOD PUBLIC VOID m(i AS INTEGER):\n    IF i = 1 THEN END METHOD.\nEND CLASS.\n",
            "THEN",
        ),
    ] {
        let words: Vec<String> = found(source).into_iter().map(|f| f.0).collect();
        assert_eq!(words, [keyword], "{source}");
    }
}

#[test]
fn a_branch_that_is_empty_on_purpose_or_not_empty_is_silent() {
    // The first is the reported control.
    assert_eq!(
        found("DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN END.\n").len(),
        1
    );
    for source in [
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN . MESSAGE \"after\". END.\n",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN DO: END. END.\n",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN MESSAGE \"x\". END.\n",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN MESSAGE \"x\". ELSE DO: END. END.\n",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN MESSAGE \"x\". ELSE . END.\n",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN MESSAGE \"x\". ELSE MESSAGE \"y\". END.\n",
    ] {
        assert_eq!(found(source), Vec::new(), "{source}");
    }
}

#[test]
fn text_that_did_not_arrive_or_a_recovered_parse_is_silent() {
    let source = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN @END.\n";
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, source).len(), 0);
    let control = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN END.\n";
    assert_eq!(check(run, control).len(), 1);
    let recovered = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO: IF i = 1 THEN END.\nMESSAGE (.\n";
    assert_eq!(check_with_recovered(run, ACCESS_SCHEMA, recovered).len(), 0);
}
