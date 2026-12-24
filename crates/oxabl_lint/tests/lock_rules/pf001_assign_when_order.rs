//! `assign-when-order` (PF001).
//!
//! OpenEdge 12.8.9 confirmed each reported row: `ASSIGN i = 5 j = 7 WHEN i = 5.`
//! leaves `j` at 0 when `i` was 0, and the same holds for a field of a
//! temp-table, an array element with a constant subscript, a property
//! (`o:Prop`) and `fi:SCREEN-VALUE`. `ASSIGN i = 9 k = i + 1.` gives `k` the
//! new value, and `ASSIGN i = 5 WHEN i = 0` reads the old value in its own pair.

use oxabl_lint::assign_when_order::run;

use super::{ACCESS_SCHEMA, check, check_lost_include, labels};

fn program(body: &str) -> String {
    format!(
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE j AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE k AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE x AS INTEGER NO-UNDO EXTENT 3.\n\
         DEFINE VARIABLE o AS Some.Thing NO-UNDO.\n\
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
fn a_when_that_reads_a_variable_of_an_earlier_pair_is_reported() {
    let source = program("ASSIGN i = 5\n       j = 7 WHEN i = 5.");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "this WHEN reads the old value of `i`: ASSIGN evaluates every WHEN before it assigns"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "i"
    );
    assert_eq!(
        labels(&source, &diags[0]),
        [(6, "assigned here".to_string())]
    );
}

#[test]
fn every_confirmed_kind_of_target_is_reported() {
    for (body, read) in [
        ("ASSIGN i = 5 j = 7 WHEN i = 5.", "i"),
        ("ASSIGN I = 5 j = 7 WHEN i = 5.", "i"),
        ("ASSIGN x[1] = 5 j = 7 WHEN x[1] = 5.", "x[1]"),
        (
            "ASSIGN Customer.CustNum = 5 j = 7 WHEN Customer.CustNum = 5.",
            "Customer.CustNum",
        ),
        ("ASSIGN o:Prop = 5 j = 7 WHEN o:Prop = 5.", "o:Prop"),
        (
            "ASSIGN o:SCREEN-VALUE = \"a\" j = 7 WHEN o:SCREEN-VALUE = \"a\".",
            "o:SCREEN-VALUE",
        ),
        ("ASSIGN i = 5 j = 7 WHEN TRUE k = 1 WHEN i = 5.", "i"),
        ("ASSIGN i = 5 WHEN TRUE j = 7 WHEN i = 5.", "i"),
        ("ASSIGN i = 5 j = 7 WHEN NOT (i = 0 OR k = 1).", "i"),
    ] {
        assert_eq!(found(body), [read], "{body}");
    }
}

#[test]
fn a_read_that_the_when_cannot_see_changed_is_silent() {
    // Each beside a reported control.
    assert_eq!(found("ASSIGN i = 5 j = 7 WHEN i = 5."), ["i"]);
    for body in [
        // The value of a pair reads the new value; only a WHEN reads the old.
        "ASSIGN i = 9 k = i + 1.",
        // The pair's own WHEN reads the value from before the statement.
        "ASSIGN i = 5 WHEN i = 0 j = 7.",
        "ASSIGN j = 1 i = 5 WHEN i = 0 k = 7.",
        // A later pair is not assigned yet when the WHEN reads.
        "ASSIGN j = 7 WHEN i = 5 i = 5.",
        // A WHEN of something the statement does not assign.
        "ASSIGN i = 5 j = 7 WHEN k = 5.",
        // Another element, or the whole array.
        "ASSIGN x[1] = 5 j = 7 WHEN x[2] = 0.",
        "ASSIGN x[1] = 5 j = 7 WHEN x[k] = 0.",
        "ASSIGN x[k] = 5 j = 7 WHEN x[k] = 0.",
        // A member of something else, and a call.
        "ASSIGN i = 5 j = 7 WHEN o:i = 5.",
        "ASSIGN i = 5 j = 7 WHEN o:Name:i = 5.",
        "ASSIGN i = 5 j = 7 WHEN i(1) = 5.",
        // The field without its buffer: another reading of the name.
        "ASSIGN Customer.CustNum = 5 j = 7 WHEN CustNum = 5.",
        // Two statements.
        "i = 5. IF i = 5 THEN j = 7.",
        // A name in a string.
        "ASSIGN i = 5 j = 7 WHEN \"i\" = \"a\".",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
}

/// A variable can have the name of a table. With a record of `tt` in its buffer,
/// `ASSIGN tt = 1 j = 2 WHEN AVAILABLE tt.` gave `j` 2 on OpenEdge 12.8.9.
#[test]
fn a_buffer_with_the_name_of_the_variable_is_silent() {
    let of = |when: &str| {
        let source = format!(
            "DEFINE VARIABLE Customer AS INTEGER NO-UNDO.\nDEFINE VARIABLE j AS INTEGER NO-UNDO.\n\
             ASSIGN Customer = 1 Customer.CustNum = 3 j = 2 WHEN {when}.\n"
        );
        check(run, &source).len()
    };
    for when in ["Customer = 1", "(Customer = 1)", "NOT Customer = 1"] {
        assert_eq!(of(when), 1, "{when}");
    }
    for when in [
        "AVAILABLE Customer",
        "AVAIL Customer",
        "AVAILABLE(Customer)",
        "NOT AVAILABLE Customer",
        "NEW Customer",
        "AMBIGUOUS Customer",
        "LOCKED(Customer)",
        "ROWID(Customer) = ?",
        "RECID(Customer) = ?",
        "CAN-FIND(Customer)",
        "CAN-FIND(FIRST Customer)",
        "BUFFER Customer:AVAILABLE",
        "Customer.Name = \"a\"",
        // The break of a group, not the value.
        "FIRST-OF(Customer.CustNum)",
        "LAST-OF(Customer.CustNum)",
    ] {
        assert_eq!(of(when), 0, "{when}");
    }
}

#[test]
fn a_statement_with_text_that_did_not_arrive_is_silent() {
    let source = program("ASSIGN i = 5 j = 7 WHEN i = 5 @.");
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, &source).len(), 0);
    let control = program("ASSIGN i = 5 j = 7 WHEN i = 5 .");
    assert_eq!(check(run, &control).len(), 1);
}

#[test]
fn a_comment_does_not_hide_the_word_before_a_name() {
    // `AVAILABLE /* c */ Customer` asks for a record, as `AVAILABLE Customer`.
    let of = |when: &str| {
        let source = format!(
            "DEFINE VARIABLE Customer AS INTEGER NO-UNDO.\nDEFINE VARIABLE j AS INTEGER NO-UNDO.\n\
             ASSIGN Customer = 1 Customer.CustNum = 3 j = 2 WHEN {when}.\n"
        );
        check(run, &source).len()
    };
    assert_eq!(of("Customer = 1"), 1, "the control reports");
    for when in ["AVAILABLE Customer", "AVAILABLE /* c */ Customer"] {
        assert_eq!(of(when), 0, "{when}");
    }
}

#[test]
fn an_attribute_of_a_value_that_is_no_handle_is_not_a_read_of_it() {
    // `i:SCREEN-VALUE` reads the widget that `i` is the name of, not the value
    // that the ASSIGN sets. For a handle or an object the colon form is the
    // handle itself, which the earlier pair sets.
    let of = |body: &str| {
        let source = format!(
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDEFINE VARIABLE j AS INTEGER NO-UNDO.\n\
             DEFINE VARIABLE h AS HANDLE NO-UNDO.\n{body}\n"
        );
        check(run, &source).len()
    };
    assert_eq!(
        of("ASSIGN i = 5 j = 7 WHEN i <> 0."),
        1,
        "the control reports"
    );
    assert_eq!(
        of("ASSIGN h = ? j = 7 WHEN h:SCREEN-VALUE <> \"\"."),
        1,
        "a handle"
    );
    assert_eq!(
        of("ASSIGN i = 5 j = 7 WHEN i:SCREEN-VALUE IN FRAME fr <> \"\"."),
        0
    );
}
