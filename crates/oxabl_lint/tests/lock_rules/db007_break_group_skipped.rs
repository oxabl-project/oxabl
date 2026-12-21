//! `break-group-skipped` (DB007).

use oxabl_lint::break_group_skipped::run;

use super::{check, check_recovered, help, labels, lines};

const HEAD: &str = "\
DEFINE TEMP-TABLE ttLine NO-UNDO
    FIELD item AS INTEGER
    FIELD seq AS INTEGER
    FIELD qty AS INTEGER.
DEFINE VARIABLE n AS INTEGER NO-UNDO.
DEFINE VARIABLE l AS LOGICAL NO-UNDO.
DEFINE BUFFER bb FOR ttLine.
";
/// Lines of [`HEAD`], so a body's line `k` is file line `OFFSET + k`.
const OFFSET: usize = 7;

/// The body of a loop over `ttLine`, broken by `item` and then `seq`.
fn program(body: &str) -> String {
    format!("{HEAD}FOR EACH ttLine BREAK BY ttLine.item BY ttLine.seq:\n{body}\nEND.\n")
}

/// The lines of the findings, counted in `body` from 1.
fn found(body: &str) -> Vec<usize> {
    let src = program(body);
    lines(&src, &check(run, &src))
        .into_iter()
        .map(|line| line - OFFSET - 1)
        .collect()
}

#[test]
fn a_next_before_first_of_is_reported() {
    let src =
        program("    IF ttLine.qty = 0 THEN NEXT.\n    IF FIRST-OF(ttLine.item) THEN n = n + 1.");
    let diags = check(run, &src);
    assert_eq!(lines(&src, &diags), [OFFSET + 3]);
    assert_eq!(
        diags[0].message,
        "a `NEXT` can skip the first row of a group, so this group is then never seen as \
         `FIRST-OF(ttLine.item)`"
    );
    assert!(help(&diags[0]).contains("`WHERE`"));
    assert_eq!(
        labels(&src, &diags[0]),
        [(OFFSET + 2, "this `NEXT` skips the row".to_string())]
    );
}

#[test]
fn a_condition_around_the_test_is_reported() {
    let src = program(
        "    IF qty > 0 THEN DO:\n        IF LAST-OF(ttLine.item) THEN n = n + 1.\n    END.",
    );
    let diags = check(run, &src);
    assert_eq!(lines(&src, &diags), [OFFSET + 3]);
    assert!(
        diags[0]
            .message
            .starts_with("a condition on the row can skip the last row"),
        "{}",
        diags[0].message
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(
            OFFSET + 2,
            "this condition can pass over the test".to_string()
        )]
    );
}

#[test]
fn every_way_of_skipping_is_reported() {
    for (body, expected) in [
        (
            "IF ttLine.qty = 0 THEN DO:\n n = n + 1.\n NEXT.\nEND.\nIF FIRST-OF(ttLine.item) THEN.",
            5,
        ),
        (
            "CASE ttLine.qty:\n WHEN 0 THEN NEXT.\nEND CASE.\nIF FIRST-OF(ttLine.item) THEN.",
            4,
        ),
        (
            "IF ttLine.qty = 0 THEN UNDO, NEXT.\nIF FIRST-OF(ttLine.item) THEN.",
            2,
        ),
        (
            "IF l THEN n = 1.\nIF ttLine.qty = 0 THEN NEXT.\nIF FIRST-OF(ttLine.item) THEN.",
            3,
        ),
        (
            "IF ttLine.qty = 0 THEN NEXT.\nIF l THEN NEXT.\nIF FIRST-OF(ttLine.item) THEN.",
            3,
        ),
        (
            "IF ttLine.qty = 0 THEN IF l THEN NEXT.\nIF FIRST-OF(ttLine.item) THEN.",
            2,
        ),
        (
            "IF ttLine.qty = 0 THEN IF l THEN NEXT.\nn = 1.\nIF FIRST-OF(ttLine.item) THEN.",
            3,
        ),
        // `seq` changes inside a group of `item`.
        (
            "IF ttLine.seq = 1 THEN NEXT.\nIF FIRST-OF(ttLine.item) THEN.",
            2,
        ),
        (
            "IF FIRST-OF(ttLine.item) THEN n = 0.\nIF ttLine.qty = 0 THEN NEXT.\nIF LAST-OF(ttLine.item) THEN.",
            3,
        ),
    ] {
        assert_eq!(found(body), [expected], "{body}");
    }
}

/// The earlier skip lets only the rows through that the later test asks about,
/// so the filter between them is meant for those rows.
#[test]
fn a_test_behind_an_earlier_skip_on_the_same_break_is_not_reported() {
    let test = "IF FIRST-OF(ttLine.item) THEN DO: n = n + 1. END.";
    for guard in [
        "IF NOT FIRST-OF(ttLine.item) THEN NEXT.",
        "IF NOT FIRST-OF(ttLine.item) THEN DO:\n n = 1.\n NEXT.\nEND.",
        "IF NOT FIRST-OF(ttLine.item) THEN IF l THEN NEXT.",
        "IF FIRST-OF(ttLine.item) THEN n = 0. ELSE NEXT.",
    ] {
        let body = format!("{guard}\nIF ttLine.qty = 0 THEN NEXT.\n{test}");
        assert_eq!(found(&body), Vec::<usize>::new(), "{body}");
    }
}

#[test]
fn an_earlier_test_that_does_not_guard_does_not_answer() {
    let filter = "IF ttLine.qty = 0 THEN NEXT.";
    let test = "IF FIRST-OF(ttLine.item) THEN.";
    for (body, expected) in [
        // It skips nothing.
        (
            format!("IF FIRST-OF(ttLine.item) THEN n = 0.\n{filter}\n{test}"),
            vec![3],
        ),
        (
            format!("IF FIRST-OF(ttLine.item) THEN n = 0.\nIF l THEN NEXT.\n{filter}\n{test}"),
            vec![4],
        ),
        // It asks another question.
        (
            format!("IF NOT LAST-OF(ttLine.item) THEN NEXT.\n{filter}\n{test}"),
            vec![3],
        ),
        (
            format!("IF NOT FIRST-OF(ttLine.seq) THEN NEXT.\n{filter}\n{test}"),
            vec![3],
        ),
        // It comes after the filter, which loses a group for both.
        (
            format!("{filter}\nIF NOT FIRST-OF(ttLine.item) THEN NEXT.\n{test}"),
            vec![2, 3],
        ),
    ] {
        assert_eq!(found(&body), expected, "{body}");
    }
}

/// The inner loop asks about its own rows, though its field has the same name.
#[test]
fn the_guard_of_an_inner_loop_does_not_answer() {
    let src = format!(
        "{HEAD}rows:\nFOR EACH ttLine BREAK BY ttLine.item:\n    \
         FOR EACH bb BREAK BY bb.item:\n        IF NOT FIRST-OF(bb.item) THEN NEXT rows.\n    END.\n    \
         IF ttLine.qty = 0 THEN NEXT.\n    IF FIRST-OF(ttLine.item) THEN.\nEND.\n"
    );
    assert_eq!(lines(&src, &check(run, &src)), [OFFSET + 7]);
}

/// A negated test, or one side of an `OR`, in a condition of more than one
/// part: a skipped row need not lose the group.
#[test]
fn a_negated_or_alternative_test_in_a_compound_condition_is_not_reported() {
    let filter = "IF NOT l AND ttLine.qty >= n THEN DO:\n l = TRUE.\n NEXT.\nEND.";
    for test in [
        "IF l OR (NOT l AND NOT LAST-OF(ttLine.item)) THEN.",
        "IF l AND NOT LAST-OF(ttLine.item) THEN.",
        "IF NOT LAST-OF(ttLine.item) AND l THEN.",
        "IF NOT (l AND LAST-OF(ttLine.item)) THEN.",
        "IF l OR LAST-OF(ttLine.item) THEN.",
        "IF LAST-OF(ttLine.item) OR l THEN.",
        "IF (LAST-OF(ttLine.item) AND n > 0) OR l THEN.",
        "IF l OR (n > 0 AND LAST-OF(ttLine.item)) THEN.",
        "IF n > 0 AND (l OR LAST-OF(ttLine.item)) THEN.",
    ] {
        let body = format!("{filter}\n{test}");
        assert_eq!(found(&body), Vec::<usize>::new(), "{body}");
    }
}

#[test]
fn a_bare_or_plainly_joined_test_is_reported() {
    for test in [
        "IF NOT LAST-OF(ttLine.item) THEN NEXT.",
        "IF NOT (LAST-OF(ttLine.item)) THEN NEXT.",
        "IF LAST-OF(ttLine.item) AND l THEN.",
        "IF NOT l AND LAST-OF(ttLine.item) THEN.",
        "IF (l OR n > 0) AND LAST-OF(ttLine.item) THEN.",
        "IF NOT (l OR n > 0) AND LAST-OF(ttLine.item) THEN.",
    ] {
        let body = format!("IF ttLine.qty = 0 THEN NEXT.\n{test}");
        assert_eq!(found(&body), [2], "{body}");
    }
}

#[test]
fn one_condition_gives_one_finding_for_the_outermost_break() {
    let src = "\
DEFINE TEMP-TABLE ttSale FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER FIELD qty AS INTEGER.
FOR EACH ttSale BREAK BY ttSale.a BY ttSale.b BY ttSale.c:
    IF ttSale.qty = 0 THEN NEXT.
    IF LAST-OF(ttSale.c) AND LAST-OF(ttSale.a) AND LAST-OF(ttSale.b) THEN.
    IF LAST-OF(ttSale.b) AND LAST-OF(ttSale.c) THEN.
END.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [4, 5]);
    for (diag, field) in diags.iter().zip(["a", "b"]) {
        let call = format!("`LAST-OF(ttSale.{field})`");
        assert!(diag.message.ends_with(&call), "{}", diag.message);
    }
}

/// The skip branch answers another question: another call, another field, or
/// the same field of another loop. Its own test is lost too.
#[test]
fn another_break_test_on_the_skip_path_does_not_answer() {
    for (inside, outside, expected) in [
        (
            "IF FIRST-OF(ttLine.item) THEN.",
            "IF LAST-OF(ttLine.item) THEN.",
            vec![2, 5],
        ),
        (
            "IF LAST-OF(ttLine.seq) THEN.",
            "IF LAST-OF(ttLine.item) THEN.",
            vec![2, 5],
        ),
        (
            "FOR EACH bb BREAK BY bb.item: IF LAST-OF(bb.item) THEN. END.",
            "IF LAST-OF(ttLine.item) THEN.",
            vec![5],
        ),
    ] {
        let body = format!("IF ttLine.qty = 0 THEN DO:\n {inside}\n NEXT.\nEND.\n{outside}");
        assert_eq!(found(&body), expected, "{body}");
    }
}

/// Each case reaches the test on every row that could be the one it asks about,
/// or the rule cannot tell.
#[test]
fn a_test_that_is_not_lost_is_not_reported() {
    let test = "IF FIRST-OF(ttLine.item) THEN n = n + 1.";
    let last = "IF LAST-OF(ttLine.item) THEN n = n + 1.";
    for body in [
        format!("{test}\nIF ttLine.qty = 0 THEN NEXT."),
        format!("IF ttLine.qty = 0 THEN n = n + 1.\n{test}"),
        format!("IF ttLine.qty = 0 THEN n = n + 1.\nIF l THEN NEXT.\n{test}"),
        format!("IF ttLine.item = 0 THEN NEXT.\n{test}"),
        format!("IF l THEN NEXT.\n{test}"),
        format!("IF ttLine.qty = 0 THEN LEAVE.\n{test}"),
        format!("IF ttLine.qty = 0 THEN RETURN.\n{test}"),
        format!("IF NOT AVAILABLE ttLine THEN NEXT.\n{test}"),
        format!("IF ROWID(ttLine) = ? THEN NEXT.\n{test}"),
        format!("IF CURRENT-CHANGED ttLine THEN NEXT.\n{test}"),
        format!("IF LOCKED ttLine THEN NEXT.\n{test}"),
        format!("IF ttLine.qty = 0 AND NOT LAST-OF(ttLine.item) THEN NEXT.\n{last}"),
        format!("IF NOT LAST-OF(ttLine.item) AND ttLine.qty = 0 THEN NEXT.\n{last}"),
        format!("IF ttLine.qty = 0 AND NOT LAST(ttLine.item) THEN NEXT.\n{last}"),
        format!("IF ttLine.qty = 0 THEN DO:\n {last}\n NEXT.\nEND.\n{last}"),
        format!("IF ttLine.qty > 0 THEN DO:\n {test}\nEND.\nELSE DO:\n {test}\nEND."),
        "IF ttLine.qty > 0 AND FIRST-OF(ttLine.item) THEN.".to_string(),
        format!("REPEAT:\n    IF ttLine.qty = 0 THEN NEXT.\n    LEAVE.\nEND.\n{test}"),
    ] {
        assert_eq!(found(&body), Vec::<usize>::new(), "{body}");
    }
}

/// A `LEAVE` ends the loop, though an outer loop runs it again.
#[test]
fn a_leave_in_a_nested_loop_is_not_reported() {
    let src = format!(
        "{HEAD}REPEAT:\nFOR EACH ttLine BREAK BY ttLine.item:\n    \
         IF l THEN NEXT.\n    IF ttLine.qty = 0 THEN LEAVE.\n    \
         IF FIRST-OF(ttLine.item) THEN.\nEND.\nEND.\n"
    );
    assert!(check(run, &src).is_empty());
}

/// The loops of two routines have nodes of their own.
#[test]
fn the_same_test_in_another_routine_does_not_answer() {
    let src = format!(
        "{HEAD}PROCEDURE one:\n    FOR EACH ttLine BREAK BY ttLine.item:\n        \
         n = 1.\n        IF FIRST-OF(ttLine.item) THEN.\n    END.\nEND PROCEDURE.\n\
         PROCEDURE two:\n    FOR EACH ttLine BREAK BY ttLine.item:\n        \
         IF ttLine.qty = 0 THEN NEXT.\n        IF FIRST-OF(ttLine.item) THEN.\n    END.\n\
         END PROCEDURE.\n"
    );
    assert_eq!(check(run, &src).len(), 1);
}

#[test]
fn a_loop_that_does_not_break_by_the_field_is_not_reported() {
    for header in [
        "FOR EACH ttLine BY ttLine.item:",
        "FOR EACH ttLine BREAK BY ttLine.seq:",
    ] {
        let src = format!(
            "{HEAD}{header}\n    IF ttLine.qty = 0 THEN NEXT.\n    \
             IF FIRST-OF(ttLine.item) THEN.\nEND.\n"
        );
        assert!(check(run, &src).is_empty(), "{src}");
    }
}

#[test]
fn a_condition_on_an_outer_record_is_not_reported() {
    let src = "\
FOR EACH Customer NO-LOCK,
    EACH Order NO-LOCK WHERE Order.CustNum = Customer.CustNum BREAK BY Customer.CustNum:
    IF Customer.Name = \"\" THEN NEXT.
    IF FIRST-OF(Customer.CustNum) THEN.
END.
";
    assert!(check(run, src).is_empty());
    let row = src.replace("Customer.Name = \"\"", "Order.OrderNum = 0");
    assert_eq!(lines(&row, &check(run, &row)), [4]);
    // The `FIRST` record follows from the row before it.
    let joined = "\
FOR EACH Order NO-LOCK,
    FIRST Customer NO-LOCK WHERE Customer.CustNum = Order.CustNum BREAK BY Order.CustNum:
    IF Customer.Name = \"\" THEN NEXT.
    IF FIRST-OF(Order.CustNum) THEN.
END.
";
    assert!(check(run, joined).is_empty());
}

#[test]
fn a_file_with_parse_errors_is_not_reported() {
    let src = program("    IF ttLine.qty = 0 THEN NEXT.\n    IF FIRST-OF(ttLine.item) THEN.");
    assert!(check_recovered(run, &format!("{src}DISPLAY (.\n")).is_empty());
}
