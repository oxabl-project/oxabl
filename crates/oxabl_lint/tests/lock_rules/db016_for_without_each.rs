//! `for-without-each` (DB016).
//!
//! The rows ran on OpenEdge 12.8.9 on temp-tables (see the module docs of the
//! rule): the block of a `FOR` with no `EACH` ran once, for the first record by
//! the index.

use oxabl_lint::for_without_each::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, check_with_recovered, help, lines};

const TABLES: &str = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER
    INDEX ia a INDEX iu IS UNIQUE b.
DEFINE TEMP-TABLE tU NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER
    INDEX iab IS UNIQUE a b.
DEFINE TEMP-TABLE tP NO-UNDO FIELD k AS INTEGER INDEX ik IS PRIMARY UNIQUE k.
DEFINE TEMP-TABLE tQ NO-UNDO FIELD k AS INTEGER FIELD x AS INTEGER INDEX iq IS PRIMARY k.
";

/// The lines of the findings in `body`, counted from its first line.
fn found(body: &str) -> Vec<usize> {
    let src = format!("{TABLES}{body}\n");
    let skip = TABLES.lines().count();
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - skip)
        .collect()
}

#[test]
fn a_for_with_a_where_that_can_match_several_records_is_reported() {
    // With two records that match, the block ran once.
    for body in [
        "FOR tt WHERE tt.a = 1:\nEND.",
        "FOR tt WHERE tt.a > 0:\nEND.",
        "FOR tt WHERE tt.a = 1 NO-LOCK:\nEND.",
        "FOR tt WHERE tt.a = 1 BY tt.b DESCENDING:\nEND.",
        "FOR tQ WHERE tQ.k = 1, EACH tP:\nEND.",
        "FOR tU WHERE tU.a = 1:\nEND.",
        "FOR tt WHERE tt.c = 5:\nEND.",
    ] {
        assert_eq!(found(body), [1], "{body}");
    }
}

#[test]
fn the_message_names_the_table_and_the_fix() {
    let src = format!("{TABLES}FOR tt WHERE tt.a = 1:\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`FOR tt` has no `EACH`, `FIRST` or `LAST`, and no unique index of `tt` has an equality \
         match on all its fields: the block runs once, for the first match"
    );
    assert_eq!(
        help(&diags[0]),
        "Write `FOR EACH` to run the block for every match, or `FOR FIRST` for the first. A \
         `WHERE` that matches a unique key in full needs neither."
    );
    let at = diags[0].span.span;
    assert_eq!(&src[at.start as usize..at.end as usize], "tt");
}

#[test]
fn a_where_that_matches_a_unique_key_in_full_is_silent() {
    // `tt.b = 2` and the full key of `tU` ran one pass each, as the right
    // answer.
    for body in [
        "FOR tt WHERE tt.b = 2:\nEND.",
        "FOR tU WHERE tU.a = 1 AND tU.b = 2:\nEND.",
        "FOR tP WHERE tP.k = 1:\nEND.",
        "FOR tP WHERE tP.k = 1, EACH tQ WHERE tQ.k = tP.k:\nEND.",
        "FOR tP OF tQ:\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
    // `FOR tQ OF tP` ran once for two matches, and `FOR tP OF tQ` once for each
    // record of `tQ`.
    assert_eq!(found("FOR tQ OF tP:\nEND."), [1]);
    // The control for the first two.
    assert_eq!(found("FOR tt WHERE tt.a = 2:\nEND."), [1]);
}

#[test]
fn a_qualifier_or_a_missing_condition_is_silent() {
    for body in [
        "FOR EACH tt WHERE tt.a = 1:\nEND.",
        "FOR FIRST tt WHERE tt.a = 1:\nEND.",
        "FOR LAST tt WHERE tt.a = 1:\nEND.",
        "FOR tt:\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
}

#[test]
fn a_later_phrase_runs_for_each_match_and_is_silent() {
    // `FOR EACH p, q OF p` and `FOR EACH p, q WHERE q.k = p.k` ran 3 passes for
    // 3 matches.
    for body in [
        "FOR EACH tP, tQ OF tP:\nEND.",
        "FOR EACH tP, tQ WHERE tQ.k = tP.k:\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
}

#[test]
fn a_database_table_is_judged_by_the_indexes_of_the_schema() {
    // On a database table, `FOR Rec WHERE Rec.a = 1` with a non-unique index
    // on `a` and two matches ran once. `Customer` has the unique primary index
    // CustNum and the index Region;
    // `OrderLine` the unique primary index (OrderNum, LineNum).
    let src = "\
FOR Customer WHERE Customer.Region = \"East\" NO-LOCK:
END.
FOR Customer WHERE Customer.CustNum = 5 NO-LOCK:
END.
FOR OrderLine WHERE OrderLine.OrderNum = 1 NO-LOCK:
END.
FOR OrderLine WHERE OrderLine.OrderNum = 1 AND OrderLine.LineNum = 2 NO-LOCK:
END.
FOR EACH Order NO-LOCK, Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK:
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [1, 5]);
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "FOR Customer WHERE Customer.Region = \"East\" NO-LOCK:\nEND.\n";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src).len(), 1);
    assert!(super::check_no_schema(run, src).is_empty());
    let broken = format!("{src}DEFINE .\n");
    assert!(check_with_recovered(run, ACCESS_SCHEMA, &broken).is_empty());
}

#[test]
fn nothing_is_reported_after_a_lost_include() {
    let src = "@\nFOR Customer WHERE Customer.Region = \"East\" NO-LOCK:\nEND.\n";
    assert!(check_lost_include(run, ACCESS_SCHEMA, src).is_empty());
}
