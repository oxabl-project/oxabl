//! `walked-index-changed` (DB012).
//!
//! The reported rows ran on OpenEdge 12.8.9 (see the module docs of the rule).
//! The temp-table `tt` has the fields `a`, `b`, `c`, `s`, `d` and `g`, the primary
//! index `ia` on `a`, and one index on each of `b`, `s`, `d` and `g`. The table
//! `v` has the index `ign` on `(g, n)`.

use oxabl_lint::walked_index_changed::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, labels, lines};

const TABLE: &str = "\
DEFINE VARIABLE k AS INTEGER NO-UNDO.
DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER
    FIELD s AS CHARACTER FIELD d AS DATE FIELD g AS CHARACTER
    INDEX ia IS PRIMARY a INDEX ib b INDEX isx s INDEX idd d INDEX ig g.
DEFINE TEMP-TABLE v NO-UNDO FIELD g AS CHARACTER FIELD n AS INTEGER INDEX ign IS PRIMARY g n.
";

/// The lines of the findings in `body`, counted from its first line.
fn found(body: &str) -> Vec<usize> {
    let src = format!("{TABLE}{body}\n");
    let skip = TABLE.lines().count();
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - skip)
        .collect()
}

#[test]
fn a_walked_field_that_moves_ahead_is_reported() {
    // Each of these ran past 100 passes over three records; the walk of a
    // field that the index does not hold ran 3.
    for body in [
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  ASSIGN tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = 10 + tt.b.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b += 10.\nEND.",
        "FOR EACH tt BY tt.b:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt BREAK BY tt.b:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt WHERE tt.b > 0:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b - -10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  IF tt.a = 2 THEN tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib TRANSACTION:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib EXCLUSIVE-LOCK:\n  tt.b = tt.b + 10.\nEND.",
    ] {
        assert_eq!(found(body).len(), 1, "{body}");
    }
    // The finding is on the assignment, not on the header.
    assert_eq!(
        found("FOR EACH tt USE-INDEX ib:\n  tt.a = 1.\n  tt.b = tt.b + 10.\nEND."),
        [3]
    );
}

#[test]
fn the_other_kinds_of_fields_move_ahead_too() {
    // A date plus 1, a string plus a letter and a decimal plus a fraction ran
    // past 50 passes; a constant string ran 6.
    for body in [
        "FOR EACH tt USE-INDEX idd:\n  tt.d = tt.d + 1.\nEND.",
        "FOR EACH tt USE-INDEX isx:\n  tt.s = tt.s + \"x\".\nEND.",
        "FOR EACH tt USE-INDEX isx:\n  tt.s = \"9\".\n  k = k + 1.\nEND.",
    ] {
        assert_eq!(found(body), [2], "{body}");
    }
}

#[test]
fn a_constant_is_reported_because_the_records_below_it_move_ahead() {
    // `tt.b = 100` ran 6 passes and `tt.b = 2` ran 4 over the keys 1, 2, 3.
    // `tt.b = -5` ran 3: it is below every key of that data, but not of every
    // table.
    for value in ["100", "2", "-5"] {
        let body = format!("FOR EACH tt USE-INDEX ib:\n  tt.b = {value}.\n  k = k + 1.\nEND.");
        assert_eq!(found(&body), [2], "{value}");
    }
}

#[test]
fn the_message_names_the_field_and_the_index() {
    let src = format!("{TABLE}FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`tt.b` is part of the index `ib` that this `FOR EACH` walks: the record can move ahead \
         of the cursor and be read again"
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(6, "walks the index `ib`".to_string())]
    );
    let at = diags[0].span.span;
    assert_eq!(&src[at.start as usize..at.end as usize], "tt.b");
}

#[test]
fn a_field_that_the_walked_index_does_not_hold_is_silent() {
    // `FOR EACH tt` walks `ia`: assigning `b` ran 3 passes. So did `c`, which
    // no index holds, and `a` with a walk of `ib`.
    assert!(found("FOR EACH tt:\n  tt.b = tt.b + 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.c = tt.c + 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.a = tt.a + 10.\nEND.").is_empty());
    // The control: `a` is reported when the walk is of `ia`.
    assert_eq!(found("FOR EACH tt:\n  tt.a = tt.a + 10.\nEND."), [2]);
}

#[test]
fn a_value_that_does_not_move_ahead_is_silent() {
    // Minus ran 3 passes, and so did a decimal minus a fraction. An expression
    // that the rule cannot read is left out, whatever it does.
    for body in [
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b - 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + -10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 0.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b * 2.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + tt.c.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.c.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = tt.c - -10.\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
    // The control for the first two.
    assert_eq!(
        found("FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND."),
        [2]
    );
}

#[test]
fn a_field_that_the_where_fixes_is_silent() {
    // `WHERE tt.b = 2` with `tt.b = 5` ran 1 pass, for the one record: it
    // leaves the range. A constant that another term puts out of range did the same
    // (`WHERE tt.b < 50` with `tt.b = 100`: 3 passes), and one that stays in
    // range ran 6 (`tt.b = 20`) as did `tt.b + 10` (15).
    assert!(found("FOR EACH tt WHERE tt.b = 2:\n  tt.b = 5.\nEND.").is_empty());
    assert!(found("FOR EACH tt WHERE tt.b = 2:\n  tt.b = tt.b + 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt WHERE tt.b < 50:\n  tt.b = 100.\nEND.").is_empty());
    assert!(found("FOR EACH tt WHERE tt.b < 50:\n  tt.b = 100 + 0.\nEND.").is_empty());
    assert_eq!(
        found("FOR EACH tt WHERE tt.b < 50:\n  tt.b = 20.\n  k = k + 1.\nEND."),
        [2]
    );
    assert_eq!(
        found("FOR EACH tt WHERE tt.b < 50:\n  tt.b = tt.b + 10.\nEND."),
        [2]
    );
    assert_eq!(
        found("FOR EACH tt WHERE 0 < tt.b:\n  tt.b = 20.\n  k = k + 1.\nEND."),
        [2]
    );
    assert!(found("FOR EACH tt WHERE 0 < tt.b:\n  tt.b = -20.\nEND.").is_empty());
    // A bound that the rule cannot read, and a term that is no conjunct.
    assert!(found("FOR EACH tt WHERE tt.b > tt.c:\n  tt.b = 20.\nEND.").is_empty());
    assert!(
        found("FOR EACH tt WHERE tt.b > 0 AND (tt.b < 5 OR tt.c = 1):\n  tt.b = 20.\nEND.")
            .is_empty()
    );
    // Index (a, b) with `a` fixed: `a` stays and `b` moves.
    let two = "DEFINE TEMP-TABLE u NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER INDEX iab IS PRIMARY a b.\n";
    let src = format!(
        "{two}FOR EACH u WHERE u.a = 1:\n  u.b = u.b + 10.\nEND.\n\
         FOR EACH u WHERE u.a = 1:\n  u.a = u.a + 10.\nEND.\n"
    );
    assert_eq!(lines(&src, &check_with(run, ACCESS_SCHEMA, &src)), [3]);
}

#[test]
fn a_loop_that_leaves_after_the_assignment_is_silent() {
    // `LEAVE` right after the assignment ended the loop after one pass.
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\n  LEAVE.\nEND.").is_empty());
    assert!(found("PROCEDURE p:\n  FOR EACH tt USE-INDEX ib:\n    tt.b = tt.b + 10.\n    RETURN.\n  END.\nEND PROCEDURE.").is_empty());
    // A test that may leave does not count: a count of passes ended a loop at
    // the third pass, and the records were still read again.
    assert_eq!(
        found("FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\n  IF tt.a > 5 THEN LEAVE.\nEND."),
        [2]
    );
}

#[test]
fn a_first_a_last_and_a_join_are_silent() {
    // A `FOR FIRST` reads one record and its block runs once. A `FOR` with a
    // second record phrase is not judged: the joins were not run.
    for body in [
        "FOR FIRST tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.",
        "FOR LAST tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.",
        "FOR tt WHERE tt.b > 3:\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib, EACH tt2 WHERE tt2.a = tt.a:\n  tt.b = tt.b + 10.\nEND.",
    ] {
        let src = format!("{TABLE}DEFINE BUFFER tt2 FOR tt.\n{body}\n");
        assert!(check_with(run, ACCESS_SCHEMA, &src).is_empty(), "{body}");
    }
    let control = format!(
        "{TABLE}DEFINE BUFFER tt2 FOR tt.\nFOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.\n"
    );
    assert_eq!(check_with(run, ACCESS_SCHEMA, &control).len(), 1);
}

#[test]
fn a_descending_index_is_not_judged() {
    // The walk of a descending index goes the other way: not judged.
    let src = "\
DEFINE TEMP-TABLE u NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER
    INDEX ia IS PRIMARY a INDEX ib b DESCENDING.
FOR EACH u USE-INDEX ib:
  u.b = u.b + 10.
END.
FOR EACH u USE-INDEX ia:
  u.a = u.a + 10.
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [7]);
}

#[test]
fn the_fields_of_an_of_join_are_fixed() {
    // `OrderLine OF Order` fixes `OrderNum` by equality, as a `WHERE` does.
    let src = "\
FOR EACH Order NO-LOCK:
  FOR EACH OrderLine OF Order EXCLUSIVE-LOCK:
    OrderLine.OrderNum = OrderLine.OrderNum + 1.
  END.
END.
FOR EACH Order NO-LOCK:
  FOR EACH OrderLine OF Order EXCLUSIVE-LOCK:
    OrderLine.LineNum = OrderLine.LineNum + 1.
  END.
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [8]);
}

#[test]
fn a_sort_a_descending_walk_and_a_preselect_are_silent() {
    // `BY c BY a` needs a sort: 3 passes. A walk of `ib` backward with `+ 10`
    // ran 3 passes. A `PRESELECT` reads the list first.
    assert!(found("FOR EACH tt BY tt.c BY tt.a:\n  tt.c = tt.c + 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt BY tt.a + 0:\n  tt.a = tt.a + 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt BY tt.b DESCENDING:\n  tt.b = tt.b + 10.\nEND.").is_empty());
    assert!(
        found("REPEAT PRESELECT EACH tt USE-INDEX ib:\n  FIND NEXT tt.\n  tt.b = tt.b + 10.\nEND.")
            .is_empty()
    );
    assert!(
        found("DO PRESELECT EACH tt USE-INDEX ib:\n  FIND NEXT tt.\n  tt.b = tt.b + 10.\nEND.")
            .is_empty()
    );
}

#[test]
fn an_index_that_the_model_does_not_pick_with_certainty_is_silent() {
    // Two indexes on `b` tie: the compiler's pick is not known. `OR` may use
    // several indexes.
    let two = "DEFINE TEMP-TABLE u NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER INDEX ia IS PRIMARY a INDEX ib1 b INDEX ib2 b.\n";
    let src = format!("{two}FOR EACH u BY u.b:\n  u.b = u.b + 10.\nEND.\n");
    assert!(check_with(run, ACCESS_SCHEMA, &src).is_empty());
    assert!(found("FOR EACH tt WHERE tt.a = 1 OR tt.b = 2:\n  tt.b = tt.b + 10.\nEND.").is_empty());
}

#[test]
fn an_assignment_to_another_buffer_is_silent() {
    let body = "\
DEFINE BUFFER bt FOR tt.
FOR EACH tt USE-INDEX ib:
  FIND FIRST bt WHERE bt.a = tt.a.
  bt.b = bt.b + 10.
END.
FOR EACH tt USE-INDEX ib:
  tt.b = tt.b + 10.
END.";
    // Only the second loop assigns a field of the buffer that it reads.
    assert_eq!(found(body), [7]);
}

#[test]
fn a_database_table_is_judged_by_the_indexes_of_the_schema() {
    // `Customer` has the indexes CustNum (unique, primary) and Region. On a
    // database table, a walk of an index on `b` with `b = b + 100` ran past 60
    // passes, and a walk of the index on `a` ran 5.
    let src = "\
FOR EACH Customer WHERE Customer.CustNum > 0 EXCLUSIVE-LOCK:
  Customer.CustNum = Customer.CustNum + 1.
END.
FOR EACH Customer USE-INDEX Region EXCLUSIVE-LOCK:
  Customer.Region = Customer.Region + \"x\".
END.
FOR EACH Customer EXCLUSIVE-LOCK:
  Customer.Name = \"x\".
  Customer.Region = \"y\".
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [2, 5]);
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "\
FOR EACH Customer USE-INDEX Region EXCLUSIVE-LOCK:
  Customer.Region = Customer.Region + \"x\".
END.
";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src).len(), 1);
    assert!(super::check_no_schema(run, src).is_empty());
    let broken = format!("{src}DEFINE .\n");
    assert!(super::check_with_recovered(run, ACCESS_SCHEMA, &broken).is_empty());
}

#[test]
fn nothing_is_reported_after_a_lost_include() {
    let src = "@\nFOR EACH Customer USE-INDEX Region EXCLUSIVE-LOCK:\n  Customer.Region = Customer.Region + \"x\".\nEND.\n";
    assert!(check_lost_include(run, ACCESS_SCHEMA, src).is_empty());
}

#[test]
fn a_record_that_leaves_the_range_in_the_same_pass_is_silent() {
    // OpenEdge 12.8.9, three records with g = "4" and b = 1, 2, 3, `USE-INDEX
    // ib`: `ASSIGN tt.g = "5" tt.b = tt.b + 10`, the same in two statements in
    // either order, and with the walk of `ig`, all ran 3 passes. Without the
    // change of `g` the loop ran past 50.
    let control = "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND.";
    assert_eq!(found(control), [2]);
    for body in [
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  ASSIGN tt.g = \"5\" tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  ASSIGN tt.b = tt.b + 10 tt.g = \"5\".\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.g = \"5\".\n  tt.b = tt.b + 10.\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\n  tt.g = \"5\".\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\n  IF tt.a > 1 THEN tt.g = \"5\".\n  ELSE tt.g = \"6\".\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\n  tt.g = tt.s.\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
    // The fixed field may be in the walked index too.
    let src = "FOR EACH v WHERE v.g = \"4\":\n  v.n = v.n + 10.\nEND.\n\
               FOR EACH v WHERE v.g = \"4\":\n  v.n = v.n + 10.\n  v.g = \"5\".\nEND.\n";
    let src = format!("{TABLE}{src}");
    let skip = TABLE.lines().count();
    let got: Vec<usize> = lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - skip)
        .collect();
    assert_eq!(got, [2]);
}

#[test]
fn a_change_of_the_fixed_field_on_some_paths_only_is_reported() {
    // With `IF tt.b > 1000 THEN tt.g = "5"` the loop ran past 50 passes: the
    // path that changes `g` never ran. The rule does not know which paths run,
    // and reports a pass that reaches the assignment and the next pass without
    // the change of `g`.
    for body in [
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\n  IF tt.b > 1000 THEN tt.g = \"5\".\nEND.",
        "FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  IF tt.a > 1 THEN tt.g = \"5\".\n  tt.b = tt.b + 10.\nEND.",
    ] {
        assert_eq!(found(body).len(), 1, "{body}");
    }
    // A change of the field that follows on every path to the next pass keeps
    // the record out, also behind a `LEAVE` of the other branch.
    assert!(found("FOR EACH tt WHERE tt.g = \"4\" USE-INDEX ib:\n  tt.b = tt.b + 10.\n  IF tt.a > 1 THEN LEAVE.\n  tt.g = \"5\".\nEND.").is_empty());
}

#[test]
fn a_constant_that_a_second_pass_repeats_to_no_effect_is_silent() {
    // OpenEdge 12.8.9: `FOR EACH tt USE-INDEX ixn: tt.n = 100.` over three
    // records left the same table as `REPEAT PRESELECT`, and so did `IF tt.n <>
    // 100 THEN tt.n = 100`. The records were read twice (6 passes with a
    // counter), and a statement that acts, `tt.m = tt.m + 1`, ran twice for
    // each record.
    for body in [
        "FOR EACH tt USE-INDEX ib:\n  tt.b = 100.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  IF tt.b = ? THEN tt.b = 0.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  ASSIGN tt.b = 100 tt.c = 0.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  CASE tt.c:\n    WHEN 1 THEN tt.b = 100.\n    OTHERWISE tt.b = 200.\n  END CASE.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  IF tt.c = 1 THEN DO:\n    tt.b = 100.\n    tt.c = 2.\n  END.\n  ELSE tt.b = 200.\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
    // The control for them, and the statements that make the repeat count.
    for acts in [
        "k = k + 1.",
        "tt.c = tt.c + 1.",
        "tt.c += 1.",
        "CASE tt.c:\n    WHEN 1 THEN k = 1.\n  END CASE.",
        "RUN other.p.",
        "CREATE v.",
        "MESSAGE tt.a.",
        "DISPLAY tt.a.",
        "FIND FIRST v NO-ERROR.",
    ] {
        let body = format!("FOR EACH tt USE-INDEX ib:\n  tt.b = 100.\n  {acts}\nEND.");
        assert_eq!(found(&body), [2], "{acts}");
    }
    // A sum is not a constant: the second pass adds again.
    assert_eq!(
        found("FOR EACH tt USE-INDEX ib:\n  tt.b = tt.b + 10.\nEND."),
        [2]
    );
}

#[test]
fn a_compound_assignment_is_read_by_its_operator() {
    // `tt.b += 10` ran past 50 passes; `-=` ran 3 and `*=` ran past 50 (the
    // rule leaves it out). The parser keeps only the operand.
    assert_eq!(found("FOR EACH tt USE-INDEX ib:\n  tt.b += 10.\nEND."), [2]);
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b -= 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b *= 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b /= 10.\nEND.").is_empty());
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b += -10.\nEND.").is_empty());
}

#[test]
fn the_empty_string_moves_a_record_behind_the_cursor_and_is_silent() {
    // OpenEdge 12.8.9, an index on `(g, s)`: `tt.s = ""` and `tt.s = "0"` read
    // each record once, `tt.s = ?` read three of four twice.
    let body =
        |value: &str| format!("FOR EACH tt USE-INDEX isx:\n  tt.s = {value}.\n  k = k + 1.\nEND.");
    assert!(found(&body("\"\"")).is_empty());
    assert_eq!(found(&body("\"9\"")), [2]);
    assert_eq!(found(&body("?")), [2]);
}

#[test]
fn a_constant_in_front_of_a_text_field_is_silent() {
    // OpenEdge 12.8.9: `"0-" + s` ran 3 passes and `"z" + s` past 50, so a
    // constant in front of a text field says nothing about the order. `s +
    // "x"` and `10 + b` moved ahead.
    for body in [
        "FOR EACH tt USE-INDEX isx:\n  tt.s = \"0-\" + tt.s.\nEND.",
        "FOR EACH tt USE-INDEX isx:\n  tt.s = \"z\" + tt.s.\nEND.",
    ] {
        assert!(found(body).is_empty(), "{body}");
    }
    for body in [
        "FOR EACH tt USE-INDEX isx:\n  tt.s = tt.s + \"x\".\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = 10 + tt.b.\nEND.",
    ] {
        assert_eq!(found(body), [2], "{body}");
    }
}

#[test]
fn a_comment_between_the_target_and_the_value_does_not_hide_the_operator() {
    for body in [
        "FOR EACH tt USE-INDEX ib:\n  tt.b = /* x */ tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = /* a /* nested */ b */ tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b = // x\n    tt.b + 10.\nEND.",
        "FOR EACH tt USE-INDEX ib:\n  tt.b /* x */ += 10.\nEND.",
    ] {
        assert_eq!(found(body).len(), 1, "{body}");
    }
    // `-=` with a comment is still no step ahead.
    assert!(found("FOR EACH tt USE-INDEX ib:\n  tt.b -= /* x */ 10.\nEND.").is_empty());
}
