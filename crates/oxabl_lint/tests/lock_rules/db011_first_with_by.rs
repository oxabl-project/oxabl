//! `first-with-by` (DB011).
//!
//! Each reported row was run on OpenEdge 12.8.9 (see the module docs of the
//! rule): the record that the statement gives is not the one that the `BY`
//! asks for. The temp-table `t` has the fields `a`, `b` and `c` and the rows
//! (a, b) = (1, 20), (2, 40), (3, 10), (4, 30).

use oxabl_lint::first_with_by::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, labels, lines};

/// `t` with the given indexes, and `body` after it.
fn program(indexes: &str, body: &str) -> String {
    format!(
        "DEFINE TEMP-TABLE t NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER\n    {indexes}.\n{body}\n"
    )
}

/// The lines of the findings, counted from the statement after the definition.
fn found(indexes: &str, body: &str) -> Vec<usize> {
    let src = program(indexes, body);
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - 2)
        .collect()
}

const PK_A: &str = "INDEX ia IS PRIMARY UNIQUE a";
const PK_A_IX_B: &str = "INDEX ia IS PRIMARY UNIQUE a INDEX ib b";
const IX_AB: &str = "INDEX iab IS PRIMARY a b";

#[test]
fn a_first_or_last_by_a_field_that_no_index_starts_with_is_reported() {
    // OpenEdge gave a = 1 and a = 4 for the first two, a = 1 for the third.
    for body in [
        "FOR FIRST t BY t.b:\nEND.",
        "FOR LAST t BY t.b:\nEND.",
        "FOR FIRST t BREAK BY t.b:\nEND.",
        "FOR FIRST t NO-LOCK BY t.b:\nEND.",
        "FOR FIRST t WHERE t.a > 0 BY t.b:\nEND.",
    ] {
        assert_eq!(found(PK_A, body), [1], "{body}");
    }
}

#[test]
fn the_message_names_the_by_item_and_the_index() {
    let src = program(PK_A, "FOR FIRST t BY t.b DESCENDING:\nEND.");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`BY t.b DESCENDING` sorts nothing: `FOR FIRST` takes the first record of the index `ia`"
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(3, "reads the first record of `ia`".to_string())]
    );
    let text = &src[diags[0].span.span.start as usize..diags[0].span.span.end as usize];
    assert_eq!(text, "BY t.b DESCENDING");
}

#[test]
fn an_index_on_the_by_field_gives_the_order_and_is_silent() {
    // With `ib`: FIRST gave a = 3 and LAST gave a = 2, the sorted answers.
    for body in [
        "FOR FIRST t BY t.b:\nEND.",
        "FOR LAST t BY t.b:\nEND.",
        "FOR FIRST t WHERE t.c > 0 BY t.b:\nEND.",
        "FOR FIRST t WHERE t.a >= 1 AND t.b > 0 BY t.b:\nEND.",
        "FOR FIRST t USE-INDEX ib BY t.b:\nEND.",
        "FOR FIRST t BREAK BY t.b:\nEND.",
    ] {
        assert!(found(PK_A_IX_B, body).is_empty(), "{body}");
    }
    // The same statements with the index on `b` left out are reported.
    assert_eq!(found(PK_A, "FOR FIRST t WHERE t.c > 0 BY t.b:\nEND."), [1]);
}

#[test]
fn use_index_and_a_where_on_another_index_decide_the_walk() {
    // OpenEdge gave a = 1 for each: the index named or bracketed is walked.
    for body in [
        "FOR FIRST t USE-INDEX ia BY t.b:\nEND.",
        "FOR FIRST t WHERE t.a > 0 BY t.b:\nEND.",
        "FOR FIRST t WHERE t.a < 4 BY t.b:\nEND.",
    ] {
        assert_eq!(found(PK_A_IX_B, body), [1], "{body}");
    }
}

#[test]
fn descending_is_ignored_by_first_and_last() {
    // With the ascending `ib`: FIRST BY b DESCENDING gave a = 3 (a = 2 sorted)
    // and LAST gave a = 2 (a = 3 sorted). With a descending index on `b` the
    // same statements gave the sorted answers, and the ascending BY did not.
    for body in [
        "FOR FIRST t BY t.b DESCENDING:\nEND.",
        "FOR LAST t BY t.b DESCENDING:\nEND.",
    ] {
        assert_eq!(found(PK_A_IX_B, body), [1], "{body}");
        assert!(
            found("INDEX ia IS PRIMARY UNIQUE a INDEX ib b DESCENDING", body).is_empty(),
            "{body}"
        );
    }
    for body in ["FOR FIRST t BY t.b:\nEND.", "FOR LAST t BY t.b:\nEND."] {
        assert_eq!(
            found("INDEX ia IS PRIMARY UNIQUE a INDEX ib b DESCENDING", body),
            [1],
            "{body}"
        );
    }
}

#[test]
fn an_unmarked_component_after_descending_is_descending_too() {
    // `INDEX i a DESCENDING b` sorts `b` descending as well.
    let indexes = "INDEX i IS PRIMARY a DESCENDING b";
    assert!(
        found(
            indexes,
            "FOR FIRST t BY t.a DESCENDING BY t.b DESCENDING:\nEND."
        )
        .is_empty()
    );
    assert_eq!(
        found(indexes, "FOR FIRST t BY t.a DESCENDING BY t.b:\nEND."),
        [1]
    );
}

#[test]
fn a_by_after_the_fixed_components_of_the_index_is_silent() {
    // Index (a, b), rows (1, 20) (1, 40) (2, 10) (2, 30): `BY b` gave (1, 20)
    // and not (2, 10); `WHERE a = 2 BY b` gave (2, 10); `WHERE a >= 1 BY b`
    // gave (1, 20); `BY a BY b` gave (1, 20).
    assert_eq!(found(IX_AB, "FOR FIRST t BY t.b:\nEND."), [1]);
    assert_eq!(
        found(IX_AB, "FOR FIRST t WHERE t.a >= 1 BY t.b:\nEND."),
        [1]
    );
    assert!(found(IX_AB, "FOR FIRST t BY t.a BY t.b:\nEND.").is_empty());
    assert!(found(IX_AB, "FOR FIRST t BY t.a:\nEND.").is_empty());
    assert!(found(IX_AB, "FOR FIRST t WHERE t.a = 2 BY t.b:\nEND.").is_empty());
    assert!(found(IX_AB, "FOR LAST t WHERE t.a = 2 BY t.b:\nEND.").is_empty());
    assert!(found(IX_AB, "FOR FIRST t WHERE t.a = 2 BY t.a BY t.b:\nEND.").is_empty());
    assert_eq!(
        found(IX_AB, "FOR FIRST t WHERE t.a = 2 BY t.b DESCENDING:\nEND."),
        [1]
    );
}

#[test]
fn a_fixed_component_inside_the_index_is_skipped() {
    // With the index (a, b, c) and `b` fixed, the records of the walk are in
    // the order of (a, c): OpenEdge gave the sorted record for `BY a BY c`
    // and not for `BY c`.
    let indexes = "INDEX iabc IS PRIMARY a b c";
    assert!(found(indexes, "FOR FIRST t WHERE t.b = 2 BY t.a BY t.c:\nEND.").is_empty());
    assert_eq!(
        found(indexes, "FOR FIRST t WHERE t.b = 2 BY t.c:\nEND."),
        [1]
    );
}

#[test]
fn a_by_item_that_the_index_gives_only_in_part_is_reported() {
    // With the index on `b` and two records with b = 10, `BY b BY c` took the
    // first of them by index order, and not the one with the lower c.
    assert_eq!(found(PK_A_IX_B, "FOR FIRST t BY t.b BY t.c:\nEND."), [1]);
}

#[test]
fn a_by_expression_and_a_table_without_an_index_are_reported() {
    // `BY b + 0` gave a = 1, and so did `BY b` on a table with no index.
    assert_eq!(found(PK_A_IX_B, "FOR FIRST t BY t.b + 0:\nEND."), [1]);
    let src = "\
DEFINE TEMP-TABLE n NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER.
FOR FIRST n BY n.b:
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [2]);
}

#[test]
fn a_join_a_unique_key_and_a_loop_are_silent() {
    // `FOR EACH p, FIRST q ... BY q.x` sorted the outer records, and
    // `FOR FIRST p, EACH q BY q.x` sorted the records of q.
    let src = "\
DEFINE TEMP-TABLE p NO-UNDO FIELD k AS INTEGER INDEX ik IS PRIMARY UNIQUE k.
DEFINE TEMP-TABLE q NO-UNDO FIELD k AS INTEGER FIELD x AS INTEGER INDEX iq IS PRIMARY k.
FOR EACH p, FIRST q WHERE q.k = p.k BY q.x:
END.
FOR FIRST p, EACH q WHERE q.k > 0 BY q.x:
END.
FOR EACH q BY q.x:
  LEAVE.
END.
FOR FIRST q BY q.k:
END.
FOR FIRST q:
END.
";
    assert!(check_with(run, ACCESS_SCHEMA, src).is_empty());
    // A WHERE that matches a unique key in full finds one record.
    assert!(found(PK_A, "FOR FIRST t WHERE t.a = 2 BY t.b:\nEND.").is_empty());
}

#[test]
fn a_database_table_is_judged_by_the_indexes_of_the_schema() {
    // `Customer` has the indexes CustNum (unique, primary) and Region. A
    // database table with a primary index on `a` and one on `b` gave the same
    // records as the temp-table rows of the module docs.
    let src = "\
FOR FIRST Customer NO-LOCK BY Customer.Name:
END.
FOR LAST Customer NO-LOCK BY Customer.Region:
END.
FOR FIRST Customer NO-LOCK BY Customer.CustNum:
END.
FOR FIRST Customer WHERE Customer.CustNum > 5 NO-LOCK BY Customer.Region:
END.
FOR FIRST Customer WHERE Customer.CustNum = 5 NO-LOCK BY Customer.Name:
END.
";
    assert_eq!(lines(src, &check_with(run, ACCESS_SCHEMA, src)), [1, 7]);
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "FOR FIRST Customer NO-LOCK BY Customer.Name:\nEND.\n";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src).len(), 1);
    assert!(super::check_no_schema(run, src).is_empty());
    let broken = "FOR FIRST Customer NO-LOCK BY Customer.Name:\nEND.\nDEFINE .\n";
    assert!(super::check_with_recovered(run, ACCESS_SCHEMA, broken).is_empty());
}

#[test]
fn nothing_is_reported_after_a_lost_include() {
    let src = "@\nFOR FIRST Customer NO-LOCK BY Customer.Name:\nEND.\n";
    assert!(check_lost_include(run, ACCESS_SCHEMA, src).is_empty());
}
