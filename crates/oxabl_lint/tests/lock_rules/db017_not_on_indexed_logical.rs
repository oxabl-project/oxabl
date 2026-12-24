//! `not-on-indexed-logical` (DB017).
//!
//! The rows ran on OpenEdge 12.8.9 with `INDEX-INFORMATION` of a query and
//! with the XREF of a compile (see the module docs of the rule).

use oxabl_lint::not_on_indexed_logical::run;

use super::{ACCESS_SCHEMA, check_lost_include, check_with, check_with_recovered, help, lines};

/// The temp-tables: `t` has an index on each of `a` and `f`, and `u` one on
/// `(a, f)`. The records are the rows (1, yes), (2, no), (3, unknown), (4, no).
const TABLES: &str = "\
DEFINE TEMP-TABLE t NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD f AS LOGICAL
    INDEX ia IS PRIMARY a INDEX ixf f INDEX ixfa f a.
DEFINE TEMP-TABLE u NO-UNDO FIELD a AS INTEGER FIELD f AS LOGICAL
    INDEX iaf IS PRIMARY a f.
DEFINE TEMP-TABLE v NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD f AS LOGICAL
    INDEX iab IS PRIMARY a b INDEX ixf f.
DEFINE TEMP-TABLE w NO-UNDO FIELD a AS INTEGER FIELD f AS LOGICAL
    INDEX ia IS PRIMARY a INDEX ixf f.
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
fn a_negation_that_an_index_of_the_field_would_bracket_is_reported() {
    // `NOT f` and `f <> YES` read the whole index (`WHOLE-INDEX`), `f = NO`
    // used the index of `f`.
    for term in [
        "NOT t.f",
        "t.f <> YES",
        "t.f <> NO",
        "t.f <> TRUE",
        "t.f NE FALSE",
        "YES <> t.f",
        "NOT t.f AND t.b > 0",
    ] {
        let body = format!("FOR EACH t WHERE {term}:\nEND.");
        assert_eq!(found(&body), [1], "{term}");
    }
}

#[test]
fn every_statement_that_searches_is_read() {
    // The XREF said `WHOLE-INDEX` for each of these, and the index of `f` for
    // the `f = NO` of each.
    for body in [
        "FOR EACH t WHERE NOT t.f:\nEND.",
        "FIND FIRST t WHERE NOT t.f NO-ERROR.",
        "DEFINE VARIABLE ok AS LOGICAL NO-UNDO.\nok = CAN-FIND(FIRST t WHERE NOT t.f).",
        "DO PRESELECT EACH t WHERE NOT t.f:\nEND.",
        "DEFINE QUERY q FOR t.\nOPEN QUERY q FOR EACH t WHERE NOT t.f.",
    ] {
        let found = found(body);
        assert_eq!(found.len(), 1, "{body}");
    }
}

#[test]
fn the_message_names_the_term_the_replacement_and_the_index() {
    let src = format!("{TABLES}FOR EACH t WHERE NOT t.f:\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`NOT t.f` brackets no index, so the search reads the whole index `ia`: `t.f = NO` \
         brackets the index `ixf`"
    );
    assert_eq!(help(&diags[0]), "Write `t.f = NO`.");
    let at = diags[0].span.span;
    assert_eq!(&src[at.start as usize..at.end as usize], "NOT t.f");
}

#[test]
fn a_not_equal_says_that_the_unknown_value_is_left_out() {
    // `f <> YES` gave the records 2, 3 and 4 and `f = NO` the records 2 and 4:
    // the record with an unknown `f` is the difference. `NOT f` gave 2 and 4.
    let src =
        format!("{TABLES}FOR EACH t WHERE t.f <> YES:\nEND.\nFOR EACH t WHERE t.f <> NO:\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 2, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`t.f <> YES` brackets no index, so the search reads the whole index `ia`: `t.f = NO` \
         brackets the index `ixf` and leaves out the records where the field is unknown"
    );
    assert_eq!(
        help(&diags[0]),
        "Write `t.f = NO`. `t.f = NO OR t.f = ?` keeps the records where it is unknown."
    );
    assert!(
        diags[1]
            .message
            .contains("`t.f = YES` brackets the index `ixf`")
    );
}

#[test]
fn the_index_that_continues_with_the_field_after_a_fixed_one_is_named() {
    // `a = 1 AND NOT f` used `ia`; `a = 1 AND f = NO` used `iaf` (two fields).
    let src = format!("{TABLES}FOR EACH u WHERE u.a = 1 AND NOT u.f:\nEND.\n");
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`NOT u.f` brackets no index, so the search brackets the index `iaf` with fewer fields: \
         `u.f = NO` brackets the index `iaf`"
    );
}

#[test]
fn an_index_that_holds_the_field_after_a_field_that_is_not_fixed_is_silent() {
    // `WHERE f = NO` read the whole index of (a, f).
    assert!(found("FOR EACH u WHERE NOT u.f:\nEND.").is_empty());
    assert!(found("FOR EACH u WHERE u.a > 1 AND NOT u.f:\nEND.").is_empty());
}

#[test]
fn another_term_that_brackets_as_much_or_more_is_silent() {
    // `NOT f AND a = 2` used `ia` and `f = NO AND a = 2` used `ia` and `ixf`;
    // `NOT f AND a = 2 AND b = 3` used `iab`.
    assert!(found("FOR EACH w WHERE NOT w.f AND w.a = 2:\nEND.").is_empty());
    assert!(found("FOR EACH v WHERE NOT v.f AND v.a = 2 AND v.b = 3:\nEND.").is_empty());
    // A range is not as much: `NOT f AND a > 2` used `ia` and `f = NO AND a >
    // 2` used `ixf`.
    assert_eq!(found("FOR EACH w WHERE NOT w.f AND w.a > 2:\nEND."), [1]);
    // The control for the first: a table with no `ia`.
    assert_eq!(found("FOR EACH v WHERE NOT v.f AND v.b > 2:\nEND."), [1]);
}

#[test]
fn a_word_index_and_an_inactive_index_bracket_nothing() {
    // With a word index on `s`, `s = "x" AND NOT f` read the whole index of
    // `a`, and `s = "x" AND f = NO` the index of `f`: only `CONTAINS` brackets
    // a word index.
    let src = "\
DEFINE TEMP-TABLE tw NO-UNDO FIELD a AS INTEGER FIELD s AS CHARACTER FIELD f AS LOGICAL
    INDEX ia IS PRIMARY a INDEX iw IS WORD-INDEX s INDEX ixf f.
FOR EACH tw WHERE tw.s = \"x\" AND NOT tw.f:
END.
";
    let diags = check_with(run, ACCESS_SCHEMA, src);
    assert_eq!(lines(src, &diags), [3]);
    assert!(
        diags[0].message.ends_with("brackets the index `ixf`"),
        "{}",
        diags[0].message
    );
    // An inactive index is not used: no rewrite brackets it.
    let df = "\
ADD TABLE \"Flag\"
ADD FIELD \"Num\" OF \"Flag\" AS integer
ADD FIELD \"On\" OF \"Flag\" AS logical
ADD INDEX \"Num\" ON \"Flag\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"Num\" ASCENDING
ADD INDEX \"On\" ON \"Flag\"
  INACTIVE
  INDEX-FIELD \"On\" ASCENDING
";
    let src = "FOR EACH Flag WHERE NOT Flag.On NO-LOCK:\nEND.\n";
    assert!(check_with(run, df, src).is_empty());
    assert_eq!(
        check_with(oxabl_lint::whole_index_scan::run, df, src).len(),
        1
    );
}

#[test]
fn use_index_names_the_index_and_nothing_changes_it() {
    assert!(found("FOR EACH t USE-INDEX ia WHERE NOT t.f:\nEND.").is_empty());
    assert_eq!(found("FOR EACH t WHERE NOT t.f:\nEND."), [1]);
}

#[test]
fn a_term_of_an_or_a_parenthesis_and_the_unknown_value_are_silent() {
    for term in [
        "NOT t.f OR t.a = 1",
        "NOT (t.f)",
        "t.f <> ?",
        "NOT t.f = YES",
        "NOT t.a = 1",
    ] {
        let body = format!("FOR EACH t WHERE {term}:\nEND.");
        assert!(found(&body).is_empty(), "{term}");
    }
}

#[test]
fn a_negation_that_no_index_of_the_field_helps_is_left_to_whole_index_scan() {
    // The XREF of a database table gave `WHOLE-INDEX` for `NOT f` and `f <> YES`
    // and the index of `f` for `f = NO`. `Account.Active` has an index,
    // `Customer.Name` has none. The negation of
    // `Active` is DB017's, whole-index-scan leaves it out; the equality of an
    // unindexed field is whole-index-scan's.
    let src = "\
FOR EACH Account WHERE NOT Account.Active NO-LOCK:
END.
FOR EACH Account WHERE Account.AcctNum > 0 AND NOT Account.Active NO-LOCK:
END.
FOR EACH Customer WHERE Customer.Name <> \"x\" NO-LOCK:
END.
";
    let db017 = lines(src, &check_with(run, ACCESS_SCHEMA, src));
    assert_eq!(db017, [1, 3]);
    let db002 = lines(
        src,
        &check_with(oxabl_lint::whole_index_scan::run, ACCESS_SCHEMA, src),
    );
    assert_eq!(db002, [5]);
}

#[test]
fn a_logical_field_with_no_index_is_judged_by_whole_index_scan_alone() {
    let df = "\
ADD TABLE \"Flag\"
ADD FIELD \"Num\" OF \"Flag\" AS integer
ADD FIELD \"On\" OF \"Flag\" AS logical
ADD INDEX \"Num\" ON \"Flag\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"Num\" ASCENDING
";
    let src = "FOR EACH Flag WHERE NOT Flag.On NO-LOCK:\nEND.\n";
    assert!(check_with(run, df, src).is_empty());
    assert_eq!(
        check_with(oxabl_lint::whole_index_scan::run, df, src).len(),
        1
    );
}

#[test]
fn nothing_is_reported_without_a_schema_or_after_a_recovered_parse() {
    let src = "FOR EACH Account WHERE NOT Account.Active NO-LOCK:\nEND.\n";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src).len(), 1);
    assert!(super::check_no_schema(run, src).is_empty());
    let broken = format!("{src}DEFINE .\n");
    assert!(check_with_recovered(run, ACCESS_SCHEMA, &broken).is_empty());
}

#[test]
fn nothing_is_reported_after_a_lost_include() {
    let src = "@\nFOR EACH Account WHERE NOT Account.Active NO-LOCK:\nEND.\n";
    assert!(check_lost_include(run, ACCESS_SCHEMA, src).is_empty());
}
