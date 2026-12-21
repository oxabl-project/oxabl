//! A name after `EXCEPT` in a `DISPLAY` must be a field of the displayed
//! record. OpenEdge 12.8.9 refuses `DISPLAY lobt EXCEPT lobt.nosuch.` and
//! `DISPLAY lobt EXCEPT nosuch.` with error 442 ("Field nosuch does not exist
//! in table lobt"), and compiles the forms that name a real field, also before
//! `NO-ERROR` and `IN WINDOW`.
//!
//! `EXCEPT` takes exactly one record (OpenEdge refuses `DISPLAY lobt tt EXCEPT
//! extra.` with error 1496), so the entries are judged only for a `DISPLAY`
//! with one item that the semantic pass resolved to a record. A qualified entry
//! whose qualifier is another table, a temp-table or an unknown name is error
//! 201. With no record, or with several items, the rule stays silent: no
//! finding is better than a guess.

use crate::support::{LOB_DF, finding_lines, rule_findings};
use oxabl_common::Diagnostic;
use oxabl_lint::{undefined_symbol, unknown_table_or_field, unused_variable};

/// `LOB_DF` and a second table `ord`.
fn two_tables() -> String {
    let lob = LOB_DF
        .strip_suffix(".\n")
        .expect("the dump ends with a period");
    format!(
        "{lob}\nADD TABLE \"ord\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"ord\"\n\n\
         ADD FIELD \"onum\" OF \"ord\" AS integer\n  FORMAT \">9\"\n  INITIAL \"0\"\n  \
         POSITION 2\n  ORDER 10\n.\n"
    )
}

fn findings(source: &str) -> Vec<Diagnostic> {
    rule_findings(unknown_table_or_field::run, source, Some(&two_tables()))
}

fn messages(source: &str) -> Vec<String> {
    findings(source).into_iter().map(|d| d.message).collect()
}

fn assert_silent(source: &str) {
    let diags = findings(source);
    assert!(diags.is_empty(), "{source}\n{diags:?}");
}

#[test]
fn a_qualified_entry_that_is_not_a_field_is_reported() {
    let source = "DISPLAY lobt EXCEPT lobt.nosuch.\n";
    let diags = findings(source);
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let span = diags[0].span.span;
    assert_eq!(&source[span.start as usize..span.end as usize], "nosuch");
}

#[test]
fn a_bare_entry_that_is_not_a_field_is_reported() {
    let source = "DISPLAY lobt EXCEPT nosuch.\n";
    let diags = findings(source);
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let span = diags[0].span.span;
    assert_eq!(&source[span.start as usize..span.end as usize], "nosuch");
}

#[test]
fn only_the_entries_that_are_not_fields_are_reported() {
    let source = "DISPLAY lobt EXCEPT cl nosuch lobt.b lobt.ghost arr[2].\n";
    assert_eq!(
        messages(source),
        ["unknown field `nosuch`", "unknown field `ghost`"]
    );
    let source = "DISPLAY lobt EXCEPT nosuch[1].\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
}

#[test]
fn an_entry_before_a_clause_is_judged() {
    for tail in [
        "NO-ERROR",
        "IN WINDOW CURRENT-WINDOW",
        "WITH FRAME f1",
        "FRAME f2",
    ] {
        let source = format!("DISPLAY lobt EXCEPT cl nosuch {tail}.\n");
        assert_eq!(messages(&source), ["unknown field `nosuch`"], "{source}");
        let source = format!("DISPLAY lobt EXCEPT lobt.cl lobt.nosuch {tail}.\n");
        assert_eq!(messages(&source), ["unknown field `nosuch`"], "{source}");
    }
}

#[test]
fn an_entry_of_a_buffer_is_judged_against_its_table() {
    let source = "DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT b2.nosuch.\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
    let source = "DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT nosuch.\n";
    assert_eq!(messages(source), ["unknown field `nosuch`"]);
}

/// The forms OpenEdge 12.8.9 compiles stay silent.
#[test]
fn the_forms_that_compile_are_silent() {
    for source in [
        "DISPLAY lobt EXCEPT cl b NO-ERROR.\n",
        "DISPLAY lobt EXCEPT cl b IN WINDOW CURRENT-WINDOW.\n",
        "DISPLAY lobt EXCEPT lobt.cl lobt.b NO-ERROR.\n",
        "DISPLAY lobt EXCEPT lobt.cl lobt.b.\n",
        "DISPLAY lobt EXCEPT arr[2] lobt.arr[1].\n",
        "DISPLAY lobt NO-ERROR.\n",
    ] {
        assert_silent(source);
    }
}

/// No displayed record, no judgement of a bare name.
#[test]
fn a_bare_entry_with_no_resolved_record_is_silent() {
    for source in [
        "DISPLAY \"x\" EXCEPT nosuch.\n",
        "DISPLAY ghost EXCEPT nosuch.\n",
        "DEFINE VARIABLE v AS CHARACTER NO-UNDO.\nDISPLAY v EXCEPT nosuch.\n",
    ] {
        assert_silent(source);
    }
}

#[test]
fn a_temp_table_record_is_not_judged() {
    assert_silent(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS CHARACTER.\nDISPLAY tt EXCEPT nosuch tt.ghost.\n",
    );
}

#[test]
fn with_no_schema_the_rule_stays_silent() {
    let diags = rule_findings(
        unknown_table_or_field::run,
        "DISPLAY lobt EXCEPT nosuch lobt.ghost.\n",
        None,
    );
    assert!(diags.is_empty(), "{diags:?}");
}

#[test]
fn the_finding_is_on_its_own_line() {
    let source = "DISPLAY lobt EXCEPT cl.\nDISPLAY lobt EXCEPT nosuch.\n";
    assert_eq!(finding_lines(source, &findings(source)), [2]);
}

const DECLARED: &str = "DEFINE TEMP-TABLE tt NO-UNDO FIELD extra AS CHARACTER.\n\
                        DEFINE BUFFER bm FOR missingtable.\n\
                        DEFINE VARIABLE h AS HANDLE NO-UNDO.\n";

fn with_declarations(statement: &str) -> String {
    format!("{DECLARED}{statement}\n")
}

/// LINT0001 reads the items and never the entries, so it is silent for each
/// statement that this file judges, whatever the entries are.
fn assert_no_undefined_symbol(source: &str) {
    let diags = rule_findings(undefined_symbol::run, source, Some(&two_tables()));
    assert!(diags.is_empty(), "{source}\n{diags:?}");
}

/// OpenEdge 12.8.9 refuses each of these with error 1496 ("EXCEPT phrase can
/// be used only in VERB FILE form statements"): `EXCEPT` takes one record. The
/// answer does not depend on the order of the items.
#[test]
fn several_items_before_except_are_silent() {
    for statement in [
        "DISPLAY lobt tt EXCEPT extra cl b.",
        "DISPLAY tt lobt EXCEPT cl b.",
        "DISPLAY lobt tt EXCEPT cl b.",
        "DISPLAY lobt tt EXCEPT extra.",
        "DISPLAY tt lobt EXCEPT extra.",
        "DISPLAY lobt ord EXCEPT onum.",
        "DISPLAY lobt ord EXCEPT nosuch.",
        "DISPLAY lobt bm EXCEPT x.",
        "DISPLAY bm lobt EXCEPT x.",
        "DISPLAY lobt tt EXCEPT tt.extra lobt.nosuch nosuchbuf.cl.",
        "DISPLAY lobt.k lobt.c EXCEPT nosuch.",
    ] {
        let source = with_declarations(statement);
        let diags = findings(&source);
        assert!(diags.is_empty(), "{statement}\n{diags:?}");
        assert_no_undefined_symbol(&source);
    }
}

/// OpenEdge refuses `DISPLAY lobt EXCEPT cl b tt.` with error 442 ("Field tt
/// does not exist in table lobt"): a bare entry is a field of the record only.
#[test]
fn a_bare_entry_named_like_another_record_is_reported() {
    let source = with_declarations("DISPLAY lobt EXCEPT cl b tt.");
    assert_eq!(messages(&source), ["unknown field `tt`"]);
}

/// OpenEdge refuses these with error 201 ("Unknown Field or Variable name"):
/// a qualified entry must name the displayed record.
#[test]
fn a_qualified_entry_of_another_record_is_reported() {
    for (statement, field) in [
        ("DISPLAY lobt EXCEPT nosuchbuf.cl b.", "cl"),
        ("DISPLAY lobt EXCEPT tt.extra cl b.", "extra"),
        ("DISPLAY lobt EXCEPT ord.onum.", "onum"),
        ("DISPLAY lobt EXCEPT cl ord.onum b.", "onum"),
    ] {
        let source = with_declarations(statement);
        let diags = findings(&source);
        assert_eq!(
            messages(&source),
            [format!("unknown field `{field}`")],
            "{statement}"
        );
        let span = diags[0].span.span;
        assert_eq!(
            &source[span.start as usize..span.end as usize],
            field,
            "{statement}"
        );
        assert_no_undefined_symbol(&source);
    }
}

/// A qualifier that is the displayed record, by its table or by its buffer,
/// stands; another buffer of the same table is not judged.
#[test]
fn a_qualified_entry_of_the_displayed_record_is_judged_as_a_field() {
    for statement in [
        "DISPLAY lobt EXCEPT lobt.cl lobt.b.",
        "DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT b2.cl b2.b.",
        "DEFINE BUFFER b2 FOR lobt.\nDISPLAY lobt EXCEPT b2.cl.",
    ] {
        assert_silent(&with_declarations(statement));
    }
    let source = with_declarations("DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT b2.nosuch.");
    assert_eq!(messages(&source), ["unknown field `nosuch`"]);
}

/// OpenEdge 12.8.9 compiles these: `UNLESS-HIDDEN` and `STREAM-HANDLE` come
/// before the one record.
#[test]
fn unless_hidden_and_a_stream_handle_keep_the_judgement_of_the_entries() {
    for statement in [
        "DISPLAY UNLESS-HIDDEN lobt EXCEPT cl b.",
        "DISPLAY STREAM-HANDLE h lobt EXCEPT cl b.",
        "DISPLAY STREAM-HANDLE h UNLESS-HIDDEN lobt EXCEPT lobt.cl b.",
    ] {
        let source = with_declarations(statement);
        assert_silent(&source);
        assert_no_undefined_symbol(&source);
    }
    let source = with_declarations("DISPLAY UNLESS-HIDDEN lobt EXCEPT cl nosuch.");
    assert_eq!(messages(&source), ["unknown field `nosuch`"]);
    let source = with_declarations("DISPLAY STREAM-HANDLE h lobt EXCEPT tt.extra.");
    assert_eq!(messages(&source), ["unknown field `extra`"]);
}

/// The variable of a `STREAM-HANDLE` or `IN WINDOW` expression is read there.
#[test]
fn a_variable_in_a_dropped_display_expression_is_used() {
    for statement in [
        "DISPLAY STREAM-HANDLE h lobt.",
        "DISPLAY lobt IN WINDOW h.",
        "DISPLAY STREAM-HANDLE h UNLESS-HIDDEN lobt EXCEPT cl IN WINDOW CURRENT-WINDOW.",
    ] {
        let source = format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\n{statement}\n");
        let diags = rule_findings(unused_variable::run, &source, Some(&two_tables()));
        assert!(diags.is_empty(), "{statement}\n{diags:?}");
    }
}
