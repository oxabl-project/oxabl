//! `type-mismatch-assignment` (LINT0004) over BLOB, CLOB, CHARACTER, LONGCHAR
//! and MEMPTR values. Each snippet is one of the compile run `L01` ... `L14`
//! against OpenEdge 12.8.9. The compiler accepts the silent ones and refuses
//! L01 and L12 (error 223), which `lob-field-misuse` (LINT0008) reports.
//!
//! The temp-table cases write the field bare, in a block of its table: the
//! semantic pass types a field written as `tt.cl` only for a database table.

use crate::support::{LOB_DF, rule_findings};
use oxabl_common::Diagnostic;
use oxabl_lint::{lob_field_misuse, type_mismatch_assignment};

const DB_PREFIX: &str = "DEFINE BUFFER b2 FOR lobt.\n\
                         FIND FIRST lobt EXCLUSIVE-LOCK NO-ERROR.\n\
                         FIND FIRST b2 NO-LOCK NO-ERROR.\n";

const TT_PREFIX: &str = "DEFINE TEMP-TABLE tt NO-UNDO FIELD b AS BLOB FIELD cl AS CLOB \
                         FIELD c AS CHARACTER.\n";

fn mismatches(source: &str) -> Vec<Diagnostic> {
    rule_findings(type_mismatch_assignment::run, source, Some(LOB_DF))
}

fn misuses(source: &str) -> Vec<Diagnostic> {
    rule_findings(lob_field_misuse::run, source, Some(LOB_DF))
}

fn db(body: &str) -> String {
    format!("{DB_PREFIX}{body}\n")
}

/// `body` runs in a block of the temp-table `tt`, where its fields are bare.
fn tt(body: &str) -> String {
    format!("{TT_PREFIX}FOR EACH tt:\n{body}\nEND.\n")
}

fn assert_silent(snippet: &str, source: &str) {
    let diags = mismatches(source);
    assert!(diags.is_empty(), "{snippet} compiled: {diags:?}\n{source}");
}

fn assert_one_mismatch(snippet: &str, source: &str, message: &str) {
    let diags = mismatches(source);
    assert_eq!(diags.len(), 1, "{snippet}: {diags:?}\n{source}");
    assert_eq!(diags[0].message, message, "{snippet}");
}

/// L04
#[test]
fn a_character_value_assigned_to_a_clob_field() {
    assert_silent("L04", &db("lobt.cl = \"abc\"."));
    assert_silent("L04 tt", &tt("cl = \"abc\"."));
}

/// L05
#[test]
fn a_longchar_variable_assigned_to_a_clob_field() {
    let decl = "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n";
    assert_silent("L05", &db(&format!("{decl}lobt.cl = lc.")));
    assert_silent("L05 tt", &tt(&format!("{decl}cl = lc.")));
}

/// L06
#[test]
fn a_clob_field_assigned_to_a_longchar_variable() {
    let decl = "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n";
    assert_silent("L06", &db(&format!("{decl}lc = lobt.cl.")));
    assert_silent("L06 tt", &tt(&format!("{decl}lc = cl.")));
}

/// L07: no narrowing warning either, as for a LONGCHAR.
#[test]
fn a_clob_field_assigned_to_a_character_variable() {
    let decl = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n";
    assert_silent("L07", &db(&format!("{decl}c = lobt.cl.")));
    assert_silent("L07 tt", &tt(&format!("{decl}c = cl.")));
}

/// L13
#[test]
fn assign_of_a_character_value_to_a_clob_field() {
    assert_silent("L13", &db("ASSIGN lobt.cl = \"x\"."));
    assert_silent("L13 tt", &tt("ASSIGN cl = \"x\"."));
}

/// L14
#[test]
fn a_clob_field_assigned_to_a_character_field() {
    assert_silent("L14", &db("lobt.c = lobt.cl."));
    assert_silent("L14 tt", &tt("c = cl."));
}

/// L02 and L03
#[test]
fn a_memptr_and_a_blob_field_assign_both_ways() {
    let decl = "DEFINE VARIABLE m AS MEMPTR NO-UNDO.\n";
    assert_silent("L02", &db(&format!("{decl}lobt.b = m.")));
    assert_silent("L03", &db(&format!("{decl}m = lobt.b.")));
}

/// L08 to L11: the unknown value and the same type.
#[test]
fn the_unknown_value_and_the_same_large_object_type() {
    assert_silent("L08", &db("lobt.b = ?."));
    assert_silent("L09", &db("lobt.cl = ?."));
    assert_silent("L10", &db("lobt.b = b2.b."));
    assert_silent("L11", &db("lobt.cl = b2.cl."));
}

/// A real mismatch still fires, also for a pair that holds a LOB.
#[test]
fn a_real_mismatch_with_a_clob_field_still_fires() {
    assert_one_mismatch(
        "INTEGER to CLOB",
        &db("DEFINE VARIABLE i AS INTEGER NO-UNDO.\nlobt.cl = i."),
        "type mismatch: cannot assign `INTEGER` to `CLOB`",
    );
    assert_one_mismatch(
        "CLOB to INTEGER",
        &db("DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = lobt.cl."),
        "type mismatch: cannot assign `CLOB` to `INTEGER`",
    );
    assert_one_mismatch(
        "INTEGER to BLOB",
        &db("DEFINE VARIABLE i AS INTEGER NO-UNDO.\nlobt.b = i."),
        "type mismatch: cannot assign `INTEGER` to `BLOB`",
    );
}

/// L01 and L12 are refused by the compiler. `lob-field-misuse` reports them
/// and this rule stays silent: one finding for each place.
#[test]
fn a_refused_plain_assignment_has_one_finding() {
    for (snippet, body) in [("L01", "lobt.b = \"abc\"."), ("L12", "lobt.cl = lobt.b.")] {
        let source = db(body);
        assert_silent(snippet, &source);
        let misuse = misuses(&source);
        assert_eq!(misuse.len(), 1, "{snippet}: {misuse:?}");
    }
}

/// `lob-field-misuse` judges no `ASSIGN` pair, so this rule reports the
/// refused forms there.
#[test]
fn a_refused_assign_pair_has_one_finding() {
    for (body, message) in [
        (
            "ASSIGN lobt.b = \"x\".",
            "type mismatch: cannot assign `CHARACTER` to `BLOB`",
        ),
        (
            "ASSIGN lobt.cl = lobt.b.",
            "type mismatch: cannot assign `BLOB` to `CLOB`",
        ),
    ] {
        let source = db(body);
        assert_one_mismatch(body, &source, message);
        assert!(misuses(&source).is_empty(), "{body}");
    }
}
