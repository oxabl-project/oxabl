//! The names after `EXCEPT` are fields of the record before them, qualified or
//! not. OpenEdge 12.8.9 compiles each statement below against the database
//! table `lobt` (`cl` a CLOB, `b` a BLOB, `arr` an `EXTENT 3` array).
//!
//! The sources have no `FIND`, so no record is in scope for a bare field name:
//! the list itself must name the record.

use crate::support::{LOB_DF, parse, rule_findings};
use oxabl_ast::StatementKind;
use oxabl_common::{Diagnostic, FileId};
use oxabl_lint::undefined_symbol;
use oxabl_semantic::{AnalysisContext, Resolution, UnresolvedReason, analyze_file};

fn findings(source: &str) -> Vec<Diagnostic> {
    rule_findings(undefined_symbol::run, source, Some(LOB_DF))
}

fn assert_silent(source: &str) {
    let diags = findings(source);
    assert!(diags.is_empty(), "{source}\n{diags:?}");
}

/// `DISPLAY` was the statement that misread the list: the period of `lobt.cl`
/// ended the statement and `cl` began a new one.
#[test]
fn display_except_with_qualified_fields() {
    assert_silent("DISPLAY lobt EXCEPT lobt.cl lobt.b.\n");
    assert_silent("FIND FIRST lobt NO-LOCK NO-ERROR.\nDISPLAY lobt EXCEPT lobt.cl lobt.b.\n");
}

#[test]
fn display_except_with_bare_fields() {
    assert_silent("DISPLAY lobt EXCEPT cl b.\n");
}

#[test]
fn display_except_with_a_subscripted_field() {
    assert_silent("DISPLAY lobt EXCEPT lobt.arr[1].\n");
    assert_silent("DISPLAY lobt EXCEPT arr[2] cl.\n");
}

#[test]
fn display_except_before_a_frame_phrase() {
    assert_silent("DISPLAY lobt EXCEPT lobt.cl lobt.b WITH FRAME f1.\n");
    assert_silent("DISPLAY lobt EXCEPT lobt.cl lobt.b FRAME f2.\n");
    assert_silent("DISPLAY lobt EXCEPT lobt.cl WITH 2 COLUMNS.\n");
}

#[test]
fn display_except_through_a_buffer() {
    assert_silent("DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT b2.cl b2.b.\n");
    assert_silent("DEFINE BUFFER b2 FOR lobt.\nDISPLAY b2 EXCEPT cl b.\n");
}

/// The other statements with an `EXCEPT` field list read it without a false
/// finding; none of them had the `DISPLAY` fault.
#[test]
fn every_other_except_list_is_silent() {
    for statement in [
        "BUFFER-COPY lobt EXCEPT lobt.cl lobt.b TO lobt.",
        "BUFFER-COPY lobt EXCEPT cl b TO lobt.",
        "BUFFER-COMPARE lobt EXCEPT lobt.cl lobt.b TO lobt.",
        "BUFFER-COMPARE lobt EXCEPT cl b TO lobt.",
        "EXPORT lobt EXCEPT lobt.cl lobt.b.",
        "EXPORT DELIMITER \",\" lobt EXCEPT cl b.",
        "UPDATE lobt EXCEPT lobt.cl lobt.b.",
        "UPDATE lobt EXCEPT cl b WITH FRAME f3.",
        "ENABLE ALL EXCEPT lobt.cl lobt.b.",
        "ENABLE lobt EXCEPT lobt.cl lobt.b.",
        "ENABLE lobt EXCEPT cl b WITH FRAME f4.",
        "ASSIGN lobt EXCEPT lobt.cl lobt.b.",
        "ASSIGN lobt EXCEPT cl b.",
        "SET lobt EXCEPT lobt.cl lobt.b.",
        "PROMPT-FOR lobt EXCEPT lobt.cl lobt.b.",
        "FORM lobt EXCEPT lobt.cl lobt.b WITH FRAME f5.",
        "DEFINE FRAME f6 lobt EXCEPT lobt.cl lobt.b.",
        "FOR EACH lobt EXCEPT (cl b) NO-LOCK: END.",
    ] {
        assert_silent(&format!("{statement}\nDISPLAY lobt.k.\n"));
    }
}

/// The resolution of the `EXCEPT` names, read from the semantic pass: a name of
/// the table resolves, in each spelling, and a name that is not one does not.
#[test]
fn except_names_resolve_as_fields_of_the_displayed_record() {
    let source = "DISPLAY lobt EXCEPT lobt.cl b arr[2] lobt.nosuch ghostfield.\n";
    let schema = oxabl_schema::test_support::schema_from_df(LOB_DF);
    let program = parse(source);
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools);
    ctx.schema_loaded = true;
    let sem = analyze_file(program.statements, &ctx);
    let stmt = program.pools.stmt_iter(program.statements).next().unwrap();
    let StatementKind::Display { except, .. } = &stmt.kind else {
        panic!("a DISPLAY statement");
    };
    let node_of = |i: usize| {
        let mut e = program.pools.expr(program.pools.exprs(*except)[i]);
        while let oxabl_ast::ExpressionKind::ArrayAccess { array, .. } = e.kind {
            e = program.pools.expr(array);
        }
        e.id
    };
    let field = |i: usize| sem.references.get(node_of(i)).cloned();
    for (i, name) in [(0, "cl"), (1, "b"), (2, "arr")] {
        let Some(Resolution::Resolved(sym)) = field(i) else {
            panic!("{name}: {:?}", field(i));
        };
        assert!(
            sem.symbols
                .get(sym)
                .name
                .as_str()
                .eq_ignore_ascii_case(name),
            "{name}"
        );
    }
    for i in [3, 4] {
        assert!(
            matches!(
                field(i),
                Some(Resolution::Unresolved {
                    reason: UnresolvedReason::NotInScope,
                    ..
                })
            ),
            "{:?}",
            field(i)
        );
    }
}
