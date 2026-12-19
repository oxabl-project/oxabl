//! `lob-field-misuse` (LINT0008): a BLOB or CLOB field in a context that an
//! OpenEdge compile refused.
//!
//! Each firing test is the body of one snippet of the compile run (`L01` ...)
//! and names the message number the compiler gave. Each silent test is a snippet
//! that compiled. The compile run put two `FIND` statements before every body,
//! so each source here does the same.
//!
//! The editor forms and the `LENGTH` form in a `WHERE` were compiled on
//! OpenEdge 12.8.9 after the review. Their tests name the shape, because they
//! have no snippet id of that run.

use crate::support::{LOB_DF, finding_lines, rule_findings};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lint::{LINT0008, lob_field_misuse};

const PREFIX: &str = "DEFINE BUFFER b2 FOR lobt.\n\
                      FIND FIRST lobt EXCLUSIVE-LOCK NO-ERROR.\n\
                      FIND FIRST b2 NO-LOCK NO-ERROR.\n";
const PREFIX_LINES: usize = 3;

/// The temp-table twin of `lobt`: the compile run gave the same result for it.
const TT_PREFIX: &str = "DEFINE TEMP-TABLE tt NO-UNDO FIELD b AS BLOB FIELD cl AS CLOB \
                         FIELD c AS CHARACTER.\n\
                         DEFINE BUFFER b2 FOR tt.\n\
                         FIND FIRST tt EXCLUSIVE-LOCK NO-ERROR.\n\
                         FIND FIRST b2 NO-LOCK NO-ERROR.\n";

fn lint(body: &str) -> (String, Vec<Diagnostic>) {
    let source = format!("{PREFIX}{body}\n");
    let diags = rule_findings(lob_field_misuse::run, &source, Some(LOB_DF));
    (source, diags)
}

/// `body` gives one finding, on its first line, with `error` in the help.
fn assert_refused(snippet: &str, body: &str, error: &str) {
    let (source, diags) = lint(body);
    assert_eq!(diags.len(), 1, "{snippet}: {diags:?}");
    assert_eq!(diags[0].code.0, LINT0008, "{snippet}");
    assert_eq!(diags[0].severity, Severity::Error, "{snippet}");
    let help = diags[0].help.as_deref().unwrap_or_default();
    assert!(help.contains(error), "{snippet}: {help}");
    assert!(help.contains("COPY-LOB"), "{snippet}: {help}");
    let first = PREFIX_LINES + 1;
    let last = first + body.matches('\n').count();
    let line = finding_lines(&source, &diags)[0];
    assert!((first..=last).contains(&line), "{snippet}: line {line}");
}

fn assert_clean(snippet: &str, body: &str) {
    let (_, diags) = lint(body);
    assert!(
        diags.is_empty(),
        "{snippet} compiled, so no finding: {diags:?}"
    );
}

/// L01: OpenEdge error 223.
#[test]
fn a_character_value_assigned_to_a_blob_field() {
    assert_refused("L01", "lobt.b = \"abc\".", "223");
}

/// L12: OpenEdge error 223.
#[test]
fn a_blob_field_assigned_to_a_clob_field() {
    assert_refused("L12", "lobt.cl = lobt.b.", "223");
}

/// L16: OpenEdge error 223.
#[test]
fn a_clob_field_equal_to_a_character_value() {
    assert_refused("L16", "IF lobt.cl = \"x\" THEN .", "223");
}

/// L19: OpenEdge error 11837.
#[test]
fn a_clob_field_in_an_ordering_comparison() {
    assert_refused("L19", "IF lobt.cl > \"a\" THEN .", "11837");
}

/// L20: OpenEdge error 223.
#[test]
fn a_clob_field_with_begins() {
    assert_refused("L20", "IF lobt.cl BEGINS \"x\" THEN .", "223");
}

/// L21: OpenEdge error 223.
#[test]
fn a_clob_field_with_matches() {
    assert_refused("L21", "IF lobt.cl MATCHES \"*x*\" THEN .", "223");
}

/// L22: OpenEdge error 11420.
#[test]
fn a_clob_field_in_the_where_of_for_each() {
    assert_refused(
        "L22",
        "FOR EACH lobt WHERE lobt.cl = \"x\" NO-LOCK: END.",
        "11420",
    );
}

/// L23: OpenEdge error 11420.
#[test]
fn a_blob_field_in_the_where_of_for_each() {
    assert_refused(
        "L23",
        "FOR EACH lobt WHERE lobt.b = ? NO-LOCK: END.",
        "11420",
    );
}

/// L24: OpenEdge error 11420.
#[test]
fn a_clob_field_in_the_where_of_find() {
    assert_refused(
        "L24",
        "FIND FIRST lobt WHERE lobt.cl = \"x\" NO-LOCK NO-ERROR.",
        "11420",
    );
}

/// OpenEdge 12.8.9: error 11420. A LOB field inside a function call in the
/// `WHERE` is still a LOB field in the `WHERE`.
#[test]
fn a_clob_field_in_a_function_in_the_where() {
    assert_refused(
        "where-length",
        "FOR EACH lobt NO-LOCK WHERE LENGTH(lobt.cl) > 0: END.",
        "11420",
    );
}

/// L25: OpenEdge error 11382.
#[test]
fn a_blob_field_in_display() {
    assert_refused("L25", "DISPLAY lobt.b.", "11382");
}

/// L26: OpenEdge error 11382.
#[test]
fn a_clob_field_in_display() {
    assert_refused("L26", "DISPLAY lobt.cl.", "11382");
}

/// OpenEdge 12.8.9: error 11382. A CLOB shown in a large editor is refused.
#[test]
fn a_clob_field_in_a_large_editor_display() {
    assert_refused(
        "editor-large",
        "DISPLAY lobt.cl VIEW-AS EDITOR LARGE SIZE 60 BY 5.",
        "11382",
    );
}

/// OpenEdge 12.8.9: error 11382. The frame definition shows the CLOB in a
/// large editor, and the `DISPLAY` uses that frame.
#[test]
fn a_clob_field_in_a_frame_editor_and_displayed_with_it() {
    assert_refused(
        "frame-editor-large",
        "DEFINE FRAME fr lobt.cl VIEW-AS EDITOR LARGE SIZE 60 BY 5.\nDISPLAY lobt.cl WITH FRAME fr.",
        "11382",
    );
}

/// OpenEdge 12.8.9: error 11382.
#[test]
fn a_clob_field_in_an_editor_display_without_large() {
    assert_refused(
        "editor",
        "DISPLAY lobt.cl VIEW-AS EDITOR SIZE 60 BY 5.",
        "11382",
    );
}

/// L27: OpenEdge error 11382.
#[test]
fn a_clob_field_in_message() {
    assert_refused("L27", "MESSAGE lobt.cl.", "11382");
}

/// L28: OpenEdge error 11382.
#[test]
fn a_clob_field_in_put() {
    assert_refused("L28", "PUT UNFORMATTED lobt.cl.", "11382");
}

/// L32: OpenEdge error 223.
#[test]
fn a_clob_field_in_substring() {
    assert_refused(
        "L32",
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = SUBSTRING(lobt.cl, 1, 2).",
        "223",
    );
}

/// L33: OpenEdge error 223.
#[test]
fn a_clob_field_joined_with_plus() {
    assert_refused(
        "L33",
        "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nlc = lobt.cl + \"x\".",
        "223",
    );
}

/// Snippets that compiled: none of them is reported.
macro_rules! compiled_clean {
    ($($name:ident: $id:literal, $body:literal;)*) => {
        $(
            #[test]
            fn $name() {
                assert_clean($id, $body);
            }
        )*
    };
}

compiled_clean! {
    l02_compiled: "L02", "DEFINE VARIABLE m AS MEMPTR NO-UNDO.\nlobt.b = m.";
    l03_compiled: "L03", "DEFINE VARIABLE m AS MEMPTR NO-UNDO.\nm = lobt.b.";
    l04_compiled: "L04", "lobt.cl = \"abc\".";
    l05_compiled: "L05", "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nlobt.cl = lc.";
    l06_compiled: "L06", "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nlc = lobt.cl.";
    l07_compiled: "L07", "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = lobt.cl.";
    l08_compiled: "L08", "lobt.b = ?.";
    l09_compiled: "L09", "lobt.cl = ?.";
    l10_compiled: "L10", "lobt.b = b2.b.";
    l11_compiled: "L11", "lobt.cl = b2.cl.";
    l13_compiled: "L13", "ASSIGN lobt.cl = \"x\".";
    l14_compiled: "L14", "lobt.c = lobt.cl.";
    l15_compiled: "L15", "IF lobt.b = b2.b THEN .";
    l17_compiled: "L17", "IF lobt.b = ? THEN .";
    l18_compiled: "L18", "IF lobt.cl <> ? THEN .";
    l29_compiled: "L29", "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = LENGTH(lobt.cl).";
    l30_compiled: "L30", "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = LENGTH(lobt.b).";
    l31_compiled: "L31", "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = STRING(lobt.cl).";
    l34_compiled: "L34", "DEFINE VARIABLE m AS MEMPTR NO-UNDO.\nCOPY-LOB FROM lobt.b TO m.";
    l35_compiled: "L35", "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nCOPY-LOB FROM lobt.cl TO lc.";
}

#[test]
fn a_where_finding_is_the_only_one_for_its_clause() {
    let (_, diags) = lint("FOR EACH lobt WHERE lobt.cl = \"x\" AND lobt.b = ? NO-LOCK: END.");
    assert_eq!(diags.len(), 2, "{diags:?}");
    assert!(
        diags.iter().all(|d| d.message.contains("WHERE")),
        "{diags:?}"
    );
}

#[test]
fn the_same_context_after_a_where_clause_is_still_judged() {
    let (_, diags) =
        lint("FOR EACH lobt NO-LOCK WHERE lobt.k = 1:\n  IF lobt.cl = \"x\" THEN .\nEND.");
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(
        diags[0].message.contains("compared"),
        "{}",
        diags[0].message
    );
}

#[test]
fn no_schema_gives_no_finding() {
    let source =
        format!("{PREFIX}lobt.b = \"abc\".\nIF lobt.cl = \"x\" THEN .\nDISPLAY lobt.cl.\n");
    assert!(rule_findings(lob_field_misuse::run, &source, None).is_empty());
}

/// The compile run gave the same result for a temp-table (`L01` to `L33` run
/// on both), but the semantic pass gives no type to a qualified temp-table
/// field (`tt.b`), so the rule cannot judge it yet. When it does, this test
/// fails and the rule starts to report these contexts.
#[test]
fn a_qualified_temp_table_field_is_not_judged_yet() {
    let cases = [
        ("L01", "tt.b = \"abc\"."),
        ("L12", "tt.cl = tt.b."),
        ("L16", "IF tt.cl = \"x\" THEN ."),
        ("L19", "IF tt.cl > \"a\" THEN ."),
        ("L22", "FOR EACH tt WHERE tt.cl = \"x\" NO-LOCK: END."),
        ("L26", "DISPLAY tt.cl."),
        (
            "L33",
            "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nlc = tt.cl + \"x\".",
        ),
    ];
    for (snippet, body) in cases {
        let source = format!("{TT_PREFIX}{body}\n");
        let diags = rule_findings(lob_field_misuse::run, &source, None);
        assert!(diags.is_empty(), "{snippet} on a temp-table: {diags:?}");
    }
}

/// A temp-table field named with no table qualifier has a known type, so the
/// same contexts are judged (snippets `L01`, `L12`, `L16`, `L19`, `L26`, `L33`
/// on a temp-table).
#[test]
fn a_temp_table_field_named_without_a_qualifier_is_judged() {
    let cases = [
        ("L01", "b = \"abc\"."),
        ("L12", "cl = b."),
        ("L16", "IF cl = \"x\" THEN ."),
        ("L19", "IF cl > \"a\" THEN ."),
        ("L26", "DISPLAY cl."),
        (
            "L33",
            "DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\nlc = cl + \"x\".",
        ),
    ];
    for (snippet, body) in cases {
        let source = format!("{TT_PREFIX}FOR EACH tt:\n{body}\nEND.\n");
        let diags = rule_findings(lob_field_misuse::run, &source, None);
        assert_eq!(diags.len(), 1, "{snippet} on a temp-table: {diags:?}");
    }
}

#[test]
fn a_temp_table_snippet_that_compiled_is_clean() {
    let cases = [
        "b = ?.",
        "cl = \"abc\".",
        "c = cl.",
        "IF b = ? THEN .",
        "IF cl <> ? THEN .",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = LENGTH(cl).",
    ];
    for body in cases {
        let source = format!("{TT_PREFIX}FOR EACH tt:\n{body}\nEND.\n");
        let diags = rule_findings(lob_field_misuse::run, &source, None);
        assert!(diags.is_empty(), "{body}: {diags:?}");
    }
}

/// How many times the rule walked the tree of `source` under `df`.
fn walks(label: &str, source: &str, df: Option<&str>) -> usize {
    oxabl_common::test_tally::within(
        || label.to_string(),
        || rule_findings(lob_field_misuse::run, source, df),
    );
    oxabl_common::test_tally::counts()
        .expect("the test build counts events")
        .into_iter()
        .filter(|(name, event, _)| name == label && *event == lob_field_misuse::WALK_EVENT)
        .map(|(.., count)| count)
        .sum()
}

/// A file that names no BLOB or CLOB field has nothing to report, so the rule
/// must not walk its tree: with no schema, with a schema of other fields, with
/// a schema whose large objects the file never names, and with a temp-table of
/// other fields.
#[test]
fn a_file_that_names_no_large_object_is_not_walked() {
    let plain = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\nDO n = 1 TO 3:\n  MESSAGE n.\nEND.\n";
    assert_eq!(walks("no-schema", plain, None), 0);
    let other = "DEFINE TEMP-TABLE tt NO-UNDO FIELD c AS CHARACTER.\nFIND FIRST tt NO-ERROR.\nMESSAGE tt.c.\n";
    assert_eq!(walks("other-fields", other, None), 0);
    let no_lob = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\nADD FIELD \"k\" OF \"t\" AS integer\n  FORMAT \"->,>>>,>>9\"\n  INITIAL \"0\"\n  POSITION 2\n  ORDER 10\n";
    assert_eq!(
        walks(
            "schema-no-lob",
            "FIND FIRST t NO-ERROR.\nMESSAGE t.k.\n",
            Some(no_lob)
        ),
        0
    );
    let unnamed = "FIND FIRST lobt NO-ERROR.\nMESSAGE lobt.k.\n";
    assert_eq!(walks("lob-not-named", unnamed, Some(LOB_DF)), 0);
}

/// The control of the test above: a file that names a CLOB of the schema, or
/// of a temp-table, makes the rule walk.
#[test]
fn a_file_that_names_a_large_object_is_walked() {
    let body = "FIND FIRST lobt NO-ERROR.\nMESSAGE lobt.cl.\n";
    assert_eq!(walks("schema-lob", body, Some(LOB_DF)), 1);
    let tt = format!("{TT_PREFIX}FOR EACH tt:\nMESSAGE cl.\nEND.\n");
    assert_eq!(walks("tt-lob", &tt, None), 1);
}
