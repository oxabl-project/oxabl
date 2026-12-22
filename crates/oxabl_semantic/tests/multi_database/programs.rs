//! The programs of the compiler runs, as the design records them. A source
//! line is one statement of the program.

use super::*;

/// The tables of the compiler runs: `acct` in both databases, `onlya` in
/// `dba`, `onlyb` in `dbb`, and the pairs that the abbreviation runs need.
fn compiled() -> Schema {
    let dba = table("acct", &["k", "ka"])
        + &table("onlya", &["x"])
        + &table("item", &["k"])
        + &table("invoice", &["k"])
        + &table("p", &["c"])
        + &table("q", &["c"]);
    let dbb = table("acct", &["k", "kb"])
        + &table("onlyb", &["y"])
        + &table("itemx", &["k"])
        + &table("invline", &["k"])
        + &table("q", &["c"]);
    load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[])
}

fn analyzed(source: &str, schema: &Schema) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    analyze_file(program.statements, &ctx)
}

/// What the last record name without a database means: a table, `425` for an
/// ambiguous name, `binding` for one that a statement may have bound,
/// `nofile`, or `-` when no name has an answer.
fn last_name(schema: &Schema, source: &str) -> String {
    let semantic = analyzed(source, schema);
    let last = records(source, &semantic, schema)
        .into_iter()
        .filter(|record| !record.split(':').next().unwrap().contains('.'))
        .last();
    let Some(record) = last else {
        return "-".to_owned();
    };
    let answer = record.split(": ").nth(1).unwrap();
    let answer = answer.split(" | ").next().unwrap();
    if let Some(table) = answer.strip_prefix("one ") {
        table.to_owned()
    } else if answer.starts_with("ambiguous ") {
        "425".to_owned()
    } else if answer.starts_with("not-known Binding ") {
        "binding".to_owned()
    } else {
        answer.to_owned()
    }
}

/// What `references` says of the field `field`, at its last use.
fn field(schema: &Schema, source: &str, field: &str) -> &'static str {
    let semantic = analyzed(source, schema);
    let mut found = "-";
    for (_, resolution) in semantic.references.iter() {
        match resolution {
            Resolution::Resolved(symbol) => {
                if semantic.symbols.get(*symbol).name.as_str() == field {
                    found = "resolved";
                }
            }
            Resolution::Unresolved { name, reason } => {
                if name.as_str() == field {
                    found = match reason {
                        UnresolvedReason::External => "external",
                        UnresolvedReason::NotInScope => "unknown",
                        other => panic!("unexpected reason {other:?} in {source}"),
                    };
                }
            }
        }
    }
    found
}

#[track_caller]
fn each(schema: &Schema, programs: &[(&str, &str, &str)]) {
    let mut wrong = Vec::new();
    for (step, source, expected) in programs {
        let found = last_name(schema, source);
        if found != *expected {
            wrong.push(format!("{step}: {found}, not {expected}: {source:?}"));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

const A: &str = "dba.acct";

#[test]
fn mb01_to_mb12_the_statements_that_bind() {
    let schema = compiled();
    each(
        &schema,
        &[
            ("MB01", "FIND FIRST dba.acct.\nDISPLAY acct.k.", A),
            ("MB02", "FIND FIRST dba.acct.\nFIND NEXT acct.", A),
            ("MB02", "FIND FIRST dba.acct.\nFIND FIRST acct.", A),
            (
                "MB03",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nDISPLAY acct.k.",
                "425",
            ),
            (
                "MB03",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acct.",
                "425",
            ),
            ("MB04 create", "CREATE dba.acct.\nFIND FIRST acct.", A),
            (
                "MB04 query",
                "DEFINE QUERY q FOR dba.acct.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 open",
                "OPEN QUERY q FOR EACH dba.acct.\nFIND FIRST acct.",
                A,
            ),
            ("MB04 delete", "DELETE dba.acct.\nFIND FIRST acct.", A),
            (
                "MB04 available",
                "IF AVAILABLE dba.acct THEN MESSAGE 1.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 copy",
                "DEFINE TEMP-TABLE tt FIELD k AS INTEGER.\nBUFFER-COPY tt TO dba.acct.\nFIND FIRST acct.",
                A,
            ),
            ("MB04 release", "RELEASE dba.acct.\nFIND FIRST acct.", A),
            ("MB04 validate", "VALIDATE dba.acct.\nFIND FIRST acct.", A),
            (
                "MB04 raw",
                "DEFINE VARIABLE r AS RAW NO-UNDO.\nRAW-TRANSFER r TO dba.acct.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 rowid",
                "DEFINE VARIABLE r AS ROWID NO-UNDO.\nFIND dba.acct WHERE ROWID(dba.acct) = r.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 trigger",
                "TRIGGER PROCEDURE FOR WRITE OF dba.acct.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 dictdb",
                "FIND FIRST dictdb.acct.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 abbreviation",
                "FIND FIRST dba.acc.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB04 abbreviation",
                "FIND FIRST dba.acc.\nFIND FIRST acc.",
                A,
            ),
            (
                "MB05 can-find",
                "IF CAN-FIND(FIRST dba.acct) THEN MESSAGE 1.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 buffer",
                "DEFINE BUFFER b FOR dba.acct.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 shared",
                "DEFINE NEW SHARED BUFFER x FOR dba.acct.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 variable",
                "DEFINE VARIABLE v LIKE dba.acct.k.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 temp-table",
                "DEFINE TEMP-TABLE tt LIKE dba.acct.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 on",
                "ON WRITE OF dba.acct DO:\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 frame",
                "DEFINE FRAME f dba.acct.ka.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 prompt-for",
                "PROMPT-FOR dba.acct.ka.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB05 parameter",
                "PROCEDURE pr:\nDEFINE PARAMETER BUFFER pb FOR dba.acct.\nFIND FIRST acct.\nEND PROCEDURE.",
                "425",
            ),
            (
                "MB06 do for",
                "DO FOR dba.acct:\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB06 for first",
                "FOR FIRST dba.acct:\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB06 preselect",
                "REPEAT PRESELECT EACH dba.acct:\nLEAVE.\nEND.\nDISPLAY acct.k.",
                "425",
            ),
            (
                "MB06 for each",
                "FOR EACH dba.acct:\nFIND FIRST dbb.acct.\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB06 do",
                "DO:\nFIND FIRST dba.acct.\nEND.\nFIND FIRST acct.",
                A,
            ),
            (
                "MB07",
                "PROCEDURE pr:\nFIND FIRST dba.acct.\nFIND NEXT acct.\nDISPLAY acct.ka.\nEND PROCEDURE.",
                A,
            ),
            (
                "MB07 method",
                "CLASS c:\nMETHOD PUBLIC VOID m():\nFIND FIRST dba.acct.\nFIND NEXT acct.\nDISPLAY acct.ka.\nEND METHOD.\nEND CLASS.",
                A,
            ),
            (
                "MB08 procedure",
                "FIND FIRST dba.acct.\nPROCEDURE pr:\nFIND FIRST acct.\nEND PROCEDURE.",
                "425",
            ),
            (
                "MB08 function",
                "FIND FIRST dba.acct.\nFUNCTION fn RETURNS LOGICAL ():\nFIND FIRST acct.\nEND FUNCTION.",
                "425",
            ),
            (
                "MB08 procedures",
                "PROCEDURE p1:\nFIND FIRST dba.acct.\nEND PROCEDURE.\nPROCEDURE p2:\nFIND FIRST acct.\nEND PROCEDURE.",
                "425",
            ),
            (
                "MB08 functions",
                "FUNCTION f1 RETURNS LOGICAL ():\nFIND FIRST dba.acct.\nEND FUNCTION.\nFUNCTION f2 RETURNS LOGICAL ():\nFIND FIRST acct.\nEND FUNCTION.",
                "425",
            ),
            (
                "MB08 methods",
                "CLASS c:\nMETHOD PUBLIC VOID m1():\nFIND FIRST dba.acct.\nEND METHOD.\nMETHOD PUBLIC VOID m2():\nFIND FIRST acct.\nEND METHOD.\nEND CLASS.",
                "425",
            ),
            (
                "MB08 constructor",
                "CLASS c:\nMETHOD PUBLIC VOID m1():\nFIND FIRST dba.acct.\nEND METHOD.\nCONSTRUCTOR c():\nFIND FIRST acct.\nEND CONSTRUCTOR.\nEND CLASS.",
                "425",
            ),
            (
                "MB08 triggers",
                "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\nON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST dba.acct.\nEND.\nON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND.",
                "425",
            ),
            (
                "MB09 procedure",
                "PROCEDURE pr:\nFIND FIRST dba.acct.\nEND PROCEDURE.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB09 function",
                "FUNCTION fn RETURNS LOGICAL ():\nFOR EACH dba.acct:\nEND.\nEND FUNCTION.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB09 trigger",
                "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\nON CHOOSE OF bt IN FRAME fr DO:\nDEFINE QUERY q FOR dba.acct.\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB10 procedures",
                "PROCEDURE p1:\nFIND FIRST dba.acct.\nEND PROCEDURE.\nPROCEDURE p2:\nFIND FIRST dbb.acct.\nEND PROCEDURE.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB10 function",
                "FUNCTION fn RETURNS LOGICAL ():\nFIND FIRST dba.acct.\nEND FUNCTION.\nFIND FIRST dbb.acct.\nDISPLAY acct.kb.",
                "425",
            ),
            (
                "MB11 buffer",
                "FIND FIRST dba.acct.\nDEFINE BUFFER b FOR acct.",
                A,
            ),
            (
                "MB12 variable",
                "DEFINE BUFFER acct FOR dba.acct.\nDEFINE VARIABLE v LIKE acct.ka.",
                "-",
            ),
        ],
    );
    assert_eq!(
        field(&schema, "FIND FIRST dba.acct.\nDISPLAY acct.kb.", "kb"),
        "unknown",
        "MB01"
    );
    assert_eq!(
        field(
            &schema,
            "FIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.",
            "kb"
        ),
        "unknown",
        "MB02"
    );
    let after =
        "PROCEDURE pr:\nFIND FIRST dba.acct.\nEND PROCEDURE.\nFIND FIRST acct.\nDISPLAY acct.kb.";
    assert_eq!(field(&schema, after, "kb"), "unknown", "MB09");
    let like =
        "FIND FIRST dba.acct.\nDEFINE TEMP-TABLE tt LIKE acct.\nFOR EACH tt:\nDISPLAY ka kb.\nEND.";
    assert_eq!(field(&schema, like, "ka"), "resolved", "MB11");
    assert_eq!(field(&schema, like, "kb"), "unknown", "MB11");
    assert_eq!(last_name(&schema, like), A, "MB11");
    let like = "FIND FIRST dba.acct.\nDEFINE VARIABLE v LIKE acct.ka.";
    assert_eq!(last_name(&schema, like), A, "MB11");
    let like = "DEFINE BUFFER acct FOR dba.acct.\nDEFINE TEMP-TABLE tt LIKE acct.";
    assert_eq!(last_name(&schema, like), "425", "MB12");
}

#[test]
fn mb13_to_mb33_abbreviations_triggers_and_members() {
    let schema = compiled();
    let choose = "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\n";
    let trigger_after = format!(
        "{choose}FIND FIRST dba.acct.\nON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND."
    );
    let trigger_before = format!(
        "{choose}ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND.\nDO FOR dba.acct:\nEND."
    );
    let inner = "ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND.";
    let in_procedure =
        format!("{choose}PROCEDURE pr:\nFIND FIRST dba.acct.\n{inner}\nEND PROCEDURE.");
    let opening = "ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST dba.acct.\nEND.";
    let out_of_trigger =
        format!("{choose}PROCEDURE pr:\n{opening}\nFIND FIRST acct.\nEND PROCEDURE.");
    let to_main = format!(
        "{choose}PROCEDURE pr:\n{opening}\nEND PROCEDURE.\nFIND FIRST acct.\nDISPLAY acct.ka."
    );
    each(
        &schema,
        &[
            (
                "MB14",
                "DEFINE BUFFER acct FOR dba.acct.\nPROCEDURE pr:\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND PROCEDURE.",
                "-",
            ),
            (
                "MB15 acc",
                "FIND FIRST dba.acct.\nFIND FIRST acc.\nDISPLAY acc.ka.",
                A,
            ),
            (
                "MB15 onl",
                "FIND FIRST dba.onlya.\nFIND FIRST onl.\nDISPLAY onl.x.",
                "dba.onlya",
            ),
            (
                "MB16",
                "FIND FIRST dbb.itemx.\nFIND FIRST item.",
                "dba.item",
            ),
            (
                "MB17",
                "DEFINE BUFFER acct FOR dbb.acct.\nFIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.",
                "-",
            ),
            (
                "MB18",
                "FIND FIRST dba.acct.\nFOR EACH dba.acct:\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB19 insert",
                "INSERT dba.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB19 current",
                "FIND CURRENT dba.acct NO-ERROR.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB19 data-source",
                "DEFINE DATA-SOURCE ds FOR dba.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB19 compare",
                "DEFINE TEMP-TABLE tt LIKE dba.acct.\nBUFFER-COMPARE dba.acct TO tt.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            (
                "MB19 of",
                "FIND FIRST p.\nFIND FIRST dba.q OF p.\nFIND FIRST q.",
                "dba.q",
            ),
            (
                "MB20 preselect",
                "DO PRESELECT EACH dba.acct:\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB20 repeat",
                "REPEAT:\nFIND FIRST dba.acct.\nLEAVE.\nEND.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB21 for",
                "PROCEDURE pr:\nFOR EACH dba.acct:\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND PROCEDURE.",
                A,
            ),
            (
                "MB21 repeat",
                "PROCEDURE pr:\nREPEAT:\nFIND FIRST dba.acct.\nLEAVE.\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND PROCEDURE.",
                A,
            ),
            ("MB22 after", &trigger_after, "425"),
            (
                "MB23",
                "ON WRITE OF dba.acct DO:\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND.",
                A,
            ),
            (
                "MB24 getter",
                "CLASS c:\nMETHOD PUBLIC VOID m():\nFIND FIRST dba.acct.\nEND METHOD.\nDEFINE PUBLIC PROPERTY pp AS INTEGER NO-UNDO\nGET():\nFIND FIRST acct.\nRETURN 1.\nEND GET.\nEND CLASS.",
                "425",
            ),
            (
                "MB24 destructor",
                "CLASS c:\nMETHOD PUBLIC VOID m():\nFIND FIRST dba.acct.\nEND METHOD.\nDESTRUCTOR c():\nFIND FIRST acct.\nEND DESTRUCTOR.\nEND CLASS.",
                "425",
            ),
            (
                "MB24 class query",
                "CLASS c:\nDEFINE QUERY qq FOR dba.acct.\nMETHOD PUBLIC VOID m():\nFIND FIRST acct.\nEND METHOD.\nEND CLASS.",
                "425",
            ),
            (
                "MB24 one getter",
                "CLASS c:\nDEFINE PUBLIC PROPERTY pp AS INTEGER NO-UNDO\nGET():\nFIND FIRST dba.acct.\nFIND FIRST acct.\nRETURN 1.\nEND GET.\nEND CLASS.",
                A,
            ),
            ("MB25", "FIND FIRST dba.acct.\nFIND FIRST acct.", A),
            (
                "MB26 preselect",
                "PROCEDURE pr:\nDO PRESELECT EACH dba.acct:\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND PROCEDURE.",
                A,
            ),
            ("MB27 in trigger", &in_procedure, "425"),
            ("MB27 after trigger", &out_of_trigger, "425"),
            ("MB27 main block", &to_main, A),
            ("MB28 form", "FORM dba.acct.ka.\nFIND FIRST acct.", "425"),
            (
                "MB28 work-table",
                "DEFINE WORK-TABLE wt LIKE dba.acct.\nFIND FIRST acct.",
                "425",
            ),
            (
                "MB28 run",
                "PROCEDURE pr:\nDEFINE PARAMETER BUFFER pb FOR dba.acct.\nEND PROCEDURE.\nRUN pr (BUFFER dba.acct).\nFIND FIRST acct.",
                A,
            ),
            (
                "MB28 browse",
                "DEFINE QUERY q FOR dba.acct.\nDEFINE BROWSE br QUERY q DISPLAY dba.acct.ka WITH 5 DOWN.\nFIND FIRST acct.",
                A,
            ),
            ("MB30", "FIND FIRST _file.", "dba._File"),
            (
                "MB13",
                "FIND FIRST dbb._file.\nFIND FIRST _file.",
                "dbb._File",
            ),
        ],
    );
    assert_eq!(last_name(&schema, &trigger_before), "425", "MB22 before");
    let query = analyzed("CLASS c:\nDEFINE QUERY qq FOR acct.\nEND CLASS.", &schema);
    assert!(
        matches!(
            query.operand_resolutions.values().next(),
            Some((TableResolution::Ambiguous { .. }, _))
        ),
        "MB24"
    );
    assert_eq!(
        field(
            &schema,
            "FIND FIRST dba.acct.\nFIND FIRST acc.\nDISPLAY acc.ka.",
            "ka"
        ),
        "resolved",
        "MB15"
    );
    let defined = "DEFINE BUFFER acct FOR dbb.acct.\nFIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.";
    assert_eq!(field(&schema, defined, "ka"), "unknown", "MB17");
    let in_routine = "DEFINE BUFFER acct FOR dba.acct.\nPROCEDURE pr:\nFIND FIRST acct.\nDISPLAY acct.ka.\nEND PROCEDURE.";
    assert_eq!(field(&schema, in_routine, "ka"), "resolved", "MB14");
}

#[test]
fn mb29_and_mb32_a_field_reference_raises_the_scope_of_a_block() {
    let schema = compiled();
    for block in [
        "REPEAT:\nFIND FIRST dba.acct.\nLEAVE.\nEND.\n",
        "FOR EACH dba.acct:\nEND.\n",
    ] {
        let rows = [
            (
                "DISPLAY dba.acct.ka.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                A,
            ),
            ("ASSIGN dba.acct.ka = 1.\nFIND FIRST acct.", A),
            ("FIND FIRST dba.acct.\nFIND FIRST acct.", A),
            ("FIND FIRST acct.\nDISPLAY dba.acct.ka.", "425"),
            ("DEFINE FRAME f dba.acct.ka.\nFIND FIRST acct.", "425"),
            (
                "IF CAN-FIND(FIRST dba.acct) THEN MESSAGE 1.\nFIND FIRST acct.",
                "425",
            ),
        ];
        for (rest, expected) in rows {
            let source = format!("{block}{rest}");
            assert_eq!(last_name(&schema, &source), expected, "MB29 {source}");
        }
        let trigger = format!("TRIGGER PROCEDURE FOR WRITE OF dba.onlya.\n{block}FIND FIRST acct.");
        assert_eq!(last_name(&schema, &trigger), "425", "MB32 {trigger}");
    }
    let plain = "TRIGGER PROCEDURE FOR WRITE OF dba.onlya.\nDO:\nFIND FIRST dba.acct.\nEND.\nFIND FIRST acct.";
    assert_eq!(last_name(&schema, plain), A, "MB32 do");
    let raised = "TRIGGER PROCEDURE FOR WRITE OF dba.onlya.\nFOR EACH dba.acct:\nEND.\nDISPLAY dba.acct.ka.\nFIND FIRST acct.";
    assert_eq!(last_name(&schema, raised), A, "MB32 raised");
    let strong = "DO FOR dba.acct:\nEND.\nDISPLAY dba.acct.ka.\nFIND FIRST acct.";
    assert_eq!(last_name(&schema, strong), "425", "MB29 do for");
}
