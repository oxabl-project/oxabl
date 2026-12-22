//! The programs of the compiler runs, as the design records them. A source
//! line is one statement of the program.

use super::*;

/// The tables of the compiler runs: `acct` in both databases, `onlya` in
/// `dba`, `onlyb` in `dbb`, and the pairs that the abbreviation runs need.
pub(super) fn compiled() -> Schema {
    connected(&["dba", "dbb"], &[], &[])
}

/// The databases of the runs in the connection order `order`, with the tables
/// that a run adds to one of them.
pub(super) fn connected(
    order: &[&str],
    added: &[(&str, &str)],
    aliases: &[(&str, &str)],
) -> Schema {
    let databases: Vec<_> = order
        .iter()
        .map(|&database| {
            let tables: &[(&str, &[&str])] = match database {
                "dba" => &[
                    ("acct", &["k", "ka"]),
                    ("onlya", &["x"]),
                    ("item", &["k"]),
                    ("invoice", &["k"]),
                    ("p", &["c"]),
                    ("q", &["c"]),
                ],
                "dbb" => &[
                    ("acct", &["k", "kb"]),
                    ("onlyb", &["y"]),
                    ("itemx", &["k"]),
                    ("invline", &["k"]),
                    ("q", &["c"]),
                ],
                "dbc" => &[
                    ("onl", &["x"]),
                    ("acct", &["x"]),
                    ("acc", &["x"]),
                    ("wz", &["x"]),
                ],
                _ => &[],
            };
            let mut text: String = tables
                .iter()
                .map(|(name, fields)| table(name, fields))
                .collect();
            for (_, name) in added.iter().filter(|(to, _)| *to == database) {
                text += &table(name, &["w"]);
            }
            // A database that is listed with no tables has no file.
            (database, (!text.is_empty()).then_some(text))
        })
        .collect();
    load_texts(&databases, aliases)
}

/// Both connection orders of the runs.
pub(super) fn both_orders() -> [Schema; 2] {
    [compiled(), connected(&["dbb", "dba"], &[], &[])]
}

pub(super) fn analyzed(source: &str, schema: &Schema) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    let semantic = analyze_file(program.statements, &ctx);
    super::parity::check(source, &program, schema, false, &semantic);
    semantic
}

/// What the last record name without a database means: a table, `425` for an
/// ambiguous name, `binding` for one that a statement may have bound,
/// `nofile`, or `-` when no name has an answer.
fn last_name(schema: &Schema, source: &str) -> String {
    let semantic = analyzed(source, schema);
    let last = records(source, &semantic, schema)
        .into_iter()
        .rfind(|record| !record.split(':').next().unwrap().contains('.'));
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
pub(super) fn field(schema: &Schema, source: &str, field: &str) -> &'static str {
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
            query.operand_resolutions().values().next(),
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

/// `statement` and then `FIND FIRST acct.` in one unit of each kind.
fn in_units(statement: &str) -> [(&'static str, String); 3] {
    let body = format!("{statement}\nFIND FIRST acct.");
    [
        ("procedure", procedure(&body)),
        ("trigger", trigger(&body)),
        (
            "method",
            format!("CLASS c:\nMETHOD PUBLIC VOID m():\n{body}\nEND METHOD.\nEND CLASS."),
        ),
    ]
}

fn procedure(body: &str) -> String {
    format!("PROCEDURE pr:\n{body}\nEND PROCEDURE.")
}

fn trigger(body: &str) -> String {
    format!("DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\nON CHOOSE OF bt IN FRAME fr DO:\n{body}\nEND.")
}

/// Run each program, and report every answer that is not `expected`.
#[track_caller]
fn all(schema: &Schema, step: &str, programs: impl IntoIterator<Item = String>, expected: &str) {
    let programs: Vec<String> = programs.into_iter().collect();
    let cases: Vec<_> = programs
        .iter()
        .map(|source| (step, source.as_str(), expected))
        .collect();
    each(schema, &cases);
}

fn then_find(statements: &[&str]) -> Vec<String> {
    statements
        .iter()
        .map(|statement| format!("{statement}\nFIND FIRST acct."))
        .collect()
}

#[test]
fn mb34_and_mb35_the_buffer_of_an_inner_block() {
    for schema in both_orders() {
        let outer = "FIND FIRST dba.acct NO-ERROR.\nFOR EACH dbb.acct NO-LOCK:";
        let inside = format!("{outer}\nFIND FIRST acct NO-ERROR.\nEND.");
        all(&schema, "MB34 inside", [inside], "dbb.acct");
        let kb = format!("{outer}\nDISPLAY acct.kb.\nEND.");
        assert_eq!(field(&schema, &kb, "kb"), "resolved", "MB34");
        let ka = format!("{outer}\nDISPLAY acct.ka.\nEND.");
        assert_eq!(field(&schema, &ka, "ka"), "unknown", "MB34");
        let after = format!("{outer}\nEND.\nFIND FIRST acct.\nDISPLAY acct.ka.");
        all(&schema, "MB34 after", [after], A);
        let repeat =
            "FIND FIRST dba.acct.\nREPEAT:\nFIND FIRST dbb.acct.\nDISPLAY acct.kb.\nLEAVE.\nEND.";
        assert_eq!(field(&schema, repeat, "kb"), "resolved", "MB34 repeat");
        let nested = "FOR EACH dba.acct:\nFOR EACH dbb.acct:\nDISPLAY acct.kb.\nEND.\nDISPLAY acct.ka.\nEND.";
        assert_eq!(field(&schema, nested, "kb"), "resolved", "MB34 nested");
        assert_eq!(field(&schema, nested, "ka"), "resolved", "MB34 nested");
        let plain = "FIND FIRST dba.acct.\nDO:\nFIND FIRST dbb.acct.\nFIND FIRST acct.\nEND.";
        all(
            &schema,
            "MB34 one level",
            [
                plain.to_owned(),
                procedure("FIND FIRST dba.acct.\nFOR EACH dbb.acct:\nDISPLAY acct.kb.\nEND."),
                procedure("FIND FIRST dba.acct.\nFOR EACH dbb.acct:\nEND.\nFIND FIRST acct."),
            ],
            "425",
        );

        let on = "ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST dba.acct.\nEND.";
        let head = "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.";
        let found = "FIND FIRST acct.\nDISPLAY acct.ka.";
        all(
            &schema,
            "MB35",
            [
                format!("{head}\nFOR EACH dba.onlya:\n{on}\nEND.\n{found}"),
                format!("{head}\nFOR EACH dba.onlya:\n{on}\n{found}\nEND."),
                format!("{head}\nDO:\n{on}\nEND.\n{found}"),
            ],
            A,
        );
        let none = "ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND.";
        all(
            &schema,
            "MB35 no buffer",
            [format!("{head}\nFOR EACH dba.acct:\n{none}\nEND.")],
            "425",
        );
    }
}

/// The statements of MB36, which open nothing in the main block.
const FRAME_STATEMENTS: [&str; 6] = [
    "ENABLE dba.acct.ka WITH FRAME f.",
    "DISABLE dba.acct.ka WITH FRAME f.",
    "UNDERLINE dba.acct.ka.",
    "COLOR DISPLAY NORMAL dba.acct.ka.",
    "CHOOSE FIELD dba.acct.ka.",
    "DEFINE FRAME f dba.acct.ka.\nENABLE dba.acct.ka WITH FRAME f.",
];

/// The statements of MB37, which open the buffer in every unit.
const RECORD_OPERANDS: [&str; 17] = [
    "h = BUFFER dba.acct:HANDLE.",
    "h:SET-BUFFERS(BUFFER dba.acct:HANDLE).",
    "DISPLAY BUFFER dba.acct:AVAILABLE.",
    "v = ROWID(dba.acct).",
    "v = RECID(dba.acct).",
    "v = LOCKED(dba.acct).",
    "v = AMBIGUOUS(dba.acct).",
    "v = NEW(dba.acct).",
    "v = CURRENT-CHANGED(dba.acct).",
    "v = RECORD-LENGTH(dba.acct).",
    "v = ERROR(dba.acct).",
    "v = REJECTED(dba.acct).",
    "v = ROW-STATE(dba.acct).",
    "v = DATA-SOURCE-MODIFIED(dba.acct).",
    "v = BUFFER-TENANT-ID(dba.acct).",
    "BUFFER-COPY dba.acct TO tt.",
    "RAW-TRANSFER BUFFER dba.acct TO BUFFER tt.",
];

/// The statements of MB38, which need a record in the main block.
const FIELD_OPERANDS: [&str; 15] = [
    "MESSAGE dba.acct.ka.",
    "IF dba.acct.ka > 0 THEN MESSAGE 1.",
    "PUT dba.acct.ka.",
    "SET dba.acct.ka.",
    "UPDATE dba.acct.ka.",
    "ASSIGN dba.acct.ka = 1.",
    "v = dba.acct.ka.",
    "ACCUMULATE dba.acct.ka (TOTAL).",
    "HIDE dba.acct.ka.",
    "VIEW dba.acct.ka.",
    "RUN pr (OUTPUT dba.acct.ka).",
    "PUBLISH \"e\" (dba.acct.ka).",
    "DEFINE FRAME f dba.acct.ka.\nDISPLAY dba.acct.ka WITH FRAME f.",
    "EXPORT dba.acct.",
    "DISPLAY dba.acct.",
];

#[test]
fn mb36_to_mb38_what_the_main_block_opens() {
    for schema in both_orders() {
        all(&schema, "MB36 frame", then_find(&FRAME_STATEMENTS), "425");
        let others = [
            "DEFINE INPUT PARAMETER pp LIKE dba.acct.ka.",
            "DEFINE TEMP-TABLE tt FIELD f LIKE dba.acct.ka.",
            "ON ASSIGN OF dba.acct.ka DO:\nEND.",
            "REPEAT FOR dba.acct:\nLEAVE.\nEND.",
            "SELECT COUNT(*) FROM dba.acct.",
            "DELETE FROM dba.acct WHERE k = 1.",
            "INSERT INTO dba.acct (k) VALUES (-99).",
            "UPDATE dba.acct SET ka = 1 WHERE k = 1.",
        ];
        all(&schema, "MB36 other", then_find(&others), "425");
        all(&schema, "MB37", then_find(&RECORD_OPERANDS), A);
        all(&schema, "MB38", then_find(&FIELD_OPERANDS), "425");
    }
}

#[test]
fn mb39_to_mb41_what_a_unit_opens() {
    for schema in both_orders() {
        let opens = [
            "CREATE dba.acct.",
            "DELETE dba.acct.",
            "v = AVAILABLE(dba.acct).",
            "BUFFER-COPY tt TO dba.acct.",
            "RELEASE dba.acct.",
            "VALIDATE dba.acct.",
            "RAW-TRANSFER tt TO dba.acct.",
            "FIND dba.acct WHERE ROWID(dba.acct) = v.",
            "INSERT dba.acct.",
            "FIND CURRENT dba.acct.",
            "BUFFER-COMPARE dba.acct TO tt.",
            "OPEN QUERY qq FOR EACH dba.acct.",
            "DEFINE QUERY qq FOR dba.acct.",
            "FOR EACH dba.acct:\nEND.",
            "FORM dba.acct.ka.",
            "PROMPT-FOR dba.acct.ka.",
            "DEFINE FRAME f dba.acct.ka.",
            "ON ASSIGN OF dba.onlya.x DO:\nEND.\nDEFINE DATA-SOURCE ds FOR dba.acct.",
            "REPEAT:\nACCUMULATE dba.acct.ka (TOTAL).\nLEAVE.\nEND.",
            "HIDE dba.acct.ka IN FRAME f.",
            "VIEW dba.acct.ka IN FRAME f.",
        ];
        // MB40 does not run a `RUN` argument, `PUBLISH` or the frame of
        // `DISPLAY`.
        let fields = FIELD_OPERANDS.iter().filter(|statement| {
            !["RUN", "PUBLISH", "DEFINE FRAME"]
                .iter()
                .any(|head| statement.starts_with(head))
        });
        for statement in opens
            .iter()
            .chain(&FRAME_STATEMENTS)
            .chain(&RECORD_OPERANDS)
            .chain(fields)
        {
            for (unit, source) in in_units(statement) {
                // The compiler refuses `CHOOSE` in a class.
                if unit == "method" && statement.starts_with("CHOOSE") {
                    continue;
                }
                all(&schema, &format!("MB39 to MB41 {unit}"), [source], A);
            }
        }
        let in_a_procedure = [
            "FIND FIRST dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka.",
            "FOR EACH dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka:\nEND.",
            "OPEN QUERY qq FOR EACH dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka.",
            "BUFFER-COMPARE tt TO dba.acct.",
            "IMPORT dba.acct.ka.",
            "IMPORT dba.acct.",
            "RUN px (OUTPUT dba.acct.ka).",
        ];
        for statement in in_a_procedure {
            let body = format!("{statement}\nFIND FIRST acct.");
            all(&schema, "MB41 procedure", [procedure(&body)], A);
        }
        // The `BY` of `FOR EACH` is text that the parser drops, so the answer
        // is given up.
        let by = procedure("FOR EACH dbb.onlyb BY dba.acct.ka:\nEND.\nFIND FIRST acct.");
        all(&schema, "MB41 by", [by], "binding");
        let closed = [
            "DEFINE VARIABLE v LIKE dba.acct.ka.",
            "v = CAN-FIND(FIRST dba.acct).",
            "GET FIRST qq.",
            "SELECT COUNT(*) FROM dba.acct.",
            "ON ASSIGN OF dba.acct.ka DO:\nEND.",
        ];
        for statement in closed {
            for (unit, source) in in_units(statement) {
                all(
                    &schema,
                    &format!("MB39 to MB41 closed {unit}"),
                    [source],
                    "425",
                );
            }
        }

        // MB41 runs these in a procedure, and `DEFINE BUFFER` in a method too.
        for (unit, source) in in_units("DEFINE BUFFER b FOR dba.acct.") {
            if unit != "trigger" {
                all(&schema, &format!("MB41 {unit}"), [source], "425");
            }
        }
        let parameters = [
            "DEFINE PARAMETER BUFFER pb FOR dba.acct.",
            "DEFINE INPUT PARAMETER pp LIKE dba.acct.ka.",
        ];
        for statement in parameters {
            let body = format!("{statement}\nFIND FIRST acct.");
            all(&schema, "MB41 parameters", [procedure(&body)], "425");
        }

        let reach = |statement: &str| format!("{}\nFIND FIRST acct.", procedure(statement));
        all(
            &schema,
            "MB39 reaches",
            FRAME_STATEMENTS
                .iter()
                .chain(&["CREATE dba.acct."])
                .map(|statement| reach(statement)),
            A,
        );
        all(
            &schema,
            "MB39 function reaches",
            ["FUNCTION fn RETURNS LOGICAL ():\nDEFINE QUERY qq FOR dba.acct.\nEND FUNCTION.\nFIND FIRST acct.".to_owned()],
            A,
        );
        all(
            &schema,
            "MB39 stays",
            [
                "v = CAN-FIND(FIRST dba.acct).",
                "DEFINE BUFFER b FOR dba.acct.",
                "DEFINE VARIABLE v LIKE dba.acct.ka.",
                "DEFINE PARAMETER BUFFER pb FOR dba.acct.",
                "DEFINE INPUT PARAMETER pp LIKE dba.acct.ka.",
            ]
            .map(reach),
            "425",
        );

        for statement in [
            "CREATE dba.acct.",
            "ENABLE dba.acct.ka.",
            "MESSAGE dba.acct.ka.",
        ] {
            let body = format!("{statement}\nFIND FIRST acct.");
            all(
                &schema,
                "MB40 other units",
                [
                    format!("FUNCTION fn RETURNS LOGICAL ():\n{body}\nEND FUNCTION."),
                    format!("CLASS c:\nCONSTRUCTOR c():\n{body}\nEND CONSTRUCTOR.\nEND CLASS."),
                    format!(
                        "CLASS c:\nDEFINE PUBLIC PROPERTY pr AS INTEGER\nGET():\n{body}\nRETURN 1.\nEND GET.\nEND CLASS."
                    ),
                ],
                A,
            );
            if !statement.starts_with("MESSAGE") {
                let event = format!("ON WRITE OF dba.onlya DO:\n{body}\nEND.");
                all(&schema, "MB40 event", [event], A);
            }
        }
        let destructor = |statement: &str| {
            format!(
                "CLASS c:\nDESTRUCTOR c():\n{statement}\nFIND FIRST acct.\nEND DESTRUCTOR.\nEND CLASS."
            )
        };
        all(
            &schema,
            "MB41 destructor",
            [
                "DISPLAY dba.acct.ka.",
                "CREATE dba.acct.",
                "FOR EACH dba.acct:\nEND.",
            ]
            .map(destructor),
            A,
        );
        all(&schema, "MB41 control", [destructor("")], "425");
        let main = [
            "FIND FIRST dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka.",
            "FOR EACH dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka:\nEND.",
        ];
        all(&schema, "MB41 main where", then_find(&main), "425");
        let main = [
            "BUFFER-COMPARE tt TO dba.acct.",
            "v = BUFFER-GROUP-ID(dba.acct).",
            "v = BUFFER-GROUP-NAME(dba.acct).",
            "v = BUFFER-PARTITION-ID(dba.acct).",
            "v = BUFFER-TENANT-NAME(dba.acct).",
        ];
        all(&schema, "MB41 main opens", then_find(&main), A);
    }
}

#[test]
fn mb42_and_mb43_field_events_and_blocks() {
    for schema in both_orders() {
        let body = "FIND FIRST acct.\nDISPLAY acct.ka.";
        let events = [
            "ON ASSIGN OF dba.acct.ka",
            "ON CREATE OF dba.acct",
            "ON DELETE OF dba.acct",
            "ON FIND OF dba.acct",
        ];
        all(
            &schema,
            "MB42",
            events.map(|event| format!("{event} DO:\n{body}\nEND.")),
            A,
        );
        let alone = "ON ASSIGN OF dba.acct.ka DO:\nDISPLAY acct.ka.\nEND.";
        assert_eq!(field(&schema, alone, "ka"), "resolved", "MB42");
        all(
            &schema,
            "MB42 procedure",
            [procedure(&format!(
                "ON ASSIGN OF dba.acct.ka DO:\n{body}\nEND."
            ))],
            A,
        );
        let procedures = [
            "ASSIGN OF dba.acct.ka",
            "CREATE OF dba.acct",
            "DELETE OF dba.acct",
            "FIND OF dba.acct",
            "REPLICATION-CREATE OF dba.acct",
        ];
        all(
            &schema,
            "MB42 trigger procedure",
            procedures.map(|event| format!("TRIGGER PROCEDURE FOR {event}.\n{body}")),
            A,
        );

        let find = "FIND FIRST dba.acct.";
        let blocks = [
            format!(
                "DO ON ERROR UNDO, THROW:\nCATCH e AS Progress.Lang.Error:\n{find}\nEND CATCH.\nEND."
            ),
            format!("DO ON ERROR UNDO, THROW:\nFINALLY:\n{find}\nEND FINALLY.\nEND."),
            format!("DO TRANSACTION:\n{find}\nEND."),
            format!("DO WHILE i < 1:\n{find}\nEND."),
            format!("DO i = 1 TO 1:\n{find}\nEND."),
        ];
        all(
            &schema,
            "MB43",
            blocks.map(|block| format!("{block}\nFIND FIRST acct.")),
            A,
        );
        let inside = format!(
            "DO ON ERROR UNDO, THROW:\nCATCH e AS Progress.Lang.Error:\n{find}\nFIND FIRST acct.\nEND CATCH.\nEND."
        );
        all(&schema, "MB43 inside", [inside], A);
    }
}

#[test]
fn mb44_and_mb45_a_third_database() {
    let two = "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.";
    for order in [["dba", "dbb", "dbc"], ["dbc", "dbb", "dba"]] {
        let schema = connected(&order, &[], &[]);
        all(
            &schema,
            "MB44 exact",
            [format!("{two}\nFIND FIRST acct.")],
            "425",
        );
        all(
            &schema,
            "MB44 abbreviation",
            [format!("{two}\nFIND FIRST acc.")],
            "dbc.acc",
        );
        let found = "FIND FIRST dbc.acct NO-ERROR.\nFIND FIRST acct NO-ERROR.\nMESSAGE acct.x.";
        all(&schema, "MB45", [found.to_owned()], "dbc.acct");
        let header = format!("{two}\nFOR EACH dbc.acct NO-LOCK:\nMESSAGE acct.x.\nEND.");
        all(&schema, "MB45 header", [header], "dbc.acct");
        let after = format!("{two}\nFOR EACH dbc.acct NO-LOCK:\nEND.\nMESSAGE acct.x.");
        all(&schema, "MB45 after", [after], "425");
    }
    let onlya = |read: &str| {
        format!(
            "FUNCTION fn RETURNS LOGICAL ():\nIF {read} > 0 THEN RETURN FALSE.\nFIND FIRST onlya.\nEND FUNCTION."
        )
    };
    for schema in both_orders() {
        all(
            &schema,
            "MB44 exact",
            [format!("{two}\nFIND FIRST acct.")],
            "425",
        );
        all(
            &schema,
            "MB44 abbreviation",
            [format!("{two}\nFIND FIRST acc.")],
            "425",
        );
        all(
            &schema,
            "MB44 function",
            [onlya("dba.onlya.x"), onlya("onlya.x")],
            "dba.onlya",
        );
    }
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let schema = connected(&order, &[], &[("xx", "dbb")]);
        let exact = "FIND FIRST xx.acct NO-ERROR.\nFIND FIRST acct NO-ERROR.\nMESSAGE acct.kb.";
        all(&schema, "MB45 alias", [exact.to_owned()], "dbb.acct");
        let short = "FIND FIRST xx.only NO-ERROR.\nFIND FIRST onl NO-ERROR.\nMESSAGE onl.y.";
        all(
            &schema,
            "MB45 alias abbreviation",
            [short.to_owned()],
            "dbb.onlyb",
        );
        all(
            &schema,
            "MB45 control",
            ["FIND FIRST onl NO-ERROR.".to_owned()],
            "425",
        );
    }
}

/// A block of `header` around the statements `body`.
fn block(header: &str, body: &str) -> String {
    format!("{header}:\n{body}\nEND.")
}

#[test]
fn mb46_to_mb48_event_blocks_and_a_raise() {
    for schema in both_orders() {
        let openers = [
            "FIND FIRST dba.acct NO-ERROR.",
            "FOR EACH dba.acct NO-LOCK:\nEND.",
            "DO PRESELECT EACH dba.acct NO-LOCK:\nEND.",
        ];
        let two = "FIND FIRST dba.acct NO-ERROR.\nCREATE dbb.acct.";
        let event = |body: String| format!("ON WRITE OF dba.onlya DO:\n{body}\nEND.");
        let setter = |body: String| {
            format!(
                "CLASS c:\nDEFINE PUBLIC PROPERTY pp AS INTEGER NO-UNDO\nGET.\nSET(INPUT v AS INTEGER):\n{body}\nEND SET.\nEND CLASS."
            )
        };
        for (step, unit) in [
            ("MB46 event", &event as &dyn Fn(String) -> String),
            ("MB46 setter", &setter),
        ] {
            all(&schema, step, then_find(&openers).into_iter().map(unit), A);
            all(
                &schema,
                step,
                then_find(&[two, ""]).into_iter().map(unit),
                "425",
            );
        }
        all(
            &schema,
            "MB46 create",
            then_find(&["CREATE dba.acct."]).into_iter().map(setter),
            A,
        );

        let raise = |statement: &str| {
            format!(
                "DEFINE VARIABLE dv AS INTEGER NO-UNDO.\nFOR EACH dba.acct NO-LOCK:\nEND.\n{statement}\nFIND FIRST acct NO-ERROR."
            )
        };
        let operands = [
            "MESSAGE dba.acct.ka.",
            "IF dba.acct.ka > 0 THEN MESSAGE 1.",
            "PUT dba.acct.ka.",
            "UPDATE dba.acct.ka.",
            "SET dba.acct.ka.",
            "dv = dba.acct.ka.",
            "EXPORT dba.acct.",
            "DISPLAY dba.acct.",
            "FIND FIRST dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka NO-ERROR.",
            "FOR EACH dbb.onlyb NO-LOCK WHERE dbb.onlyb.y = dba.acct.ka:\nEND.",
            "DISPLAY dba.acct.ka.",
            "ASSIGN dba.acct.ka = 1.",
        ];
        all(&schema, "MB47", operands.map(raise), A);
        all(&schema, "MB47 control", [raise("MESSAGE 1.")], "425");
    }
}

#[test]
fn mb49_and_mb50_the_level_of_a_buffer() {
    for schema in both_orders() {
        let bound = "FIND FIRST dba.acct NO-ERROR.";
        let pick = "FIND FIRST dbb.acct NO-ERROR.\nFIND FIRST acct NO-ERROR.\nDISPLAY acct.kb.";
        let found = "FIND FIRST acct NO-ERROR.\nDISPLAY acct.kb.";
        let other = "FIND FIRST dbb.acct NO-ERROR.";
        for header in ["DO FOR dba.onlya", "DO PRESELECT EACH dba.onlya"] {
            let inside = format!("{bound}\n{}", block(header, pick));
            all(&schema, "MB49 inside DO", [inside], "425");
            let after = format!("{}\n{found}", block(header, other));
            all(&schema, "MB49 after DO", [after], "dbb.acct");
        }
        for header in ["REPEAT FOR dba.onlya", "REPEAT PRESELECT EACH dba.onlya"] {
            let inside = format!("{bound}\n{}", block(header, pick));
            all(&schema, "MB49 inside REPEAT", [inside], "dbb.acct");
            let after = format!("{}\n{found}", block(header, other));
            all(&schema, "MB49 after REPEAT", [after], "425");
        }
        let header = "DO FOR dba.acct";
        let shown =
            "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.";
        all(&schema, "MB49 header", [block(header, shown)], A);
        let shown = "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nDISPLAY acct.ka.";
        assert_eq!(
            field(&schema, &block(header, shown), "ka"),
            "resolved",
            "MB49"
        );
        let header = "DO PRESELECT EACH dba.acct";
        let ka = block(header, "FIND FIRST dbb.acct.\nDISPLAY acct.ka.");
        assert_eq!(field(&schema, &ka, "ka"), "resolved", "MB49 s11");
        let kb = block(header, "FIND FIRST dbb.acct.\nDISPLAY acct.kb.");
        assert_eq!(field(&schema, &kb, "kb"), "unknown", "MB49 s12");
        all(
            &schema,
            "MB49 none",
            [
                "DO FOR dba.onlya:\nEND.\nFIND FIRST acct.".to_owned(),
                format!("{}\nFIND FIRST acct.", block("FOR EACH dba.onlya", other)),
            ],
            "425",
        );
        let nested = block("DO FOR dba.onlya", &block("DO", other));
        all(
            &schema,
            "MB49 nested",
            [format!("{nested}\n{found}")],
            "dbb.acct",
        );
        for header in ["DO FOR dba.onlya", "DO PRESELECT EACH dba.onlya"] {
            let inner = block(header, other);
            let inside = block("FOR EACH dba.invoice", &format!("{inner}\n{found}"));
            all(
                &schema,
                "MB49 in FOR",
                [inside.clone(), format!("{bound}\n{inside}")],
                "dbb.acct",
            );
            let outer = block("FOR EACH dba.invoice", &inner);
            all(
                &schema,
                "MB49 after FOR",
                [format!("{outer}\n{found}")],
                "425",
            );
            all(
                &schema,
                "MB49 after FOR",
                [format!("{bound}\n{outer}\n{found}")],
                A,
            );
        }

        let nested = "FOR EACH dba.acct NO-LOCK:\nEND.\nDISPLAY dba.acct.ka.";
        let after = "FIND FIRST acct NO-ERROR.\nDISPLAY acct.ka.";
        for header in ["FOR EACH dba.onlya", "REPEAT"] {
            let outer = block(header, nested);
            all(&schema, "MB50 strong", [format!("{outer}\n{after}")], "425");
        }
        for header in ["DO FOR dba.onlya", "DO", "DO PRESELECT EACH dba.onlya"] {
            let outer = block(header, nested);
            all(&schema, "MB50 plain", [format!("{outer}\n{after}")], A);
        }
        let inside = block("FOR EACH dba.onlya", &format!("{nested}\n{after}"));
        all(&schema, "MB50 inside", [inside], A);
        let outer = block("FOR EACH dba.onlya", nested);
        let second = format!("{outer}\n{pick}");
        all(&schema, "MB50 second", [second], "dbb.acct");
        let headers = ["REPEAT", "FOR EACH dba.invoice", "DO FOR dba.onlya", "DO"];
        all(
            &schema,
            "MB50 in a block",
            headers.map(|header| {
                let raise = block(header, "DISPLAY dba.acct.ka.");
                format!("FOR EACH dba.acct NO-LOCK:\nEND.\n{raise}\n{after}")
            }),
            A,
        );
    }
}

#[test]
fn mb51_to_mb56_events_of_a_unit_and_header_buffers() {
    for schema in both_orders() {
        for event in ["WRITE", "CREATE", "DELETE", "FIND"] {
            let on = format!("ON {event} OF dba.acct DO:\nEND.");
            for (unit, source) in in_units(&on) {
                all(&schema, &format!("MB51 {event} {unit}"), [source], "425");
            }
            let body = "FIND FIRST acct NO-ERROR.\nDISPLAY acct.ka.";
            let on = format!("ON {event} OF dba.acct DO:\n{body}\nEND.");
            all(&schema, "MB51 inside", [procedure(&on), trigger(&on)], A);
        }
        let of = "FIND FIRST dba.p NO-ERROR.\nFIND FIRST dba.q OF dba.p NO-ERROR.\nFIND FIRST q NO-ERROR.";
        let method = format!("CLASS c:\nMETHOD PUBLIC VOID m():\n{of}\nEND METHOD.\nEND CLASS.");
        all(
            &schema,
            "MB52",
            [procedure(of), trigger(of), method],
            "dba.q",
        );
        all(
            &schema,
            "MB52 control",
            [procedure("FIND FIRST q NO-ERROR.")],
            "425",
        );

        let found = "FIND FIRST acct NO-ERROR.";
        let shown = "DISPLAY dba.acct.ka.";
        let find = "FIND FIRST dba.acct.";
        let strong = |body: &str| block("DO FOR dba.acct", body);
        let weak = "FOR EACH dba.acct:\nEND.";
        let ended = [
            strong(find),
            block("DO PRESELECT EACH dba.acct", find),
            block("REPEAT FOR dba.acct", &format!("{find}\nLEAVE.")),
            format!("{weak}\n{}", strong(shown)),
            format!("{weak}\n{}", block("DO PRESELECT EACH dba.acct", shown)),
            strong(&block("DO", find)),
            strong(&block("FOR EACH dba.onlya", find)),
            strong(shown),
            strong("FIND FIRST acct."),
            strong("FIND FIRST dba.acc."),
            block("DO PRESELECT EACH dba.acct", shown),
        ];
        all(
            &schema,
            "MB53",
            ended.map(|body| format!("{body}\n{found}")),
            "425",
        );
        for header in ["DO FOR dba.acct", "DO PRESELECT EACH dba.acct"] {
            let body = block(header, find);
            let after = format!("{body}\nFIND FIRST dbb.acct.\nFIND FIRST acct.");
            let kb = format!("{after}\nDISPLAY acct.kb.");
            assert_eq!(field(&schema, &kb, "kb"), "resolved", "MB53 {header}");
            let ka = format!("{after}\nDISPLAY acct.ka.");
            assert_eq!(field(&schema, &ka, "ka"), "unknown", "MB53 {header}");
        }

        for header in [
            "FOR EACH dba.acct",
            "REPEAT PRESELECT EACH dba.acct",
            "REPEAT FOR dba.acct",
        ] {
            let inside = block(
                header,
                "FIND FIRST dbb.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.",
            );
            all(&schema, "MB56", [inside], "425");
        }
        let after = block("FOR EACH dba.acct", "FIND FIRST dbb.acct.");
        all(
            &schema,
            "MB56 after",
            [format!("{after}\nFIND FIRST acct.")],
            "425",
        );
    }
}

#[test]
fn mb54_and_mb55_one_table_two_qualifiers_and_outer_scopes() {
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let schema = connected(&order, &[], &[]);
        let first = format!("{}.acct", order[0]);
        let found = "FIND FIRST acct NO-ERROR.";
        for header in ["DO FOR dba.acct", "DO PRESELECT EACH dba.acct"] {
            let body = block(header, "FIND FIRST dictdb.acct.");
            all(&schema, "MB54", [format!("{body}\n{found}")], &first);
        }
        let body = block("DO FOR dictdb.acct", "FIND FIRST dba.acct.");
        all(&schema, "MB54 reversed", [format!("{body}\n{found}")], A);

        let find = "FIND FIRST dba.acct.";
        for second in [find, "DISPLAY dba.acct.ka."] {
            let body = format!("FIND FIRST dbb.acct.\n{second}\nFIND FIRST acct.");
            for (name, read) in [("kb", "resolved"), ("ka", "unknown")] {
                let inner = block(
                    "FOR EACH dba.onlya",
                    &format!("{body}\nDISPLAY acct.{name}."),
                );
                let source = format!("{find}\n{inner}");
                assert_eq!(field(&schema, &source, name), read, "MB55 {second}");
            }
        }
        let body = "FIND FIRST dbb.acct.\nFIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.";
        let strong = block("DO FOR dba.acct", &block("FOR EACH dba.onlya", body));
        all(&schema, "MB55 strong", [strong], "dbb.acct");
        let repeat = block("REPEAT", &format!("{body}\nLEAVE."));
        let weak = block("FOR EACH dba.acct", &repeat);
        all(&schema, "MB55 repeat", [weak], "dbb.acct");
    }
}

#[test]
fn mb57_to_mb59_weak_and_strong_scopes() {
    for schema in both_orders() {
        let found = "FIND FIRST acct NO-ERROR.";
        let weak = "FOR EACH dba.acct:\nEND.";
        let find = "FIND FIRST dba.acct.";
        let repeat = |body: &str| block("REPEAT", &format!("{body}\nLEAVE."));
        let opened = [
            format!("{weak}\n{}", repeat(find)),
            format!("{weak}\n{}", block("FOR EACH dba.invoice", find)),
            format!("{weak}\n{}", block("DO FOR dba.onlya", find)),
            format!("{weak}\n{}", block("DO", find)),
            format!("{weak}\n{}", repeat("CREATE dba.acct.")),
            format!("{weak}\n{}", repeat("DELETE dba.acct.")),
            format!(
                "{weak}\n{}",
                repeat("IF AVAILABLE dba.acct THEN MESSAGE 1.")
            ),
            format!("{weak}\n{}\n{}", repeat(find), repeat(find)),
            format!(
                "{weak}\n{}\n{}",
                repeat(find),
                repeat("DISPLAY dba.acct.ka.")
            ),
        ];
        all(
            &schema,
            "MB57",
            opened.map(|body| format!("{body}\n{found}")),
            A,
        );
        let nested = format!("{weak}\n{}", repeat(find));
        let after = format!("{}\n{found}", block("FOR EACH dba.onlya", &nested));
        all(&schema, "MB57 after the outer block", [after], "425");
        let inside = block("FOR EACH dba.onlya", &format!("{nested}\n{found}"));
        all(&schema, "MB57 inside the outer block", [inside], A);
        let two = repeat(&format!("{find}\nFIND FIRST dbb.acct.\nFIND FIRST acct."));
        all(&schema, "MB57 two", [format!("{weak}\n{two}")], "dbb.acct");
        for header in ["FOR EACH dba.acct", "DO PRESELECT EACH dba.acct"] {
            let body = repeat(&block(header, ""));
            all(
                &schema,
                "MB57 header",
                [format!("{weak}\n{body}\n{found}")],
                "425",
            );
        }

        let shown = "DISPLAY dba.acct.ka.";
        let ended = [
            "DO PRESELECT EACH dba.acct",
            "REPEAT PRESELECT EACH dba.acct",
            "FOR FIRST dba.acct",
            "FOR LAST dba.acct",
        ];
        all(
            &schema,
            "MB58 shown",
            ended.map(|header| format!("{}\n{shown}\n{found}", block(header, ""))),
            A,
        );
        let preselect = block("DO PRESELECT EACH dba.acct", "");
        all(
            &schema,
            "MB58 found",
            [format!("{preselect}\n{}\n{found}", repeat(find))],
            A,
        );
        let strong = ["DO FOR dba.acct", "REPEAT FOR dba.acct"];
        all(
            &schema,
            "MB58 strong",
            strong.map(|header| format!("{}\n{}\n{found}", block(header, ""), repeat(find))),
            "425",
        );
        let strong = block("DO FOR dba.acct", "");
        all(
            &schema,
            "MB58 refused",
            [
                format!(
                    "{}\n{shown}\n{found}",
                    block("REPEAT FOR dba.acct", "LEAVE.")
                ),
                format!("{strong}\n{preselect}\n{found}"),
            ],
            "425",
        );

        let on = "ON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST dba.acct.\nEND.";
        let head = "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.";
        let headers = [
            "DO FOR dba.onlya",
            "FOR EACH dba.acct",
            "REPEAT",
            "DO PRESELECT EACH dba.onlya",
        ];
        all(
            &schema,
            "MB59",
            headers.map(|header| {
                format!(
                    "{head}\n{}\nFIND FIRST acct.\nDISPLAY acct.ka.",
                    block(header, on)
                )
            }),
            A,
        );
    }
}

#[test]
fn mb60_the_blocks_that_scope() {
    let head = "DEFINE VARIABLE v AS INTEGER NO-UNDO.\nDEFINE TEMP-TABLE tt FIELD f AS INTEGER.\nDEFINE BUFFER b FOR dba.onlya.";
    let find = "FIND FIRST dba.acct NO-ERROR.";
    let program = |body: String| format!("{head}\n{body}\nFIND FIRST acct NO-ERROR.");
    let scoping = [
        "REPEAT WHILE v < 1",
        "REPEAT v = 1 TO 1",
        "REPEAT TRANSACTION",
        "REPEAT ON ENDKEY UNDO, LEAVE",
        "REPEAT STOP-AFTER 5",
        "REPEAT FOR dba.onlya, dba.invoice",
        "FOR EACH tt",
        "FOR EACH b",
        "FOR EACH dba.onlya BREAK BY dba.onlya.x",
        "FOR LAST dba.onlya",
        "FOR EACH dba.onlya, EACH dba.invoice",
        "FOR EACH dba.onlya TRANSACTION",
        "DO FOR dba.onlya, dba.acct",
    ];
    let plain = [
        "DO ON ENDKEY UNDO, LEAVE",
        "DO WITH FRAME fx",
        "DO ON ERROR UNDO, LEAVE",
        "DO ON ERROR UNDO, RETRY",
        "DO ON STOP UNDO, LEAVE",
        "DO ON QUIT UNDO, LEAVE",
        "DO STOP-AFTER 5",
        "DO TRANSACTION ON ERROR UNDO, THROW",
        "IF TRUE THEN DO",
        "blk:\nDO",
        "DO FOR dba.onlya, dba.invoice",
        "DO PRESELECT EACH dba.onlya, EACH dba.invoice",
    ];
    for schema in both_orders() {
        all(
            &schema,
            "MB60 scoping",
            scoping.map(|header| program(block(header, find))),
            "425",
        );
        all(
            &schema,
            "MB60 plain",
            plain.map(|header| program(block(header, find))),
            A,
        );
        let case = format!("CASE v:\nWHEN 0 THEN {}\nEND CASE.", block("DO", find));
        all(&schema, "MB60 case", [program(case)], A);
        // The body of `EDITING` is text that the parser drops.
        let editing = program(format!("UPDATE v EDITING:\n{find}\nEND."));
        all(&schema, "MB60 editing", [editing], "binding");
    }
}

/// The rows of MB61, which open the buffer at their innermost scoping block.
const OPEN_ROWS: [&str; 20] = [
    "FIND FIRST dba.acct NO-ERROR.",
    "CREATE dba.acct.",
    "DELETE dba.acct.",
    "RELEASE dba.acct.",
    "VALIDATE dba.acct.",
    "BUFFER-COPY tt TO dba.acct.",
    "BUFFER-COPY dba.acct TO tt.",
    "BUFFER-COMPARE dba.acct TO tt.",
    "BUFFER-COMPARE tt TO dba.acct.",
    "RUN pr (BUFFER dba.acct).",
    "DEFINE DATA-SOURCE ds FOR dba.acct.",
    "DEFINE QUERY q FOR dba.acct.",
    "INSERT dba.acct.",
    "RAW-TRANSFER BUFFER dba.acct TO BUFFER tt.",
    "RAW-TRANSFER tt TO dba.acct.",
    "h = BUFFER dba.acct:HANDLE.",
    "v = AVAILABLE(dba.acct).",
    "v = RECID(dba.acct).",
    "v = LOCKED(dba.acct).",
    "v = NEW(dba.acct).",
];

#[test]
fn mb61_to_mb63_the_position_in_the_main_block() {
    let found = "FIND FIRST acct.";
    let positions = |statement: &str| {
        [
            format!("{statement}\n{found}"),
            format!("{}\n{found}", block("DO", statement)),
            format!("{}\n{found}", block("FOR EACH dba.onlya", statement)),
            format!(
                "{}\n{found}",
                block("REPEAT", &format!("{statement}\nLEAVE."))
            ),
        ]
    };
    for schema in both_orders() {
        for statement in OPEN_ROWS {
            let [main, plain, for_each, repeat] = positions(statement);
            all(&schema, "MB61 open", [main, plain], A);
            all(&schema, "MB61 ended", [for_each, repeat], "425");
        }
        let find = block("REPEAT", "FIND FIRST dba.acct.\nLEAVE.");
        for statement in [
            "DEFINE PARAMETER BUFFER pb2 FOR dba.acct.",
            "IMPORT dba.acct.",
        ] {
            all(&schema, "MB62 and MB63", positions(statement), "425");
            let first = block("REPEAT", &format!("{statement}\nLEAVE."));
            all(
                &schema,
                "MB62 and MB63",
                [format!("{first}\n{find}\n{found}")],
                "425",
            );
        }
    }
}

#[test]
fn mb64_and_mb65_an_alias_and_dictdb() {
    for order in [["dba", "dbb"], ["dbb", "dba"]] {
        let schema = connected(&order, &[], &[("app", "dba")]);
        let body = "FIND FIRST dbb.acct.\nFIND FIRST dba.acct.\nDISPLAY acct.k.\nLEAVE.";
        let repeat = block("REPEAT", body);
        for first in ["FIND FIRST dictdb.acct.", "FIND FIRST app.acct."] {
            all(
                &schema,
                "MB64",
                [
                    format!("{first}\n{repeat}"),
                    format!("{first}\nFIND FIRST acct.\n{repeat}"),
                ],
                "425",
            );
        }
        all(
            &schema,
            "MB64 control",
            [format!("FIND FIRST dba.acct.\n{repeat}")],
            "dbb.acct",
        );

        let dictdb = format!("{}.acct", order[0]);
        for (header, expected) in [("dictdb.acct", dictdb.as_str()), ("app.acct", A), (A, A)] {
            let header = format!("FOR EACH {header}");
            let found = block(&header, "FIND FIRST acct.");
            all(&schema, "MB65", [found], expected);
        }
    }
}

/// A method or function argument has the field cell of its statement, or
/// `taint` for a `BUFFER t`. Only `RUN` has argument cells of its own.
#[test]
fn a_call_argument_with_a_stated_mode_has_the_place_of_its_statement() {
    each(
        &compiled(),
        &[
            (
                "a",
                "obj:m(INPUT BUFFER dbb.acct).\nDISPLAY acct.k.",
                "binding",
            ),
            (
                "b",
                "obj:m(INPUT-OUTPUT BUFFER dbb.acct).\nDISPLAY acct.k.",
                "binding",
            ),
            (
                "c",
                "obj:m(OUTPUT dbb.acct.kb).\nDISPLAY acct.k.",
                "binding",
            ),
            (
                "d",
                "v = NEW Foo(OUTPUT dbb.acct.kb).\nDISPLAY acct.k.",
                "425",
            ),
            (
                "e",
                "v = f(INPUT-OUTPUT dbb.acct.kb[1]).\nDISPLAY acct.k.",
                "425",
            ),
            (
                "f",
                "RUN p (INPUT BUFFER dbb.acct).\nDISPLAY acct.k.",
                "dbb.acct",
            ),
            ("g", "RUN p (OUTPUT dbb.acct.kb).\nDISPLAY acct.k.", "425"),
            (
                "h",
                "PROCEDURE q:\n  v = f(OUTPUT dbb.acct.kb).\n  DISPLAY acct.k.\nEND.",
                "dbb.acct",
            ),
            (
                "i",
                "PROCEDURE q:\n  obj:m(OUTPUT dbb.acct.kb).\n  DISPLAY acct.k.\nEND.",
                "binding",
            ),
            (
                "j",
                "PROCEDURE q:\n  RUN p (OUTPUT dbb.acct.kb).\n  DISPLAY acct.k.\nEND.",
                "dbb.acct",
            ),
            (
                "k",
                "PROCEDURE q:\n  obj:m(INPUT BUFFER dbb.acct).\n  DISPLAY acct.k.\nEND.",
                "binding",
            ),
        ],
    );
}
