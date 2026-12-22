//! Which record a field reference reads from.
//!
//! Two shapes, both driven through the full pipeline:
//!
//! 1. **A record phrase names a buffer, not a table.** `FOR EACH foo` over a
//!    `DEFINE BUFFER foo FOR bar` reads `bar`, even when a schema table is
//!    also called `foo`. The same holds for a temp-table that shares a schema
//!    table's name.
//! 2. **An unqualified field resolves against every record in scope.**
//!    Temp-tables and their buffers are candidates as well as schema buffers.
//!    The nearest scope wins, and two records at that scope with the field is
//!    ambiguous: the resolver does not pick one, and no rule reports it.
//!
//! Every fixture here is synthetic.

use oxabl_common::{Diagnostic, FileId};
use oxabl_lexer::tokenize;
use oxabl_lint::{LINT0001, LINT0003, lint_file};
use oxabl_parser::Parser;
use oxabl_schema::{Schema, test_support::schema_from_df};
use oxabl_semantic::{
    AnalysisContext, PrimitiveTy, Resolution, ResolvedType, Semantic, SymbolKind, UnresolvedReason,
    analyze_file,
};

const DF: &str = r#"
ADD TABLE "foo"
ADD FIELD "alpha" OF "foo" AS character

ADD TABLE "bar"
ADD FIELD "gamma" OF "bar" AS character
"#;

fn parse(source: &str) -> oxabl_parser::Program {
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(
        program.errors.is_empty(),
        "fixture must parse cleanly: {:?}",
        program.errors
    );
    program
}

fn analyze(source: &str, schema: &Schema) -> (Semantic, Vec<Diagnostic>) {
    let program = parse(source);
    let stmts = program.statements;
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools);
    ctx.schema_loaded = !schema.is_empty();
    let sem = analyze_file(stmts, &ctx);
    let diags = lint_file(stmts, &sem, &ctx);
    (sem, diags)
}

fn lint(source: &str) -> Vec<Diagnostic> {
    analyze(source, &schema_from_df(DF)).1
}

fn messages(diags: &[Diagnostic], code: &str) -> Vec<String> {
    diags
        .iter()
        .filter(|d| d.code.0 == code)
        .map(|d| d.message.clone())
        .collect()
}

/// Every resolution recorded for a reference spelled `name`, resolved or not.
fn resolutions<'s>(sem: &'s Semantic, name: &str) -> Vec<&'s Resolution> {
    sem.references
        .iter()
        .map(|(_, r)| r)
        .filter(|r| match r {
            Resolution::Resolved(sym) => sem.symbols.get(*sym).name.as_str() == name,
            Resolution::Unresolved { name: n, .. } => n.as_str() == name,
        })
        .collect()
}

/// The declared type of the field every reference spelled `name` resolved to.
fn field_types(sem: &Semantic, name: &str) -> Vec<Option<ResolvedType>> {
    resolutions(sem, name)
        .into_iter()
        .map(|r| match r {
            Resolution::Resolved(sym) => {
                let s = sem.symbols.get(*sym);
                assert_eq!(s.kind, SymbolKind::Field, "`{name}` must bind a field");
                s.data_type.clone()
            }
            other => panic!("`{name}` did not resolve: {other:?}"),
        })
        .collect()
}

// ---------------------------------------------------------------------------
// A record phrase names a buffer
// ---------------------------------------------------------------------------

#[test]
fn for_each_over_a_buffer_named_like_another_table_reads_its_own_table() {
    let diags = lint(
        "DEFINE BUFFER foo FOR bar.
FOR EACH foo NO-LOCK:
    MESSAGE foo.gamma.
    MESSAGE foo.alpha.
END.
",
    );
    assert_eq!(
        messages(&diags, LINT0003),
        vec!["unknown field `alpha`".to_string()]
    );
}

#[test]
fn for_first_over_a_buffer_named_like_another_table_reads_its_own_table() {
    let diags = lint(
        "DEFINE BUFFER foo FOR bar.
FOR FIRST foo NO-LOCK:
    MESSAGE foo.gamma.
    MESSAGE foo.alpha.
END.
",
    );
    assert_eq!(
        messages(&diags, LINT0003),
        vec!["unknown field `alpha`".to_string()]
    );
}

#[test]
fn for_each_over_a_buffer_with_its_own_name_still_checks_its_fields() {
    let diags = lint(
        "DEFINE BUFFER b2 FOR bar.
FOR EACH b2 NO-LOCK:
    MESSAGE b2.gamma.
    MESSAGE b2.alpha.
END.
",
    );
    assert_eq!(
        messages(&diags, LINT0003),
        vec!["unknown field `alpha`".to_string()]
    );
}

#[test]
fn for_each_over_a_temp_table_named_like_a_schema_table_reads_the_temp_table() {
    let diags = lint(
        "DEFINE TEMP-TABLE foo NO-UNDO FIELD delta AS CHARACTER.
FOR EACH foo NO-LOCK:
    MESSAGE foo.delta.
    MESSAGE delta.
END.
",
    );
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
}

#[test]
fn for_each_over_a_temp_table_credits_the_temp_table() {
    let (sem, _) = analyze(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS INTEGER.
FOR EACH tt NO-LOCK:
END.
",
        &Schema::empty(),
    );
    let tt = sem
        .symbols
        .iter()
        .filter(|(_, s)| s.name.as_str() == "tt")
        .map(|(_, s)| s)
        .collect::<Vec<_>>();
    assert_eq!(tt.len(), 1, "FOR EACH must not mint a second `tt`");
    assert_eq!(tt[0].kind, SymbolKind::TempTable);
    assert_eq!(tt[0].read_count, 1);
}

// ---------------------------------------------------------------------------
// Unqualified fields
// ---------------------------------------------------------------------------

#[test]
fn unqualified_temp_table_field_after_find_resolves() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f-date AS DATE.
DEFINE VARIABLE d AS DATE NO-UNDO.
FIND FIRST tt NO-LOCK NO-ERROR.
d = f-date.
MESSAGE d.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "f-date"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Date))]
    );
}

#[test]
fn unqualified_temp_table_field_resolves_without_a_schema() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f-date AS DATE.
DEFINE VARIABLE d AS DATE NO-UNDO.
FOR EACH tt:
    d = f-date.
END.
MESSAGE d.
";
    let (_, diags) = analyze(src, &Schema::empty());
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
}

#[test]
fn unqualified_field_of_a_table_parameter_resolves() {
    let src = "DEFINE TEMP-TABLE t-misc NO-UNDO FIELD t-date AS DATE.
DEFINE INPUT-OUTPUT PARAMETER TABLE FOR t-misc.
DEFINE VARIABLE d AS DATE NO-UNDO.
FIND FIRST t-misc NO-ERROR.
d = t-date.
MESSAGE d.
";
    let diags = lint(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
}

#[test]
fn unqualified_field_through_a_buffer_for_a_temp_table_resolves() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD qty AS INTEGER.
PROCEDURE p:
    DEFINE BUFFER b FOR tt.
    FOR EACH b:
        MESSAGE qty.
    END.
END PROCEDURE.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "qty"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Integer))]
    );
}

#[test]
fn unqualified_field_copied_by_like_resolves() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO LIKE bar.
DEFINE TEMP-TABLE tt2 NO-UNDO LIKE tt FIELD extra AS INTEGER.
FOR EACH tt2:
    MESSAGE gamma extra.
END.
";
    let diags = lint(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
}

#[test]
fn unqualified_name_no_record_has_is_still_undefined() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD f-date AS DATE.
FOR EACH tt:
    MESSAGE f-daet.
END.
";
    assert_eq!(
        messages(&lint(src), LINT0001),
        vec!["undefined symbol `f-daet`".to_string()]
    );
}

#[test]
fn the_record_phrase_buffer_beats_an_outer_record() {
    let src = "DEFINE TEMP-TABLE t1 NO-UNDO FIELD code AS INTEGER.
DEFINE TEMP-TABLE t2 NO-UNDO FIELD code AS CHARACTER.
FOR EACH t2:
    MESSAGE code.
END.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "code"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Character))]
    );
}

#[test]
fn a_temp_table_and_a_schema_buffer_both_with_the_field_are_ambiguous() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD gamma AS INTEGER.
DEFINE BUFFER b FOR bar.
FIND FIRST tt NO-ERROR.
MESSAGE gamma.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert!(
        matches!(
            resolutions(&sem, "gamma").as_slice(),
            [Resolution::Unresolved {
                reason: UnresolvedReason::PresentButUnusable,
                ..
            }]
        ),
        "an ambiguous field must not bind either record"
    );
}

#[test]
fn two_buffers_for_one_table_are_not_ambiguous() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD qty AS INTEGER.
DEFINE BUFFER b1 FOR tt.
DEFINE BUFFER b2 FOR TEMP-TABLE tt.
MESSAGE qty.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "qty"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Integer))]
    );
}

#[test]
fn a_buffer_for_an_unknown_table_blocks_an_outer_answer() {
    // `nosuch` is not in the schema, so it may have `qty` itself: the outer
    // temp-table field must not be picked, and nothing is reported.
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD qty AS INTEGER.
FOR EACH nosuch:
    MESSAGE qty.
END.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(
        !messages(&diags, LINT0001).contains(&"undefined symbol `qty`".to_string()),
        "got: {diags:#?}"
    );
    assert!(
        matches!(
            resolutions(&sem, "qty").as_slice(),
            [Resolution::Unresolved {
                reason: UnresolvedReason::External,
                ..
            }]
        ),
        "a field an unknown table may own must not bind the temp-table"
    );
}

// ---------------------------------------------------------------------------
// Unqualified fields of a named buffer
// ---------------------------------------------------------------------------

#[test]
fn unqualified_field_of_a_buffer_for_a_database_qualified_table_resolves() {
    let src = "DEFINE BUFFER b FOR sports.foo.
FOR EACH b NO-LOCK:
    EXPORT alpha.
    DISPLAY alpha.
END.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "alpha"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Character)); 2]
    );
}

#[test]
fn unqualified_field_of_a_named_buffer_resolves_outside_a_record_block() {
    let src = "DEFINE BUFFER b FOR sports.bar.
FIND FIRST b NO-LOCK NO-ERROR.
DISPLAY gamma.
";
    let (sem, diags) = analyze(src, &schema_from_df(DF));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "gamma"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Character))]
    );
}

#[test]
fn can_find_of_a_database_qualified_table_is_defined() {
    let src = "DEFINE VARIABLE c AS CHARACTER NO-UNDO.
IF CAN-FIND(sports.foo WHERE sports.foo.alpha = c) THEN DISPLAY c.
IF CAN-FIND(FIRST sports.bar NO-LOCK) THEN DISPLAY c.
FIND FIRST sports.foo WHERE sports.foo.alpha = c NO-LOCK NO-ERROR.
";
    let diags = lint(src);
    assert_eq!(messages(&diags, LINT0001), Vec::<String>::new());
    assert_eq!(messages(&diags, LINT0003), Vec::<String>::new());
}

#[test]
fn can_find_of_an_unknown_database_qualified_table_is_undefined() {
    let diags = lint("IF CAN-FIND(sports.nope) THEN MESSAGE 1.\n");
    assert_eq!(messages(&diags, LINT0001).len(), 1, "{diags:#?}");
}

#[test]
fn a_field_two_named_buffers_have_is_ambiguous() {
    let df = r#"
ADD TABLE "foo"
ADD FIELD "code" OF "foo" AS character

ADD TABLE "bar"
ADD FIELD "code" OF "bar" AS integer
"#;
    let src = "DEFINE BUFFER b1 FOR foo.
DEFINE BUFFER b2 FOR bar.
DISPLAY code.
";
    let (sem, diags) = analyze(src, &schema_from_df(df));
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert!(
        matches!(
            resolutions(&sem, "code").as_slice(),
            [Resolution::Unresolved {
                reason: UnresolvedReason::PresentButUnusable,
                ..
            }]
        ),
        "an ambiguous field must not bind either buffer"
    );
}

// ---------------------------------------------------------------------------
// Abbreviated table names
// ---------------------------------------------------------------------------

const ABBREV_DF: &str = r#"
ADD TABLE "shipments"
ADD FIELD "ship-num" OF "shipments" AS integer
ADD FIELD "carrier" OF "shipments" AS character

ADD TABLE "ship-via"
ADD FIELD "via-code" OF "ship-via" AS character

ADD TABLE "orders"
ADD FIELD "order-num" OF "orders" AS integer
"#;

fn lint_abbrev(source: &str) -> (Semantic, Vec<Diagnostic>) {
    analyze(source, &schema_from_df(ABBREV_DF))
}

#[test]
fn an_abbreviated_table_name_resolves_in_record_phrases_and_qualifiers() {
    let src = "DEFINE VARIABLE n AS INTEGER NO-UNDO.
FIND FIRST shipment WHERE shipment.ship-num > 0 NO-LOCK NO-ERROR.
IF AVAILABLE shipment THEN n = shipment.ship-num.
FOR EACH shipm NO-LOCK:
    DISPLAY shipm.carrier carrier.
END.
IF CAN-FIND(FIRST ord WHERE ord.order-num = n) THEN MESSAGE n.
DISPLAY sports.shipment.carrier.
";
    let (sem, diags) = lint_abbrev(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "carrier"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Character)); 3]
    );
    // The default buffer carries the table's own name, whatever the spelling.
    assert!(!resolutions(&sem, "shipments").is_empty());
    assert!(resolutions(&sem, "shipment").is_empty());
}

#[test]
fn a_buffer_and_a_variable_can_be_defined_for_an_abbreviated_table() {
    let src = "DEFINE BUFFER b FOR shipment.
DEFINE VARIABLE c LIKE shipment.carrier NO-UNDO.
FIND FIRST b NO-LOCK NO-ERROR.
c = b.carrier.
MESSAGE c.
";
    let (sem, diags) = lint_abbrev(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "carrier"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Character))]
    );
}

#[test]
fn a_temp_table_can_be_like_an_abbreviated_table() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO LIKE shipment.
FIND FIRST tt NO-ERROR.
MESSAGE ship-num.
";
    let (sem, diags) = lint_abbrev(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "ship-num"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Integer))]
    );
}

#[test]
fn an_unknown_field_through_an_abbreviated_table_is_still_reported() {
    let (_, diags) = lint_abbrev("DISPLAY shipment.no-such-field.\n");
    assert_eq!(
        messages(&diags, LINT0003),
        vec!["unknown field `no-such-field`".to_string()]
    );
    assert!(messages(&diags, LINT0001).is_empty(), "got: {diags:#?}");
}

#[test]
fn a_prefix_of_two_tables_is_not_an_abbreviation() {
    let (_, diags) = lint_abbrev("FIND FIRST ship NO-ERROR.\nDISPLAY ship.carrier.\n");
    assert!(
        messages(&diags, LINT0001).contains(&"undefined symbol `ship`".to_string()),
        "got: {diags:#?}"
    );
}

#[test]
fn temp_table_and_buffer_names_are_never_abbreviated() {
    let src = "DEFINE TEMP-TABLE tt-lines NO-UNDO FIELD qty AS INTEGER.
DEFINE BUFFER b-lines FOR tt-lines.
DISPLAY tt-line.qty b-line.qty.
";
    let (_, diags) = lint_abbrev(src);
    let undefined = messages(&diags, LINT0001);
    assert!(
        undefined.contains(&"undefined symbol `tt-line`".to_string())
            && undefined.contains(&"undefined symbol `b-line`".to_string()),
        "got: {diags:#?}"
    );
}

#[test]
fn a_field_of_a_record_in_scope_beats_an_abbreviated_table() {
    let src = "DEFINE TEMP-TABLE tt NO-UNDO FIELD ord AS INTEGER.
FIND FIRST tt NO-ERROR.
MESSAGE ord.
";
    let (sem, diags) = lint_abbrev(src);
    assert!(diags.is_empty(), "expected no findings, got: {diags:#?}");
    assert_eq!(
        field_types(&sem, "ord"),
        vec![Some(ResolvedType::Primitive(PrimitiveTy::Integer))]
    );
}

// ---------------------------------------------------------------------------
// The record that an earlier statement scopes
// ---------------------------------------------------------------------------

/// Sources that OpenEdge compiles: a statement before the bare field put the
/// default buffer of `foo` in scope.
const SCOPED_BY_A_STATEMENT: &[&str] = &[
    "FIND FIRST foo NO-LOCK.\nDISPLAY alpha.",
    "FIND FIRST foo NO-LOCK.\nDISPLAY alph.",
    "FIND FIRST foo WHERE alpha = \"a\" NO-LOCK.",
    "CREATE foo.\nASSIGN alpha = \"a\".",
    "RELEASE foo.\nDISPLAY alpha.",
    "DELETE foo.\nDISPLAY alpha.",
    "VALIDATE foo.\nDISPLAY alpha.",
    "INSERT foo.\nDISPLAY alpha.",
    "IF AVAILABLE foo THEN .\nDISPLAY alpha.",
    "IF LOCKED foo THEN .\nDISPLAY alpha.",
    "IF NEW foo THEN .\nDISPLAY alpha.",
    "DEFINE VARIABLE r AS RECID NO-UNDO.\nr = RECID(foo).\nDISPLAY alpha.",
    "DEFINE VARIABLE r AS ROWID NO-UNDO.\nr = ROWID(foo).\nDISPLAY alpha.",
    "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER foo:HANDLE.\nDISPLAY alpha.",
    "DEFINE QUERY q FOR foo.\nDISPLAY alpha.",
    "DEFINE DATA-SOURCE ds FOR foo.\nDISPLAY alpha.",
    "RUN x.p (BUFFER foo).\nDISPLAY alpha.",
    "DO:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "REPEAT:\n  FIND FIRST foo NO-LOCK.\n  LEAVE.\nEND.\nDISPLAY alpha.",
    "FOR EACH bar:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "FOR EACH foo NO-LOCK:\nEND.\nDISPLAY alpha.",
    "FOR EACH bar:\n  FOR EACH foo:\n  END.\n  DISPLAY alpha.\nEND.",
    "DO PRESELECT EACH foo:\nEND.\nDISPLAY alpha.",
    "FOR EACH bar, EACH foo:\n  DISPLAY alpha.\nEND.",
    "FOR EACH bar, EACH foo WHERE alpha = \"a\":\nEND.",
    "DO FOR bar:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "DO FOR foo:\n  FIND FIRST foo NO-LOCK.\n  DISPLAY alpha.\nEND.",
    "IF CAN-FIND(FIRST foo WHERE alpha = \"a\") THEN .",
    "FIND FIRST sports.foo NO-LOCK.\nDISPLAY alpha.",
    "IF AVAILABLE sports.foo THEN .\nDISPLAY alpha.",
    "DEFINE QUERY q FOR bar, foo.\nDISPLAY alpha.",
    "DEFINE QUERY q FOR foo.\nOPEN QUERY q FOR EACH foo WHERE alpha = \"a\".",
    "PROCEDURE p:\n  DEFINE FRAME f foo.alpha.\n  DISPLAY alpha.\nEND PROCEDURE.",
    "PROCEDURE p:\n  foo.alpha = \"a\".\nEND PROCEDURE.\nDISPLAY alpha.",
    "TRIGGER PROCEDURE FOR ASSIGN OF foo.alpha.\nDISPLAY alpha.",
    "TRIGGER PROCEDURE FOR FIND OF foo.\nDISPLAY alpha.",
    "FOR EACH bar, EACH foo:\nEND.\nDISPLAY alpha.",
    "DO PRESELECT EACH bar, EACH foo:\n  DISPLAY alpha.\nEND.",
    "REPEAT PRESELECT EACH bar, EACH foo:\n  DISPLAY alpha.\n  LEAVE.\nEND.",
    "DO FOR bar, foo:\n  DISPLAY alpha.\nEND.",
    "PROCEDURE p:\n  FIND FIRST foo NO-LOCK.\nEND PROCEDURE.\nDISPLAY alpha.",
    "PROCEDURE p:\n  FIND FIRST foo NO-LOCK.\n  DISPLAY alpha.\nEND PROCEDURE.",
    "PROCEDURE p:\n  DISPLAY foo.alpha.\n  DISPLAY alpha.\nEND PROCEDURE.",
    "PROCEDURE p:\n  FOR EACH foo:\n  END.\nEND PROCEDURE.\nDISPLAY alpha.",
    "PROCEDURE p:\n  RELEASE foo.\nEND PROCEDURE.\nDISPLAY alpha.",
    "FUNCTION f RETURNS LOGICAL ():\n  FIND FIRST foo NO-LOCK.\n  RETURN TRUE.\nEND FUNCTION.\nDISPLAY alpha.",
    "DEFINE BUTTON b.\nON CHOOSE OF b DO:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "DEFINE BUTTON b.\nON CHOOSE OF b DO:\n  FIND FIRST foo NO-LOCK.\n  DISPLAY alpha.\nEND.",
    "ON WRITE OF foo DO:\n  DISPLAY alpha.\nEND.",
    "ON ASSIGN OF foo.alpha DO:\n  DISPLAY alpha.\nEND.",
    "TRIGGER PROCEDURE FOR WRITE OF foo.\nDISPLAY alpha.",
    "CLASS c:\n  METHOD PUBLIC VOID m():\n    FIND FIRST foo NO-LOCK.\n    DISPLAY alpha.\n  END METHOD.\nEND CLASS.",
    "DEFINE TEMP-TABLE tt LIKE bar.\nBUFFER-COPY foo TO tt.\nDISPLAY alpha.",
    "DEFINE TEMP-TABLE tt LIKE bar.\nBUFFER-COMPARE foo TO tt NO-ERROR.\nDISPLAY alpha.",
    "DEFINE VARIABLE v AS RAW NO-UNDO.\nRAW-TRANSFER foo TO FIELD v.\nDISPLAY alpha.",
    "CLASS c:\n  CONSTRUCTOR PUBLIC c():\n    FIND FIRST foo NO-LOCK.\n    DISPLAY alpha.\n  END CONSTRUCTOR.\nEND CLASS.",
    "CLASS c:\n  DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n    GET():\n      FIND FIRST foo.\n      RETURN alpha.\n    END GET.\n    SET.\nEND CLASS.",
    "DEFINE VARIABLE w AS WIDGET-HANDLE NO-UNDO.\nCREATE BUTTON w TRIGGERS:\n  ON CHOOSE DO:\n    FIND FIRST foo NO-LOCK.\n  END.\nEND TRIGGERS.\nDISPLAY alpha.",
    "DEFINE VARIABLE w AS WIDGET-HANDLE NO-UNDO.\nCREATE BUTTON w TRIGGERS:\n  ON CHOOSE DO:\n    FIND FIRST foo NO-LOCK.\n    DISPLAY alpha.\n  END.\nEND TRIGGERS.",
];

/// Sources that OpenEdge refuses with error 232: no record of `foo` is in
/// scope at the bare field.
const NOT_SCOPED: &[&str] = &[
    "DISPLAY alpha.",
    "DISPLAY alpha.\nFIND FIRST foo NO-LOCK.",
    "REPEAT:\n  DISPLAY alpha.\n  LEAVE.\nEND.\nFIND FIRST foo.",
    "FIND FIRST bar NO-LOCK.\nDISPLAY alpha.",
    "IF CAN-FIND(FIRST foo) THEN .\nDISPLAY alpha.",
    "DISPLAY foo.alpha.\nDISPLAY alpha.",
    "DEFINE TEMP-TABLE tt LIKE bar.\nDISPLAY alpha.",
    "DO FOR foo:\nEND.\nDISPLAY alpha.",
    "REPEAT FOR foo:\n  LEAVE.\nEND.\nDISPLAY alpha.",
    "DO FOR foo:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "PROCEDURE p:\n  IF CAN-FIND(FIRST foo WHERE foo.alpha = \"a\") THEN .\n  DISPLAY alpha.\nEND.",
    "IF CAN-FIND(FIRST foo WHERE alpha = \"a\") THEN .\nDISPLAY alpha.",
    "ON WRITE OF foo DO:\n  FIND FIRST foo NO-LOCK.\nEND.\nDISPLAY alpha.",
    "ON WRITE OF foo DO:\n  DISPLAY foo.alpha.\nEND.\nDISPLAY alpha.",
    "ON ASSIGN OF foo.alpha DO:\nEND.\nDISPLAY alpha.",
    "FIND FIRST foo NO-LOCK.\nPROCEDURE p:\n  DISPLAY alpha.\nEND.",
    "PROCEDURE p:\n  DISPLAY alpha.\nEND.\nFIND FIRST foo NO-LOCK.",
    "PROCEDURE p:\n  FIND FIRST foo NO-LOCK.\nEND.\nPROCEDURE q:\n  DISPLAY alpha.\nEND.",
    "FIND FIRST foo NO-LOCK.\nFUNCTION f RETURNS CHARACTER ():\n  RETURN alpha.\nEND FUNCTION.",
    "FIND FIRST foo NO-LOCK.\nDEFINE BUTTON b.\nON CHOOSE OF b DO:\n  DISPLAY alpha.\nEND.",
    "FIND FIRST foo NO-LOCK.\nON WRITE OF bar DO:\n  DISPLAY alpha.\nEND.",
    "ON WRITE OF foo DO:\nEND.\nDISPLAY alpha.",
    "CLASS c:\n  METHOD PUBLIC VOID m():\n    FIND FIRST foo NO-LOCK.\n  END METHOD.\n  METHOD PUBLIC VOID n():\n    DISPLAY alpha.\n  END METHOD.\nEND CLASS.",
    "DEFINE VARIABLE w AS WIDGET-HANDLE NO-UNDO.\nFIND FIRST foo NO-LOCK.\nCREATE BUTTON w TRIGGERS:\n  ON CHOOSE DO:\n    DISPLAY alpha.\n  END.\nEND TRIGGERS.",
    "DEFINE VARIABLE w AS WIDGET-HANDLE NO-UNDO.\nCREATE BUTTON w TRIGGERS:\n  ON CHOOSE DO:\n    FIND FIRST foo NO-LOCK.\n  END.\n  ON LEAVE DO:\n    DISPLAY alpha.\n  END.\nEND TRIGGERS.",
    "CLASS c:\n  CONSTRUCTOR PUBLIC c():\n    FIND FIRST foo NO-LOCK.\n  END CONSTRUCTOR.\n  METHOD PUBLIC VOID n():\n    DISPLAY alpha.\n  END METHOD.\nEND CLASS.",
];

#[test]
fn a_bare_field_reads_the_record_that_an_earlier_statement_scopes() {
    let schema = schema_from_df(DF);
    for source in SCOPED_BY_A_STATEMENT {
        let (sem, diags) = analyze(source, &schema);
        assert_eq!(messages(&diags, LINT0001), [""; 0], "source: {source}");
        let name = if source.contains("alph.") {
            "alph"
        } else {
            "alpha"
        };
        for resolution in resolutions(&sem, name) {
            let Resolution::Resolved(sym) = resolution else {
                panic!("`{name}` did not resolve: {resolution:?}, source: {source}");
            };
            assert_eq!(
                sem.symbols.get(*sym).kind,
                SymbolKind::Field,
                "source: {source}"
            );
        }
    }
}

/// The compiler refuses a field that two records in scope have (error 72). No
/// rule reports it, and no record is picked.
#[test]
fn a_field_that_two_scoped_records_have_reads_neither() {
    let schema = schema_from_df(
        r#"
ADD TABLE "foo"
ADD FIELD "common" OF "foo" AS character

ADD TABLE "bar"
ADD FIELD "common" OF "bar" AS character
"#,
    );
    for source in [
        "FIND FIRST foo.\nFIND FIRST bar.\nDISPLAY common.",
        "FOR EACH foo:\nEND.\nFOR EACH bar:\nEND.\nDISPLAY common.",
        "PROCEDURE p:\n  FIND FIRST foo.\nEND.\nFIND FIRST bar.\nDISPLAY common.",
    ] {
        let (sem, diags) = analyze(source, &schema);
        assert!(diags.is_empty(), "source: {source}\n{diags:#?}");
        assert!(
            matches!(
                resolutions(&sem, "common")[..],
                [Resolution::Unresolved {
                    reason: UnresolvedReason::PresentButUnusable,
                    ..
                }]
            ),
            "source: {source}"
        );
    }
}

#[test]
fn a_bare_field_with_no_record_in_scope_stays_undefined() {
    for source in NOT_SCOPED {
        assert_eq!(
            messages(&lint(source), LINT0001),
            ["undefined symbol `alpha`"],
            "source: {source}"
        );
    }
}
