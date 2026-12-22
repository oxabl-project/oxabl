//! The scope analysis gives each record name the table and the lookup key
//! that the semantic pass gives it. Every program of these tests is checked.

use std::collections::BTreeMap;

use oxabl_flow::FileInput;
use oxabl_parser::Program;
use oxabl_scope::{BufferKind, Inherited, ReadKind, ScopeOptions, Table};

use super::programs::connected;
use super::*;

/// Assert that the two passes agree on every record name of `source`.
pub(super) fn check(
    source: &str,
    program: &Program,
    schema: &Schema,
    fragment: bool,
    semantic: &Semantic,
) {
    replayed(source, schema, semantic);
    if !program.errors.is_empty() {
        return;
    }
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        fragment,
        ..ScopeOptions::default()
    };
    // The class index tells the scope analysis of a base class it cannot read.
    let inherited = Inherited {
        opaque: source.contains("INHERITS"),
        ..Inherited::default()
    };
    let tokens = oxabl_lexer::tokenize(source);
    let input = FileInput::new(program.statements, &program.pools, source, &tokens);
    let scopes = oxabl_scope::analyze_tokens_inherited(input, Some(schema), &options, &inherited);
    let tables: BTreeMap<u32, &Table> = scopes.names().iter().map(|(at, t)| (*at, t)).collect();
    // `x.y` can have two readings, the record `x` and the record `y` of the
    // database `x`. The scope analysis binds one of them.
    let mut readings: BTreeMap<u32, Vec<_>> = BTreeMap::new();
    for (span, found) in semantic.table_resolutions() {
        readings.entry(span.start).or_default().push((*span, found));
    }
    for (start, readings) in readings {
        let span = readings[0].0;
        let written = &source[span.start as usize..span.end as usize];
        // A name built at run time is no name of the source.
        if written.starts_with(['"', '\'']) {
            continue;
        }
        let defined = scopes
            .buffers()
            .iter()
            .find(|x| {
                x.defined
                    .is_some_and(|d| d.start <= span.start && span.end <= d.end)
            })
            .map(|x| &x.table);
        // A read or reference that the binder did not answer has the table of
        // its buffer. A name inside a `CAN-FIND` binds its private buffer.
        let read = scopes.reads().iter().find(|read| {
            let private = read.kind == ReadKind::CanFind
                && read.name.eq_ignore_ascii_case(written)
                && read
                    .phrase
                    .is_some_and(|p| p.start <= start && start < p.end);
            read.at.start == start || private
        });
        let buffer = read.and_then(|read| read.buffer).or_else(|| {
            let mut references = scopes.references().iter();
            references.find(|r| r.at.start == start).map(|r| r.buffer)
        });
        let buffer = buffer.map(|id| &scopes.buffers()[id.index()]);
        let used = read
            .map(|read| &read.table)
            .or_else(|| buffer.map(|b| &b.table));
        // A trigger's buffer has the key of the header's `db.table`. The
        // semantic pass has no symbol for it and looks up the name as written.
        let of_trigger = buffer.is_some_and(|b| b.kind == BufferKind::Trigger);
        let Some(table) = tables.get(&start).copied().or(defined).or(used) else {
            // `LIKE t.f` names a type, which the scope analysis does not hold.
            let like = source[..start as usize].trim_end();
            assert!(
                like.to_ascii_uppercase().ends_with(" LIKE"),
                "no table for {written:?} in {source:?}"
            );
            continue;
        };
        assert!(
            readings
                .iter()
                .any(|(_, found)| agree(found, table, of_trigger)),
            "{written:?} at {start}: semantic {readings:?}, scope {table:?} in {source:?}"
        );
    }
}

/// The bindings replayed to a record name give it what the pass gave it.
fn replayed(source: &str, schema: &Schema, semantic: &Semantic) {
    let names = semantic
        .table_resolutions()
        .keys()
        .chain(semantic.operand_resolutions().keys())
        .chain(semantic.table_bindings().keys());
    for span in names {
        let written = &source[span.start as usize..span.end as usize];
        if written.contains(['.', '"', '\'']) {
            continue;
        }
        let bindings = semantic
            .bindings_at(schema, span.start)
            .expect("two or more databases");
        let found = bindings.lookup(written, schema);
        let row = match found.binding {
            Binding::None => found.shadow,
            binding => binding,
        };
        let kept = semantic.table_bindings().get(span);
        assert_eq!(
            &row,
            kept.unwrap_or(&Binding::None),
            "{written:?} at {} in {source:?}",
            span.start
        );
    }
}

fn agree(
    (resolution, key): &(TableResolution, LookupKey),
    table: &Table,
    of_trigger: bool,
) -> bool {
    let (same, theirs) = match (resolution, table) {
        (TableResolution::One(a), Table::Database { id, key, .. }) => (a == id, key),
        (
            TableResolution::Uncertain { best, .. },
            Table::Database {
                id, no_file, key, ..
            },
        ) => (best == id && *no_file, key),
        (
            TableResolution::Uncertain { best, .. },
            Table::NotKnown {
                candidates, key, ..
            },
        ) => (candidates.as_slice() == [*best], key),
        (
            TableResolution::Ambiguous { candidates: a, .. },
            Table::Ambiguous {
                candidates, key, ..
            },
        ) => (a == candidates, key),
        (
            TableResolution::NotKnown { candidates: a, .. },
            Table::NotKnown {
                candidates, key, ..
            },
        ) => (a == candidates, key),
        _ => return false,
    };
    // The semantic pass alone says that a name stood where a field may.
    let mut expected = key.clone();
    if expected.kind == LookupKind::FieldPosition {
        expected.kind = theirs.kind;
    }
    if of_trigger && expected.scope == KeyScope::Any {
        expected.scope = theirs.scope.clone();
    }
    same && expected == *theirs
}

/// One statement of each form that names a table. Left out, because the parser
/// ends them at the `.` of `db.table`: `ASSIGN FRAME f db.t.f`,
/// `UNSUBSCRIBE TO db.t.f` and `ON ... OF db.t.f` for a widget.
const STATEMENTS: &str = r#"FORM dba.acct.ka.
FORM dba.acct.
DEFINE FRAME f dba.acct.ka.
DEFINE FRAME f dba.acct.ka WITH SIDE-LABELS.
FORM dba.acct EXCEPT dba.acct.k WITH FRAME f.
DEFINE DATA-SOURCE ds FOR dba.acct.
DEFINE DATA-SOURCE ds FOR dba.acct KEYS (ka).
DEFINE QUERY q FOR dba.acct.
DEFINE QUERY q FOR dba.acct FIELDS (ka).
OPEN QUERY q FOR EACH dba.acct.
OPEN QUERY q PRESELECT EACH dba.acct BY dba.acct.ka.
DEFINE BROWSE br QUERY q DISPLAY dba.acct.ka WITH 5 DOWN.
DEFINE VARIABLE v LIKE dba.acct.ka.
DEFINE INPUT PARAMETER pp LIKE dba.acct.ka.
DEFINE TEMP-TABLE tt LIKE dba.acct.
DEFINE TEMP-TABLE tt FIELD f LIKE dba.acct.ka.
DEFINE WORK-TABLE wt FIELD f LIKE dba.acct.ka.
DEFINE BUFFER b FOR dba.acct.
DEFINE RECTANGLE r LIKE dba.acct.ka.
DEFINE BUTTON bt LIKE dba.acct.ka.
DEFINE IMAGE im LIKE dba.acct.ka.
DEFINE MENU mn LIKE dba.acct.ka.
DEFINE STREAM st.
DEFINE DATASET dst FOR tt DATA-RELATION dr FOR tt, tt2.
CREATE dba.acct.
DELETE dba.acct.
RELEASE dba.acct.
VALIDATE dba.acct.
ASSIGN dba.acct.ka = 1.
dba.acct.ka = 1.
ASSIGN dba.acct.
v = dba.acct.ka.
v = dba.acct.ka + 1 NO-ERROR.
v = dba.acct.ka:SCREEN-VALUE.
v = zz.acct.ka:SCREEN-VALUE.
MESSAGE zz.acct.Name:Method().
DISPLAY dba.acct.ka.
DISPLAY dba.acct.
DISPLAY dba.acct EXCEPT ka.
DISPLAY STREAM st dba.acct.ka WITH FRAME f.
UPDATE dba.acct.ka.
UPDATE dba.acct.
SET dba.acct.ka.
PROMPT-FOR dba.acct.ka.
INSERT dba.acct.
ENABLE dba.acct.ka WITH FRAME f.
ENABLE ALL EXCEPT dba.acct.ka WITH FRAME f.
DISABLE dba.acct.ka WITH FRAME f.
HIDE dba.acct.ka.
VIEW dba.acct.ka.
CLEAR FRAME f.
EXPORT dba.acct.
EXPORT dba.acct.ka.
IMPORT dba.acct.
IMPORT dba.acct.ka.
IMPORT UNFORMATTED dba.acct.ka.
PUT dba.acct.ka.
PUT UNFORMATTED dba.acct.ka SKIP.
BUFFER-COPY dba.acct TO dbb.acct.
BUFFER-COPY dbb.onlyb TO dba.acct ASSIGN dba.acct.ka = dbb.onlyb.y.
BUFFER-COMPARE dba.acct TO dbb.acct SAVE RESULT IN v.
BUFFER-COMPARE dbb.onlyb TO dba.acct SAVE v.
RAW-TRANSFER dba.acct TO v.
RAW-TRANSFER v TO dba.acct.
RUN x.p (BUFFER dba.acct).
RUN x.p (dba.acct.ka).
RUN x.p (INPUT dba.acct.ka).
RUN x.p (OUTPUT dba.acct.ka).
RUN VALUE(dba.acct.ka).
RUN pr IN dba.acct.ka.
FUNC(dba.acct.ka).
FUNC(BUFFER dba.acct).
obj:Method(dba.acct.ka).
obj:Method(BUFFER dba.acct).
v = BUFFER dba.acct:HANDLE.
v = TEMP-TABLE tt:HANDLE.
v = dba.acct.ka:HANDLE.
dba.acct.ka:SENSITIVE = TRUE.
v = AVAILABLE dba.acct.
v = AVAILABLE(dba.acct).
v = NEW dba.acct.
v = LOCKED dba.acct.
v = RECID(dba.acct).
v = ROWID(dba.acct).
v = AMBIGUOUS dba.acct.
v = CURRENT-CHANGED dba.acct.
v = RECORD-LENGTH(dba.acct).
v = DATA-SOURCE-MODIFIED(dba.acct).
v = ERROR(dba.acct).
v = REJECTED(dba.acct).
v = ROW-STATE(dba.acct).
v = BUFFER-TENANT-ID(dba.acct).
v = BUFFER-TENANT-NAME(dba.acct).
v = BUFFER-GROUP-ID(dba.acct).
v = BUFFER-GROUP-NAME(dba.acct).
v = BUFFER-PARTITION-ID(dba.acct).
v = CAN-FIND(FIRST dba.acct).
v = CAN-FIND(FIRST dba.acct WHERE dba.acct.ka = 1).
v = INPUT dba.acct.ka.
v = ACCUM TOTAL dba.acct.ka.
ACCUMULATE dba.acct.ka (TOTAL).
ENTRY(1, dba.acct.ka) = "x".
SUBSTRING(dba.acct.ka, 1, 1) = "x".
OVERLAY(dba.acct.ka, 1) = "x".
LENGTH(dba.acct.ka) = 1.
EXTENT(dba.acct.ka) = 1.
PUT-BYTE(dba.acct.ka, 1) = 1.
IF dba.acct.ka = 1 THEN MESSAGE 1.
IF v THEN dba.acct.ka = 1. ELSE DELETE dba.acct.
CASE dba.acct.ka: WHEN 1 THEN MESSAGE 1. END CASE.
MESSAGE dba.acct.ka.
MESSAGE "x" UPDATE dba.acct.ka.
MESSAGE "x" SET dba.acct.ka AS LOGICAL.
MESSAGE "x" VIEW-AS ALERT-BOX TITLE dba.acct.ka.
RETURN STRING(dba.acct.ka).
CHOOSE FIELD dba.acct.ka.
CHOOSE ROW dba.acct.ka WITH FRAME f.
APPLY "x" TO dba.acct.ka IN FRAME f.
NEXT-PROMPT dba.acct.ka.
COLOR DISPLAY NORMAL dba.acct.ka WITH FRAME f.
STATUS INPUT dba.acct.ka.
UNDERLINE dba.acct.ka WITH FRAME f.
DOWN dba.acct.ka WITH FRAME f.
PUBLISH "x" (dba.acct.ka).
INPUT FROM VALUE(dba.acct.ka).
OUTPUT TO VALUE(dba.acct.ka).
COPY-LOB FROM dba.acct.ka TO v.
COPY-LOB v TO dba.acct.ka.
ON WRITE OF dba.acct DO: END.
ON ASSIGN OF dba.acct.ka DO: END.
ON CHOOSE OF bt MESSAGE dba.acct.ka.
WAIT-FOR CHOOSE OF dba.acct.ka.
FIND FIRST dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka.
FIND FIRST dbb.onlyb OF dba.acct.
FOR EACH dbb.onlyb WHERE dbb.onlyb.y = dba.acct.ka: END.
FOR EACH dbb.onlyb BY dba.acct.ka: END.
FOR EACH dbb.onlyb BREAK BY dba.acct.ka: END.
FOR FIRST dbb.onlyb, FIRST dbb.q WHERE dbb.q.c = dba.acct.ka: END.
DO WHILE dba.acct.ka = 1: END.
DO v = dba.acct.ka TO 3: END.
DO ON ERROR UNDO, RETRY: MESSAGE dba.acct.ka. END.
REPEAT WHILE dba.acct.ka = 1: END.
GET FIRST q.
REPOSITION q TO ROWID ROWID(dba.acct).
CREATE BUFFER hb FOR TABLE "dba.acct".
CREATE QUERY hq.
CREATE ALIAS "x" FOR DATABASE VALUE(dba.acct.ka).
ASSIGN v = dba.acct.ka WHEN dba.acct.k = 1.
ASSIGN dba.acct.ka = v WHEN v.
BELL.
PAUSE dba.acct.ka.
QUIT.
THROW NEW Progress.Lang.AppError(dba.acct.ka).
UNDO, THROW NEW Progress.Lang.AppError(dba.acct.ka).
UNDO, RETURN ERROR dba.acct.ka.
USING x.
BLOCK-LEVEL ON ERROR UNDO, THROW."#;

#[test]
fn the_passes_agree_on_each_statement_form() {
    let schema = connected(&["dbb", "dba"], &[], &[("app", "dba")]);
    for stmt in STATEMENTS.lines() {
        for tail in ["FIND FIRST acct.", "FIND FIRST acc."] {
            let source = format!("{stmt}\n{tail}");
            let tokens = oxabl_lexer::tokenize(&source);
            let program = oxabl_parser::Parser::new(&tokens, &source).parse_program();
            assert!(program.errors.is_empty(), "{stmt:?} does not parse");
            let ctx = AnalysisContext::new(FileId::UNKNOWN, &source, &schema, &program.pools)
                .with_dropped_ranges(&program.dropped_ranges);
            let semantic = analyze_file(program.statements, &ctx);
            check(&source, &program, &schema, false, &semantic);
        }
    }
}
