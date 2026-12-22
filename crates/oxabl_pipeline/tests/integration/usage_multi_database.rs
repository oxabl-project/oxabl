//! The usage rows of a source over a schema of two or more databases
//! (`docs/design/multi-database.md`): a use counts for the table of its
//! database, and a name with no one answer is a gap of its unit.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_common::FileId;
use oxabl_effects::{Detail, EffectOptions};
use oxabl_index::calls::FileCalls;
use oxabl_lint::{SchemaObject, SchemaUses};
use oxabl_pipeline::usage::{
    Answered, Doubt, FileUsage, GapKind, NAMES_OPERATION, NameHow, SchemaName, UsageIndex,
    UsageUses, Window, index_report, resolve_table_name, usage_line,
};
use oxabl_schema::{
    DatabaseFile, DatabaseFiles, DatabaseId, KeyScope, Schema, SchemaLoader, TableId, fold_atom,
};
use oxabl_scope::{Inherited, InheritedKind, InheritedRecord, InheritedTable, ScopeOptions};
use oxabl_semantic::{AnalysisContext, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

/// A table and its fields.
pub(crate) type TableDef<'a> = (&'a str, &'a [&'a str]);

pub(crate) fn df(tables: &[TableDef<'_>]) -> String {
    let mut text = String::new();
    for (table, fields) in tables {
        text.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
        for field in *fields {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n"
            ));
        }
        // An index on each field, named after it: the first is the primary one.
        for field in *fields {
            text.push_str(&format!(
                "ADD INDEX \"{field}idx\" ON \"{table}\"\n  INDEX-FIELD \"{field}\" ASCENDING\n\n"
            ));
        }
    }
    text
}

/// `dba` and `dbb`, and each of `no_file` listed with no file. `dba` has the
/// table `dbb`, which has the name of the other database.
fn databases(no_file: &[&str]) -> Schema {
    let dba = df(&[
        ("acct", &["k", "ka"]),
        ("customer", &["custnum"]),
        ("onlya", &["x"]),
        ("dbb", &["fa"]),
    ]);
    let dbb = df(&[("acct", &["k", "kb"])]);
    load(&[("dba", &dba), ("dbb", &dbb)], no_file)
}

/// The databases of `files`, each with the text of one `.df`, and each of
/// `no_file` listed with no file.
pub(crate) fn load(files: &[(&str, &str)], no_file: &[&str]) -> Schema {
    load_aliased(files, &[], no_file)
}

/// [`load`] with each of `aliases` an alias of the first database.
pub(crate) fn load_aliased(files: &[(&str, &str)], aliases: &[&str], no_file: &[&str]) -> Schema {
    let aliases: Vec<_> = aliases
        .iter()
        .map(|alias| ((*alias).to_owned(), DatabaseId::FIRST))
        .collect();
    let mut fs = InMemoryFileSystem::new();
    let mut databases = Vec::new();
    for (at, (name, text)) in files.iter().enumerate() {
        let path = PathBuf::from(format!("/schema/{name}.df"));
        fs.insert(path.clone(), (*text).to_owned());
        databases.push(DatabaseFiles {
            name: (*name).to_owned(),
            files: vec![DatabaseFile {
                id: FileId::new(at as u32 + 1),
                path,
            }],
        });
    }
    databases.extend(no_file.iter().map(|name| DatabaseFiles {
        name: (*name).to_owned(),
        files: Vec::new(),
    }));
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &aliases, &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

fn usage_inherited(schema: &Schema, source: &str, inherited: &Inherited) -> FileUsage {
    usage_of(schema, source, inherited, &[])
}

/// The rows of `source`, which reads each include of `includes`, by name and
/// text.
pub(crate) fn usage_of(
    schema: &Schema,
    source: &str,
    inherited: &Inherited,
    includes: &[(&str, &str)],
) -> FileUsage {
    let mut fs = InMemoryFileSystem::new();
    for (name, text) in includes {
        fs.insert(Path::new("/proj").join(name), (*text).to_owned());
    }
    let propath = [PathBuf::from("/proj")];
    let expanded = oxabl_analyze::expand_source(FileId::new(0), source, &fs, &propath, true)
        .expect("the source preprocesses");
    let text = expanded.text.as_str();
    let tokens = oxabl_lexer::tokenize(text);
    let program = oxabl_parser::Parser::new(&tokens, text).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        ..ScopeOptions::default()
    };
    let flow = oxabl_flow::build_file_with(program.statements, &program.pools, text, &options.flow);
    let scopes = oxabl_scope::analyze_flow_inherited(
        oxabl_flow::FileInput::new(program.statements, &program.pools, text, &tokens),
        &flow,
        Some(schema),
        &options,
        inherited,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, text, &tokens);
    let effects = oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        text,
        &tokens,
        &flow,
        &scopes,
        &calls,
        Some(schema),
        &EffectOptions {
            detail: Detail::Fields,
            ..EffectOptions::default()
        },
    );
    let ctx = AnalysisContext::new(FileId::new(0), text, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    let semantic = analyze_file(program.statements, &ctx);
    let root = Path::new("/proj/a.p");
    FileUsage::of(root, &expanded, &effects, schema, Some(&semantic))
}

pub(crate) fn usage(schema: &Schema, source: &str) -> FileUsage {
    usage_inherited(schema, source, &Inherited::default())
}

fn table(schema: &Schema, database: &str, name: &str) -> TableId {
    let named = schema.tables_named(&fold_atom(name));
    let held = named
        .iter()
        .find(|&&id| schema.qualified_name(id).starts_with(database));
    *held.expect("the database holds the table")
}

/// The unit and kind of each gap.
fn gaps(usage: &FileUsage) -> Vec<(u32, GapKind)> {
    let mut found: Vec<_> = usage.unknowns.iter().map(|u| (u.unit, u.kind)).collect();
    found.sort();
    found
}

/// The table of each effect row, by its qualified name.
fn searched(schema: &Schema, usage: &FileUsage) -> Vec<String> {
    let rows = usage.effects.iter();
    rows.map(|row| schema.qualified_name(row.table).to_owned())
        .collect()
}

#[test]
fn a_use_counts_for_the_table_of_its_database() {
    let schema = databases(&[]);
    let found = usage(
        &schema,
        "FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.k.\n",
    );
    assert_eq!(gaps(&found), []);
    assert_eq!(searched(&schema, &found), ["dba.acct"]);
    let dba = table(&schema, "dba", "acct");
    assert_eq!(
        found.fields.iter().map(|f| f.table).collect::<Vec<_>>(),
        [dba]
    );
    assert_eq!(
        found.tables.iter().map(|t| t.table).collect::<Vec<_>>(),
        // The name of the `FIND`, and that of `dba.acct.k`.
        [dba, dba]
    );
    let index = UsageIndex::build(vec![Arc::new(found)], Vec::new());
    assert_eq!(index.table_counts(dba).units, 1);
    assert_eq!(index.table_counts(table(&schema, "dbb", "acct")).units, 0);
}

#[test]
fn an_ambiguous_name_is_one_gap_of_its_unit() {
    let schema = databases(&[]);
    let source = "FIND FIRST acct.\nFIND NEXT acct.\n\
                  PROCEDURE p:\n    FIND FIRST acct.\nEND PROCEDURE.\n";
    let found = usage(&schema, source);
    assert_eq!(
        gaps(&found),
        [(0, GapKind::AmbiguousTable), (1, GapKind::AmbiguousTable)]
    );
    assert_eq!(searched(&schema, &found), Vec::<String>::new());
    let first = found.unknowns.iter().find(|u| u.unit == 0).expect("a gap");
    assert_eq!(
        first.place.start as usize,
        source.find("acct").expect("a use")
    );
}

#[test]
fn a_name_that_is_not_known_is_one_gap_of_its_unit() {
    for (no_file, source) in [
        // An unknown qualifier.
        (&[][..], "FIND FIRST xx.acct.\n"),
        // A use that bound the name to a table that no file describes.
        (&["audit"], "FIND FIRST audit.acct.\nFIND FIRST acct.\n"),
        // An abbreviation that a database with no file may hold as a name.
        (&["audit"], "FIND FIRST cust.\n"),
        (
            &[],
            "DEFINE NEW SHARED QUERY q FOR dbb.acct.\nFIND FIRST acct.\nDISPLAY kb.\n",
        ),
        // Uses that no row of the effects shows.
        (
            &[],
            "DEFINE SHARED BUFFER sb FOR xx.acct.\nDISPLAY sb.kb.\n",
        ),
        (&[], "DEFINE PARAMETER BUFFER pb FOR xx.acct.\n"),
        (&[], "DISPLAY xx.acct.kb.\n"),
        (&[], "CREATE xx.acct.\n"),
    ] {
        let found = usage(&databases(no_file), source);
        assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)], "{source}");
    }
}

#[test]
fn a_name_that_no_file_can_change_is_no_gap() {
    let schema = databases(&["audit"]);
    // A table of the database with no file, and a name no file holds.
    for source in ["FIND FIRST audit.acct.\n", "FIND FIRST audtab.\n"] {
        let found = usage(&schema, source);
        assert_eq!(gaps(&found), [], "{source}");
        assert_eq!(searched(&schema, &found), Vec::<String>::new(), "{source}");
    }
    // An exact name of one known table is that table or a compile error.
    let found = usage(&schema, "FIND FIRST onlya NO-LOCK.\n");
    assert_eq!(gaps(&found), []);
    assert_eq!(searched(&schema, &found), ["dba.onlya"]);
}

#[test]
fn a_statement_with_too_many_operands_is_a_gap_of_every_unit() {
    let names = "dbb.acct.kb ".repeat(oxabl_schema::OPERANDS_MAX + 1);
    let source =
        format!("DISPLAY 1 WITH FRAME f {names}.\nPROCEDURE p:\n    RETURN.\nEND PROCEDURE.\n");
    let found = usage(&databases(&[]), &source);
    let mut units: Vec<u32> = found
        .unknowns
        .iter()
        .filter(|u| u.kind == GapKind::UnknownTable)
        .map(|u| u.unit)
        .collect();
    units.dedup();
    assert_eq!(units, [0, 1], "{:?}", found.unknowns);
}

#[test]
fn a_qualified_field_position_counts_for_the_table_that_has_the_name_of_a_database() {
    let schema = databases(&[]);
    let found = usage(&schema, "DISPLAY dbb.fa.\n");
    let dba_dbb = table(&schema, "dba", "dbb");
    assert_eq!(
        found.fields.iter().map(|f| f.table).collect::<Vec<_>>(),
        [dba_dbb]
    );
}

#[test]
fn an_inherited_buffer_counts_for_the_table_of_its_database() {
    let schema = databases(&[]);
    let inherited = Inherited {
        records: vec![InheritedRecord {
            name: "b".to_owned(),
            kind: InheritedKind::Buffer,
            table: InheritedTable::Named("dbb.acct".to_owned()),
        }],
        opaque: false,
    };
    let found = usage_inherited(&schema, "FIND FIRST b NO-LOCK.\n", &inherited);
    assert_eq!(gaps(&found), []);
    assert_eq!(searched(&schema, &found), ["dbb.acct"]);
}

#[test]
fn a_name_that_no_statement_on_records_holds_is_a_gap() {
    for (source, kind) in [
        (
            "DEFINE VARIABLE v LIKE xx.acct.kb.\n",
            GapKind::UnknownTable,
        ),
        ("DEFINE VARIABLE v LIKE acct.k.\n", GapKind::AmbiguousTable),
        (
            "DEFINE DATA-SOURCE ds FOR xx.acct.\n",
            GapKind::UnknownTable,
        ),
        ("DEFINE QUERY q FOR xx.acct.\n", GapKind::UnknownTable),
        (
            "TRIGGER PROCEDURE FOR WRITE OF xx.acct.\n",
            GapKind::UnknownTable,
        ),
        ("DO FOR xx.acct: END.\n", GapKind::UnknownTable),
    ] {
        let found = usage(&databases(&[]), source);
        assert_eq!(gaps(&found), [(0, kind)], "{source}");
    }
}

/// The qualified name of the table of each table-name row, and its text.
fn named(schema: &Schema, usage: &FileUsage, source: &str) -> Vec<(String, String)> {
    let rows = usage.tables.iter();
    rows.map(|row| {
        let written = &source[row.place.start as usize..row.place.end as usize];
        let table = schema.qualified_name(row.table).to_owned();
        (table, written.to_owned())
    })
    .collect()
}

#[test]
fn a_like_names_the_table_of_its_database() {
    let schema = databases(&[]);
    let source = "DEFINE TEMP-TABLE tt LIKE dbb.acct.\n";
    let found = usage(&schema, source);
    assert_eq!(gaps(&found), []);
    let expected = ("dbb.acct".to_owned(), "acct".to_owned());
    assert_eq!(named(&schema, &found, source), [expected]);
}

#[test]
fn a_name_that_has_one_answer_is_no_gap() {
    let schema = databases(&[]);
    for source in [
        // Bound by the statement before.
        "FIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.k.\n",
        // A temp-table of the name of a table.
        "DEFINE TEMP-TABLE acct FIELD k AS INTEGER.\nFIND FIRST acct.\nDISPLAY acct.k.\n",
    ] {
        assert_eq!(gaps(&usage(&schema, source)), [], "{source}");
    }
}

#[test]
fn an_exact_name_beside_a_database_with_no_file_is_a_row_and_no_gap() {
    let schema = databases(&["audit"]);
    let source = "DEFINE VARIABLE v LIKE onlya.x.\n";
    let found = usage(&schema, source);
    assert_eq!(gaps(&found), []);
    let expected = ("dba.onlya".to_owned(), "onlya".to_owned());
    assert_eq!(named(&schema, &found, source), [expected]);
    // An abbreviation may be the name of a table of that database.
    let found = usage(&schema, "DEFINE VARIABLE v LIKE cust.custnum.\n");
    assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)]);
    let found = usage(&schema, "DEFINE VARIABLE v LIKE audit.acct.k.\n");
    assert_eq!(gaps(&found), []);
}

/// The index of `source` as one file of a workspace.
fn indexed(schema: &Schema, source: &str) -> UsageIndex {
    UsageIndex::build(vec![Arc::new(usage(schema, source))], Vec::new())
}

#[test]
fn a_use_of_a_table_is_counted_for_its_database_by_name() {
    let schema = databases(&[]);
    let source = "FIND FIRST dbb.acct USE-INDEX kidx NO-LOCK.\nDISPLAY dbb.acct.kb.\n";
    let index = indexed(&schema, source);
    let dbb = table(&schema, "dbb", "acct");
    let dba = table(&schema, "dba", "acct");

    let root = [PathBuf::from("/proj/a.p")];
    let roots = |table: &str| index.field_roots(&schema, table, "k");
    assert_eq!(
        index.field_roots(&schema, "dbb.acct", "kb").as_deref(),
        Some(&root[..])
    );
    assert_eq!(roots("dba.acct").as_deref(), Some(&[][..]));
    // Two databases hold the name, and no database holds the other.
    assert_eq!(roots("acct"), None);
    assert_eq!(roots("xx.acct"), None);
    // An abbreviation is not the name.
    assert_eq!(index.field_roots(&schema, "dbb.acc", "k"), None);

    let used = |table: &str| {
        let found = index.object_uses(&schema, &SchemaObject::Table(table), 10);
        found.map(|uses| uses.total)
    };
    assert_eq!(used("dbb.acct"), Some(2));
    assert_eq!(used("dba.acct"), Some(0));
    assert_eq!(used("onlya"), Some(0));
    assert_eq!(used("acct"), None);

    let read = |_: &Path| None;
    let uses = UsageUses::new(&index, &schema, Path::new("/proj"), &read);
    assert_eq!(uses.index_chosen(None, "dbb.acct", "kidx"), Some(true));
    assert_eq!(uses.index_chosen(None, "acct", "kidx"), None);
    // A `.df` document names its tables with no database.
    assert_eq!(uses.index_chosen(Some("dbb"), "acct", "kidx"), Some(true));
    let field = SchemaObject::Field {
        table: "acct",
        name: "kb",
    };
    let found = uses.object_uses(Some("dbb"), &[field], 10).pop().flatten();
    assert_eq!(found.map(|found| found.1), Some(1));
    assert_eq!(uses.index_chosen(Some("dba"), "acct", "kidx"), Some(false));

    let line = |table| usage_line(&index, &schema, table, None);
    assert!(line(dbb).is_some_and(|line| line.starts_with("Used in 1 unit")));
    assert!(line(dba).is_some_and(|line| line.starts_with("No use found")));

    let report = index_report(&index, &schema, Some("dbb.acct")).expect("the table");
    let named: Vec<&str> = report.tables.iter().map(|t| t.table.as_str()).collect();
    assert_eq!(named, ["dbb.acct"]);
    assert_eq!(index_report(&index, &schema, Some("acct")), None);
    assert_eq!(resolve_table_name(&schema, Some("dbb"), "acc"), Some(dbb));
    assert_eq!(resolve_table_name(&schema, Some("xx"), "acct"), None);
}

/// The doubtful names that may mean a table: the word at each place, and
/// whether the name has no row but this one.
fn doubts(source: &str, usage: &FileUsage) -> Vec<(Doubt, Option<TableId>, String, bool)> {
    let mut found: Vec<_> = usage
        .doubts
        .iter()
        .map(|row| {
            let word = &source[row.place.start as usize..row.place.end as usize];
            (row.doubt, row.table, word.to_owned(), row.candidate)
        })
        .collect();
    found.sort_by_key(|(_, table, word, _)| (word.clone(), table.map(|id| id.raw())));
    found
}

fn counted(usage: FileUsage, table: TableId) -> (usize, usize, bool) {
    let index = UsageIndex::build(vec![Arc::new(usage)], Vec::new());
    let counts = index.doubt_counts(table);
    (counts.no_file, counts.not_certain, index.has_gaps())
}

/// The names of the rows of `table` in the table answer, with their flags.
fn answered(schema: &Schema, usage: FileUsage, table: TableId) -> Vec<(&'static str, bool, bool)> {
    let index = UsageIndex::build(vec![Arc::new(usage)], Vec::new());
    let window = Window {
        offset: 0,
        limit: 100,
    };
    let answer = index
        .table_usage(schema, table, window)
        .expect("the schema has the table");
    answer
        .units
        .rows
        .iter()
        .flat_map(|unit| &unit.effects)
        .map(|effect| (effect.operation, effect.no_file, effect.not_certain))
        .collect()
}

#[test]
fn a_name_that_the_bound_buffers_leave_open_is_a_row_of_each_table_it_may_be() {
    let schema = databases(&[]);
    let source = "FOR EACH dba.acct BY acct.ka: END.\nDISPLAY acct.kb.\n";
    let found = usage(&schema, source);
    let (dba, dbb) = (table(&schema, "dba", "acct"), table(&schema, "dbb", "acct"));
    assert_eq!(
        doubts(source, &found),
        [
            (Doubt::NotCertain, Some(dba), "acct".to_owned(), true),
            (Doubt::NotCertain, Some(dbb), "acct".to_owned(), true),
        ]
    );
    // The row is the `acct` of the `DISPLAY`, not one of the loop.
    let display = source.rfind("acct").expect("the DISPLAY");
    assert_eq!(found.doubts[0].place.start as usize, display);
    assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)]);
    assert_eq!(counted(found.clone(), dba), (0, 1, true));
    assert_eq!(counted(found.clone(), dbb), (0, 1, true));
    assert_eq!(
        answered(&schema, found, dbb),
        [(NAMES_OPERATION, false, true)]
    );
}

#[test]
fn an_abbreviation_beside_a_database_with_no_file_is_a_candidate_row() {
    let schema = databases(&["audit"]);
    let source = "FIND FIRST cust.\n";
    let found = usage(&schema, source);
    let customer = table(&schema, "dba", "customer");
    assert_eq!(
        doubts(source, &found),
        [(Doubt::NoFile, Some(customer), "cust".to_owned(), true)]
    );
    assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)]);
    assert_eq!(counted(found.clone(), customer), (1, 0, true));
    assert_eq!(
        answered(&schema, found, customer),
        [(NAMES_OPERATION, true, false)]
    );
}

#[test]
fn an_exact_name_beside_a_database_with_no_file_marks_the_rows_of_its_table() {
    let schema = databases(&["audit"]);
    let source = "FIND FIRST customer.\nDISPLAY customer.custnum.\n";
    let found = usage(&schema, source);
    let customer = table(&schema, "dba", "customer");
    assert_eq!(gaps(&found), []);
    assert!(
        found.doubts.iter().all(|row| !row.candidate),
        "no other row"
    );
    assert!(found.effects.iter().all(|row| row.no_file));
    assert!(found.fields.iter().all(|row| row.no_file));
    assert!(found.tables.iter().all(|row| row.no_file));
    assert_eq!(found.fields.len(), 1);
    assert_eq!(counted(found.clone(), customer), (2, 0, false));
    assert_eq!(
        answered(&schema, found, customer),
        [("read", true, false), (NAMES_OPERATION, true, false)]
    );
}

#[test]
fn a_name_that_no_table_answers_beside_a_database_with_no_file_is_counted_and_no_gap() {
    let schema = databases(&["audit"]);
    for source in ["FIND FIRST audtab.\n", "FIND FIRST audit.acct.\n"] {
        let found = usage(&schema, source);
        assert_eq!(gaps(&found), [], "{source}");
        assert_eq!(
            counted(found, table(&schema, "dba", "acct")),
            (1, 0, false),
            "{source}"
        );
    }
}

#[test]
fn a_row_says_how_the_statement_names_the_table() {
    let schema = databases(&[]);
    let source = "FIND FIRST dba.acct.\nFIND NEXT acct.\nFIND FIRST onlya.\nFIND FIRST custom.\n";
    let found = usage(&schema, source);
    let how: Vec<_> = found
        .effects
        .iter()
        .map(|row| (row.how.map(NameHow::as_str), row.abbreviated))
        .collect();
    assert_eq!(
        how,
        [
            (Some("qualified"), false),
            (Some("bound"), false),
            (Some("unqualified"), false),
            (Some("unqualified"), true),
        ]
    );
}

/// Each lookup row: the written part, the scope of its key and its answer.
fn lookups(schema: &Schema, usage: &FileUsage) -> Vec<String> {
    let name = |object: &SchemaName| match object {
        SchemaName::Table(id) => schema.qualified_name(*id).to_owned(),
        SchemaName::Sequence(id) => schema.qualified_sequence_key(*id).to_string(),
    };
    let names = |found: &[SchemaName]| found.iter().map(name).collect::<Vec<_>>().join(",");
    let rows = usage.lookups.iter().map(|row| {
        let scope = match &row.key.scope {
            KeyScope::Any => "*".to_owned(),
            KeyScope::In(database) => database.to_string(),
            KeyScope::Runtime => "run".to_owned(),
        };
        let answered = match &row.answered {
            Answered::One(object) => name(object),
            Answered::Unsure(found) => format!("unsure {}", names(found)),
            Answered::Ambiguous(found) => format!("ambiguous {}", names(found)),
            Answered::None => "none".to_owned(),
        };
        format!("{} {scope} {answered}", row.written)
    });
    let mut found: Vec<String> = rows.collect();
    found.sort();
    found
}

#[test]
fn each_name_that_asks_the_schema_is_a_lookup_row() {
    let schema = databases(&[]);
    for (source, expected) in [
        ("IF AVAILABLE onlya THEN MESSAGE 1.", "onlya * dba.onlya"),
        (
            "IF CAN-FIND(FIRST onlya) THEN MESSAGE 1.",
            "onlya * dba.onlya",
        ),
        ("DEFINE PARAMETER BUFFER b FOR onlya.", "onlya * dba.onlya"),
        ("DEFINE DATA-SOURCE ds FOR onlya.", "onlya * dba.onlya"),
        ("TRIGGER PROCEDURE FOR WRITE OF onlya.", "onlya * dba.onlya"),
        ("ON WRITE OF onlya DO: END.", "onlya * dba.onlya"),
        ("DO FOR onlya: END.", "onlya * dba.onlya"),
        ("DEFINE VARIABLE v LIKE dba.onlya.x.", "onlya dba dba.onlya"),
        ("FIND FIRST ACCT.", "ACCT * ambiguous dba.acct,dbb.acct"),
        ("FIND FIRST zz.", "zz * none"),
    ] {
        let found = usage(&schema, source);
        assert_eq!(lookups(&schema, &found), [expected], "{source}");
    }
}

#[test]
fn a_qualifier_that_names_no_database_has_a_row_for_each_key() {
    let schema = databases(&[]);
    let found = usage(&schema, "FIND FIRST xx.onlya.\n");
    assert_eq!(
        lookups(&schema, &found),
        ["onlya * unsure dba.onlya", "onlya xx unsure dba.onlya"]
    );
}

#[test]
fn a_run_time_literal_is_a_lookup_row_and_no_record_row() {
    let schema = databases(&[]);
    for (literal, expected) in [
        ("\"onlya\"", "onlya run dba.onlya"),
        ("\"dba.OnlyA\"", "OnlyA dba dba.onlya"),
        ("\"zz\"", "zz run none"),
    ] {
        let source =
            format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE {literal}.\n");
        let found = usage(&schema, &source);
        assert_eq!(lookups(&schema, &found), [expected], "{literal}");
        assert_eq!(found.records, [], "{literal}");
        assert_eq!(found.tables, [], "a rename edits no literal");
    }
}

#[test]
fn a_sequence_name_is_a_lookup_row() {
    let schema = load(&[("dba", "ADD SEQUENCE \"seqab\"\n\n")], &["audit"]);
    let found = usage(
        &schema,
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = NEXT-VALUE(seqab).\n",
    );
    assert_eq!(lookups(&schema, &found), ["seqab * unsure dba.seqab"]);
    let found = usage(
        &schema,
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = NEXT-VALUE(seqab, audit).\n",
    );
    assert_eq!(lookups(&schema, &found), ["seqab audit unsure "]);
    assert_eq!(found.doubts.len(), 1, "a use of a database with no file");
}

/// `kb` is a field, and `kbidx` an index, of the `acct` of `dbb` only.
#[test]
fn a_use_that_may_be_of_either_table_is_a_gap_for_what_one_of_them_has() {
    let schema = databases(&[]);
    let field = SchemaObject::Field {
        table: "dbb.acct",
        name: "kb",
    };
    let index_name = SchemaObject::Index {
        table: "dbb.acct",
        name: "kbidx",
    };
    for (source, object) in [
        ("FIND FIRST acct.\nDISPLAY acct.kb.\n", &field),
        ("FIND FIRST acct.\nDISPLAY kb.\n", &field),
        ("FIND FIRST acct USE-INDEX kbidx.\n", &index_name),
    ] {
        let used = |first: &str| {
            let index = indexed(&schema, &format!("{first}\n{source}"));
            let uses = index.object_uses(&schema, object, 10).expect("the object");
            (uses.total > 0, index.has_gaps())
        };
        let tainted = used("DEFINE NEW SHARED QUERY q FOR dbb.acct.");
        assert_eq!(tainted, (false, true), "{source}");
        assert_eq!(used("FIND FIRST dbb.acct."), (true, false), "{source}");
    }
}

/// A name that a skipped statement leaves open is every table that starts with
/// it, not the one that a lookup would give.
#[test]
fn an_abbreviation_that_is_not_known_may_be_each_table_that_starts_with_it() {
    let dba = df(&[("acct", &["k"]), ("accx", &["k"])]);
    let dbb = df(&[("accz", &["k"])]);
    let schema = load(&[("dba", &dba), ("dbb", &dbb)], &[]);
    let source = "DEFINE NEW SHARED QUERY q FOR dba.acct.\nFIND FIRST acc.\n";
    let found = usage(&schema, source);
    let expected = [("dba", "acct"), ("dba", "accx"), ("dbb", "accz")].map(|(database, name)| {
        let id = table(&schema, database, name);
        (Doubt::NotCertain, Some(id), "acc".to_owned(), true)
    });
    let mut listed = doubts(source, &found);
    listed.sort_by_key(|(_, id, _, _)| id.map(|id| id.raw()));
    assert_eq!(listed, expected);
    assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)]);
    // `DEFINE QUERY` opens its table at the main level, so the name is bound.
    let found = usage(&schema, "DEFINE QUERY q FOR dba.acct.\nFIND FIRST acc.\n");
    assert_eq!(gaps(&found), []);
    assert_eq!(searched(&schema, &found), ["dba.acct"]);
}

#[test]
fn a_longer_table_of_an_open_name_is_a_candidate_too() {
    let dba = df(&[("acct", &["k"])]);
    let dbb = df(&[("acct", &["k"]), ("acctx", &["k"])]);
    let schema = load(&[("dba", &dba), ("dbb", &dbb)], &[]);
    let source = "FIND FIRST dbb.acctx.\nFIND FIRST acct.\n";
    let found = usage(&schema, source);
    for (database, name) in [("dba", "acct"), ("dbb", "acct"), ("dbb", "acctx")] {
        let id = table(&schema, database, name);
        let index = UsageIndex::build(vec![Arc::new(found.clone())], Vec::new());
        assert_eq!(index.doubt_counts(id).not_certain, 1, "{database}.{name}");
    }
    assert_eq!(gaps(&found), [(0, GapKind::UnknownTable)]);
}

/// Each source is alone in its workspace, so that no other gap hides its own.
#[test]
fn a_use_of_an_open_name_leaves_the_workspace_with_a_gap() {
    for (no_file, source) in [
        (
            &[][..],
            "PROCEDURE p:\n    DEFINE PARAMETER BUFFER pb FOR xx.acct.\n    ASSIGN pb.kb = 1.\n\
             END PROCEDURE.\n",
        ),
        (&[], "CREATE xx.acct.\nASSIGN xx.acct.kb = 1.\n"),
        (&[], "DEFINE VARIABLE v LIKE xx.acct.kb.\n"),
        (
            &["audit"],
            "DEFINE SHARED BUFFER sb FOR cust.\nDISPLAY sb.region.\n",
        ),
        (&["audit"], "FIND FIRST cust.\nDISPLAY cust.custnum.\n"),
        (&["audit"], "FIND FIRST cust USE-INDEX custnumidx.\n"),
    ] {
        let schema = databases(no_file);
        assert!(indexed(&schema, source).has_gaps(), "{source}");
    }
}

#[test]
fn a_schema_of_one_database_has_no_lookup_row() {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/schema/dba.df");
    fs.insert(path.clone(), df(&[("onlya", &["x"])]));
    let (schema, _) = SchemaLoader::load_files(&[path], &fs);
    assert!(!schema.is_multi());
    let found = usage(&schema, "FIND FIRST onlya.\nDO FOR onlya: END.\n");
    assert_eq!(found.lookups, []);
    assert_eq!(found.doubts, []);
}
