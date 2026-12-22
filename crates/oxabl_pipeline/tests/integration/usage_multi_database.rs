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
    FileUsage, GapKind, UsageIndex, UsageUses, index_report, resolve_table_name, usage_line,
};
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader, TableId, fold_atom};
use oxabl_scope::{Inherited, InheritedKind, InheritedRecord, InheritedTable, ScopeOptions};
use oxabl_semantic::{AnalysisContext, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

/// A table and its fields.
type TableDef<'a> = (&'a str, &'a [&'a str]);

fn df(tables: &[TableDef<'_>]) -> String {
    let mut text = String::new();
    for (table, fields) in tables {
        text.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
        for field in *fields {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n"
            ));
        }
        // An index on the first field, named after it.
        let first = fields[0];
        text.push_str(&format!(
            "ADD INDEX \"{first}idx\" ON \"{table}\"\n  INDEX-FIELD \"{first}\" ASCENDING\n\n"
        ));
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
    let mut fs = InMemoryFileSystem::new();
    let mut files = Vec::new();
    for (at, (name, text)) in [("dba", dba), ("dbb", dbb)].into_iter().enumerate() {
        let path = PathBuf::from(format!("/schema/{name}.df"));
        fs.insert(path.clone(), text);
        files.push(DatabaseFiles {
            name: name.to_owned(),
            files: vec![DatabaseFile {
                id: FileId::new(at as u32 + 1),
                path,
            }],
        });
    }
    files.extend(no_file.iter().map(|name| DatabaseFiles {
        name: (*name).to_owned(),
        files: Vec::new(),
    }));
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &[], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

fn usage_inherited(schema: &Schema, source: &str, inherited: &Inherited) -> FileUsage {
    let fs = InMemoryFileSystem::new();
    let expanded = oxabl_analyze::expand_source(FileId::new(0), source, &fs, &[], true)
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

fn usage(schema: &Schema, source: &str) -> FileUsage {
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
    assert_eq!(uses.index_chosen("dbb.acct", "kidx"), Some(true));
    assert_eq!(uses.index_chosen("acct", "kidx"), None);
    // A `.df` document names its tables with no database.
    let uses = uses.in_database("dbb");
    assert_eq!(uses.index_chosen("acct", "kidx"), Some(true));
    let field = SchemaObject::Field {
        table: "acct",
        name: "kb",
    };
    assert_eq!(uses.object_uses(&field, 10).map(|found| found.1), Some(1));
    let other = UsageUses::new(&index, &schema, Path::new("/proj"), &read).in_database("dba");
    assert_eq!(other.index_chosen("acct", "kidx"), Some(false));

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
