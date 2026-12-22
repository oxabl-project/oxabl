//! The work of the usage index grows with the rows, not with the rows times
//! the tables: the inner steps are counted, never the time.

use std::path::PathBuf;
use std::sync::Arc;

use oxabl_effects::{Op, Shape};
use oxabl_flow::UnitKind;
use oxabl_pipeline::usage::{
    AccessRow, Answered, EffectRow, FieldRow, FieldSetRow, FileUsage, GAP_STEP, GapKind, LookupRow,
    NewName, ROW_STEP, SEARCH_STEP, SchemaName, TableNameRow, UnitRow, UnknownRow, UsageIndex,
    UsagePlace, index_report,
};
use oxabl_schema::test_support::schema_from_df;
use oxabl_schema::{Binding, KeyScope, LookupKey, LookupKind, LookupSpace, Schema, fold_atom};

use crate::usage_multi_database::{TableDef, df, load};

/// Tables of the schema. A workspace of `n` files uses `n / 4` of them, so the
/// number of tables grows with the number of files.
const TABLES: usize = 1000;

fn schema() -> Schema {
    let mut df = String::new();
    for table in 0..TABLES {
        df.push_str(&format!(
            "ADD TABLE \"t{table}\"\n  AREA \"Data\"\n\n\
             ADD FIELD \"Alpha\" OF \"t{table}\" AS character\n  ORDER 10\n\n\
             ADD FIELD \"Beta\" OF \"t{table}\" AS character\n  ORDER 20\n\n"
        ));
    }
    df.push_str(".\n");
    schema_from_df(&df)
}

fn place(start: u32) -> UsagePlace {
    UsagePlace {
        file: 0,
        start,
        end: start + 5,
    }
}

/// One file that reads table `t(n % (files / 4))`, uses its two fields and names it.
fn part(schema: &Schema, n: usize, files: usize) -> Arc<FileUsage> {
    let table = schema
        .resolve_table(&fold_atom(&format!("t{}", n % (files / 4))))
        .unwrap();
    let field = |at: u16, start: u32| FieldRow {
        unit: 0,
        table,
        field: at,
        place: place(start),
        write: false,
        abbreviated: false,
        qualified: true,
        written_len: 5,
        no_file: false,
    };
    Arc::new(FileUsage {
        files: vec![PathBuf::from(format!("/w/f{n}.p"))],
        units: vec![UnitRow {
            kind: UnitKind::Main,
            name: None,
            place: place(0),
            fields: (0, 2),
        }],
        effects: vec![EffectRow {
            unit: 0,
            table,
            op: Op::Read,
            lock: None,
            read: None,
            shape: Shape::Once,
            access: None,
            fields: FieldSetRow::default(),
            place: place(10),
            how: None,
            abbreviated: false,
            no_file: false,
        }],
        fields: vec![field(0, 20), field(1, 30)],
        tables: vec![TableNameRow {
            unit: 0,
            table,
            place: place(40),
            abbreviated: true,
            written_len: 2,
            how: None,
            no_file: false,
        }],
        ..FileUsage::default()
    })
}

fn count(label: &str, event: &str) -> usize {
    oxabl_common::test_tally::counts()
        .expect("the test-panics feature is on")
        .into_iter()
        .filter(|(held, name, _)| held == label && *name == event)
        .map(|(_, _, n)| n)
        .sum()
}

fn build(schema: &Schema, files: usize, label: &str) -> UsageIndex {
    let parts: Vec<_> = (0..files).map(|n| part(schema, n, files)).collect();
    oxabl_common::test_tally::within(
        || label.to_string(),
        || UsageIndex::build(parts, Vec::new()),
    )
}

#[test]
fn building_the_index_reads_each_row_once() {
    let schema = schema();
    build(&schema, 1000, "build-1000");
    build(&schema, 4000, "build-4000");
    let (small, large) = (count("build-1000", ROW_STEP), count("build-4000", ROW_STEP));
    assert!(small > 0 && large > 0, "{small} {large}");
    // Four times the files, at most four and a half times the steps.
    assert!(
        large * 2 <= small * 9,
        "{small} rows for 1000 files, {large} for 4000"
    );
}

/// The steps of `names` over the index of `files` files.
fn conflict_steps(schema: &Schema, names: &[NewName], files: usize, label: &str) -> usize {
    let index = build(schema, files, &format!("index-{label}-{files}"));
    let held = format!("conflicts-{label}-{files}");
    oxabl_common::test_tally::within(
        || held.clone(),
        || index.abbreviation_conflicts(schema, names),
    );
    count(&held, ROW_STEP)
}

#[test]
fn a_new_field_reads_the_uses_of_its_table_and_no_other() {
    let schema = schema();
    let names = [NewName {
        table: "t3".to_string(),
        field: Some("AlphaX".to_string()),
        sequence: false,
    }];
    let small = conflict_steps(&schema, &names, 1000, "field");
    let large = conflict_steps(&schema, &names, 4000, "field");
    assert!(small > 0 && large > 0, "{small} {large}");
    // Each file uses one table, so the uses of one table do not grow with the
    // number of files: four times the files must not cost more steps.
    assert!(
        large <= small + 8,
        "{small} steps for 1000 files, {large} for 4000"
    );
}

#[test]
fn a_new_table_reads_each_table_name_once() {
    let schema = schema();
    let names = [NewName {
        table: "t3x".to_string(),
        field: None,
        sequence: false,
    }];
    let small = conflict_steps(&schema, &names, 1000, "table");
    let large = conflict_steps(&schema, &names, 4000, "table");
    assert!(small > 0 && large > 0, "{small} {large}");
    assert!(
        large * 2 <= small * 9,
        "{small} steps for 1000 files, {large} for 4000"
    );
}

fn new_tables(count: usize) -> Vec<NewName> {
    (0..count)
        .map(|n| NewName {
            table: format!("zz{n}"),
            field: None,
            sequence: false,
        })
        .collect()
}

#[test]
fn the_new_tables_of_one_document_cost_one_walk_over_the_table_names() {
    let schema = schema();
    let one = conflict_steps(&schema, &new_tables(1), 4000, "one-table");
    let many = conflict_steps(&schema, &new_tables(60), 4000, "sixty-tables");
    // One walk over the 4,000 table-name rows, whatever the number of names:
    // no name matches a written text, so a name costs its lookups and no row.
    assert_eq!(one, 4000, "the walk reads each table-name row once");
    assert_eq!(many, one, "sixty names read no row a name does not match");
}

#[test]
fn a_new_table_reads_the_rows_that_wrote_a_prefix_of_its_name_and_no_others() {
    let schema = schema();
    // Each file writes the first two letters of its table. The 1,000 tables
    // are `t0` .. `t999`, and four files use each: `t1`, `t10` .. `t19` and
    // `t100` .. `t199` are 111 tables, so 444 rows wrote `t1`, a prefix of
    // `t1x`. They are read besides the walk, and no other row is.
    let names = [NewName {
        table: "t1x".to_string(),
        field: None,
        sequence: false,
    }];
    let steps = conflict_steps(&schema, &names, 4000, "prefix");
    assert_eq!(steps, 4000 + 444, "{steps} steps for 4,000 files");
}

/// A file that holds `gaps` dynamic queries.
fn gap_part(gaps: usize) -> Arc<FileUsage> {
    Arc::new(FileUsage {
        files: vec![PathBuf::from("/w/dynamic.p")],
        units: vec![UnitRow {
            kind: UnitKind::Main,
            name: None,
            place: place(0),
            fields: (0, 0),
        }],
        unknowns: (0..gaps)
            .map(|n| UnknownRow {
                unit: 0,
                kind: GapKind::Dynamic,
                place: place(u32::try_from(n).unwrap() * 10),
            })
            .collect(),
        ..FileUsage::default()
    })
}

/// The gap searches that an index report builds for `files` files that read a
/// table each, and `gaps` dynamic queries.
fn report_gap_steps(schema: &Schema, files: usize, gaps: usize, label: &str) -> usize {
    let mut parts: Vec<_> = (0..files).map(|n| part(schema, n, files)).collect();
    parts.push(gap_part(gaps));
    let index = UsageIndex::build(parts, Vec::new());
    let held = format!("report-{label}-{files}");
    let report = oxabl_common::test_tally::within(
        || held.clone(),
        || index_report(&index, schema, None).unwrap(),
    );
    assert_eq!(report.total_gaps, gaps);
    count(&held, GAP_STEP)
}

#[test]
fn an_index_report_builds_the_gap_list_once_and_not_for_each_table() {
    let schema = schema();
    // 250 tables are touched, then 1,000: each gap is made into a search of an
    // index once, not once for each table.
    assert_eq!(report_gap_steps(&schema, 1000, 10, "small"), 10);
    assert_eq!(report_gap_steps(&schema, 4000, 10, "large"), 10);
}

/// A file that scans table `t(n % tables)` and reads no whole index.
fn scan_part(schema: &Schema, n: usize, tables: usize) -> Arc<FileUsage> {
    let table = schema
        .resolve_table(&fold_atom(&format!("t{}", n % tables)))
        .unwrap();
    let mut file = part(schema, n, tables * 4);
    let usage = Arc::make_mut(&mut file);
    usage.effects[0].table = table;
    usage.effects[0].access = Some(AccessRow::TableScan);
    file
}

#[test]
fn an_index_report_makes_a_row_only_for_a_whole_index_search() {
    let schema = schema();
    for files in [1000, 4000] {
        let parts: Vec<_> = (0..files).map(|n| scan_part(&schema, n, 250)).collect();
        let index = UsageIndex::build(parts, Vec::new());
        let held = format!("report-rows-{files}");
        let report = oxabl_common::test_tally::within(
            || held.clone(),
            || index_report(&index, &schema, None).unwrap(),
        );
        // Every search is known and none reads a whole index: they are counted
        // and no search row (a path and a unit label) is made for any of them.
        assert_eq!(report.clean_tables, 250);
        assert_eq!(count(&held, SEARCH_STEP), 0, "{files} files");
    }
}

/// `dba` with `tables` tables `t0` .. and a table that stays, and `dbb`.
fn two_databases(tables: usize) -> Schema {
    let names: Vec<String> = (0..tables).map(|n| format!("t{n}")).collect();
    let mut dba: Vec<TableDef<'_>> = names.iter().map(|name| (&**name, &["k"][..])).collect();
    dba.push(("stays", &["k"]));
    load(
        &[("dba", &df(&dba)), ("dbb", &df(&[("onlyb", &["k"])]))],
        &[],
    )
}

/// A file that names table `n` of `dba`, of the `TABLES` tables.
fn lookup_part(schema: &Schema, n: usize) -> Arc<FileUsage> {
    let name = format!("t{}", n % TABLES);
    let id = schema.tables_named(&fold_atom(&name))[0];
    Arc::new(FileUsage {
        files: vec![PathBuf::from(format!("/w/{n}.p"))],
        lookups: vec![LookupRow {
            unit: 0,
            place: place(0),
            key: LookupKey {
                space: LookupSpace::Table,
                scope: KeyScope::Any,
                written: fold_atom(&name),
                kind: LookupKind::Record,
                via: None,
            },
            answered: Answered::One(SchemaName::Table(id)),
            binding: Binding::None,
            written: name.into_boxed_str(),
        }],
        ..FileUsage::default()
    })
}

#[test]
fn the_removed_tables_of_one_change_read_each_use_once() {
    let (old, new) = (two_databases(TABLES), two_databases(0));
    let removed: Vec<NewName> = (0..TABLES)
        .map(|n| NewName {
            table: format!("dba.t{n}"),
            field: None,
            sequence: false,
        })
        .collect();
    let parts = (0..4000).map(|n| lookup_part(&old, n)).collect();
    let index = UsageIndex::build(parts, Vec::new());
    let found = oxabl_common::test_tally::within(
        || "removal".to_string(),
        || index.removal_conflicts(&old, &new, &removed),
    );
    assert_eq!(found.len(), 4000, "each use names a removed table");
    // One walk to group the 4,000 lookup rows, and one read of each.
    assert_eq!(count("removal", ROW_STEP), 8000);
}
