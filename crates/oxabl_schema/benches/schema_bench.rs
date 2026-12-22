use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Mutex;

use criterion::{Criterion, black_box, criterion_group, criterion_main};
use oxabl_common::FileId;
use oxabl_schema::{
    Bindings, Buffer, DatabaseFile, DatabaseFiles, DatabaseScope, Operand, Qualifier, Schema,
    SchemaCache, SchemaLayoutKey, SchemaLoader, SchemaSource, StatementForm, UnitKind, fold_atom,
    parse_df, parse_df_tree,
};
use oxabl_workspace::InMemoryFileSystem;

const SP2K: &str = include_str!("../fixtures/sp2k.df");

fn parse_sp2k(c: &mut Criterion) {
    c.bench_function("parse_df:sp2k", |b| {
        b.iter(|| {
            let out = parse_df(black_box(SP2K), FileId::new(1));
            black_box(out);
        });
    });
}

fn parse_tree_sp2k(c: &mut Criterion) {
    c.bench_function("parse_df_tree:sp2k", |b| {
        b.iter(|| {
            let tree = parse_df_tree(black_box(SP2K), FileId::new(1));
            black_box(tree);
        });
    });
}

fn load_sp2k(c: &mut Criterion) {
    c.bench_function("load_files:sp2k", |b| {
        b.iter(|| {
            let mut fs = InMemoryFileSystem::new();
            fs.insert(PathBuf::from("/sp2k.df"), SP2K.to_string());
            let (schema, diags) = SchemaLoader::load_files(&[PathBuf::from("/sp2k.df")], &fs);
            black_box(schema);
            black_box(diags);
        });
    });
}

/// Keeps entries in memory, under one key for every load.
#[derive(Default)]
struct Memory(Mutex<HashMap<String, Vec<u8>>>);

impl SchemaCache for Memory {
    fn key(&self, _: &[SchemaSource<'_>], _: &SchemaLayoutKey) -> String {
        String::new()
    }

    fn fetch(&self, key: &str) -> Option<Vec<u8>> {
        self.0.lock().unwrap().get(key).cloned()
    }

    fn store(&self, key: &str, entry: &[u8]) {
        self.0
            .lock()
            .unwrap()
            .insert(key.to_string(), entry.to_vec());
    }
}

/// A load that the cache already holds: the decode of the entry.
fn load_sp2k_cached(c: &mut Criterion) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/sp2k.df"), SP2K.to_string());
    let paths = [PathBuf::from("/sp2k.df")];
    let cache = Memory::default();
    SchemaLoader::load_files_cached(&paths, &fs, Some(&cache));
    c.bench_function("load_files_cached:sp2k", |b| {
        b.iter(|| {
            let (schema, diags) = SchemaLoader::load_files_cached(&paths, &fs, Some(&cache));
            black_box(schema);
            black_box(diags);
        });
    });
}

fn load_large_merged(c: &mut Criterion) {
    // Synthesise a ~5 MB merged fixture by concatenating sp2k several times
    // with distinct table names. Approximates the "5 MB merged .df" target
    // from the plan's Phase 2 section.
    let mut corpus = String::new();
    let target_size = 5 * 1024 * 1024;
    let mut i = 0;
    while corpus.len() < target_size {
        for line in SP2K.lines() {
            // Namespace table names so merges don't collapse into one table.
            let rewritten = line
                .replace("\"Benefits\"", &format!("\"Benefits{i}\""))
                .replace("\"Customer\"", &format!("\"Customer{i}\""))
                .replace("\"Order\"", &format!("\"Order{i}\""))
                .replace("\"Order-Line\"", &format!("\"Order-Line{i}\""))
                .replace("\"Warehouse\"", &format!("\"Warehouse{i}\""));
            corpus.push_str(&rewritten);
            corpus.push('\n');
        }
        i += 1;
    }
    c.bench_function("load_files:5mb_merged", |b| {
        b.iter(|| {
            let out = parse_df(black_box(&corpus), FileId::new(1));
            black_box(out);
        });
    });
}

/// A schema of `databases` databases of `tables` tables each, under one name
/// space for each database.
fn databases(databases: usize, tables: usize) -> Schema {
    let text: String = (0..tables)
        .map(|i| format!("ADD TABLE \"table-{i:05}\"\n\n"))
        .collect();
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/all.df");
    fs.insert(path.clone(), text);
    let file = DatabaseFile {
        id: FileId::new(1),
        path: path.clone(),
    };
    if databases == 1 {
        return SchemaLoader::load_files(&[path], &fs).0;
    }
    let databases: Vec<DatabaseFiles> = (0..databases)
        .map(|at| DatabaseFiles {
            name: format!("db{at:03}"),
            files: vec![file.clone()],
        })
        .collect();
    SchemaLoader::load_databases(&databases, &[], &fs).0
}

/// An exact name and an abbreviation that one table of each database matches.
/// 240 databases hold 100 tables each, to stay under the table cap.
fn lookup_table(c: &mut Criterion) {
    let exact = fold_atom("table-00042");
    let short = fold_atom("table-0004");
    for count in [1, 2, 240] {
        let schema = databases(count, 100);
        for (kind, name) in [("exact", &exact), ("abbreviation", &short)] {
            c.bench_function(&format!("lookup_table:{kind}:{count}"), |b| {
                b.iter(|| black_box(schema.lookup_table(black_box(name), DatabaseScope::Any)));
            });
        }
    }
}

/// An abbreviation of a bound name, in a main block that binds ten buffers.
fn bindings_lookup(c: &mut Criterion) {
    for count in [2, 240] {
        let schema = databases(count, 100);
        let mut bindings = Bindings::new();
        bindings.enter_unit(UnitKind::Main, false);
        for at in (2..100).step_by(10) {
            let written = format!("table-{at:05}");
            let buffer = Buffer {
                table: schema.tables_named(&fold_atom(&written))[0],
                written: &written,
                qualifier: Qualifier::Logical,
            };
            bindings.begin_statement();
            bindings.reference(&schema, StatementForm::Find, Operand::Record, buffer);
        }
        c.bench_function(&format!("bindings_lookup:abbreviation:{count}"), |b| {
            b.iter(|| black_box(bindings.lookup(black_box("table-0004"), &schema)));
        });
    }
}

criterion_group!(
    benches,
    parse_sp2k,
    parse_tree_sp2k,
    load_sp2k,
    load_sp2k_cached,
    load_large_merged,
    lookup_table,
    bindings_lookup
);
criterion_main!(benches);
