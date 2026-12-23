//! A schema of two or more databases: names, ids, lookups, the joined load, its
//! cache entry and the diff (`docs/design/multi-database.md`, "The model").

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Mutex;

use oxabl_common::{FileId, test_tally};
use oxabl_schema::{
    CANDIDATES_MAX, DATABASES_MAX, DatabaseFile, DatabaseFiles, DatabaseId, DatabaseScope,
    KeyScope, Lookup, LookupKind, LookupVia, NotKnownReason, Schema, SchemaCache, SchemaLayoutKey,
    SchemaLoader, SchemaSource, TableId, database_hint_problems, df_files_by_database,
    diff_databases, diff_databases_with_hints, fold_atom, read_rename_hints,
};
use oxabl_workspace::InMemoryFileSystem;

/// Counts the allocations of each thread.
struct Counting;

thread_local! {
    static ALLOCATIONS: Cell<usize> = const { Cell::new(0) };
}

unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        let _ = ALLOCATIONS.try_with(|count| count.set(count.get() + 1));
        unsafe { System.alloc(layout) }
    }

    unsafe fn dealloc(&self, pointer: *mut u8, layout: Layout) {
        unsafe { System.dealloc(pointer, layout) }
    }
}

#[global_allocator]
static ALLOCATOR: Counting = Counting;

fn allocations(work: impl FnOnce()) -> usize {
    let before = ALLOCATIONS.with(Cell::get);
    work();
    ALLOCATIONS.with(Cell::get) - before
}

/// How many table names the name indexes read during `work`.
fn name_reads(label: &str, work: impl FnOnce()) -> usize {
    events(label, test_tally::SCHEMA_NAME_READ, work)
}

/// How many times `work` counts `event`. Each caller takes its own label.
fn events(label: &str, event: &str, work: impl FnOnce()) -> usize {
    test_tally::within(|| label.to_owned(), work);
    test_tally::counts()
        .expect("the test build has the counts")
        .into_iter()
        .filter(|(at, counted, _)| at == label && *counted == event)
        .map(|(_, _, count)| count)
        .sum()
}

fn tables(names: &[&str]) -> String {
    names
        .iter()
        .map(|name| format!("ADD TABLE \"{name}\"\n\nADD FIELD \"k\" OF \"{name}\" AS integer\n\n"))
        .collect()
}

fn sequences(names: &[&str]) -> String {
    names
        .iter()
        .map(|name| format!("ADD SEQUENCE \"{name}\"\n\n"))
        .collect()
}

struct Layouted {
    fs: InMemoryFileSystem,
    databases: Vec<DatabaseFiles>,
}

/// Each database and its files, a file being a name and its text. A file name
/// that two databases give is one file.
fn layout(databases: &[(&str, &[(&str, String)])]) -> Layouted {
    let mut fs = InMemoryFileSystem::new();
    let mut ids: Vec<PathBuf> = Vec::new();
    let databases = databases
        .iter()
        .map(|(name, files)| DatabaseFiles {
            name: (*name).to_owned(),
            files: files
                .iter()
                .map(|(file, text)| {
                    let path = PathBuf::from(format!("/schema/{file}"));
                    fs.insert(path.clone(), text.clone());
                    let at = ids.iter().position(|p| *p == path).unwrap_or_else(|| {
                        ids.push(path.clone());
                        ids.len() - 1
                    });
                    DatabaseFile {
                        id: FileId::new(at as u32 + 1),
                        path,
                    }
                })
                .collect(),
        })
        .collect();
    Layouted { fs, databases }
}

fn load(databases: &[(&str, &[(&str, String)])]) -> Schema {
    let layout = layout(databases);
    let (schema, diagnostics) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

fn two(first: &[&str], second: &[&str]) -> Schema {
    load(&[
        ("dba", &[("a.df", tables(first))]),
        ("dbb", &[("b.df", tables(second))]),
    ])
}

fn name(schema: &Schema, id: TableId) -> &str {
    schema.qualified_name(id)
}

/// The answer of `lookup_table` as text.
fn answer(schema: &Schema, written: &str, scope: DatabaseScope) -> String {
    text(
        schema,
        &schema.lookup_table(&fold_atom(written), scope).lookup,
    )
}

fn text(schema: &Schema, lookup: &Lookup<TableId>) -> String {
    let names = |ids: &[TableId]| {
        ids.iter()
            .map(|&id| name(schema, id))
            .collect::<Vec<_>>()
            .join(" ")
    };
    match lookup {
        Lookup::One(id) => name(schema, *id).to_owned(),
        Lookup::Ambiguous {
            candidates,
            truncated,
        } => {
            let cut = if *truncated { " ..." } else { "" };
            format!("ambiguous: {}{cut}", names(candidates))
        }
        Lookup::NotKnown {
            candidates, reason, ..
        } => format!("not known ({reason:?}): {}", names(candidates)),
        Lookup::None => "none".to_owned(),
    }
}

const ANY: DatabaseScope = DatabaseScope::Any;
const A: DatabaseScope = DatabaseScope::In(DatabaseId::new(0));
const B: DatabaseScope = DatabaseScope::In(DatabaseId::new(1));

#[test]
fn one_table_name_in_two_databases_is_two_tables() {
    let schema = two(&["Acct", "only-a"], &["acct"]);
    assert!(schema.is_multi());
    assert_eq!(schema.len(), 3);
    assert_eq!(answer(&schema, "acct", ANY), "ambiguous: dba.Acct dbb.acct");
    assert_eq!(answer(&schema, "acct", A), "dba.Acct");
    assert_eq!(answer(&schema, "acct", B), "dbb.acct");
    assert_eq!(answer(&schema, "only-a", ANY), "dba.only-a");
    assert_eq!(answer(&schema, "only-a", B), "none");
    let named: Vec<&str> = schema
        .tables_named(&fold_atom("acct"))
        .iter()
        .map(|&id| name(&schema, id))
        .collect();
    assert_eq!(named, ["dba.Acct", "dbb.acct"]);
    let id = schema.tables_named(&fold_atom("acct"))[1];
    assert_eq!(schema.database_of(id), DatabaseId::new(1));
    assert_eq!(schema.qualified_key(id), &fold_atom("dbb.acct"));
    assert_eq!(schema.get_by_id(id).unwrap().display_name, "acct");
    assert_eq!(
        schema.databases()[1].name,
        Some(fold_atom("dbb")),
        "connection order"
    );
}

/// The assertion of a test build. A release build answers `None` for each.
#[test]
fn a_lookup_that_takes_no_database_is_refused_with_two() {
    let schema = two(&["acct"], &["other"]);
    let atom = fold_atom("acct");
    let lookups: [(&str, &dyn Fn()); 7] = [
        ("get", &|| _ = schema.get(&atom)),
        ("table", &|| _ = schema.table("acct")),
        ("table_id", &|| _ = schema.table_id(&atom)),
        ("resolve_table", &|| _ = schema.resolve_table(&atom)),
        ("resolve_table_with_metaschema", &|| {
            _ = schema.resolve_table_with_metaschema(&atom);
        }),
        ("get_sequence", &|| _ = schema.get_sequence(&atom)),
        ("sequence", &|| _ = schema.sequence("acct")),
    ];
    for (name, lookup) in lookups {
        let panic = std::panic::catch_unwind(std::panic::AssertUnwindSafe(lookup)).expect_err(name);
        let message = panic.downcast_ref::<&str>().copied().unwrap_or_default();
        assert!(
            message.contains("a lookup of one database"),
            "{name}: {message:?}"
        );
    }
}

#[test]
fn a_database_is_named_by_its_name_an_alias_or_dictdb() {
    let layout = layout(&[
        ("Ledger", &[("a.df", tables(&["t"]))]),
        ("audit", &[("b.df", tables(&["t"]))]),
    ]);
    let second = DatabaseId::new(1);
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    let named = |schema: &Schema, name: &str| schema.database_named(&fold_atom(name));
    assert_eq!(named(&schema, "LEDGER"), Some(DatabaseId::FIRST));
    assert_eq!(named(&schema, "audit"), Some(second));
    assert_eq!(named(&schema, "dictdb"), Some(DatabaseId::FIRST));
    assert_eq!(named(&schema, "old"), None);

    let aliases = [("Old".to_owned(), second), ("DictDb".to_owned(), second)];
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &aliases, &layout.fs);
    assert_eq!(named(&schema, "old"), Some(second));
    assert_eq!(named(&schema, "dictdb"), Some(second));
    assert_eq!(answer(&schema, "_file", ANY), "audit._File", "MB30");
}

/// MN07, MN23, MN05, MN19.
#[test]
fn an_abbreviation_is_decided_one_database_at_a_time() {
    let schema = two(
        &["wza", "wzb", "gadget", "gizmo-a", "item"],
        &["wzc", "gadgets"],
    );
    assert_eq!(answer(&schema, "wz", ANY), "dbb.wzc", "MN23");
    assert_eq!(answer(&schema, "wz", A), "none", "MN21");
    assert_eq!(
        answer(&schema, "gadg", ANY),
        "ambiguous: dba.gadget dbb.gadgets"
    );
    assert_eq!(
        answer(&schema, "gadget", ANY),
        "dba.gadget",
        "MN07: exact wins"
    );
    assert_eq!(answer(&schema, "g", ANY), "dbb.gadgets");
    assert_eq!(answer(&schema, "nothing", ANY), "none");
}

/// MB13, MN24 and the case that no step decides.
#[test]
fn a_catalog_name_is_the_table_of_dictdb() {
    let schema = two(&["t"], &["u"]);
    assert_eq!(answer(&schema, "_file", ANY), "dba._File");
    assert_eq!(answer(&schema, "_file", B), "dbb._File");
    assert_eq!(answer(&schema, "_sequen", B), "dbb._Sequence", "MN24");
    assert_eq!(answer(&schema, "_fil", B), "none", "MN24: two of them");
    assert_eq!(answer(&schema, "_sequen", ANY), "dba._Sequence");
    let file = fold_atom("_file");
    let [first, second] = [A, B].map(|scope| match schema.lookup_table(&file, scope).lookup {
        Lookup::One(id) => id,
        other => panic!("{other:?}"),
    });
    assert_ne!(first, second, "each database has the catalog");
    assert_eq!(second.database(), DatabaseId::new(1));
    assert_eq!(schema.database_of(second), DatabaseId::new(1));
    assert_eq!(
        schema.get_by_id(first).unwrap().name,
        schema.get_by_id(second).unwrap().name
    );
    assert_eq!(schema.qualified_key(second), &fold_atom("dbb._file"));
    assert_eq!(schema.tables_named(&file), [first]);
    assert!(schema.table_source(second).is_none());
}

#[test]
fn a_catalog_abbreviation_that_dictdb_does_not_give_is_not_decided() {
    // `dba`, the database of `DICTDB`, has a user table that the abbreviation
    // matches too, so only `dbb` gives the catalog table.
    let schema = two(&["_sequencing"], &["u"]);
    assert_eq!(
        answer(&schema, "_sequen", ANY),
        "not known (MetaschemaAbbreviation): dba._Sequence dba._sequencing"
    );
}

#[test]
fn a_database_without_files_may_hold_any_name() {
    let schema = load(&[("dba", &[("a.df", tables(&["t"]))]), ("dbb", &[])]);
    let lookup = |written: &str, scope| schema.lookup_table(&fold_atom(written), scope);
    assert!(lookup("t", ANY).no_file);
    assert!(lookup("zz", ANY).no_file);
    assert!(lookup("zz", B).no_file);
    assert!(!lookup("zz", A).no_file);
    assert!(!lookup("_file", ANY).no_file, "no user table has the name");
    assert!(schema.lookup_sequence(&fold_atom("s"), ANY).no_file);
    assert!(!schema.lookup_sequence(&fold_atom("s"), A).no_file);
    assert!(schema.lookup_runtime_table("zz").no_file);
    assert!(!schema.lookup_runtime_table("dba.zz").no_file);
    assert!(
        !two(&["t"], &["u"])
            .lookup_table(&fold_atom("zz"), ANY)
            .no_file
    );
}

/// MS01 and MS05.
#[test]
fn a_sequence_takes_no_abbreviation() {
    let schema = load(&[
        ("dba", &[("a.df", sequences(&["next-k", "only-a"]))]),
        ("dbb", &[("b.df", sequences(&["Next-K"]))]),
    ]);
    let lookup = |written: &str, scope| schema.lookup_sequence(&fold_atom(written), scope).lookup;
    let Lookup::Ambiguous { candidates, .. } = lookup("next-k", ANY) else {
        panic!("two databases have the sequence");
    };
    let names: Vec<&str> = candidates
        .iter()
        .map(|&id| schema.qualified_sequence_name(id))
        .collect();
    assert_eq!(names, ["dba.next-k", "dbb.Next-K"]);
    assert_eq!(lookup("next-k", B), Lookup::One(candidates[1]));
    assert_eq!(
        schema.qualified_sequence_key(candidates[1]),
        &fold_atom("dbb.next-k")
    );
    assert_eq!(
        schema.sequence_by_id(candidates[1]).unwrap().display_name,
        "Next-K"
    );
    assert!(matches!(lookup("only-a", ANY), Lookup::One(_)));
    assert_eq!(lookup("next", ANY), Lookup::None, "MS05");
}

/// MD01, MD03, MD05.
#[test]
fn a_name_built_at_run_time_is_the_first_database_that_holds_it() {
    let layout = layout(&[
        ("dba", &[("a.df", tables(&["shared", "item"]))]),
        ("dbb", &[("b.df", tables(&["shared", "only-b"]))]),
    ]);
    let aliases = [("dictdb".to_owned(), DatabaseId::new(1))];
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &aliases, &layout.fs);
    let runtime = |written: &str| text(&schema, &schema.lookup_runtime_table(written).lookup);
    assert_eq!(runtime("Shared"), "dba.shared");
    assert_eq!(runtime("only-b"), "dbb.only-b", "MD03");
    assert_eq!(runtime("dbb.shared"), "dbb.shared");
    assert_eq!(runtime("dictdb.shared"), "dbb.shared");
    assert_eq!(runtime("ite"), "none", "exact names only");
    assert_eq!(runtime("nowhere.shared"), "none");
    assert_eq!(runtime("_file"), "dba._File", "MD05: not that of DICTDB");
    let key = schema.lookup_runtime_table("dbb.shared").key;
    assert_eq!(key.scope, KeyScope::In(fold_atom("dbb")));
    assert_eq!(key.written, fold_atom("shared"));
    assert_eq!(key.kind, LookupKind::Runtime);
    assert_eq!(
        schema.lookup_runtime_table("shared").key.scope,
        KeyScope::Runtime
    );
}

#[test]
fn a_key_names_the_database_not_its_position() {
    let schema = two(&["t"], &["t"]);
    let key = schema.lookup_table(&fold_atom("t"), B).key;
    assert_eq!(key.scope, KeyScope::In(fold_atom("dbb")));
    assert_eq!(
        schema.lookup_table(&fold_atom("t"), ANY).key.scope,
        KeyScope::Any
    );
}

#[test]
fn a_word_may_name_a_table_of_any_database() {
    let schema = two(&["acct"], &["order-line"]);
    for word in ["acct", "ac", "order", "order-line", "_fil", "_File"] {
        assert!(schema.may_name_table(&fold_atom(word)), "{word}");
    }
    assert!(!schema.may_name_table(&fold_atom("zz")));
    assert!(schema.tables_named(&fold_atom("order")).is_empty());
}

#[test]
fn candidates_are_cut_and_the_answer_is_not() {
    let many: Vec<String> = (0..CANDIDATES_MAX + 4)
        .map(|i| format!("wz{i:02}"))
        .collect();
    let many: Vec<&str> = many.iter().map(String::as_str).collect();
    let schema = two(&many, &["wzz"]);
    assert_eq!(
        answer(&schema, "wz", ANY),
        "dbb.wzz",
        "one database gives one"
    );
    let (candidates, truncated) = schema.table_candidates(&fold_atom("wz"));
    assert_eq!(candidates.len(), CANDIDATES_MAX);
    assert!(truncated);
    let (candidates, truncated) = schema.table_candidates(&fold_atom("wzz"));
    assert_eq!(candidates.len(), 1);
    assert!(!truncated);

    let databases: Vec<(String, String)> = (0..CANDIDATES_MAX + 1)
        .map(|i| (format!("db{i:02}"), tables(&["acct"])))
        .collect();
    let files: Vec<[(&str, String); 1]> = databases
        .iter()
        .map(|(name, text)| [(name.as_str(), text.clone())])
        .collect();
    let given: Vec<(&str, &[(&str, String)])> = databases
        .iter()
        .zip(&files)
        .map(|((name, _), files)| (name.as_str(), files.as_slice()))
        .collect();
    let schema = load(&given);
    let Lookup::Ambiguous {
        candidates,
        truncated,
    } = schema.lookup_table(&fold_atom("acct"), ANY).lookup
    else {
        panic!("every database has the table");
    };
    assert_eq!(candidates.len(), CANDIDATES_MAX);
    assert!(truncated);
}

#[test]
fn the_table_cap_counts_every_database() {
    let many = |prefix: &str, count: usize| -> String {
        (0..count)
            .map(|i| format!("ADD TABLE \"{prefix}{i}\"\n\n"))
            .collect()
    };
    let layout = layout(&[
        ("dba", &[("a.df", many("a", 60_000))]),
        ("dbb", &[("b.df", many("b", 40_001))]),
    ]);
    let (schema, diagnostics) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    assert_eq!(schema.len(), oxabl_schema::LOAD_TABLE_CAP);
    let codes: Vec<&str> = diagnostics.iter().map(|d| d.code.0).collect();
    assert_eq!(codes, ["SCHEMA0031"]);
}

#[test]
fn a_file_of_two_databases_is_one_file_that_each_holds() {
    let shared = tables(&["acct"]) + "ADD FIELD \"k\" OF \"missing\" AS integer\n\n";
    let layout = layout(&[
        ("dba", &[("shared.df", shared.clone())]),
        ("dbb", &[("b.df", tables(&["u"])), ("shared.df", shared)]),
    ]);
    let (schema, diagnostics) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    assert_eq!(answer(&schema, "acct", ANY), "ambiguous: dba.acct dbb.acct");
    for &id in schema.tables_named(&fold_atom("acct")) {
        let (path, table) = schema.table_source(id).unwrap();
        assert_eq!(path, PathBuf::from("/schema/shared.df"));
        assert_eq!(table.source.file, FileId::new(1), "the global id");
    }
    let files: Vec<&[FileId]> = schema.databases().iter().map(|d| &d.files[..]).collect();
    assert_eq!(
        files,
        [&[FileId::new(1)][..], &[FileId::new(2), FileId::new(1)]]
    );
    assert_eq!(diagnostics.len(), 1, "said once: {diagnostics:?}");
}

#[test]
fn a_file_that_cannot_be_read_leaves_its_database_unknown() {
    let mut layout = layout(&[
        ("dba", &[("a.df", tables(&["t"]))]),
        ("dbb", &[("b.df", tables(&["u"]))]),
    ]);
    layout.databases[1].files[0].path = PathBuf::from("/schema/gone.df");
    let (schema, diagnostics) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    assert_eq!(diagnostics.len(), 1);
    assert_eq!(diagnostics[0].code.0, "SCHEMA0001");
    assert!(!schema.databases()[1].has_files);
    assert!(schema.lookup_table(&fold_atom("u"), B).no_file);
}

/// The records of a file move to the last database that holds it, so only a
/// file of two databases is copied, once.
#[test]
fn the_records_of_a_file_are_copied_for_a_second_database_only() {
    let copies = |label: &str, databases: &[(&str, &[(&str, String)])]| {
        let layout = layout(databases);
        events(label, test_tally::SCHEMA_RECORDS_COPIED, || {
            SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
        })
    };
    let own = [
        ("dba", &[("a.df", tables(&["t"]))][..]),
        ("dbb", &[("b.df", tables(&["u"]))][..]),
    ];
    assert_eq!(copies("own files", &own), 0);
    let shared = [
        ("dba", &[("shared.df", tables(&["t"]))][..]),
        ("dbb", &[("shared.df", tables(&["t"]))][..]),
    ];
    assert_eq!(copies("a shared file", &shared), 1);
}

#[test]
fn the_sequence_cap_counts_every_database() {
    let many = |prefix: &str, count: usize| -> String {
        (0..count)
            .map(|i| format!("ADD SEQUENCE \"{prefix}{i}\"\n\n"))
            .collect()
    };
    let layout = layout(&[
        ("dba", &[("a.df", many("a", 60_000))]),
        ("dbb", &[("b.df", many("b", 40_001))]),
    ]);
    let (schema, diagnostics) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    assert_eq!(schema.sequence_count(), oxabl_schema::LOAD_TABLE_CAP);
    let codes: Vec<&str> = diagnostics.iter().map(|d| d.code.0).collect();
    assert_eq!(codes, ["SCHEMA0031"]);
}

/// A sequence is found by its id, which tells two of one name apart.
#[test]
fn a_sequence_of_one_name_in_two_databases_has_its_own_source() {
    let layout = layout(&[
        ("dba", &[("a.df", sequences(&["s"]))]),
        ("dbb", &[("b.df", sequences(&["s"]))]),
    ]);
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &[], &layout.fs);
    let Lookup::Ambiguous { candidates, .. } = schema.lookup_sequence(&fold_atom("s"), ANY).lookup
    else {
        panic!("two sequences");
    };
    let paths: Vec<&std::path::Path> = candidates
        .iter()
        .map(|&id| schema.sequence_source_by_id(id).unwrap().0)
        .collect();
    assert_eq!(
        paths,
        [
            std::path::Path::new("/schema/a.df"),
            std::path::Path::new("/schema/b.df")
        ]
    );
}

/// As many databases as a schema takes come back from a cache.
#[test]
fn a_cached_load_of_every_database_is_a_hit() {
    let databases: Vec<DatabaseFiles> = (0..DATABASES_MAX)
        .map(|at| DatabaseFiles {
            name: format!("db{at}"),
            files: Vec::new(),
        })
        .collect();
    let fs = InMemoryFileSystem::new();
    let cache = Memory::default();
    let load = || SchemaLoader::load_databases_cached(&databases, &[], &fs, Some(&cache)).0;
    load();
    assert_eq!(load().databases().len(), DATABASES_MAX);
    assert_eq!(*cache.stored.lock().unwrap(), 1);
}

/// A cache adds the bytes of a layout to its key.
#[test]
fn the_key_bytes_of_a_layout_hold_all_of_it() {
    let database = |name: &str, files: &[u32]| DatabaseFiles {
        name: name.to_owned(),
        files: files
            .iter()
            .map(|&id| DatabaseFile {
                id: FileId::new(id),
                path: PathBuf::from(format!("/schema/{id}.df")),
            })
            .collect(),
    };
    let alias = |name: &str, database: u8| (name.to_owned(), DatabaseId::new(database));
    let base = [database("dba", &[1]), database("dbb", &[2])];
    let key = |databases: &[DatabaseFiles], aliases: &[(String, DatabaseId)]| {
        SchemaLayoutKey::new(databases, aliases)
    };
    assert!(
        SchemaLayoutKey::default().bytes().is_empty(),
        "one database"
    );
    let aliases = [alias("a", 0), alias("b", 1)];
    assert_eq!(
        key(&base, &aliases).bytes(),
        key(&base, &[alias("b", 1), alias("a", 0)]).bytes(),
        "the order in which aliases are declared is no part of a layout"
    );
    let layouts = [
        key(&base, &[]),
        key(&base, &aliases),
        key(&base, &[alias("a", 1), alias("b", 1)]),
        key(&base, &[alias("a", 0), alias("c", 1)]),
        key(&[database("dba", &[1]), database("dbc", &[2])], &[]),
        key(&[database("dba", &[1, 2]), database("dbb", &[])], &[]),
        key(&[database("dbb", &[2]), database("dba", &[1])], &[]),
    ];
    for (at, one) in layouts.iter().enumerate() {
        assert!(!one.bytes().is_empty());
        for other in &layouts[at + 1..] {
            assert_ne!(one.bytes(), other.bytes(), "{one:?} {other:?}");
        }
    }
    // The order in which the aliases are declared is no part of a layout.
    assert_eq!(
        key(&base, &aliases),
        key(&base, &[alias("b", 1), alias("a", 0)])
    );
}

#[derive(Default)]
struct Memory {
    entries: Mutex<HashMap<String, Vec<u8>>>,
    stored: Mutex<usize>,
}

impl SchemaCache for Memory {
    fn key(&self, files: &[SchemaSource<'_>], layout: &SchemaLayoutKey) -> String {
        let files: Vec<_> = files.iter().map(|f| (f.path, f.text)).collect();
        format!("{files:?}{:?}", layout.bytes())
    }

    fn fetch(&self, key: &str) -> Option<Vec<u8>> {
        self.entries.lock().unwrap().get(key).cloned()
    }

    fn store(&self, key: &str, entry: &[u8]) {
        *self.stored.lock().unwrap() += 1;
        self.entries
            .lock()
            .unwrap()
            .insert(key.to_owned(), entry.to_vec());
    }
}

fn hash(schema: &Schema) -> u64 {
    use std::hash::Hasher;
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    schema.hash_content(&mut hasher);
    hasher.finish()
}

#[test]
fn a_cached_load_gives_the_schema_back_and_a_new_layout_misses() {
    let a = tables(&["acct"]) + &sequences(&["s"]);
    let b = tables(&["acct", "u"]) + &sequences(&["s"]);
    let mut layout = layout(&[("dba", &[("a.df", a)]), ("dbb", &[("b.df", b)])]);
    let cache = Memory::default();
    let aliases = [("old".to_owned(), DatabaseId::new(1))];
    let load = |databases: &[DatabaseFiles], aliases: &[(String, DatabaseId)], fs| {
        SchemaLoader::load_databases_cached(databases, aliases, fs, Some(&cache))
    };
    let stored = || *cache.stored.lock().unwrap();

    let (first, _) = load(&layout.databases, &aliases, &layout.fs);
    let (again, _) = load(&layout.databases, &aliases, &layout.fs);
    assert_eq!(stored(), 1, "the second load is a hit");
    assert_eq!(hash(&again), hash(&first));
    assert_eq!(answer(&again, "acct", ANY), "ambiguous: dba.acct dbb.acct");
    assert_eq!(answer(&again, "_file", B), "dbb._File");
    assert_eq!(
        again.database_named(&fold_atom("old")),
        Some(DatabaseId::new(1))
    );
    assert_eq!(again.databases(), first.databases());
    let Lookup::Ambiguous { candidates, .. } = again.lookup_sequence(&fold_atom("s"), ANY).lookup
    else {
        panic!("two sequences");
    };
    assert_eq!(again.qualified_sequence_name(candidates[1]), "dbb.s");

    load(&layout.databases, &[], &layout.fs);
    assert_eq!(stored(), 2, "another alias");
    layout.databases.push(DatabaseFiles {
        name: "dbc".to_owned(),
        files: Vec::new(),
    });
    load(&layout.databases, &[], &layout.fs);
    assert_eq!(stored(), 3, "a database with no file");
    layout.databases.swap(0, 1);
    let (swapped, _) = load(&layout.databases, &[], &layout.fs);
    assert_eq!(stored(), 4, "another connection order");
    assert_eq!(answer(&swapped, "u", ANY), "dbb.u");
}

// A hit and a miss give the same schema, so the count of stores tells them
// apart.
#[test]
fn an_entry_of_version_2_is_a_miss() {
    let layout = layout(&[
        ("dba", &[("a.df", tables(&["t"]))]),
        ("dbb", &[("b.df", tables(&["u"]))]),
    ]);
    let cache = Memory::default();
    let load =
        || SchemaLoader::load_databases_cached(&layout.databases, &[], &layout.fs, Some(&cache)).0;
    load();
    for entry in cache.entries.lock().unwrap().values_mut() {
        entry[8..12].copy_from_slice(&2u32.to_le_bytes());
    }
    load();
    assert_eq!(*cache.stored.lock().unwrap(), 2);
}

/// An entry of another layout under the same key is not taken.
#[test]
fn an_entry_of_another_layout_is_not_used() {
    struct OneKey(Memory);
    impl SchemaCache for OneKey {
        fn key(&self, _: &[SchemaSource<'_>], _: &SchemaLayoutKey) -> String {
            "one".to_owned()
        }
        fn fetch(&self, key: &str) -> Option<Vec<u8>> {
            self.0.fetch(key)
        }
        fn store(&self, key: &str, entry: &[u8]) {
            self.0.store(key, entry);
        }
    }
    let layout = layout(&[
        ("dba", &[("a.df", tables(&["t"]))]),
        ("dbb", &[("b.df", tables(&["u"]))]),
    ]);
    let cache = OneKey(Memory::default());
    let load = |aliases: &[(String, DatabaseId)]| {
        SchemaLoader::load_databases_cached(&layout.databases, aliases, &layout.fs, Some(&cache)).0
    };
    load(&[]);
    let aliases = [("old".to_owned(), DatabaseId::FIRST)];
    assert!(load(&aliases).database_named(&fold_atom("old")).is_some());
    let paths = [layout.databases[0].files[0].path.clone()];
    let (single, _) = SchemaLoader::load_files_cached(&paths, &layout.fs, Some(&cache));
    assert!(!single.is_multi());
}

/// The same files split between the databases in another way, and a file under
/// another path, are other layouts.
#[test]
fn an_entry_of_other_files_is_not_used() {
    struct OneKey(Memory);
    impl SchemaCache for OneKey {
        fn key(&self, _: &[SchemaSource<'_>], _: &SchemaLayoutKey) -> String {
            "one".to_owned()
        }
        fn fetch(&self, key: &str) -> Option<Vec<u8>> {
            self.0.fetch(key)
        }
        fn store(&self, key: &str, entry: &[u8]) {
            self.0.store(key, entry);
        }
    }
    let cache = OneKey(Memory::default());
    let load = |layout: &Layouted| {
        SchemaLoader::load_databases_cached(&layout.databases, &[], &layout.fs, Some(&cache)).0
    };
    let (t, u, v) = (tables(&["t"]), tables(&["u"]), tables(&["v"]));
    load(&layout(&[
        ("dba", &[("a.df", t.clone()), ("b.df", u.clone())]),
        ("dbb", &[("c.df", v.clone())]),
    ]));
    let split = load(&layout(&[
        ("dba", &[("a.df", t.clone())]),
        ("dbb", &[("b.df", u.clone()), ("c.df", v.clone())]),
    ]));
    assert_eq!(answer(&split, "u", ANY), "dbb.u");
    let renamed = load(&layout(&[
        ("dba", &[("a.df", t)]),
        ("dbb", &[("b.df", u), ("d.df", v)]),
    ]));
    let id = renamed.tables_named(&fold_atom("v"))[0];
    let (path, _) = renamed.table_source(id).unwrap();
    assert_eq!(path, PathBuf::from("/schema/d.df"));
}

#[test]
fn a_schema_of_one_database_has_the_names_of_today() {
    let layout = layout(&[("x", &[("a.df", tables(&["Acct"]) + &sequences(&["S"]))])]);
    let paths = [layout.databases[0].files[0].path.clone()];
    let (schema, _) = SchemaLoader::load_files(&paths, &layout.fs);
    assert!(!schema.is_multi());
    assert_eq!(schema.databases().len(), 1);
    assert_eq!(schema.databases()[0].name, None);
    assert_eq!(schema.databases()[0].files, [FileId::new(1)]);
    assert_eq!(schema.database_named(&fold_atom("x")), None);
    let id = schema.resolve_table(&fold_atom("ac")).unwrap();
    assert_eq!(schema.qualified_name(id), "Acct");
    assert_eq!(schema.qualified_key(id), &fold_atom("acct"));
    assert_eq!(answer(&schema, "ac", ANY), "Acct");
    assert_eq!(answer(&schema, "ac", A), "Acct");
    assert_eq!(answer(&schema, "ac", B), "none");
    assert_eq!(schema.tables_named(&fold_atom("acct")), [id]);
    assert!(schema.tables_named(&fold_atom("ac")).is_empty());
    let catalog = schema.tables_named(&fold_atom("_file"))[0];
    assert_eq!(Some(catalog), schema.table_id(&fold_atom("_file")));
    assert_eq!(schema.qualified_name(catalog), "_File");
    let Lookup::One(sequence) = schema.lookup_sequence(&fold_atom("s"), ANY).lookup else {
        panic!("one sequence");
    };
    assert_eq!(schema.qualified_sequence_name(sequence), "S");
    let runtime = |written: &str| schema.lookup_runtime_table(written).lookup;
    assert_eq!(runtime("Acct"), Lookup::One(id));
    assert_eq!(runtime("ac"), Lookup::None);
}

#[test]
fn a_lookup_of_one_database_allocates_nothing_and_scans_nothing() {
    let names: Vec<String> = (0..4096).map(|i| format!("table-number-{i:05}")).collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let layout = layout(&[("x", &[("a.df", tables(&names))])]);
    let paths = [layout.databases[0].files[0].path.clone()];
    let (schema, _) = SchemaLoader::load_files(&paths, &layout.fs);
    let exact = fold_atom("table-number-00700");
    let short = fold_atom("table-number-0300");
    let missing = fold_atom("zz-no-such-table-name");
    let id = schema.table_id(&exact).unwrap();
    // The first lookup of a process makes the catalog and the list of its ids.
    // Another schema makes them, so a thing that this one makes late counts.
    let (other, _) = SchemaLoader::load_files(&paths, &layout.fs);
    other.may_name_table(&missing);
    other.tables_named(&missing);
    let work = || {
        for name in [&exact, &short, &missing] {
            std::hint::black_box(schema.table_id(name));
            std::hint::black_box(schema.resolve_table(name));
            std::hint::black_box(schema.lookup_table(name, ANY));
            std::hint::black_box(schema.tables_named(name));
            std::hint::black_box(schema.may_name_table(name));
        }
        std::hint::black_box(schema.qualified_name(id));
        std::hint::black_box(schema.qualified_key(id));
    };
    assert_eq!(allocations(work), 0);
    // Each of the 12 prefix searches is a binary search of 4096 names and at
    // most three more reads.
    let reads = name_reads("single", work);
    assert!(reads > 0 && reads <= 12 * (13 + 3), "{reads} names read");
}

#[test]
fn a_lookup_of_two_databases_allocates_nothing_and_scans_nothing() {
    let names: Vec<String> = (0..4096).map(|i| format!("table-number-{i:05}")).collect();
    let names: Vec<&str> = names.iter().map(String::as_str).collect();
    let schema = two(&names, &names);
    let exact = fold_atom("table-number-00700");
    let short = fold_atom("table-number-0300");
    schema.may_name_table(&fold_atom("zz"));
    let work = || {
        for name in [&exact, &short] {
            std::hint::black_box(schema.lookup_table(name, ANY));
            std::hint::black_box(schema.lookup_table(name, B));
            std::hint::black_box(schema.tables_named(name));
            std::hint::black_box(schema.may_name_table(name));
        }
    };
    assert_eq!(allocations(work), 0);
    let reads = name_reads("two", work);
    assert!(reads > 0 && reads <= 10 * (13 + 3), "{reads} names read");
}

/// The files of a folder by the database that each stem names, without case, in
/// the order of the folded names.
#[test]
fn files_are_grouped_by_the_database_that_their_stem_names() {
    let files = |names: &[&str]| names.iter().map(PathBuf::from).collect::<Vec<_>>();
    assert_eq!(
        df_files_by_database(files(&["a/Sports.df", "a/audit.df", "b/sports.df"])),
        [
            ("audit".to_owned(), files(&["a/audit.df"])),
            ("Sports".to_owned(), files(&["a/Sports.df", "b/sports.df"])),
        ]
    );
}

/// A rename hint is a problem when no database that both layouts have holds it.
#[test]
fn a_hint_that_one_database_applies_is_no_problem() {
    let one = |name: &str, table: &str| {
        let layout = layout(&[("x", &[("a.df", tables(&[table]))])]);
        let paths = [layout.databases[0].files[0].path.clone()];
        (
            name.to_owned(),
            SchemaLoader::load_files(&paths, &layout.fs).0,
        )
    };
    let (hints, problems) = read_rename_hints("T,a,b\nT,c,d\nT,no,such\n");
    assert_eq!(problems, [] as [String; 0]);
    let old = [one("dba", "c"), one("dbb", "a")];
    // `dbn` is new, so the hints are not read for it.
    let new = [one("dbn", "n"), one("dba", "d"), one("dbb", "b")];
    let diffs = diff_databases_with_hints(&old, &new, &hints);
    let problems = database_hint_problems(&diffs);
    assert_eq!(problems.len(), 1, "{problems:?}");
    assert!(problems[0].starts_with("line 3: "), "{problems:?}");
    // With no database on both sides there is none to say it of.
    let added = diff_databases_with_hints(&[], &new, &hints);
    assert_eq!(database_hint_problems(&added), [] as [String; 0]);
}

#[test]
fn a_catalog_name_and_its_candidates_are_those_of_dictdb() {
    let layout = layout(&[
        ("dba", &[("a.df", tables(&["t"]))]),
        ("dbb", &[("b.df", tables(&["u"]))]),
    ]);
    let aliases = [("dictdb".to_owned(), DatabaseId::new(1))];
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &aliases, &layout.fs);
    let (exact, truncated) = schema.table_candidates(&fold_atom("_file"));
    let names: Vec<&str> = exact.iter().map(|&id| name(&schema, id)).collect();
    assert_eq!(names.first(), Some(&"dbb._File"), "{names:?}");
    assert!(!truncated);
    // The catalog alone has more names that start so than the list holds.
    let (all, truncated) = schema.table_candidates(&fold_atom("_"));
    assert_eq!(all.len(), CANDIDATES_MAX);
    assert!(truncated);
}

#[test]
fn the_candidates_of_an_undecided_catalog_abbreviation_are_cut() {
    // The catalog table is one candidate beside the tables of `dba`.
    for (user_tables, cut) in [(CANDIDATES_MAX - 1, false), (CANDIDATES_MAX, true)] {
        let many: Vec<String> = (0..user_tables)
            .map(|i| format!("_sequence-{i:02}"))
            .collect();
        let many: Vec<&str> = many.iter().map(String::as_str).collect();
        let schema = two(&many, &["u"]);
        let lookup = schema.lookup_table(&fold_atom("_sequen"), ANY).lookup;
        let Lookup::NotKnown {
            candidates,
            truncated,
            reason: NotKnownReason::MetaschemaAbbreviation,
        } = lookup
        else {
            panic!("{lookup:?}");
        };
        assert_eq!(candidates.len(), CANDIDATES_MAX);
        assert_eq!(truncated, cut, "{user_tables} user tables");
    }
}

#[test]
fn a_prefix_of_several_tables_of_a_database_abbreviates_many() {
    let schema = two(&["order", "order-line", "item"], &["ledger"]);
    let many = |written: &str, database: u8| {
        schema.abbreviates_many(&fold_atom(written), DatabaseId::new(database))
    };
    assert!(many("ord", 0));
    assert!(!many("order", 0), "the name of one");
    assert!(!many("order-l", 0), "one table");
    assert!(!many("ite", 0));
    assert!(!many("ord", 1), "of the other database");
    assert!(!many("zz", 0));
    // The catalog tables count in each database.
    assert!(many("_fi", 1));
    assert!(!many("_file", 1));
}

#[test]
fn a_database_is_declared_by_its_name_and_its_aliases() {
    let layout = layout(&[("Ledger", &[("a.df", tables(&["t"]))]), ("audit", &[])]);
    let second = DatabaseId::new(1);
    let aliases = [
        ("old".to_owned(), second),
        ("main".to_owned(), DatabaseId::FIRST),
    ];
    let (schema, _) = SchemaLoader::load_databases(&layout.databases, &aliases, &layout.fs);
    let declared = |database| schema.declared_names(database).collect::<Vec<_>>();
    assert_eq!(declared(DatabaseId::FIRST), ["Ledger", "main"]);
    assert_eq!(declared(second), ["audit", "old"]);
    assert!(schema.a_database_has_no_file());
    assert!(!two(&["t"], &["u"]).a_database_has_no_file());

    let via = |written: &str, database| schema.lookup_via(&fold_atom(written), database);
    assert_eq!(via("ledger", DatabaseId::FIRST), None);
    assert_eq!(via("dictdb", DatabaseId::FIRST), Some(LookupVia::DictDb));
    assert_eq!(via("main", DatabaseId::FIRST), Some(LookupVia::Alias));
    assert_eq!(via("audit", second), None);
    assert_eq!(via("old", second), Some(LookupVia::Alias));
}

#[test]
fn a_schema_with_rows_has_a_revision() {
    let none = Schema::empty().revision();
    assert_ne!(two(&["t"], &["u"]).revision(), none);
    let empty = load(&[("dba", &[]), ("dbb", &[])]);
    assert_eq!(empty.revision(), none);
}

/// The tables and sequences that `names` reach, as output writes them, sorted.
fn objects(schema: &Schema, names: &[&str]) -> Vec<String> {
    let mut all = Vec::new();
    for written in names {
        for &id in schema.tables_named(&fold_atom(written)) {
            all.push(format!("table {}", schema.qualified_name(id)));
        }
        let ids = match schema.lookup_sequence(&fold_atom(written), ANY).lookup {
            Lookup::One(id) => vec![id],
            Lookup::Ambiguous { candidates, .. } => candidates.to_vec(),
            _ => Vec::new(),
        };
        for id in ids {
            all.push(format!("sequence {}", schema.qualified_sequence_name(id)));
        }
    }
    all.sort();
    all
}

#[test]
fn a_schema_with_new_names_adds_only_those_that_no_database_holds() {
    let text = tables(&["t"]) + &sequences(&["s"]);
    let schema = load(&[("dba", &[("a.df", text)]), ("dbb", &[])]);
    let new_tables = [
        "dba.new",
        "dba.NEW",
        "dba.t",
        "dbb.t",
        "nowhere.x",
        "plain",
        "dba.",
    ];
    let new_sequences = ["dba.s", "dbb.s", "dbb.S", "dba.n", "nowhere.s", "dba."];
    let with = schema.with_names(&new_tables, &new_sequences);
    assert_eq!(
        objects(&with, &["t", "new", "s", "n", "x", "plain"]),
        [
            "sequence dba.n",
            "sequence dba.s",
            "sequence dbb.s",
            "table dba.new",
            "table dba.t",
            "table dbb.t",
        ]
    );
    assert_eq!(with.len(), 3);
    assert_eq!(with.sequence_count(), 3);
    assert!(!with.a_database_has_no_file(), "a database gains a file");
    assert_ne!(with.revision(), schema.revision());
    assert_eq!(schema.len(), 1, "a copy");
}

#[test]
fn a_schema_with_a_table_named_again_or_without_names() {
    let first = tables(&["t", "u"]) + &sequences(&["s", "r"]);
    let second = tables(&["t"]) + &sequences(&["s"]);
    let schema = load(&[("dba", &[("a.df", first)]), ("dbb", &[("b.df", second)])]);
    let id = schema.tables_named(&fold_atom("t"))[0];
    let renamed = schema.with_table_names(&[id], "V").unwrap();
    assert_eq!(renamed.qualified_name(id), "dba.V");
    assert_eq!(renamed.tables_named(&fold_atom("v")), [id]);
    assert_eq!(
        objects(&renamed, &["t", "v"]),
        ["table dba.V", "table dbb.t"]
    );
    assert_ne!(renamed.revision(), schema.revision());
    assert!(schema.with_table_names(&[id], "u").is_none(), "held");

    let without = schema.without_names(&["DBA.T", "nowhere.u"], &["dbb.s", "dba.r"]);
    assert_eq!(
        objects(&without, &["t", "u", "s", "r"]),
        ["sequence dba.s", "table dba.u", "table dbb.t"]
    );
    assert_ne!(without.revision(), schema.revision());
}

/// With one database a name built at run time takes no qualifier.
#[test]
fn a_run_time_name_of_one_database_is_read_whole() {
    let layout = layout(&[("x", &[("a.df", tables(&["t"]))])]);
    let paths = [layout.databases[0].files[0].path.clone()];
    let (schema, _) = SchemaLoader::load_files(&paths, &layout.fs);
    let answer = schema.lookup_runtime_table("x.t");
    assert_eq!(answer.lookup, Lookup::None);
    assert_eq!(answer.key.written, fold_atom("x.t"));
}

#[test]
fn a_run_time_name_that_is_not_held_may_be_of_a_database_with_no_file() {
    let all = two(&["t"], &["u"]);
    assert!(!all.lookup_runtime_table("zz").no_file);
    let one = load(&[("dba", &[("a.df", tables(&["t"]))]), ("dbb", &[])]);
    assert!(one.lookup_runtime_table("zz").no_file);
    assert!(!one.lookup_runtime_table("_file").no_file);
}

#[test]
fn layouts_are_compared_database_by_database() {
    let schema = |text: String| {
        let layout = layout(&[("x", &[("a.df", text)])]);
        let paths = [layout.databases[0].files[0].path.clone()];
        SchemaLoader::load_files(&paths, &layout.fs).0
    };
    let old = [
        ("dba".to_owned(), schema(tables(&["kept", "gone"]))),
        ("dbx".to_owned(), schema(tables(&["x"]))),
    ];
    let new = [
        ("DBA".to_owned(), schema(tables(&["kept"]))),
        (
            "dbn".to_owned(),
            schema(tables(&["n"]) + &sequences(&["s"])),
        ),
    ];
    let diffs = diff_databases(&old, &new);
    let shape: Vec<(&str, bool, bool, usize, usize)> = diffs
        .iter()
        .map(|d| {
            (
                d.name.as_str(),
                d.in_old,
                d.in_new,
                d.diff.tables.len(),
                d.diff.sequences.len(),
            )
        })
        .collect();
    assert_eq!(
        shape,
        [
            ("DBA", true, true, 1, 0),
            ("dbn", false, true, 1, 1),
            ("dbx", true, false, 1, 0),
        ]
    );
}
