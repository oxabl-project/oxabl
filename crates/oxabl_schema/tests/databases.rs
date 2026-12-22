//! A schema of two or more databases: names, ids, lookups, the joined load, its
//! cache entry and the diff (`docs/design/multi-database.md`, "The model").

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::Mutex;

use oxabl_common::{FileId, test_tally};
use oxabl_schema::{
    CANDIDATES_MAX, DatabaseFile, DatabaseFiles, DatabaseId, DatabaseScope, KeyScope, Lookup,
    LookupKind, Schema, SchemaCache, SchemaLayoutKey, SchemaLoader, SchemaSource, TableId,
    diff_databases, fold_atom,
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
    test_tally::within(|| label.to_owned(), work);
    test_tally::counts()
        .expect("the test build has the counts")
        .into_iter()
        .filter(|(at, event, _)| at == label && *event == test_tally::SCHEMA_NAME_READ)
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
    // The catalog is parsed at its first use.
    schema.may_name_table(&missing);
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
