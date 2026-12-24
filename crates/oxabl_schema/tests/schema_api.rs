//! The small public pieces of `Schema`: ids, sources, the metaschema switch and
//! the content hash. All inputs are synthetic.

use std::hash::{DefaultHasher, Hasher};
use std::path::{Path, PathBuf};

use oxabl_common::FileId;
use oxabl_schema::{
    DatabaseFile, DatabaseFiles, Schema, SchemaLoader, TableId, fold_atom, metaschema,
};
use oxabl_workspace::InMemoryFileSystem;

fn load(files: &[(&str, &str)]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let mut paths = Vec::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), (*text).to_string());
        paths.push(PathBuf::from(*path));
    }
    let (schema, diagnostics) = SchemaLoader::load_files(&paths, &fs);
    assert_eq!(diagnostics, []);
    schema
}

fn content_hash(schema: &Schema) -> u64 {
    let mut hasher = DefaultHasher::new();
    schema.hash_content(&mut hasher);
    hasher.finish()
}

#[test]
fn a_table_id_gives_back_its_number() {
    assert_eq!(TableId::new(0).raw(), 0);
    assert_eq!(TableId::new(7).raw(), 7);
    assert_eq!(TableId::new(123_456).raw(), 123_456);
}

#[test]
fn a_loaded_schema_has_the_metaschema_on() {
    assert!(load(&[("/a.df", "ADD TABLE \"t\"\n")]).metaschema_enabled());
    assert!(!Schema::empty().metaschema_enabled());
    let mut schema = Schema::empty();
    schema.enable_metaschema();
    assert!(schema.metaschema_enabled());
}

#[test]
fn a_load_without_the_metaschema_does_not_see_its_tables() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), "ADD TABLE \"t\"\n");
    let paths = [PathBuf::from("/a.df")];
    let (plain, diagnostics) = SchemaLoader::load_files_without_metaschema(&paths, &fs);
    assert_eq!(diagnostics, []);
    assert!(!plain.metaschema_enabled());
    assert!(plain.table("t").is_some());
    assert!(plain.table("_file").is_none());
    let (with, _) = SchemaLoader::load_files(&paths, &fs);
    assert!(with.table("_file").is_some());
}

#[test]
fn the_metaschema_resolves_on_request_even_when_it_is_off() {
    let schema = Schema::empty();
    assert!(schema.table("_file").is_none());
    let id = schema
        .resolve_table_with_metaschema(&fold_atom("_file"))
        .expect("the dictionary table");
    let table = schema.get_by_id(id).expect("a table");
    assert_eq!(table.name, fold_atom("_file"));
    assert!(table.fields.len() > 3);
    assert_eq!(
        metaschema().table("_file").map(|t| t.name.clone()),
        Some(table.name.clone())
    );
    assert_eq!(
        schema.resolve_table_with_metaschema(&fold_atom("no_such_table_anywhere")),
        None
    );
}

#[test]
fn the_own_table_wins_over_a_metaschema_table_of_the_same_name() {
    let schema = load(&[(
        "/a.df",
        "ADD TABLE \"_file\"\nADD FIELD \"mine\" OF \"_file\" AS integer\n",
    )]);
    let id = schema
        .resolve_table_with_metaschema(&fold_atom("_file"))
        .expect("a table");
    let table = schema.get_by_id(id).expect("a table");
    assert!(table.field("mine").is_some());
}

#[test]
fn a_table_knows_the_file_that_declares_it() {
    let schema = load(&[
        ("/one.df", "ADD TABLE \"a\"\n"),
        ("/two.df", "ADD TABLE \"b\"\n"),
    ]);
    for (name, path) in [("a", "/one.df"), ("b", "/two.df")] {
        let id = schema.table_id(&fold_atom(name)).expect("a table");
        let (file, table) = schema.table_source(id).expect("a source");
        assert_eq!(file, Path::new(path));
        assert_eq!(table.display_name, name);
    }
}

#[test]
fn a_metaschema_table_and_an_unknown_id_have_no_source() {
    let schema = load(&[("/one.df", "ADD TABLE \"a\"\n")]);
    let builtin = schema.table_id(&fold_atom("_file")).expect("a table");
    assert!(schema.table_source(builtin).is_none());
    assert!(schema.table_source(TableId::new(99)).is_none());
    assert!(Schema::empty().table_source(TableId::new(0)).is_none());
}

#[test]
fn the_content_hash_follows_the_tables_the_sequences_the_files_and_the_switch() {
    let base = load(&[("/a.df", "ADD TABLE \"t\"\n")]);
    assert_eq!(
        content_hash(&base),
        content_hash(&load(&[("/a.df", "ADD TABLE \"t\"\n")]))
    );
    let others = [
        load(&[("/a.df", "ADD TABLE \"u\"\n")]),
        load(&[("/a.df", "ADD TABLE \"t\"\nADD SEQUENCE \"s\"\n")]),
        load(&[("/b.df", "ADD TABLE \"t\"\n")]),
        Schema::empty(),
    ];
    for other in &others {
        assert_ne!(content_hash(&base), content_hash(other));
    }
    let mut on = Schema::empty();
    on.enable_metaschema();
    assert_ne!(content_hash(&on), content_hash(&Schema::empty()));
}

#[test]
fn a_database_is_named_by_its_df_files_or_by_dictdb() {
    let schema = load(&[
        ("/db/sports.df", "ADD TABLE \"a\"\n"),
        ("/db/extra.df", "ADD TABLE \"b\"\n"),
    ]);
    for name in ["sports", "SPORTS", "extra", "dictdb", "DictDB"] {
        assert!(schema.names_database(name), "{name}");
    }
    assert!(!schema.names_database("other"));
    assert!(!Schema::empty().names_database("sports"));
}

#[test]
fn stated_database_names_replace_the_names_of_the_files() {
    let mut schema = load(&[("/db/sports.df", "ADD TABLE \"a\"\n")]);
    schema.state_databases(&["live".to_string(), "audit".to_string()]);
    for name in ["live", "AUDIT", "dictdb"] {
        assert!(schema.names_database(name), "{name}");
    }
    assert!(!schema.names_database("sports"));
}

#[test]
fn a_sequence_knows_the_file_that_declares_it() {
    let schema = load(&[
        ("/one.df", "ADD SEQUENCE \"first\"\n"),
        ("/two.df", "ADD SEQUENCE \"second\"\n"),
    ]);
    for (name, path) in [("first", "/one.df"), ("second", "/two.df")] {
        let (file, sequence) = schema.sequence_source(&fold_atom(name)).expect("a source");
        assert_eq!(file, Path::new(path));
        assert_eq!(sequence.display_name, name);
    }
    assert!(schema.sequence_source(&fold_atom("third")).is_none());
}

/// A schema lives for the whole run, so a vector that grew while the files
/// were read must not keep its spare capacity.
#[test]
fn a_loaded_schema_keeps_no_spare_capacity() {
    let mut first = String::from("ADD TABLE \"t\"\n\n");
    for n in 0..5 {
        first.push_str(&format!(
            "ADD FIELD \"f{n}\" OF \"t\" AS integer\n  LENGTH 1\n\n"
        ));
    }
    for n in 0..5 {
        first.push_str(&format!(
            "ADD INDEX \"i{n}\" ON \"t\"\n  INDEX-FIELD \"f{n}\" ASCENDING\n\n"
        ));
    }
    let second = "ADD FIELD \"late\" OF \"t\" AS integer\n\n\
                  ADD INDEX \"late\" ON \"t\"\n  INDEX-FIELD \"late\" ASCENDING\n\n";
    let one = load(&[("/a.df", &first), ("/b.df", second)]);
    let databases =
        [("first", 1, "/a.df"), ("second", 2, "/b.df")].map(|(name, id, path)| DatabaseFiles {
            name: name.to_string(),
            files: vec![DatabaseFile {
                id: FileId::new(id),
                path: PathBuf::from(path),
            }],
        });
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), first.clone());
    fs.insert(PathBuf::from("/b.df"), first.clone());
    let (two, _) = SchemaLoader::load_databases(&databases, &[], &fs);
    for schema in [&one, &two] {
        for (_, table) in schema.tables() {
            assert_eq!(table.fields.capacity(), table.fields.len(), "fields");
            assert_eq!(table.indexes.capacity(), table.indexes.len(), "indexes");
            for index in &table.indexes {
                assert_eq!(index.fields.capacity(), index.fields.len(), "index fields");
            }
            for field in &table.fields {
                assert_eq!(field.extras.capacity(), field.extras.len(), "extras");
            }
        }
    }
    assert_eq!(one.tables().count() + two.tables().count(), 3);
}
