//! What a temp-table takes from the table of its `LIKE` clause: the rules at
//! the top of `src/like.rs`, over a program and a `.df` text.

use std::path::PathBuf;

use oxabl_ast::StatementKind;
use oxabl_parser::try_parse;
use oxabl_schema::{EffectiveTable, SchemaLoader};
use oxabl_workspace::InMemoryFileSystem;

/// The table `src`. Its primary index is not the first one.
const DF: &str = r#"ADD TABLE "src"

ADD FIELD "K" OF "src" AS integer

ADD FIELD "Name" OF "src" AS character

ADD INDEX "byname" ON "src"
  INDEX-FIELD "Name" DESCENDING
  INDEX-FIELD "K" ASCENDING

ADD INDEX "byk" ON "src"
  UNIQUE
  PRIMARY
  INDEX-FIELD "K" ASCENDING

ADD INDEX "both" ON "src"
  INDEX-FIELD "K" ASCENDING
  INDEX-FIELD "Name" ASCENDING

"#;

fn source() -> EffectiveTable {
    let path = PathBuf::from("/schema/src.df");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(path.clone(), DF.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    EffectiveTable::from_schema(schema.table("src").expect("the table"))
}

/// Each index as `name[*] field[-] ...`: `*` marks the primary index and `-` a
/// field that sorts descending.
fn shown(table: &EffectiveTable) -> Vec<String> {
    let index = |index: &oxabl_schema::EffectiveIndex| {
        let mut text = index.name.clone();
        text.push_str(if index.primary { "*" } else { "" });
        assert_eq!(index.fields.len(), index.descending.len());
        for (field, descending) in index.fields.iter().zip(&index.descending) {
            text.push_str(&format!(" {field}{}", if *descending { "-" } else { "" }));
        }
        text
    };
    table.indexes.iter().map(index).collect()
}

/// The table of `DEFINE TEMP-TABLE tt <options>.`; with a `LIKE`, `src` is the
/// source.
fn declared(options: &str) -> EffectiveTable {
    let text = format!("DEFINE TEMP-TABLE tt NO-UNDO {options}.");
    let program = try_parse(&text).expect("no panic");
    assert!(program.errors.is_empty(), "{text}: {:?}", program.errors);
    let statement = program.top_level().next().expect("a statement");
    let StatementKind::DefineTempTable(table) = &statement.kind else {
        panic!("{text}: {statement:?}");
    };
    let names = &program.pools.names;
    EffectiveTable::declare(
        table.like_table.is_some().then(source),
        &table.use_indexes,
        table.fields.iter().map(|field| names.get(field.name.name)),
        &table.indexes,
        names,
    )
}

#[test]
fn like_alone_takes_every_field_and_index() {
    let table = declared("LIKE src FIELD extra AS INTEGER");

    assert_eq!(table.fields, ["K", "Name", "extra"]);
    assert_eq!(
        shown(&table),
        ["byname Name- K", "byk* K", "both K Name"],
        "in the order of the source"
    );
}

#[test]
fn an_own_index_takes_the_place_of_every_index_of_the_source() {
    let table = declared("LIKE src INDEX own Name");

    assert_eq!(table.fields, ["K", "Name"]);
    assert_eq!(shown(&table), ["own* Name"]);
}

#[test]
fn use_index_takes_the_named_indexes_in_the_order_of_the_source() {
    for (options, expected) in [
        ("USE-INDEX BYK", &["byk* K"][..]),
        // The primary index of the source stays primary when it is taken.
        (
            "USE-INDEX both USE-INDEX byk",
            &["byk* K", "both K Name"][..],
        ),
        // Without it, the first index is.
        (
            "USE-INDEX both USE-INDEX byname",
            &["byname* Name- K", "both K Name"][..],
        ),
        (
            "USE-INDEX byk USE-INDEX both AS PRIMARY",
            &["byk K", "both* K Name"][..],
        ),
        ("USE-INDEX byk INDEX own Name", &["byk* K", "own Name"][..]),
        (
            "USE-INDEX byk INDEX own IS PRIMARY Name",
            &["byk K", "own* Name"][..],
        ),
    ] {
        let table = declared(&format!("LIKE src {options}"));
        assert_eq!(shown(&table), expected, "{options}");
        assert_eq!(table.fields, ["K", "Name"], "{options}");
    }
}

#[test]
fn a_field_with_no_direction_takes_the_one_of_the_field_before_it() {
    let table = declared(
        "FIELD a AS INTEGER FIELD b AS INTEGER FIELD c AS INTEGER \
         INDEX one a DESCENDING b INDEX two a b DESCENDING c ASCENDING",
    );

    assert_eq!(shown(&table), ["one* a- b-", "two a b- c"]);
}
