//! The effects of a source over a schema of two or more databases
//! (`docs/design/multi-database.md`): each table is named with its database and
//! keeps its own indexes.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_effects::summary::Node;
use oxabl_effects::{Access, Detail, Effect, EffectOptions, FileEffects, JoinKind, Op, RowidKey};
use oxabl_index::calls::FileCalls;
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader, Spelling};
use oxabl_scope::{ScopeOptions, Table};
use oxabl_workspace::InMemoryFileSystem;

/// The name of a table, of its fields and of its unique indexes, each index
/// with its one field. The first index is the primary one.
type TableDef<'a> = (&'a str, &'a [&'a str], &'a [(&'a str, &'a str)]);

fn df(tables: &[TableDef<'_>]) -> String {
    let mut text = String::new();
    for (table, fields, indexes) in tables {
        text.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
        for field in *fields {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n"
            ));
        }
        for (at, (index, field)) in indexes.iter().enumerate() {
            let primary = if at == 0 { "  PRIMARY\n" } else { "" };
            text.push_str(&format!(
                "ADD INDEX \"{index}\" ON \"{table}\"\n  UNIQUE\n{primary}  \
                 INDEX-FIELD \"{field}\" ASCENDING\n\n"
            ));
        }
    }
    text
}

fn pair() -> Schema {
    let dba = df(&[
        ("acct", &["k", "ka"], &[("ak", "k")]),
        ("customer", &["custnum"], &[("custnum", "custnum")]),
        ("child", &["kb"], &[]),
    ]);
    let dbb = df(&[
        ("acct", &["k", "kb"], &[("bkb", "kb"), ("bk", "k")]),
        ("ledger", &["k"], &[("lk", "k")]),
        ("ordhead", &["ordnum", "custnum"], &[("ordnum", "ordnum")]),
    ]);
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
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &[], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

fn analyze_over(source: &str, schema: &Schema) -> FileEffects {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        ..ScopeOptions::default()
    };
    let flow =
        oxabl_flow::build_file_with(program.statements, &program.pools, source, &options.flow);
    let scopes = oxabl_scope::analyze_flow(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        &flow,
        Some(schema),
        &options,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, source, &tokens);
    oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        Some(schema),
        &EffectOptions {
            detail: Detail::Fields,
            ..EffectOptions::default()
        },
    )
}

fn analyze(source: &str) -> FileEffects {
    analyze_over(source, &pair())
}

fn reads(fe: &FileEffects) -> Vec<&Effect> {
    fe.effects().iter().filter(|e| e.op == Op::Read).collect()
}

fn index(e: &Effect) -> &str {
    match &e.access {
        Some(Access::Index(c)) => &c.name,
        other => panic!("no index: {other:?}"),
    }
}

fn name(table: &Table) -> String {
    let qualified = table.qualified_name();
    qualified.map_or_else(|| table.name().to_owned(), |n| n.into_owned())
}

/// The other side of each join: its table, the two fields and its kind.
fn joins(e: &Effect) -> Vec<(String, String, String, JoinKind)> {
    let joins = e.joins.iter();
    joins
        .map(|j| {
            (
                name(&j.other_table),
                j.field.clone(),
                j.other_field.clone(),
                j.kind,
            )
        })
        .collect()
}

fn join(table: &str, field: &str, kind: JoinKind) -> (String, String, String, JoinKind) {
    (table.to_owned(), field.to_owned(), field.to_owned(), kind)
}

#[test]
fn two_tables_of_one_name_join_each_other_and_keep_their_own_indexes() {
    let fe = analyze(
        "FOR EACH dba.acct NO-LOCK WHERE dba.acct.k = 1, \
         EACH dbb.acct NO-LOCK WHERE dbb.acct.k = dba.acct.k: END.\n",
    );
    let r = reads(&fe);
    assert_eq!(
        r.iter().map(|e| name(&e.table)).collect::<Vec<_>>(),
        ["dba.acct", "dbb.acct"]
    );
    assert_eq!(joins(r[1]), [join("dba.acct", "k", JoinKind::Where)]);
    assert_eq!([index(r[0]), index(r[1])], ["ak", "bk"]);
}

#[test]
fn a_sort_field_of_the_other_database_chooses_no_index() {
    let fe = analyze(
        "FIND FIRST dba.acct NO-LOCK.\n\
         FOR EACH dbb.acct NO-LOCK BY dba.acct.k: END.\n",
    );
    assert_eq!(index(reads(&fe)[1]), "bkb");
}

#[test]
fn the_rowid_of_the_other_database_is_no_rowid_search() {
    let fe = analyze(
        "DEFINE VARIABLE r AS ROWID NO-UNDO.\n\
         FIND FIRST dba.acct NO-LOCK.\n\
         FIND FIRST dbb.acct WHERE ROWID(dba.acct) = r NO-LOCK.\n",
    );
    let access = &reads(&fe)[1].access;
    assert!(!matches!(access, Some(Access::Rowid(_))), "{access:?}");
}

#[test]
fn a_temp_table_like_a_table_of_a_database_has_its_indexes() {
    let fe = analyze(
        "DEFINE TEMP-TABLE tt LIKE dbb.acct.\n\
         FOR EACH tt WHERE tt.kb = 1: END.\n",
    );
    assert_eq!(index(reads(&fe)[0]), "bkb");
}

#[test]
fn an_of_phrase_takes_the_buffer_that_its_name_means() {
    let fe = analyze(
        "FIND FIRST dba.acct NO-LOCK.\n\
         FIND FIRST dbb.acct NO-LOCK.\n\
         FIND FIRST child OF dbb.acct NO-LOCK.\n",
    );
    assert_eq!(joins(reads(&fe)[2]), [join("dbb.acct", "kb", JoinKind::Of)]);
}

#[test]
fn an_of_phrase_takes_an_abbreviated_table_name() {
    let fe = analyze("FOR EACH dba.customer NO-LOCK, EACH ordhead OF custom NO-LOCK: END.\n");
    assert_eq!(
        joins(reads(&fe)[1]),
        [join("dba.customer", "custnum", JoinKind::Of)]
    );
}

#[test]
fn an_abbreviated_table_name_has_its_table_and_its_spelling() {
    let schema = pair();
    let ledger = schema
        .lookup_table(
            &oxabl_schema::fold_atom("ledger"),
            oxabl_schema::DatabaseScope::Any,
        )
        .lookup;
    let oxabl_schema::Lookup::One(ledger) = ledger else {
        panic!("{ledger:?}")
    };
    for source in [
        "FIND FIRST ledg.",
        "FIND FIRST dbb.ledg.",
        "FIND FIRST ledger. DISPLAY ledg.k.",
        "CREATE ledg.",
        "DEFINE BUFFER b FOR ledg.",
        "FOR EACH ledg NO-LOCK: END.",
        "OPEN QUERY q FOR EACH ledg NO-LOCK.",
        "EXPORT ledg.",
        "RUN p (BUFFER ledg).",
        "FIND FIRST dbb.acct WHERE dbb.acct.k = ledg.k.",
        "DO FOR ledg: END.",
    ] {
        let fe = analyze_over(source, &schema);
        let uses = fe.table_name_uses().iter();
        let uses: Vec<_> = uses.filter(|u| u.abbreviated).collect();
        let [u] = uses.as_slice() else {
            panic!("{source}: {uses:?}")
        };
        let written = &source[u.at.start as usize..u.at.end as usize];
        assert_eq!(written, "ledg", "{source}");
        assert_eq!(
            (u.table.as_str(), u.database.as_deref(), u.id, u.spelling),
            ("ledger", Some("dbb"), ledger, Spelling::Plain),
            "{source}"
        );
    }
}

#[test]
fn the_full_name_is_qualified_where_a_temp_table_takes_it() {
    let fe = analyze(
        "DEFINE TEMP-TABLE ledger NO-UNDO FIELD k AS INTEGER.\n\
         FIND FIRST dbb.ledg.\n",
    );
    let spellings: Vec<_> = fe.table_name_uses().iter().map(|u| u.spelling).collect();
    assert_eq!(spellings, [Spelling::Qualified]);
}

#[test]
fn the_dumps_and_the_summary_name_the_database() {
    let source = "FIND FIRST dba.acct EXCLUSIVE-LOCK.\ndba.acct.k = 1.\n\
                  FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.k.\n";
    let fe = analyze(source);
    for dump in [fe.dump(source), fe.dump_fields(source)] {
        assert!(dump.contains("dba.acct"), "{dump}");
        assert!(dump.contains("dbb.acct"), "{dump}");
    }
    let node = Node::of_unit(&fe, &fe.units()[0], |_| None);
    let tables: Vec<&str> = node.effects.iter().map(|e| e.table.as_str()).collect();
    assert!(tables.contains(&"dba.acct"), "{tables:?}");
    assert!(tables.contains(&"dbb.acct"), "{tables:?}");
    assert!(!tables.contains(&"acct"), "{tables:?}");
}

/// The line, the written text and the written name of each use of a table that
/// no one name answers.
fn unanswered(source: &str) -> Vec<(u32, String, String)> {
    let fe = analyze(source);
    fe.unanswered_uses()
        .iter()
        .map(|u| {
            let line = source[..u.at.start as usize].matches('\n').count() as u32 + 1;
            let text = source[u.at.start as usize..u.at.end as usize].to_owned();
            (line, text, u.table.name().to_owned())
        })
        .collect()
}

#[test]
fn each_use_of_a_table_that_is_not_known_is_listed() {
    let uses = unanswered(
        "DEFINE SHARED BUFFER sb FOR xx.acct.\n\
         DISPLAY xx.acct.k.\n\
         CREATE xx.acct.\n\
         FIND FIRST acct.\n\
         IF CAN-FIND(FIRST xx.ledger) THEN RETURN.\n",
    );
    let lines: Vec<u32> = uses.iter().map(|u| u.0).collect();
    for line in 1..=5 {
        assert!(lines.contains(&line), "line {line}: {uses:?}");
    }
    let definition = uses.iter().find(|u| u.0 == 1).expect("the definition");
    assert_eq!(definition.1, "sb");
}

#[test]
fn a_known_table_is_no_unanswered_use() {
    assert_eq!(unanswered("FIND FIRST dba.acct. DISPLAY dba.acct.k."), []);
}

#[test]
fn an_abbreviated_qualifier_is_its_buffer_in_a_where() {
    let fe = analyze(
        "FIND FIRST ledger NO-LOCK.\n\
         FIND FIRST dba.acct WHERE dba.acct.k = ledg.k NO-LOCK.\n\
         FIND FIRST dbb.acct WHERE ROWID(dbb.acct) = ledg.k NO-LOCK.\n",
    );
    let r = reads(&fe);
    assert_eq!(joins(r[1]), [join("dbb.ledger", "k", JoinKind::Where)]);
    assert_eq!(index(r[1]), "ak");
    assert_eq!(r[2].access, Some(Access::Rowid(RowidKey::Field)));
}
