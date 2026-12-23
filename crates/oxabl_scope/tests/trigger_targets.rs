//! The table of a trigger target that is qualified by its database.

use oxabl_scope::Table;

const SCHEMA: &str = "ADD TABLE \"acct\"\nADD FIELD \"ka\" OF \"acct\" AS character\n";

/// The buffers of `source` as `name table`, in the order of the analysis.
fn buffers(source: &str) -> Vec<(String, Table)> {
    let schema = oxabl_schema::test_support::schema_from_df(SCHEMA);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    oxabl_scope::analyze_file(program.statements, &program.pools, source, Some(&schema))
        .buffers()
        .iter()
        .map(|b| (b.name.clone(), b.table.clone()))
        .collect()
}

/// A table of the schema, to compare with.
fn database(name: &str) -> Table {
    let schema = oxabl_schema::test_support::schema_from_df("ADD TABLE \"any\"\n");
    let any = oxabl_schema::fold_atom("any");
    let answer = schema.lookup_table(&any, oxabl_schema::DatabaseScope::Any);
    let oxabl_schema::Lookup::One(id) = answer.lookup else {
        panic!("{answer:?}")
    };
    // Two tables of one database are equal when their names are.
    Table::Database {
        name: name.to_string(),
        database: None,
        id,
        key: answer.key,
        no_file: false,
    }
}

fn acct(name: &str) -> (String, Table) {
    (name.to_string(), database("acct"))
}

#[test]
fn a_table_event_of_a_qualified_table_gives_its_buffers_that_table() {
    for source in [
        "ON WRITE OF dba.acct NEW BUFFER nb DO: DISPLAY nb.ka. DISPLAY acct.ka. END.",
        "TRIGGER PROCEDURE FOR WRITE OF dba.acct NEW BUFFER nb. DISPLAY nb.ka. DISPLAY acct.ka.",
    ] {
        let found = buffers(source);
        assert!(found.contains(&acct("nb")), "{source}: {found:?}");
        assert!(found.contains(&acct("acct")), "{source}: {found:?}");
        assert_eq!(found.len(), 2, "{source}: {found:?}");
    }
}

#[test]
fn a_field_event_of_a_qualified_field_gives_a_buffer_of_its_table() {
    for source in [
        "ON ASSIGN OF dba.acct.ka DO: DISPLAY acct.ka. END.",
        "ON ASSIGN OF acct.ka DO: DISPLAY acct.ka. END.",
        "TRIGGER PROCEDURE FOR ASSIGN OF dba.acct.ka. DISPLAY acct.ka.",
    ] {
        assert_eq!(buffers(source), [acct("acct")], "{source}");
    }
}
