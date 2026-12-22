//! Names of buffers and temp-tables that a superclass defines
//! (`analyze_tokens_inherited`), on source that stands for a subclass.

use oxabl_scope::{
    Inherited, InheritedKind, InheritedRecord, InheritedTable, Lock, LockMode, ScopeOptions, Table,
    UnknownReason,
};

const SCHEMA: &str = "ADD TABLE \"customer\"\nADD FIELD \"name\" OF \"customer\" AS character\n";

fn record(name: &str, kind: InheritedKind, table: InheritedTable) -> InheritedRecord {
    InheritedRecord {
        name: name.to_string(),
        kind,
        table,
    }
}

fn scopes(source: &str, inherited: &Inherited) -> oxabl_scope::FileScopes {
    let schema = oxabl_schema::test_support::schema_from_df(SCHEMA);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    oxabl_scope::analyze_tokens_inherited(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        Some(&schema),
        &ScopeOptions::default(),
        inherited,
    )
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

fn tables_of_reads(scopes: &oxabl_scope::FileScopes) -> Vec<Table> {
    scopes.reads().iter().map(|r| r.table.clone()).collect()
}

#[test]
fn an_inherited_temp_table_has_no_fields_of_a_local_one_with_its_name() {
    // The file's own `ttRoot` is not the table `rootTt_` is a buffer of.
    let source = "DEFINE TEMP-TABLE ttRoot NO-UNDO FIELD zzz AS INTEGER.\nFOR EACH rootTt_:\n    zzz = 1.\nEND.\n";
    let inherited = Inherited {
        records: vec![record(
            "roottt_",
            InheritedKind::Buffer,
            InheritedTable::TempTable("ttRoot".into()),
        )],
        opaque: false,
    };
    let scopes = scopes(source, &inherited);
    assert!(
        scopes.references().iter().all(|r| !r.field),
        "{}",
        scopes.dump(source)
    );
}

#[test]
fn a_name_no_record_has_is_a_schema_table_unless_a_class_was_not_read() {
    let source = "FIND FIRST customer NO-LOCK.\n";
    let read = scopes(source, &Inherited::default());
    assert_eq!(tables_of_reads(&read), [database("customer")]);
    let opaque = Inherited {
        records: Vec::new(),
        opaque: true,
    };
    // The schema has the name: the read is of that table, with the use not
    // certain, because an unread class can only add a temp-table or a buffer
    // of that name.
    let blind = scopes(source, &opaque);
    assert_eq!(tables_of_reads(&blind), [database("customer")]);
    assert!(
        blind
            .write_unknowns()
            .iter()
            .any(|u| u.unknown.reason == UnknownReason::UnplacedTable),
        "the unit is unknown: {:?}",
        blind.write_unknowns()
    );
    assert!(
        blind.buffers().iter().all(|b| !b.unknown.is_empty()),
        "the scopes of the buffer are unknown"
    );
    assert_eq!(blind.reads()[0].lock, Lock::Explicit(LockMode::NoLock));
    let default = scopes("FIND FIRST customer.\n", &opaque);
    assert_eq!(
        default.reads()[0].lock,
        Lock::Unknown(UnknownReason::UnknownTable),
        "the default lock of a table that may be a temp-table is not known"
    );
    // A name the schema lacks stays unknown.
    let none = scopes("FIND FIRST nosuch NO-LOCK.\n", &opaque);
    assert_eq!(tables_of_reads(&none), [Table::Unknown("nosuch".into())]);
    // A read with no inheritance at all is certain.
    assert!(read.write_unknowns().is_empty());
}

#[test]
fn a_can_find_and_a_define_buffer_in_a_class_with_an_unread_base_are_not_certain() {
    let opaque = Inherited {
        records: Vec::new(),
        opaque: true,
    };
    let can_find = scopes(
        "DEFINE VARIABLE ok AS LOGICAL NO-UNDO.\nok = CAN-FIND(FIRST customer).\n",
        &opaque,
    );
    assert_eq!(tables_of_reads(&can_find), [database("customer")]);
    assert!(!can_find.write_unknowns().is_empty());
    let buffer = scopes(
        "DEFINE BUFFER b FOR customer.\nFIND FIRST b NO-LOCK.\n",
        &opaque,
    );
    assert_eq!(tables_of_reads(&buffer), [database("customer")]);
    assert!(!buffer.write_unknowns().is_empty());
    assert!(buffer.buffers().iter().all(|b| !b.unknown.is_empty()));
}

#[test]
fn an_exclusive_read_in_a_class_with_an_unread_base_is_an_unknown_write() {
    let opaque = Inherited {
        records: Vec::new(),
        opaque: true,
    };
    let s = scopes("FIND FIRST customer EXCLUSIVE-LOCK.\n", &opaque);
    assert_eq!(tables_of_reads(&s), [database("customer")]);
    assert!(!s.write_unknowns().is_empty());
}

#[test]
fn a_buffer_for_a_name_is_bound_to_a_schema_table_only_when_nothing_hides_it() {
    let source = "DEFINE BUFFER b FOR customer.\nFIND FIRST b NO-LOCK.\n";
    let inherited = Inherited {
        records: vec![record(
            "customer",
            InheritedKind::TempTable,
            InheritedTable::TempTable("customer".into()),
        )],
        opaque: false,
    };
    let hidden = scopes(source, &inherited);
    assert!(
        matches!(tables_of_reads(&hidden)[..], [Table::TempTable { .. }]),
        "{}",
        hidden.dump(source)
    );
    // A buffer of the same name is not a table: it hides nothing.
    let buffer = Inherited {
        records: vec![record(
            "customer",
            InheritedKind::Buffer,
            InheritedTable::Named("customer".into()),
        )],
        opaque: false,
    };
    let bound = scopes(source, &buffer);
    assert_eq!(tables_of_reads(&bound), [database("customer")]);
}

fn scopes_with(
    source: &str,
    schema: &str,
    options: &ScopeOptions<'_>,
    inherited: &Inherited,
) -> oxabl_scope::FileScopes {
    let schema = oxabl_schema::test_support::schema_from_df(schema);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    oxabl_scope::analyze_tokens_inherited(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        Some(&schema),
        options,
        inherited,
    )
}

const TWO_TABLES: &str = "ADD TABLE \"customer\"\nADD FIELD \"CustName\" OF \"customer\" AS character\n\
                          ADD TABLE \"custtype\"\nADD FIELD \"Code\" OF \"custtype\" AS character\n";

#[test]
fn a_table_name_abbreviation_is_the_one_table_it_abbreviates() {
    let source = "FIND FIRST custo NO-LOCK.\nFIND FIRST customer NO-LOCK.\n";
    let scopes = scopes_with(
        source,
        TWO_TABLES,
        &ScopeOptions::default(),
        &Inherited::default(),
    );
    let customer = database("customer");
    assert_eq!(tables_of_reads(&scopes), [customer.clone(), customer]);
    // One buffer for the two names.
    let buffers: Vec<_> = scopes.reads().iter().map(|r| r.buffer).collect();
    assert_eq!(buffers[0], buffers[1]);
}

#[test]
fn an_ambiguous_or_unknown_table_name_stays_unknown() {
    let scopes = scopes_with(
        "FIND FIRST cust NO-LOCK.\nFIND FIRST nosuch NO-LOCK.\n",
        TWO_TABLES,
        &ScopeOptions::default(),
        &Inherited::default(),
    );
    assert_eq!(
        tables_of_reads(&scopes),
        [
            Table::Unknown("cust".into()),
            Table::Unknown("nosuch".into())
        ]
    );
}

#[test]
fn no_abbreviation_where_the_file_may_define_the_name() {
    let source = "FIND FIRST custo NO-LOCK.\n";
    let unknown = [Table::Unknown("custo".into())];
    // An include file read on its own: the includer may define `custo`.
    let fragment = ScopeOptions {
        fragment: true,
        ..ScopeOptions::default()
    };
    let scopes = scopes_with(source, TWO_TABLES, &fragment, &Inherited::default());
    assert_eq!(tables_of_reads(&scopes), unknown);
    // A class whose superclass was not read.
    let opaque = Inherited {
        records: Vec::new(),
        opaque: true,
    };
    let scopes = scopes_with(source, TWO_TABLES, &ScopeOptions::default(), &opaque);
    assert_eq!(tables_of_reads(&scopes), unknown);
}

#[test]
fn an_inherited_temp_table_of_the_name_wins_over_the_table_it_abbreviates() {
    let inherited = Inherited {
        records: vec![record(
            "custo",
            InheritedKind::TempTable,
            InheritedTable::TempTable("custo".into()),
        )],
        opaque: false,
    };
    let scopes = scopes_with(
        "FIND FIRST custo NO-LOCK.\n",
        TWO_TABLES,
        &ScopeOptions::default(),
        &inherited,
    );
    assert!(
        matches!(tables_of_reads(&scopes)[..], [Table::TempTable { .. }]),
        "{:?}",
        tables_of_reads(&scopes)
    );
}

#[test]
fn a_qualifier_that_is_no_prefix_of_a_table_with_that_field_makes_no_buffer() {
    // `custo` abbreviates `customer`, which has no field `Nope`; a bare word
    // never abbreviates a table.
    for source in ["DISPLAY custo.Nope.\n", "DISPLAY custo.\n"] {
        let scopes = scopes_with(
            source,
            TWO_TABLES,
            &ScopeOptions::default(),
            &Inherited::default(),
        );
        assert!(
            scopes.buffers().is_empty(),
            "{source}: {:?}",
            scopes.buffers()
        );
    }
    let named = scopes_with(
        "DISPLAY custo.CustName.\n",
        TWO_TABLES,
        &ScopeOptions::default(),
        &Inherited::default(),
    );
    assert_eq!(named.buffers().len(), 1);
}

#[test]
fn no_abbreviation_where_an_include_did_not_arrive() {
    // The include may define a temp-table `custo`.
    let source = "FIND FIRST custo NO-LOCK.\n";
    let lost = ScopeOptions {
        elided_includes: &[0],
        elided: &[0],
        ..ScopeOptions::default()
    };
    let scopes = scopes_with(source, TWO_TABLES, &lost, &Inherited::default());
    assert_eq!(tables_of_reads(&scopes), [Table::Unknown("custo".into())]);
    // A name written in full is still that table.
    let full = scopes_with(
        "FIND FIRST customer NO-LOCK.\n",
        TWO_TABLES,
        &lost,
        &Inherited::default(),
    );
    assert_eq!(tables_of_reads(&full), [database("customer")]);
}

#[test]
fn two_uses_of_one_table_are_one_table_with_its_id() {
    let scopes = scopes_with(
        "FIND FIRST custo EXCLUSIVE-LOCK.\nFIND FIRST customer EXCLUSIVE-LOCK.\n",
        TWO_TABLES,
        &ScopeOptions::default(),
        &Inherited::default(),
    );
    let schema = oxabl_schema::test_support::schema_from_df(TWO_TABLES);
    let customer = schema.table_id(&oxabl_schema::fold_atom("customer"));
    let tables = tables_of_reads(&scopes);
    assert_eq!(tables.len(), 2);
    assert_eq!(tables[0], tables[1]);
    for table in &tables {
        let Table::Database {
            database,
            id,
            no_file,
            ..
        } = table
        else {
            panic!("{table:?}")
        };
        assert_eq!((database, Some(*id), *no_file), (&None, customer, false));
    }
}
