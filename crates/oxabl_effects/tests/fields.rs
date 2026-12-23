//! Field uses, record uses, table names and the field set of each effect,
//! through `analyze_file` over the schema of `fields/schema.df`.

mod support;

use oxabl_effects::{
    EffectUnknown, FieldAccess, FieldList, FileEffects, MAX_FIELD_USES, Op, RecordUseKind,
};
use oxabl_scope::{Table, UpdateKind};
use support::{analyze, schema_text, with_schema};

fn names(fe: &FileEffects) -> Vec<(String, String)> {
    fe.field_uses()
        .iter()
        .map(|u| (u.table.name().to_string(), u.field.clone()))
        .collect()
}

fn has_unknown(fe: &FileEffects, reason: EffectUnknown) -> bool {
    fe.units()
        .iter()
        .any(|u| u.unknown.iter().any(|(r, _)| *r == reason))
}

#[test]
fn an_assignment_target_is_one_write() {
    let fe = with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\nASSIGN customer.CustName = \"x\".");
    let uses: Vec<_> = fe
        .field_uses()
        .iter()
        .filter(|u| u.access != FieldAccess::Read)
        .collect();
    assert_eq!(uses.len(), 1);
    assert_eq!(uses[0].field, "CustName");
    assert_eq!(uses[0].access, FieldAccess::Write(UpdateKind::Assign));
    assert!(!uses[0].abbreviated);
    assert_eq!(uses[0].table, database("customer"));
}

#[test]
fn an_abbreviated_name_resolves_to_the_full_field() {
    let source = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustNa = \"x\".";
    let fe = with_schema(source);
    let u = &fe.field_uses()[0];
    assert!(u.abbreviated);
    assert_eq!(u.field, "CustName");
    let at = &source[u.at.start as usize..u.at.end as usize];
    assert_eq!(at, "CustNa", "the span is the name as written");
}

#[test]
fn a_prefix_of_two_fields_is_no_field_use() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustN.");
    assert!(fe.field_uses().is_empty(), "{:?}", names(&fe));
}

#[test]
fn an_unknown_field_name_is_no_field_use() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY customer.Nothing.");
    assert!(fe.field_uses().is_empty());
}

#[test]
fn a_bare_field_after_a_find_is_a_read() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY CustName.");
    let u = &fe.field_uses()[0];
    assert_eq!(u.field, "CustName");
    assert_eq!(u.access, FieldAccess::Read);
}

#[test]
fn update_of_a_field_is_a_write_of_kind_input() {
    let fe = with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\nUPDATE customer.Region.");
    let u = fe
        .field_uses()
        .iter()
        .find(|u| u.field == "Region")
        .expect("Region");
    assert_eq!(u.access, FieldAccess::Write(UpdateKind::Input));
}

const COPY: &str = "DEFINE TEMP-TABLE src LIKE customer.\nFIND FIRST customer EXCLUSIVE-LOCK.\n";

#[test]
fn buffer_copy_except_names_the_list_and_writes_the_rest() {
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src EXCEPT CustNum TO customer."
    ));
    let target = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
        .expect("target");
    assert_eq!(
        target.fields,
        FieldList::Except(vec!["CustNum".to_string()])
    );
    let source = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopySource)
        .expect("source");
    assert_eq!(source.table.name(), "src");
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update)
        .expect("the copy writes customer");
    assert!(write.fields.all_written);
    assert!(write.fields.written.is_empty());
}

#[test]
fn buffer_copy_using_names_the_fields_it_writes() {
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src USING Region custname TO customer."
    ));
    let target = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
        .expect("target");
    let only = FieldList::Only(vec!["Region".to_string(), "CustName".to_string()]);
    assert_eq!(target.fields, only, "the table's own spelling");
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update)
        .expect("write");
    assert_eq!(write.fields.written, ["Region", "CustName"]);
    assert!(!write.fields.all_written);
}

#[test]
fn buffer_copy_with_no_list_writes_all_and_assign_is_a_field_write() {
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src TO customer ASSIGN customer.Region = \"n\"."
    ));
    let target = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
        .expect("target");
    assert_eq!(target.fields, FieldList::All);
    let region = fe
        .field_uses()
        .iter()
        .find(|u| u.field == "Region")
        .expect("Region");
    assert_eq!(region.access, FieldAccess::Write(UpdateKind::Assign));
    assert!(
        fe.effects()
            .iter()
            .any(|e| e.op == Op::Update && e.fields.all_written)
    );
}

#[test]
fn export_names_the_whole_record() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nEXPORT customer.");
    let r = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::Export)
        .expect("EXPORT");
    assert_eq!(r.fields, FieldList::All);
    assert_eq!(r.table.name(), "customer");
}

#[test]
fn update_import_and_insert_of_a_record_are_whole_record_writes() {
    let fe = with_schema(
        "FIND FIRST customer EXCLUSIVE-LOCK.\nUPDATE customer.\nIMPORT customer.\nINSERT customer.",
    );
    let kinds: Vec<_> = fe.record_uses().iter().map(|r| r.kind).collect();
    assert_eq!(
        kinds,
        [
            RecordUseKind::Input,
            RecordUseKind::Import,
            RecordUseKind::Input
        ]
    );
    assert!(fe.record_uses().iter().all(|r| r.fields == FieldList::All));
}

#[test]
fn raw_transfer_between_two_buffers_is_two_record_uses() {
    let fe = with_schema(&format!("{COPY}RAW-TRANSFER customer TO src."));
    let kinds: Vec<_> = fe.record_uses().iter().map(|r| r.kind).collect();
    assert_eq!(
        kinds,
        [
            RecordUseKind::RawTransferSource,
            RecordUseKind::RawTransferTarget
        ]
    );
}

#[test]
fn raw_transfer_to_a_variable_is_unknown_for_that_side() {
    let fe = with_schema(
        "DEFINE VARIABLE r AS RAW NO-UNDO.\nFIND FIRST customer NO-LOCK.\nRAW-TRANSFER customer TO r.",
    );
    let kinds: Vec<_> = fe.record_uses().iter().map(|r| r.kind).collect();
    assert_eq!(kinds, [RecordUseKind::RawTransferSource]);
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn a_dynamic_field_access_is_an_unknown_and_no_field_use() {
    for access in [
        "h:BUFFER-FIELD(\"CustName\"):BUFFER-VALUE = 1.",
        "h::CustName = 1.",
        "x = h:BUFFER-FIELD(1):BUFFER-VALUE.",
    ] {
        let source = format!(
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE x AS CHARACTER NO-UNDO.\n{access}"
        );
        let fe = with_schema(&source);
        assert!(has_unknown(&fe, EffectUnknown::DynamicField), "{access}");
        assert!(fe.field_uses().is_empty(), "{access}");
    }
}

#[test]
fn a_source_with_no_dynamic_access_has_no_dynamic_field_unknown() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.");
    assert!(!has_unknown(&fe, EffectUnknown::DynamicField));
}

#[test]
fn a_temp_table_like_field_is_a_field_use_of_the_temp_table() {
    let fe = with_schema(
        "DEFINE TEMP-TABLE tt LIKE customer.\nCREATE tt.\ntt.CustNa = \"x\".\nDISPLAY tt.Region.",
    );
    let found: Vec<_> = fe
        .field_uses()
        .iter()
        .map(|u| (u.table.clone(), u.field.clone(), u.abbreviated))
        .collect();
    let tt = Table::TempTable {
        name: "tt".to_string(),
        no_undo: false,
    };
    assert_eq!(
        found,
        [
            (tt.clone(), "CustName".to_string(), true),
            (tt, "Region".to_string(), false)
        ]
    );
}

#[test]
fn a_read_names_the_where_and_by_fields_of_its_own_buffer_only() {
    let source = "FOR EACH customer NO-LOCK WHERE customer.Region = \"a\" AND customer.Balance > 0 BY customer.CustName:\n  DISPLAY customer.CustNum.\nEND.";
    let fe = with_schema(source);
    let read = fe.effects().iter().find(|e| e.op == Op::Read).expect("FOR");
    assert_eq!(read.fields.read, ["Region", "Balance", "CustName"]);
    assert!(read.fields.written.is_empty());
    assert!(
        fe.field_uses().iter().any(|u| u.field == "CustNum"),
        "the body's field is a field use, and not the read's"
    );
}

#[test]
fn a_where_of_another_buffer_is_not_in_the_field_set_of_the_first() {
    let source = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum AND ordhead.Status = \"a\": END.";
    let fe = with_schema(source);
    let reads: Vec<_> = fe.effects().iter().filter(|e| e.op == Op::Read).collect();
    assert!(reads[0].fields.read.is_empty(), "{:?}", reads[0].fields);
    assert_eq!(reads[1].fields.read, ["CustNum", "Status"]);
}

#[test]
fn an_abbreviated_table_name_is_a_table_name_use() {
    let fe = with_schema(
        "FIND FIRST cust NO-LOCK.\nFIND FIRST customer NO-LOCK.\nDEFINE BUFFER b FOR cust.",
    );
    let uses: Vec<_> = fe
        .table_name_uses()
        .iter()
        .map(|t| (t.table.as_str(), t.abbreviated))
        .collect();
    assert_eq!(
        uses,
        [("customer", true), ("customer", false), ("customer", true)]
    );
}

#[test]
fn a_table_name_is_not_a_use_without_a_schema() {
    let fe = analyze("FIND FIRST cust NO-LOCK.", None);
    assert!(fe.table_name_uses().is_empty());
}

#[test]
fn past_the_bound_the_rest_are_dropped_and_every_unit_is_too_complex() {
    let mut source =
        String::from("FIND FIRST customer EXCLUSIVE-LOCK.\nPROCEDURE p:\nEND PROCEDURE.\n");
    for _ in 0..MAX_FIELD_USES + 4_000 {
        source.push_str("customer.Region = \"x\".\n");
    }
    let fe = with_schema(&source);
    assert_eq!(fe.field_uses().len(), MAX_FIELD_USES);
    for u in fe.units() {
        assert!(
            u.unknown
                .iter()
                .any(|(r, _)| *r == EffectUnknown::TooComplex),
            "unit {:?}",
            u.name
        );
    }
}

#[test]
fn under_the_bound_no_unit_is_too_complex() {
    let fe = with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.Region = \"x\".");
    assert!(!has_unknown(&fe, EffectUnknown::TooComplex));
}

/// Two tables whose names share the prefix `cust`.
const AMBIGUOUS_DF: &str = "\
ADD TABLE \"customer\"
ADD FIELD \"CustName\" OF \"customer\" AS character
ADD TABLE \"custtype\"
ADD FIELD \"Code\" OF \"custtype\" AS character
";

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

#[test]
fn an_abbreviated_table_in_a_read_is_the_database_table() {
    // AB06 and AB07: the compiler reads `custo` as `customer`.
    let source = "FIND FIRST customer NO-LOCK.\n\
                  FIND FIRST custo WHERE custo.CustName = \"x\" NO-LOCK NO-ERROR.";
    let fe = with_schema(source);
    assert!(!has_unknown(&fe, EffectUnknown::UnknownTable));
    let reads: Vec<_> = fe.effects().iter().collect();
    assert_eq!(reads.len(), 2);
    assert!(reads.iter().all(|e| e.table == database("customer")));
    assert_eq!(
        reads[0].buffer, reads[1].buffer,
        "customer and custo are one buffer"
    );
    let u = fe
        .field_uses()
        .iter()
        .find(|u| u.field == "CustName")
        .expect("the field of the abbreviated qualifier");
    assert_eq!(u.table, database("customer"));
    assert_eq!(Some(u.buffer), reads[0].buffer);
    assert!(
        reads[1].fields.read.iter().any(|f| f == "CustName"),
        "the WHERE field is in the field set of the read: {:?}",
        reads[1].fields
    );
}

#[test]
fn an_abbreviated_qualifier_is_the_buffer_of_the_table() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY custo.CustName.");
    assert!(!has_unknown(&fe, EffectUnknown::UnknownTable));
    let read = &fe.effects()[0];
    let u = &fe.field_uses()[0];
    assert_eq!(u.buffer, read.buffer.expect("buffer"));
    assert_eq!(u.table, database("customer"));
}

#[test]
fn an_abbreviated_table_in_a_create_and_a_define_buffer_is_the_database_table() {
    // AB08.
    let fe = with_schema(
        "DEFINE BUFFER b FOR cust.\nDO TRANSACTION:\n  CREATE custo.\n  FIND FIRST b NO-LOCK.\nEND.",
    );
    assert!(!has_unknown(&fe, EffectUnknown::UnknownTable));
    let tables: Vec<_> = fe.effects().iter().map(|e| e.table.clone()).collect();
    assert_eq!(tables, [database("customer"), database("customer")]);
}

#[test]
fn an_ambiguous_or_unknown_table_name_stays_unknown() {
    let source = "FIND FIRST cust NO-LOCK.\nFIND FIRST nosuch NO-LOCK.";
    let fe = analyze(source, Some(AMBIGUOUS_DF));
    assert!(has_unknown(&fe, EffectUnknown::UnknownTable));
    assert!(fe.effects().iter().all(|e| !e.table.is_database()));
    assert!(fe.table_name_uses().is_empty());
    let fe = analyze("FIND FIRST custo NO-LOCK.", Some(AMBIGUOUS_DF));
    assert_eq!(
        fe.effects()[0].table,
        database("customer"),
        "a longer prefix is one table"
    );
}

#[test]
fn a_temp_table_is_never_an_abbreviation_of_a_database_table() {
    // The temp-table `cust` wins over the table `customer` that `cust`
    // abbreviates, and a buffer of it is a buffer of the temp-table.
    let fe = with_schema(
        "DEFINE TEMP-TABLE cust NO-UNDO FIELD x AS CHARACTER.\n\
         DEFINE BUFFER bc FOR cust.\n\
         FIND FIRST cust NO-LOCK.\n\
         FIND FIRST bc NO-LOCK.",
    );
    assert!(
        fe.effects()
            .iter()
            .all(|e| matches!(e.table, Table::TempTable { .. })),
        "{:?}",
        fe.effects().iter().map(|e| &e.table).collect::<Vec<_>>()
    );
    assert!(
        fe.table_name_uses().is_empty(),
        "a temp-table name is no table name of the schema: {:?}",
        fe.table_name_uses()
    );
}

#[test]
fn a_qualifier_that_abbreviates_a_table_is_a_table_name_use() {
    // N6: the qualifier of a field and the target of a `CREATE`.
    let source = "FIND FIRST customer NO-LOCK.\nDISPLAY custo.CustName.\n\
                  DO TRANSACTION: CREATE custo. END.";
    let fe = with_schema(source);
    let uses: Vec<_> = fe
        .table_name_uses()
        .iter()
        .map(|t| {
            (
                &source[t.at.start as usize..t.at.end as usize],
                t.table.as_str(),
                t.abbreviated,
            )
        })
        .collect();
    assert_eq!(
        uses,
        [
            ("customer", "customer", false),
            ("custo", "customer", true),
            ("custo", "customer", true)
        ]
    );
}

#[test]
fn a_qualifier_that_names_a_buffer_is_no_table_name() {
    // A qualifier that is the name of a buffer is no table name.
    let fe =
        with_schema("DEFINE BUFFER cu FOR customer.\nFIND FIRST cu NO-LOCK.\nDISPLAY cu.CustName.");
    let names: Vec<_> = fe.table_name_uses().iter().map(|t| t.at.start).collect();
    assert_eq!(names.len(), 1, "only the FOR of the definition: {names:?}");
}

#[test]
fn assign_of_a_record_is_a_whole_record_write() {
    // S1: `ASSIGN t.` assigns every field of the screen buffer.
    let fe = with_schema(
        "DO TRANSACTION:\n  CREATE customer.\n  PROMPT-FOR customer.\n  ASSIGN customer.\nEND.",
    );
    let uses: Vec<_> = fe
        .record_uses()
        .iter()
        .filter(|r| r.kind == RecordUseKind::Input)
        .collect();
    assert_eq!(uses.len(), 1, "{:?}", fe.record_uses());
    assert_eq!(uses[0].fields, FieldList::All);
}

#[test]
fn assign_of_a_record_reads_its_except_list() {
    let fe =
        with_schema("DO TRANSACTION:\n  CREATE customer.\n  ASSIGN customer EXCEPT Region.\nEND.");
    let r = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::Input)
        .expect("a record use");
    assert_eq!(r.fields, FieldList::Except(vec!["Region".to_string()]));
}

#[test]
fn an_except_list_of_a_record_statement_is_read_and_is_no_field_use() {
    // N2.
    for head in ["UPDATE", "SET", "INSERT", "EXPORT", "IMPORT"] {
        // `date` is a keyword that is also a field name: the list goes on.
        let source = format!("FIND FIRST stamp EXCLUSIVE-LOCK.\n{head} stamp EXCEPT date Region.");
        let schema = format!(
            "{}ADD TABLE \"stamp\"\nADD FIELD \"date\" OF \"stamp\" AS date\n\
             ADD FIELD \"Region\" OF \"stamp\" AS character\n",
            schema_text()
        );
        let fe = analyze(&source, Some(&schema));
        let r = fe
            .record_uses()
            .first()
            .unwrap_or_else(|| panic!("{head}: no record use"));
        assert_eq!(
            r.fields,
            FieldList::Except(vec!["date".to_string(), "Region".to_string()]),
            "{head}"
        );
        assert!(
            fe.field_uses().iter().all(|u| u.field != "Region"),
            "{head}: an EXCEPT name is neither read nor written: {:?}",
            fe.field_uses()
        );
    }
}

#[test]
fn buffer_copy_writes_only_the_fields_the_source_has() {
    // S3: the copy is by name.
    let fe = with_schema(
        "DEFINE TEMP-TABLE src NO-UNDO FIELD CustName AS CHARACTER.\n\
         FIND FIRST customer EXCLUSIVE-LOCK.\nBUFFER-COPY src TO customer.",
    );
    let target = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
        .expect("target");
    assert_eq!(target.fields, FieldList::Only(vec!["CustName".to_string()]));
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update)
        .expect("the copy writes customer");
    assert_eq!(write.fields.written, ["CustName"]);
    assert!(!write.fields.all_written);
}

#[test]
fn buffer_copy_except_and_using_take_only_the_fields_the_source_has() {
    let decl = "DEFINE TEMP-TABLE src NO-UNDO FIELD CustName AS CHARACTER FIELD Region AS CHARACTER.\n\
                FIND FIRST customer EXCLUSIVE-LOCK.\n";
    let list = |tail: &str| {
        let fe = with_schema(&format!("{decl}{tail}"));
        fe.record_uses()
            .iter()
            .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
            .expect("target")
            .fields
            .clone()
    };
    assert_eq!(
        list("BUFFER-COPY src EXCEPT Region TO customer."),
        FieldList::Only(vec!["CustName".to_string()])
    );
    assert_eq!(
        list("BUFFER-COPY src USING CustName TO customer."),
        FieldList::Only(vec!["CustName".to_string()])
    );
}

#[test]
fn buffer_copy_from_a_table_that_is_not_known_is_unknown() {
    let fe = with_schema(
        "DEFINE TEMP-TABLE src LIKE nosuch.\n\
         FIND FIRST customer EXCLUSIVE-LOCK.\nBUFFER-COPY src TO customer.",
    );
    let target = fe
        .record_uses()
        .iter()
        .find(|r| r.kind == RecordUseKind::BufferCopyTarget)
        .expect("target");
    assert_eq!(
        target.fields,
        FieldList::Only(Vec::new()),
        "no field is a confident write"
    );
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn an_include_file_read_alone_has_no_table_abbreviation() {
    // The includer may define `custo`: the name is not known to be a table.
    let fe = support::analyze_options(
        "FIND FIRST custo NO-LOCK.\nDISPLAY custo.CustName.",
        Some(&support::schema_text()),
        oxabl_effects::Detail::Fields,
        true,
    );
    assert!(
        fe.table_name_uses().is_empty(),
        "{:?}",
        fe.table_name_uses()
    );
    assert!(fe.effects().iter().all(|e| !e.table.is_database()));
    assert!(fe.field_uses().is_empty());
}

#[test]
fn a_qualifier_that_has_no_such_field_is_no_table() {
    // `custo` abbreviates `customer`, which has no field `Nope`.
    let fe = with_schema("DISPLAY custo.Nope.");
    assert!(fe.table_name_uses().is_empty());
    assert!(fe.field_uses().is_empty());
}

#[test]
fn a_buffer_name_in_an_assign_expression_is_no_record_assigned() {
    let fe = with_schema(
        "DEFINE VARIABLE ok AS LOGICAL NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
         ASSIGN ok = AVAILABLE customer.",
    );
    assert!(fe.record_uses().is_empty(), "{:?}", fe.record_uses());
}

#[test]
fn an_except_list_that_ends_at_a_token_it_cannot_place_makes_the_statement_unknown() {
    // NS2: the list ends where the reader knows an end, or the unit is unknown.
    let fe = with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\nIMPORT customer EXCEPT Region + 1.");
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
    let fe =
        with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\nIMPORT customer EXCEPT Region NO-ERROR.");
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn a_record_write_with_an_except_list_says_what_it_leaves_out() {
    // NS3: one update effect for the statement, with the list that it leaves out.
    for head in ["UPDATE", "SET", "IMPORT", "ASSIGN"] {
        let source =
            format!("FIND FIRST customer EXCLUSIVE-LOCK.\n{head} customer EXCEPT CustName Region.");
        let fe = with_schema(&source);
        let updates: Vec<_> = fe.effects().iter().filter(|e| e.op == Op::Update).collect();
        assert_eq!(updates.len(), 1, "{head}: {updates:?}");
        let f = &updates[0].fields;
        assert!(f.all_written, "{head}");
        assert_eq!(f.except, ["CustName", "Region"], "{head}");
        assert!(f.written.is_empty(), "{head}");
    }
}

#[test]
fn a_buffer_copy_with_an_except_list_says_what_it_leaves_out() {
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src EXCEPT CustNum TO customer."
    ));
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update)
        .expect("the copy writes customer");
    assert!(write.fields.all_written);
    assert_eq!(write.fields.except, ["CustNum"]);
}

/// A name that the schema cannot have as a table is `UnknownTable`. A name
/// that may be a table of the schema the analysis could not place (the leading
/// part of two tables) is `UnplacedTable`: only that one can be a use of a
/// table of the schema.
#[test]
fn an_unknown_table_name_that_may_be_a_schema_table_is_unplaced() {
    let unknown_of = |source: &str| {
        let fe = analyze(source, Some(AMBIGUOUS_DF));
        (
            has_unknown(&fe, EffectUnknown::UnknownTable),
            has_unknown(&fe, EffectUnknown::UnplacedTable),
        )
    };
    for foreign in [
        "FIND FIRST nosuch NO-LOCK NO-ERROR.",
        "FIND FIRST otherdb.nosuch NO-LOCK NO-ERROR.",
        "DO TRANSACTION:\n  CREATE nosuch.\nEND.",
    ] {
        assert_eq!(unknown_of(foreign), (true, false), "{foreign}");
    }
    for placeable in [
        "FIND FIRST cust NO-LOCK NO-ERROR.",
        "DO TRANSACTION:\n  CREATE cust.\nEND.",
    ] {
        assert_eq!(unknown_of(placeable), (false, true), "{placeable}");
    }
}

const BOTH: &str = "FIND FIRST customer EXCLUSIVE-LOCK.\nFIND FIRST ordhead EXCLUSIVE-LOCK.\n";

fn update_tables(fe: &FileEffects) -> Vec<String> {
    fe.effects()
        .iter()
        .filter(|e| e.op == Op::Update)
        .map(|e| e.table.name().to_string())
        .collect()
}

#[test]
fn an_except_list_with_a_field_of_another_record_keeps_that_records_update() {
    // R4: a name qualified by another buffer is no name of the list. The list
    // is not understood, so the unit is unknown and the update of `ordhead`
    // is not dropped under a complete summary.
    let fe = with_schema(&format!(
        "{BOTH}UPDATE customer EXCEPT Region ordhead.OrdNum WITH FRAME f."
    ));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
    // The list is not read, so its names stay uses of the statement.
    assert!(
        fe.field_uses().iter().any(|u| u.field == "Region"),
        "{:?}",
        names(&fe)
    );
    assert!(
        update_tables(&fe).contains(&"ordhead".to_string()),
        "{:?}",
        update_tables(&fe)
    );
    // The control: a name qualified by the record itself is a name of the list.
    let fe = with_schema(&format!(
        "{BOTH}UPDATE customer EXCEPT Region customer.CustName WITH FRAME f."
    ));
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn a_second_except_in_the_list_makes_the_statement_unknown() {
    let fe = with_schema(&format!(
        "{BOTH}UPDATE customer EXCEPT Region ordhead EXCEPT OrdNum WITH FRAME f."
    ));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn no_lobs_ends_the_except_list_and_is_no_name() {
    let fe = with_schema(&format!(
        "{BOTH}IMPORT customer EXCEPT Region NO-LOBS NO-ERROR."
    ));
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update && e.table.name() == "customer")
        .expect("the import writes customer");
    assert_eq!(write.fields.except, ["Region"]);
}

#[test]
fn a_name_that_is_no_field_of_a_known_table_makes_the_statement_unknown() {
    let fe = with_schema(&format!("{BOTH}UPDATE customer EXCEPT Region Nothing."));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
    // An abbreviated name is a field, as it is everywhere else.
    let fe = with_schema(&format!("{BOTH}UPDATE customer EXCEPT CustNa."));
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
    // No schema: the fields are not known, so no name is refused.
    let fe = analyze(
        "FIND FIRST customer EXCLUSIVE-LOCK.\nUPDATE customer EXCEPT Nothing.",
        None,
    );
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
}

/// OpenEdge compiles `DISPLAY CustNa.` after `FIND FIRST customer` as the
/// field `customer.CustName` (AB03), outside any block or record phrase.
#[test]
fn an_unqualified_abbreviation_of_a_field_of_a_buffer_the_file_names_is_that_field() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY CustNa.");
    let uses: Vec<_> = fe
        .field_uses()
        .iter()
        .map(|u| (u.field.as_str(), u.access, u.abbreviated))
        .collect();
    assert_eq!(uses, [("CustName", FieldAccess::Read, true)]);
}

#[test]
fn an_unqualified_abbreviated_assignment_is_a_write_of_the_full_field() {
    let fe =
        with_schema("FIND FIRST customer EXCLUSIVE-LOCK.\nCustNa = \"x\".\ncustomer.Reg = \"r\".");
    let written: Vec<_> = fe
        .field_uses()
        .iter()
        .filter(|u| u.access != FieldAccess::Read)
        .map(|u| u.field.as_str())
        .collect();
    assert_eq!(written, ["CustName", "Region"]);
}

#[test]
fn an_unqualified_abbreviation_that_two_buffers_share_is_not_resolved_to_either() {
    // `Stat` abbreviates `ordhead.Status` only: it resolves. `CustNu` is the
    // prefix of the field of two buffers: it is the use of neither.
    let fe = with_schema(&format!("{BOTH}DISPLAY Stat.\nDISPLAY CustNu."));
    assert_eq!(names(&fe), [("ordhead".to_string(), "Status".to_string())]);
}

fn kinds_and_lists(fe: &FileEffects) -> Vec<(RecordUseKind, FieldList)> {
    fe.record_uses()
        .iter()
        .map(|r| (r.kind, r.fields.clone()))
        .collect()
}

#[test]
fn display_of_a_record_names_every_field() {
    let fe = with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY customer.");
    assert_eq!(
        kinds_and_lists(&fe),
        [(RecordUseKind::Display, FieldList::All)]
    );
    assert!(!RecordUseKind::Display.writes());
}

#[test]
fn display_of_a_record_with_an_except_list_leaves_those_fields_out() {
    let fe =
        with_schema("FIND FIRST customer NO-LOCK.\nDISPLAY customer EXCEPT Balance WITH FRAME f.");
    assert_eq!(
        kinds_and_lists(&fe),
        [(
            RecordUseKind::Display,
            FieldList::Except(vec!["Balance".to_string()])
        )]
    );
}

#[test]
fn display_of_a_field_or_an_expression_with_a_record_is_no_record_use() {
    for item in [
        "customer.CustName",
        "RECID(customer)",
        "AVAILABLE customer",
        "STRING(ROWID(customer))",
    ] {
        let fe = with_schema(&format!("FIND FIRST customer NO-LOCK.\nDISPLAY {item}."));
        assert!(
            kinds_and_lists(&fe).is_empty(),
            "{item}: {:?}",
            kinds_and_lists(&fe)
        );
    }
}

/// The synthetic schema of the `BUFFER-COMPARE` results of OpenEdge: `customer`
/// and `ordhead` share `CustNum` and `Region`.
const COMPARE_DF: &str = r#"ADD TABLE "customer"
ADD FIELD "CustNum" OF "customer" AS integer
ADD FIELD "CustName" OF "customer" AS character
ADD FIELD "Region" OF "customer" AS character
ADD FIELD "Balance" OF "customer" AS decimal

ADD TABLE "ordhead"
ADD FIELD "OrdNum" OF "ordhead" AS integer
ADD FIELD "CustNum" OF "ordhead" AS integer
ADD FIELD "Region" OF "ordhead" AS character
"#;

fn compare_uses(statement: &str) -> Vec<(String, RecordUseKind, FieldList)> {
    let source = format!("{BOTH}{statement}");
    let fe = support::analyze(&source, Some(COMPARE_DF));
    fe.record_uses()
        .iter()
        .map(|r| (r.table.name().to_string(), r.kind, r.fields.clone()))
        .collect()
}

fn only(names: &[&str]) -> FieldList {
    FieldList::Only(names.iter().map(|n| n.to_string()).collect())
}

#[test]
fn buffer_compare_reads_the_fields_both_records_have() {
    // R4-14: the fields with the same name in both records, on each side.
    let common = only(&["CustNum", "Region"]);
    assert_eq!(
        compare_uses("BUFFER-COMPARE customer TO ordhead."),
        [
            (
                "customer".to_string(),
                RecordUseKind::BufferCompare,
                common.clone()
            ),
            ("ordhead".to_string(), RecordUseKind::BufferCompare, common),
        ]
    );
    assert!(!RecordUseKind::BufferCompare.writes());
}

#[test]
fn buffer_compare_with_a_list_narrows_the_common_fields() {
    // R4-15 and R4-16: `EXCEPT` takes a field of the common ones out and
    // `USING` limits them; a name that only the source has is no common field.
    let cases = [
        ("EXCEPT Region", only(&["CustNum"])),
        ("USING CustNum", only(&["CustNum"])),
        ("EXCEPT Balance", only(&["CustNum", "Region"])),
        ("USING Balance", only(&[])),
    ];
    for (list, expected) in cases {
        let uses = compare_uses(&format!("BUFFER-COMPARE customer {list} TO ordhead."));
        let lists: Vec<_> = uses.into_iter().map(|u| u.2).collect();
        assert_eq!(lists, [expected.clone(), expected], "{list}");
    }
}

#[test]
fn buffer_compare_names_each_side_in_its_own_spelling() {
    let df = COMPARE_DF.replace("\"Region\" OF \"ordhead\"", "\"REGION\" OF \"ordhead\"");
    let source = format!("{BOTH}BUFFER-COMPARE customer TO ordhead.");
    let fe = support::analyze(&source, Some(&df));
    let lists: Vec<_> = fe.record_uses().iter().map(|r| r.fields.clone()).collect();
    assert_eq!(
        lists,
        [only(&["CustNum", "Region"]), only(&["CustNum", "REGION"])]
    );
}

#[test]
fn buffer_compare_of_a_record_the_model_does_not_know_is_unknown_and_reads_no_field() {
    // A side with no known table: which fields are common is not known, so the
    // statement is unknown and never a read of every field.
    let df = COMPARE_DF.replace("ordhead", "orders");
    let fe = support::analyze(
        &format!("{BOTH}BUFFER-COMPARE customer TO ordhead."),
        Some(&df),
    );
    assert!(fe.record_uses().is_empty(), "{:?}", kinds_and_lists(&fe));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
    // No schema at all: the same.
    let fe = support::analyze(
        "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead NO-LOCK.\nBUFFER-COMPARE customer TO ordhead.",
        None,
    );
    assert!(fe.record_uses().is_empty(), "{:?}", kinds_and_lists(&fe));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

#[test]
fn a_handle_method_that_copies_or_serializes_a_record_is_a_dynamic_field_access() {
    for call in [
        "h:BUFFER-COPY(h2).",
        "h:BUFFER-COMPARE(h2).",
        "h:RAW-TRANSFER(TRUE, h2).",
        "h:WRITE-JSON(\"file\", \"x.json\").",
        "h:WRITE-XML(\"file\", \"x.xml\").",
        "h:READ-JSON(\"file\", \"x.json\").",
        "h:READ-XML(\"file\", \"x.xml\").",
        "h:SERIALIZE-ROW(\"json\", \"file\", \"x.json\").",
    ] {
        let fe = with_schema(&format!(
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE h2 AS HANDLE NO-UNDO.\n{call}"
        ));
        assert!(has_unknown(&fe, EffectUnknown::DynamicField), "{call}");
    }
    let fe = with_schema("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh:NAME = \"x\".");
    assert!(!has_unknown(&fe, EffectUnknown::DynamicField));
}

fn copy_uses(fe: &FileEffects) -> Vec<(RecordUseKind, FieldList)> {
    fe.record_uses()
        .iter()
        .filter(|r| {
            matches!(
                r.kind,
                RecordUseKind::BufferCopySource | RecordUseKind::BufferCopyTarget
            )
        })
        .map(|r| (r.kind, r.fields.clone()))
        .collect()
}

#[test]
fn a_qualified_name_in_a_buffer_copy_list_is_the_field_of_the_source() {
    // The list names the field `Region`, not a field `src` and a field
    // `Region`: the source and the target say the same.
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src EXCEPT src.Region TO customer."
    ));
    let except = FieldList::Except(vec!["Region".to_string()]);
    assert_eq!(
        copy_uses(&fe),
        [
            (RecordUseKind::BufferCopySource, except.clone()),
            (RecordUseKind::BufferCopyTarget, except)
        ]
    );
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
    // A qualifier that is a buffer of the source's own name only.
    let fe = with_schema(&format!(
        "{COPY}BUFFER-COPY src USING src.Region src.CustName TO customer."
    ));
    let only = FieldList::Only(vec!["Region".to_string(), "CustName".to_string()]);
    assert_eq!(copy_uses(&fe)[0], (RecordUseKind::BufferCopySource, only));
}

#[test]
fn a_buffer_copy_list_with_the_name_of_another_record_is_not_understood() {
    let fe = with_schema(&format!(
        "{BOTH}DEFINE TEMP-TABLE src LIKE customer.\nBUFFER-COPY src EXCEPT ordhead.OrdNum TO customer."
    ));
    assert!(copy_uses(&fe).is_empty(), "{:?}", copy_uses(&fe));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

const THING_DF: &str = "
ADD TABLE \"thing\"
ADD FIELD \"CustName\" OF \"thing\" AS character
ADD FIELD \"Region\" OF \"thing\" AS character
ADD FIELD \"RegionName\" OF \"thing\" AS character
";

const THING_SRC: &str = "DEFINE TEMP-TABLE src\n  FIELD CustName AS CHARACTER\n  FIELD Region AS CHARACTER.\n\
                         FIND FIRST thing EXCLUSIVE-LOCK.\n";

fn thing_copy(list_and_target: &str) -> FileEffects {
    let df = format!("{}{THING_DF}", schema_text());
    support::analyze(
        &format!("{THING_SRC}BUFFER-COPY src {list_and_target}"),
        Some(&df),
    )
}

fn names_of(names: &[&str]) -> Vec<String> {
    names.iter().map(|n| n.to_string()).collect()
}

/// OpenEdge 12.8.9 (R4-01 to R4-04): a name of the list may be an abbreviation,
/// and it is read against the source, not the target (`Reg` is a prefix of two
/// fields of `thing`). The use is of the full field of the source.
#[test]
fn a_buffer_copy_list_name_is_an_abbreviation_of_a_field_of_the_source() {
    let cases = [
        // R4-01 and R4-03: the name leaves its field out of the copy.
        (
            "EXCEPT CustN TO thing.",
            FieldList::Except(names_of(&["CustName"])),
            FieldList::Only(names_of(&["Region"])),
        ),
        (
            "EXCEPT Reg TO thing.",
            FieldList::Except(names_of(&["Region"])),
            FieldList::Only(names_of(&["CustName"])),
        ),
        // R4-02 and R4-04: the name limits the copy.
        (
            "USING CustN TO thing.",
            FieldList::Only(names_of(&["CustName"])),
            FieldList::Only(names_of(&["CustName"])),
        ),
        (
            "USING Reg TO thing.",
            FieldList::Only(names_of(&["Region"])),
            FieldList::Only(names_of(&["Region"])),
        ),
    ];
    for (list, source, target) in cases {
        let fe = thing_copy(list);
        assert_eq!(
            copy_uses(&fe),
            [
                (RecordUseKind::BufferCopySource, source),
                (RecordUseKind::BufferCopyTarget, target)
            ],
            "{list}"
        );
        assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement), "{list}");
    }
}

/// R4-05: a name that is no field of the source does not compile (201). The
/// statement is not understood: no record use, and the unit is unknown.
#[test]
fn a_buffer_copy_list_name_that_is_no_field_of_the_source_is_not_understood() {
    for list in ["EXCEPT Nothing", "USING Nothing", "EXCEPT Region Nothing"] {
        let fe = thing_copy(&format!("{list} TO thing."));
        assert!(copy_uses(&fe).is_empty(), "{list}: {:?}", copy_uses(&fe));
        assert!(has_unknown(&fe, EffectUnknown::SkippedStatement), "{list}");
    }
    // A prefix that two fields of the source share is no one field.
    let df = format!("{}{THING_DF}", schema_text());
    let fe = support::analyze(
        "DEFINE TEMP-TABLE src\n  FIELD RegionA AS CHARACTER\n  FIELD RegionB AS CHARACTER.\n\
         FIND FIRST thing EXCLUSIVE-LOCK.\nBUFFER-COPY src EXCEPT Reg TO thing.",
        Some(&df),
    );
    assert!(copy_uses(&fe).is_empty(), "{:?}", copy_uses(&fe));
    assert!(has_unknown(&fe, EffectUnknown::SkippedStatement));
}

/// R4-06: `src.Region` is the field `Region` of the source.
#[test]
fn a_buffer_copy_list_name_qualified_by_the_source_is_that_field() {
    let fe = thing_copy("EXCEPT src.Region TO thing.");
    assert_eq!(
        copy_uses(&fe),
        thing_copy("EXCEPT Region TO thing.")
            .record_uses()
            .iter()
            .map(|r| (r.kind, r.fields.clone()))
            .collect::<Vec<_>>()
    );
}

/// R4-07: OpenEdge warns (5378) that the `EXCEPT` phrase only honors fields of
/// the source and ignores `thing.Region`: the field is copied. The name leaves
/// the list, the list stays understood and the field is written.
#[test]
fn a_buffer_copy_except_name_qualified_by_the_target_is_ignored() {
    let fe = thing_copy("EXCEPT thing.Region TO thing.");
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
    assert_eq!(
        copy_uses(&fe),
        [
            (RecordUseKind::BufferCopySource, FieldList::All),
            (
                RecordUseKind::BufferCopyTarget,
                FieldList::Only(names_of(&["CustName", "Region"]))
            )
        ]
    );
    // The other names of the list still leave their field out.
    let fe = thing_copy("EXCEPT CustName thing.Region TO thing.");
    assert!(!has_unknown(&fe, EffectUnknown::SkippedStatement));
    assert_eq!(
        copy_uses(&fe),
        [
            (
                RecordUseKind::BufferCopySource,
                FieldList::Except(names_of(&["CustName"]))
            ),
            (
                RecordUseKind::BufferCopyTarget,
                FieldList::Only(names_of(&["Region"]))
            )
        ]
    );
    // The effect writes the field too.
    let write = fe
        .effects()
        .iter()
        .find(|e| e.op == Op::Update)
        .expect("the copy writes thing");
    assert!(write.fields.written.iter().any(|f| f == "Region"));
}

/// Only a name qualified by the target is ignored, and only in an `EXCEPT`
/// list: OpenEdge was not asked about `USING`, a name that is no field of the
/// target, or a name of a third record.
#[test]
fn a_qualified_name_that_is_not_an_except_name_of_the_target_is_not_understood() {
    let ordhead = format!("{BOTH}DEFINE TEMP-TABLE src LIKE customer.\n");
    for list_and_target in [
        "USING thing.Region TO thing.",
        "EXCEPT thing.Nothing TO thing.",
        "EXCEPT ordhead.OrdNum TO thing.",
    ] {
        let df = format!("{}{THING_DF}", schema_text());
        let fe = support::analyze(
            &format!(
                "{ordhead}FIND FIRST thing EXCLUSIVE-LOCK.\nBUFFER-COPY src {list_and_target}"
            ),
            Some(&df),
        );
        assert!(
            copy_uses(&fe).is_empty(),
            "{list_and_target}: {:?}",
            copy_uses(&fe)
        );
        assert!(
            has_unknown(&fe, EffectUnknown::SkippedStatement),
            "{list_and_target}"
        );
    }
}

fn read_fields_of(fe: &FileEffects, table: &str) -> Vec<Vec<String>> {
    fe.effects()
        .iter()
        .filter(|e| e.op == Op::Read && e.table.name() == table)
        .map(|e| e.fields.read.clone())
        .collect()
}

/// A `CAN-FIND` reads a buffer of its own, so its fields are not references of
/// a buffer of the file. The effect still lists the fields of its table that
/// its `WHERE` names, as the read of a statement does.
#[test]
fn a_can_find_lists_the_where_fields_of_its_own_table() {
    let fe = with_schema(
        "FIND FIRST customer NO-LOCK.\n\
         IF CAN-FIND(FIRST ordhead WHERE ordhead.CustNum = customer.CustNum AND OrdNum = 1) THEN\n  \
         DISPLAY 1.",
    );
    assert_eq!(
        read_fields_of(&fe, "ordhead"),
        [["CustNum".to_string(), "OrdNum".to_string()]]
    );
    // The field of the outer record is not a field of the `CAN-FIND` table.
    assert_eq!(read_fields_of(&fe, "customer"), [Vec::<String>::new()]);
}

#[test]
fn a_can_find_word_that_a_variable_hides_is_no_field() {
    let fe = with_schema(
        "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         IF CAN-FIND(FIRST ordhead WHERE ordhead.OrdNum = 1 AND ordhead.CustNum = n) THEN\n  \
         DISPLAY 1.",
    );
    assert_eq!(
        read_fields_of(&fe, "ordhead"),
        [["OrdNum".to_string(), "CustNum".to_string()]]
    );
    let fe = with_schema(
        "DEFINE VARIABLE OrdNum AS INTEGER NO-UNDO.\n\
         IF CAN-FIND(FIRST ordhead WHERE OrdNum = 1) THEN\n  DISPLAY 1.",
    );
    assert_eq!(read_fields_of(&fe, "ordhead"), [Vec::<String>::new()]);
}

#[test]
fn the_query_that_get_reads_is_no_table_name() {
    let fe = with_schema(
        "DEFINE QUERY q FOR customer.\n\
         OPEN QUERY q FOR EACH customer NO-LOCK.\n\
         GET FIRST q.\n",
    );
    let names: Vec<_> = fe
        .table_name_uses()
        .iter()
        .filter(|u| u.abbreviated)
        .collect();
    assert!(names.is_empty(), "{names:?}");
}
