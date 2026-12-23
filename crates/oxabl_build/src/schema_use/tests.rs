use super::*;

fn table(name: &str, fields: &[&str], expressions: &[&str]) -> TableNames {
    TableNames {
        name: name.into(),
        fields: fields.iter().map(|&field| field.into()).collect(),
        expressions: expressions.iter().map(|&text| text.into()).collect(),
    }
}

fn database() -> DatabaseNames {
    DatabaseNames {
        tables: vec![
            table("Customer", &["cust-num", "zonea", "shared"], &[]),
            table("CustOrder", &["order-num", "zone", "shared"], &[]),
            table("Item", &["item-num", "weight"], &[]),
            table("ItemLog", &["logid"], &[]),
            table("warehouse", &["wh-code"], &["CAN-FIND(FIRST region)"]),
            table("region", &["code"], &["CAN-FIND(FIRST carrier)"]),
            table("carrier", &["scac"], &[]),
        ],
        sequences: vec!["next-order".into()],
    }
}

fn used(source: &str) -> Result<SchemaUse, WholeSchema> {
    let names = SchemaNames::new(&[database()]).unwrap();
    schema_use(&names, [source.as_bytes()])
}

fn tables(source: &str) -> Vec<String> {
    let used = used(source).unwrap();
    used.tables.into_iter().map(|(_, name)| name).collect()
}

#[test]
fn a_table_is_used_by_its_name_or_the_only_abbreviation() {
    assert_eq!(tables("FOR EACH CUSTOMER: END."), ["customer"]);
    assert_eq!(tables("FOR EACH custom: END."), ["customer"]);
    assert_eq!(tables("x = -carrier.x."), ["carrier"]);
    assert_eq!(tables("MESSAGE \"nothing\"."), Vec::<String>::new());
}

#[test]
fn an_abbreviation_of_two_tables_is_ambiguous_and_an_exact_name_wins() {
    let answer = used("FOR EACH cust: END.").unwrap();
    assert!(
        answer
            .ambiguous
            .contains(&(0, Namespace::Table, "cust".into()))
    );
    // Only the field `cust-num` is left of the word.
    assert_eq!(answer.tables, [(0, "customer".into())].into());
    let answer = used("FOR EACH item: END.").unwrap();
    assert!(answer.ambiguous.is_empty(), "{answer:?}");
}

#[test]
fn a_field_of_one_table_uses_it_and_of_two_tables_is_ambiguous() {
    assert_eq!(tables("DEFINE VARIABLE v LIKE weig."), ["item"]);
    // The exact name `zone` does not win over `zonea` of another table.
    let answer = used("DEFINE VARIABLE v LIKE zone.").unwrap();
    assert!(
        answer
            .ambiguous
            .contains(&(0, Namespace::Field, "zone".into()))
    );
    assert!(answer.tables.is_empty(), "{answer:?}");
}

#[test]
fn a_sequence_is_used_by_its_whole_name_only() {
    let answer = used("NEXT-VALUE(next-order)").unwrap();
    assert!(answer.sequences.contains(&(0, "next-order".into())));
    assert!(used("NEXT-VALUE(next-ord)").unwrap().sequences.is_empty());
}

#[test]
fn the_expressions_of_a_used_table_bring_their_tables() {
    assert_eq!(
        tables("UPDATE warehouse.wh-code."),
        ["carrier", "region", "warehouse"]
    );
}

#[test]
fn each_database_resolves_a_word_on_its_own() {
    let other = DatabaseNames {
        tables: vec![table("custom", &[], &[])],
        sequences: Vec::new(),
    };
    let names = SchemaNames::new(&[database(), other]).unwrap();
    let answer = schema_use(&names, [b"FOR EACH custom".as_slice()]).unwrap();
    let expected = [(0, "customer".into()), (1, "custom".into())];
    assert_eq!(answer.tables, expected.into());
}

/// Two databases with a table `customer`, each with an expression of its own.
fn two_customers() -> SchemaNames {
    let database = |expression: &str, other: &str| DatabaseNames {
        tables: vec![
            table("customer", &["name"], &[expression]),
            table(other, &[], &[]),
        ],
        sequences: Vec::new(),
    };
    SchemaNames::new(&[
        database("CAN-FIND(FIRST region)", "region"),
        database("CAN-FIND(FIRST carrier)", "carrier"),
    ])
    .unwrap()
}

/// Each `customer` with the table that its own expression names.
fn both_customers() -> BTreeSet<Name> {
    [
        (0, "customer".into()),
        (0, "region".into()),
        (1, "carrier".into()),
        (1, "customer".into()),
    ]
    .into()
}

#[test]
fn a_table_name_that_two_databases_hold_uses_both_tables() {
    for source in ["FOR EACH customer: END.", "DEFINE VARIABLE v LIKE name."] {
        let answer = schema_use(&two_customers(), [source.as_bytes()]).unwrap();
        assert_eq!(answer.tables, both_customers(), "{source}");
        assert!(answer.ambiguous.is_empty(), "{source}: {answer:?}");
    }
}

/// The qualifier can be an alias or `DICTDB`, so it never narrows the answer.
#[test]
fn a_name_that_carries_its_database_uses_the_tables_of_both() {
    for source in [
        "FIND FIRST dba.customer.",
        "DEFINE VARIABLE v LIKE dbb.customer.name.",
    ] {
        let answer = schema_use(&two_customers(), [source.as_bytes()]).unwrap();
        assert_eq!(answer.tables, both_customers(), "{source}");
    }
}

#[test]
fn an_escape_inside_a_name_joins_its_parts() {
    // `c` alone abbreviates three tables, so only the whole word uses one.
    for source in [
        "FOR EACH c~arrier",
        "FOR EACH c~\narrier",
        "FOR EACH c\\ar~\r\nrier",
    ] {
        assert!(tables(source).contains(&"carrier".to_string()), "{source}");
    }
}

#[test]
fn a_reference_that_touches_a_part_of_a_name_needs_the_whole_schema() {
    for source in [
        "FOR EACH {&x}house",
        "FOR EACH ware{&x}",
        "FOR EACH {a.i}{&b}",
        "FOR EACH ware{&nothing}house",
    ] {
        assert_eq!(used(source), Err(WholeSchema::JoinedName), "{source}");
    }
    for source in [
        "DEFINE BUTTON btn-{&x}.",
        "{&x}.cust-num",
        "{a.i} house",
        "{&x}:Frame",
    ] {
        assert!(used(source).is_ok(), "{source}");
    }
}

#[test]
fn text_that_cannot_be_read_needs_the_whole_schema() {
    assert_eq!(used("\u{11}\u{2}abc"), Err(WholeSchema::NotText));
    assert_eq!(used("F\0O\0R\0"), Err(WholeSchema::NotText));
    let mut names = database();
    names.tables.push(table("caf\u{e9}", &[], &[]));
    assert_eq!(
        SchemaNames::new(&[names]).err(),
        Some(WholeSchema::NotAscii)
    );
    let mut names = database();
    names.tables.push(table("bin", &[], &["{valid.i}"]));
    let names = SchemaNames::new(&[names]).unwrap();
    assert_eq!(
        schema_use(&names, [b"FOR EACH bin".as_slice()]),
        Err(WholeSchema::Expression)
    );
}
