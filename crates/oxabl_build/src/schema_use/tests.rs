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
fn a_part_that_touches_a_reference_brings_every_table_that_holds_it() {
    // `warehouse` brings `region` and `carrier` with its expressions.
    let warehouse: &[&str] = &["carrier", "region", "warehouse"];
    for (source, expected) in [
        ("FOR EACH {&x}house", warehouse),
        ("FOR EACH wareh{&x}", warehouse),
        ("FOR EACH {a.x}rehou{&b}", warehouse),
        // A part of a field name, with the value in another file.
        ("x = {1}eigh.", &["item"]),
        ("x = {&arg}eigh.", &["item"]),
        ("x = y{&x}-cod{&z}.", &["carrier", "region", "warehouse"]),
        ("x = {&x}g.", &["carrier", "item", "itemlog", "region"]),
        ("DEFINE BUTTON btn-{&x}.", &[]),
    ] {
        assert_eq!(tables(source), expected, "{source}");
    }
    let answer = used("NEXT-VALUE({&x}xt-ord{&y})").unwrap();
    assert_eq!(answer.sequences, [(0, "next-order".into())].into());
    assert_eq!(answer.parts, ["xt-ord".to_string()].into());
    for source in [
        "{&x}.cust-num",
        "{a.i} house",
        "{&x}:Frame",
        "ware{&x} house",
    ] {
        assert!(used(source).is_ok(), "{source}");
    }
}

#[test]
fn a_new_name_that_holds_a_part_changes_the_answer() {
    let before = used("x = {&x}zzz.").unwrap();
    assert!(before.tables.is_empty(), "{before:?}");
    let mut names = database();
    names.tables.push(table("abczzzd", &[], &[]));
    let names = SchemaNames::new(&[names]).unwrap();
    let after = schema_use(&names, [b"x = {&x}zzz.".as_slice()]).unwrap();
    assert_eq!(after.tables, [(0, "abczzzd".into())].into());
}

#[test]
fn two_references_that_touch_need_the_whole_schema() {
    for source in ["FOR EACH {a.i}{&b}", "{&a}~{&b}", "{&a}~\n{&b}"] {
        assert_eq!(used(source), Err(WholeSchema::JoinedName), "{source:?}");
    }
}

#[test]
fn an_escape_between_a_name_and_a_reference_needs_the_whole_schema() {
    for source in [
        "FOR EACH {&x}~house",
        "FOR EACH {&x}~\nhouse",
        "FOR EACH {&x}\\\r\nhouse",
        "FOR EACH ware~\n{&x}",
        "FOR EACH ware~{&x}",
        "x = {&x}~nzzz.",
    ] {
        assert_eq!(used(source), Err(WholeSchema::JoinedName), "{source:?}");
    }
    // A line break with no escape joins nothing.
    assert!(used("{a.i}\nFOR EACH carrier: END.\n{b.i}").is_ok());
}

/// `car~` and a line break give `carrier`, which holds `car`.
#[test]
fn a_name_before_an_escape_that_can_end_a_value_is_a_part() {
    let names = SchemaNames::new(&[database()]).unwrap();
    for value in [
        "&SCOPED-DEFINE t car~~\n&SCOPED-DEFINE u 1\n",
        "&SCOPED-DEFINE t car~~  \n",
        "&SCOPED-DEFINE t car~~/* c */\n",
        "&SCOPED-DEFINE t \"car~~\"",
        "&SCOPED-DEFINE t 'car~~'",
        "{a.i car~~}",
        "&SCOPED-DEFINE t car~\r\r",
        "&SCOPED-DEFINE t car~\n\n",
        "&SCOPED-DEFINE t car~\n~\n\n",
        "&SCOPED-DEFINE t car;?\r\n\r\n",
        "&SCOPED-DEFINE t car~1\n",
        "&SCOPED-DEFINE t car~14",
        "&SCOPED-DEFINE t car~",
        "&SCOPED-DEFINE t car\\\\\n",
        "&SCOPED-DEFINE t car/* c */~~\n",
        "&SCOPED-DEFINE t car/**//* /* n */ */~~\n",
        "&SCOPED-DEFINE t car/*\n*/~~\n",
        "&SCOPED-DEFINE t car~\n~~\n",
        "&SCOPED-DEFINE t CAR~~\n",
    ] {
        let texts: [&[u8]; 2] = [value.as_bytes(), b"{&t}\nrier"];
        let answer = schema_use(&names, texts);
        let answer = answer.unwrap_or_else(|whole| panic!("{value:?}: {whole:?}"));
        assert!(answer.parts.contains("car"), "{value:?}: {answer:?}");
        assert!(answer.tables.contains(&(0, "carrier".into())), "{value:?}");
    }
    // The middle of a name is no abbreviation, so only the part brings the
    // table. The reference stands in a file that is read before the value.
    let texts: [&[u8]; 2] = [b"{&t}\n", b"&SCOPED-DEFINE t rrie~~\n"];
    let answer = schema_use(&names, texts).unwrap();
    assert_eq!(answer.tables, [(0, "carrier".into())].into());
    // With no reference, nothing reads the value.
    assert!(used("x = car~~\n").unwrap().parts.is_empty());
    // The value does not end here, or no name stands before the escape.
    for value in [
        "&SCOPED-DEFINE t car~~x",
        "&SCOPED-DEFINE t car~~.",
        "&SCOPED-DEFINE t car~1x",
        "x = \"~012 ~\" \\ \". ",
        "x = replace(y, '~\\', '~\\~\\').",
        "x = car~\nrier. ",
        "x = a~ \n",
        "&SCOPED-DEFINE t car ~~",
        "&SCOPED-DEFINE t \"car\"~~",
    ] {
        let source = format!("{value}\n{{a.i}}");
        let parts = used(&source).unwrap().parts;
        assert!(parts.is_empty(), "{source:?}: {parts:?}");
    }
}

/// With `t` = `~`, `{&t}143arrier` is `carrier`: no name holds a part of it.
#[test]
fn a_value_that_is_only_an_escape_can_need_the_whole_schema() {
    let names = SchemaNames::new(&[database()]).unwrap();
    for value in [
        "&SCOPED-DEFINE t ~~\n",
        "&SCOPED-DEFINE t ~14\n",
        "&SCOPED-DEFINE t ~~{&empty}\n",
    ] {
        let texts: [&[u8]; 2] = [value.as_bytes(), b"{&t}143arrier"];
        let answer = schema_use(&names, texts);
        assert_eq!(answer, Err(WholeSchema::JoinedName), "{value:?}");
        let texts: [&[u8]; 2] = [value.as_bytes(), b"ware{&t}\nrier"];
        let answer = schema_use(&names, texts).unwrap();
        assert!(
            answer.tables.contains(&(0, "warehouse".into())),
            "{value:?}"
        );
        // No value makes an escape, so the digits stay digits.
        assert!(used("{&t}143arrier").is_ok());
    }
    for source in [
        "&SCOPED-DEFINE t {&u}~~\n",
        "&SCOPED-DEFINE t {&u}/* c */~~\n",
        "&SCOPED-DEFINE t {&u}~~{&empty}\n",
        "&SCOPED-DEFINE t car~~{&empty}\n",
        "{a.i}\nx = \"*/~~\".",
    ] {
        assert_eq!(used(source), Err(WholeSchema::JoinedName), "{source:?}");
    }
}

#[test]
fn a_reference_to_a_built_in_name_needs_the_whole_schema() {
    for source in [
        "FOR EACH {&OPSYS}",
        "x = \"{ & file-name }\".",
        "x = \"{0}\".",
        "x = {&Line-Number}.",
        "x = ;(&SEQUENCE;).",
    ] {
        assert_eq!(used(source), Err(WholeSchema::BuiltIn), "{source:?}");
    }
    for source in ["x = {&opsys2}.", "x = {&my-opsys}.", "{1} {0a.i} {opsys.i}"] {
        assert!(used(source).is_ok(), "{source:?}");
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
    for expression in ["{valid.i}", ";(valid.i;)"] {
        let mut names = database();
        names.tables.push(table("bin", &[], &[expression]));
        let names = SchemaNames::new(&[names]).unwrap();
        assert_eq!(
            schema_use(&names, [b"FOR EACH bin".as_slice()]),
            Err(WholeSchema::Expression),
            "{expression}"
        );
    }
}

#[test]
fn a_comment_names_no_table() {
    for source in [
        "/* carrier */",
        "x = 1. /* FOR EACH carrier /* nested region */ */ y = 2.",
        "\n// carrier\n",
        "x = (1) // carrier\n.",
        "DO:\n\t// carrier\r\nEND.",
        "f(1,// carrier\n2).",
        "/* a */// carrier\n",
        "/* first\n   carrier\n*/",
        "MESSAGE \"text\"/* carrier */.",
        "{x.v}\n/* carrier */",
        "{x.v} // carrier",
        "MESSAGE \"~{\". /* carrier */",
        "/**/ /* carrier **/",
        "c = \"~* and ~~\". /* carrier */",
        "&SCOPED-DEFINE x 1\n// carrier",
        "&SCOPED-DEFINE x /* a\n */ 1\n// carrier",
        "&ENDIF\n// carrier",
        "/* a; b */ // carrier; (c)",
        "/* see http://example.test & carrier */",
    ] {
        assert_eq!(tables(source), Vec::<String>::new(), "{source:?}");
    }
}

/// Each source is one that OpenEdge can compile the word of the comment from,
/// or one for which no probe showed that it cannot.
#[test]
fn a_comment_that_a_compile_may_read_keeps_its_words() {
    for source in [
        // Arguments of an include: a comment marker is argument text.
        "{x.v /* carrier */}",
        "{x.v \"x\" // carrier\n}",
        "{x.v\n/* carrier */\n}",
        "{x.v ~{ }\n/* carrier */ }",
        "{x.v a~}\n/* carrier */ }",
        "{x.v a\\}\n/* carrier */ }",
        "/* } */ {x.v /* carrier */ }",
        "{x.v \u{e9}}\n/* carrier */ }",
        // A value can end the comment opener with a `//` or a quote.
        "{1} /* carrier */",
        "{&s} x /* carrier */",
        "MESSAGE \"//\" /* carrier */",
        "~/~/ /* carrier */",
        "~057~057 /* carrier */",
        // `/` is a part of a name after a name.
        "ab/* carrier */",
        "x./* carrier */",
        "^/* carrier */",
        ";/* carrier */",
        "|/* carrier */",
        "\u{feff}/* carrier */",
        "{&e}/* carrier */",
        "ab// carrier",
        "x:// carrier",
        "~/* carrier */",
        // What the comment holds can be code after a string or another comment.
        "/* \" carrier */",
        "/* ' carrier */",
        "/* {x.v} carrier */",
        "/* a ~*/ carrier /* b */",
        "/* a \\ carrier */",
        "\n// a note\ncarrier",
        "\n// a note\r\ncarrier",
        "\n// carrier \"",
        "\n// carrier */",
        "\n// a *~/ carrier",
        // `;(` is `{`, `;?` is `~` and `;*` is `^`.
        ";(x.v\n/* carrier */ }",
        ";?/;?/ /* carrier */",
        ";/* carrier */",
        "/* a *;?/ carrier /* b */",
        "/* a ;*/ carrier */",
        "/* a ;( carrier */",
        // A `//` comment is part of the value that a define gives a name.
        "&SCOPED-DEFINE x a // carrier",
        "&GLOBAL-DEFINE x a ~\n// carrier",
        "&GLOBAL-DEFINE x a ~\r\n// carrier",
        "&SCOPED-DEFINE x a /* b\n */ // carrier",
        "&scop x a /* b\n */ /* c\n */ // carrier",
        // A `//` comment that the compiler reads inside a comment does not
        // change how deep that comment is.
        "\n// /* carrier",
        // An include that starts so may follow a name.
        "// carrier\n",
        "/* &scoped carrier */",
        "/* // carrier */",
        "/* /**/// carrier */",
        // The bracket can be the second byte of a character.
        "\u{e9}]/* carrier */",
        // So can the `~`, and then the `{` opens a reference.
        "\u{e9}~{x.v\n/* carrier */ }",
        // No end.
        "/* carrier",
        "/* /* */ carrier",
    ] {
        assert_eq!(tables(source), ["carrier"], "{source:?}");
    }
}

#[test]
fn an_octal_escape_that_can_spell_a_name_needs_the_whole_schema() {
    for source in [
        "FOR EACH ~143arrier",
        "FOR EACH ware~055house",
        "FOR EACH c\\141rrier",
        "FOR EACH ;?143arrier",
        "x = ~173inc.i~175.",
        "~173x.v\n/* carrier */ }",
        ";?173x.v\n/* carrier */ }",
        "&SCOPED-DEFINE x ~~143arrier",
        "FOR EACH ~1{&x}arrier",
    ] {
        assert_eq!(used(source), Err(WholeSchema::Escape), "{source}");
    }
    for source in ["x = \"~012 ~040 ~011\".", "x = \"~14 and \\9\"."] {
        assert!(used(source).is_ok(), "{source}");
    }
}

#[test]
fn an_escape_that_is_white_space_ends_a_word() {
    for source in [
        "FOR~tEACH~tcarrier",
        "FOR EACH~ncarrier",
        "FOR EACH\\rcarrier",
        "FOR EACH;?tcarrier",
        "FOR EACH~tc~arrier",
        "&SCOPED-DEFINE x EACH~~tcarrier",
    ] {
        assert!(tables(source).contains(&"carrier".to_string()), "{source}");
    }
}

#[test]
fn a_reference_that_digraphs_spell_touches_a_name() {
    for source in [
        "FOR EACH ;(&a;)house",
        "FOR EACH ;(&a}house",
        "FOR EACH wareh{&a;)",
    ] {
        assert_eq!(used(source).unwrap().parts.len(), 1, "{source}");
    }
    let source = "FOR EACH ;(&a;);(&b;)";
    assert_eq!(used(source), Err(WholeSchema::JoinedName), "{source}");
}

/// 0 is a unit with the include 1 and the class 2. Class 2 has the include 3
/// and names class 4, which names class 5 with its include 6.
const EDGES: [&[u32]; 7] = [&[1, 2], &[], &[3, 4], &[], &[5], &[6], &[]];

fn found(by_signature: &[u32], edges: &'static [&'static [u32]]) -> (Vec<u32>, Vec<u32>) {
    let classes = [2, 4, 5].into_iter().collect();
    let found = sources(0, by_signature, &classes, |node| edges[node as usize]);
    (
        found.texts.into_iter().collect(),
        found.signatures.into_iter().collect(),
    )
}

#[test]
fn a_class_that_the_key_holds_by_signature_gives_its_signature_and_no_include() {
    assert_eq!(found(&[2, 4], &EDGES), (vec![0, 1, 5, 6], vec![2, 4]));
    // The classes below a class that the key holds by its bytes still count by
    // their own entry.
    assert_eq!(found(&[4], &EDGES), (vec![0, 1, 2, 3, 5, 6], vec![4]));
}

#[test]
fn a_key_that_holds_no_signature_reads_every_file() {
    assert_eq!(found(&[], &EDGES), ((0..7).collect(), vec![]));
}

#[test]
fn an_include_of_a_signed_class_counts_when_the_unit_reaches_it_too() {
    const SHARED: [&[u32]; 7] = [&[2, 3], &[], &[3], &[], &[], &[], &[]];
    assert_eq!(found(&[2], &SHARED), (vec![0, 3], vec![2]));
}
