//! Black-box tests of the `.df` printer (`docs/design/schema-print.md`): the
//! golden fixtures of `fixtures/print/`, the round trip over every `.df` file
//! of the repository, the known differences against the Sports2000 dump, the
//! delta directives and the trailer. All inline inputs are synthetic.
//!
//! The round-trip tests compare `test_support::model_text`, so they need the
//! `test-support` feature, which the other crates of the workspace turn on.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_common::{Diagnostic, FileId};
use oxabl_schema::{
    AddObject, AttrValue, LineEnd, ObjectKind, ObjectName, PrintDirective, PrintOptions, Schema,
    SchemaLoader, Trigger, attribute_keywords, attribute_text, inventory, parse_df_tree,
    print_directive, print_field, print_index, print_schema, print_sequence, print_table, trailer,
    trailer_count,
};
use oxabl_workspace::InMemoryFileSystem;

const SP2K: &str = include_str!("../fixtures/sp2k.df");

/// Each fixture of `fixtures/print/` is the canonical text of the schema it
/// holds: the printer writes it back byte for byte.
const GOLDEN: &[(&str, &str)] = &[
    ("table", include_str!("../fixtures/print/table.df")),
    ("field", include_str!("../fixtures/print/field.df")),
    (
        "field-types",
        include_str!("../fixtures/print/field-types.df"),
    ),
    ("index", include_str!("../fixtures/print/index.df")),
    ("sequence", include_str!("../fixtures/print/sequence.df")),
];

/// Dumps that OpenEdge 12.8.9 wrote (`prodict/dump_df.p ("ALL", ...)`) for
/// synthetic schemas. The printer writes each back byte for byte, trailer
/// included.
const DUMPS: &[(&str, &str)] = &[
    ("dump-pr01", include_str!("../fixtures/print/dump-pr01.df")),
    (
        "dump-hidden",
        include_str!("../fixtures/print/dump-hidden.df"),
    ),
    (
        "dump-table-order",
        include_str!("../fixtures/print/dump-table-order.df"),
    ),
    (
        "dump-field-position",
        include_str!("../fixtures/print/dump-field-position.df"),
    ),
    (
        "dump-table-fold",
        include_str!("../fixtures/print/dump-table-fold.df"),
    ),
    (
        "dump-index-fold",
        include_str!("../fixtures/print/dump-index-fold.df"),
    ),
    (
        "dump-sequence-order",
        include_str!("../fixtures/print/dump-sequence-order.df"),
    ),
    (
        "dump-index-flags",
        include_str!("../fixtures/print/dump-index-flags.df"),
    ),
    (
        "dump-extent",
        include_str!("../fixtures/print/dump-extent.df"),
    ),
    ("dump-utf8", include_str!("../fixtures/print/dump-utf8.df")),
];

fn load_all(texts: &[&str]) -> (Schema, Vec<Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    let mut paths = Vec::new();
    for (at, text) in texts.iter().enumerate() {
        let path = PathBuf::from(format!("/f{at}.df"));
        fs.insert(path.clone(), (*text).to_string());
        paths.push(path);
    }
    SchemaLoader::load_files(&paths, &fs)
}

/// A load that must raise no diagnostic.
fn load_clean(texts: &[&str]) -> Schema {
    let (schema, diagnostics) = load_all(texts);
    assert_eq!(diagnostics, [], "unexpected diagnostics");
    schema
}

fn print(schema: &Schema) -> String {
    print_schema(schema, &PrintOptions::default())
}

fn line_end_text(line_end: LineEnd) -> &'static str {
    match line_end {
        LineEnd::Lf => "\n",
        LineEnd::CrLf => "\r\n",
    }
}

fn repository() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

// ---------------------------------------------------------------------------
// The golden fixtures and the layout table
// ---------------------------------------------------------------------------

/// The code page of the trailer of a dump.
fn codepage_of(dump: &str) -> &str {
    dump.lines()
        .find_map(|line| line.strip_prefix("cpstream="))
        .expect("the dump has a trailer")
}

#[test]
fn an_openedge_dump_prints_back_as_it_is() {
    for (name, text) in DUMPS {
        let schema = load_clean(&[text]);
        let options = PrintOptions {
            codepage: Some(codepage_of(text).to_string()),
            line_end: LineEnd::Lf,
        };
        assert_eq!(print_schema(&schema, &options), *text, "{name}");
    }
}

#[test]
fn a_dump_that_is_loaded_and_printed_again_is_the_same_text() {
    // The dump of a dump is a fixed point: the second print is the first.
    for (name, text) in DUMPS {
        let options = PrintOptions {
            codepage: Some(codepage_of(text).to_string()),
            line_end: LineEnd::Lf,
        };
        let once = print_schema(&load_clean(&[text]), &options);
        let twice = print_schema(&load_clean(&[&once]), &options);
        assert_eq!(twice, once, "{name}");
    }
}

#[test]
fn objects_are_printed_in_the_order_of_the_dump_whatever_the_order_they_were_added_in() {
    // The dump lists the tables by name, the fields by `POSITION` and the
    // primary index before the others by name, and the sequences as they were
    // added. The inputs add them in other orders.
    let scrambled = "\
ADD SEQUENCE \"Zseq\"\n\nADD SEQUENCE \"Aseq\"\n\n\
ADD TABLE \"tz\"\n\n\
ADD TABLE \"Ta\"\n\n\
ADD FIELD \"fb\" OF \"Ta\" AS integer\n  POSITION 3\n\n\
ADD FIELD \"fa\" OF \"Ta\" AS integer\n  POSITION 4\n\n\
ADD FIELD \"fc\" OF \"Ta\" AS integer\n  POSITION 2\n\n\
ADD INDEX \"izz\" ON \"Ta\"\n  INDEX-FIELD \"fa\" ASCENDING\n\n\
ADD INDEX \"ibb\" ON \"Ta\"\n  INDEX-FIELD \"fb\" ASCENDING\n\n\
ADD INDEX \"Imm\" ON \"Ta\"\n  PRIMARY\n  INDEX-FIELD \"fc\" ASCENDING\n\n\
ADD INDEX \"iaa\" ON \"Ta\"\n  INDEX-FIELD \"fc\" ASCENDING\n\n";
    let printed = print(&load_clean(&[scrambled]));
    let headers: Vec<&str> = printed
        .lines()
        .filter(|line| line.starts_with("ADD "))
        .map(str::trim_end)
        .collect();
    assert_eq!(
        headers,
        [
            "ADD SEQUENCE \"Zseq\"",
            "ADD SEQUENCE \"Aseq\"",
            "ADD TABLE \"Ta\"",
            "ADD FIELD \"fc\" OF \"Ta\" AS integer",
            "ADD FIELD \"fb\" OF \"Ta\" AS integer",
            "ADD FIELD \"fa\" OF \"Ta\" AS integer",
            "ADD INDEX \"Imm\" ON \"Ta\"",
            "ADD INDEX \"iaa\" ON \"Ta\"",
            "ADD INDEX \"ibb\" ON \"Ta\"",
            "ADD INDEX \"izz\" ON \"Ta\"",
            "ADD TABLE \"tz\"",
        ]
    );
}

#[test]
fn each_golden_fixture_prints_back_as_it_is() {
    for (name, text) in GOLDEN {
        let schema = load_clean(&[text]);
        assert_eq!(print(&schema), *text, "fixtures/print/{name}.df");
    }
}

/// An attribute of the grammar that the model drops: the loader reads it and
/// keeps no value, so the printer has nothing to write.
const NOT_KEPT: &[(ObjectKind, &str)] = &[
    (ObjectKind::Table, "CAN-CREATE"),
    (ObjectKind::Table, "CAN-DELETE"),
    (ObjectKind::Table, "CAN-DUMP"),
    (ObjectKind::Table, "CAN-LOAD"),
    (ObjectKind::Table, "CAN-READ"),
    (ObjectKind::Table, "CAN-WRITE"),
    (ObjectKind::Table, "LABEL-SA"),
    (ObjectKind::Table, "REPLICATION"),
    (ObjectKind::Table, "VALMSG-SA"),
    (ObjectKind::Index, "BUFFER-POOL"),
];

/// An attribute that is the negative of another: a printed file never has it.
const NEGATIVE: &[(ObjectKind, &str)] = &[
    (ObjectKind::Field, "NULL-ALLOWED"),
    (ObjectKind::Field, "NOT-CASE-SENSITIVE"),
];

#[test]
fn every_attribute_of_the_grammar_is_in_a_fixture_or_listed_as_dropped() {
    let trees: Vec<_> = GOLDEN
        .iter()
        .map(|(_, text)| parse_df_tree(text, FileId::new(1)))
        .collect();
    let counts = inventory(&trees);
    let shown: Vec<(ObjectKind, String)> = counts
        .attributes()
        .map(|(_, object, name, _)| (object, name.to_string()))
        .collect();
    for kind in [
        ObjectKind::Table,
        ObjectKind::Field,
        ObjectKind::Index,
        ObjectKind::Sequence,
    ] {
        for keyword in attribute_keywords(kind) {
            let listed = NOT_KEPT
                .iter()
                .chain(NEGATIVE)
                .any(|(k, name)| *k == kind && *name == keyword);
            let in_fixture = shown.iter().any(|(k, name)| *k == kind && name == keyword);
            assert!(
                listed != in_fixture,
                "{} {keyword}: listed as dropped {listed}, in a fixture {in_fixture}",
                kind.keyword()
            );
        }
    }
}

#[test]
fn an_attribute_that_the_model_drops_is_not_printed() {
    let text = r#"
ADD TABLE "t"
  CAN-CREATE "x"
  CAN-DELETE "x"
  CAN-DUMP "x"
  CAN-LOAD "x"
  CAN-READ "x"
  CAN-WRITE "x"
  LABEL-SA "x"
  REPLICATION "x"
  VALMSG-SA "x"
  AREA "kept"

ADD FIELD "f" OF "t" AS integer

ADD INDEX "i" ON "t"
  BUFFER-POOL "Alternate"
  INDEX-FIELD "f" ASCENDING
"#;
    let printed = print(&load_clean(&[text]));
    for (_, keyword) in NOT_KEPT {
        assert!(!printed.contains(keyword), "{keyword} in\n{printed}");
    }
    assert!(
        printed.contains("  AREA \"kept\"\n"),
        "control: AREA is kept"
    );
}

#[test]
fn a_comment_a_database_directive_and_a_constraint_are_not_printed() {
    let text = "# a comment\nADD DATABASE \"db\"\n  TYPE \"x\"\n\nADD TABLE \"t\"\n\nADD CONSTRAINT \"c\" ON \"t\"\n  PRIMARY\n\n";
    let printed = print(&load_clean(&[text]));
    assert_eq!(printed, "ADD TABLE \"t\"\n\n");
}

// ---------------------------------------------------------------------------
// Values
// ---------------------------------------------------------------------------

#[test]
fn a_quote_inside_a_value_is_doubled() {
    let text =
        "ADD TABLE \"say \"\"hi\"\"\"\n  LABEL \"a \"\"b\"\" c\"\n  DESCRIPTION \"\"\"\"\n\n";
    let schema = load_clean(&[text]);
    let table = schema.table("say \"hi\"").expect("the table loads");
    assert_eq!(table.label.as_deref(), Some("a \"b\" c"));
    assert_eq!(print(&schema), text);
}

#[test]
fn an_unknown_attribute_of_a_field_is_printed_after_the_known_ones() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer \n  CUSTOM \"two words\"\n  LABEL \"L\"\n  OTHER 5\n\n";
    let printed = print(&load_clean(&[text]));
    assert_eq!(
        printed,
        "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer \n  LABEL \"L\"\n  CUSTOM \"two words\"\n  OTHER 5\n\n"
    );
}

#[test]
fn a_length_that_is_not_digits_is_printed_as_a_string() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS character \n  SQL-WIDTH \"1 0\"\n  LENGTH 8\n\n";
    assert_eq!(print(&load_clean(&[text])), text);
}

#[test]
fn an_extra_whose_keyword_is_not_one_word_is_not_printed() {
    let schema = load_clean(&["ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n"]);
    let table = schema.table("t").expect("table");
    let mut field = table.field("f").expect("field").clone();
    let plain = print_field(table, &field);
    for keyword in ["a=b", "a b", "a\u{1}b"] {
        field.extras = vec![(keyword.into(), "x".to_string())];
        assert_eq!(print_field(table, &field), plain, "{keyword}");
    }
    field.extras = vec![("ab".into(), "x".to_string())];
    assert_ne!(
        print_field(table, &field),
        plain,
        "control: an extra is printed"
    );
}

#[test]
fn a_quoted_question_mark_initial_stays_a_string_and_a_bare_one_stays_unknown() {
    let text = "ADD TABLE \"t\"\n\nADD FIELD \"a\" OF \"t\" AS character \n  INITIAL \"?\"\n\nADD FIELD \"b\" OF \"t\" AS date \n  INITIAL ?\n\n";
    assert_eq!(print(&load_clean(&[text])), text);
}

#[test]
fn a_line_break_inside_a_value_keeps_the_line_end_of_the_value() {
    let text = "ADD TABLE \"t\"\n  DESCRIPTION \"one\ntwo\"\n\n";
    let schema = load_clean(&[text]);
    let options = PrintOptions {
        codepage: None,
        line_end: LineEnd::CrLf,
    };
    let printed = print_schema(&schema, &options);
    assert_eq!(
        printed,
        "ADD TABLE \"t\"\r\n  DESCRIPTION \"one\ntwo\"\r\n\r\n"
    );
    assert_eq!(print(&load_clean(&[&printed])), text);
}

#[test]
fn a_table_of_the_metaschema_is_never_printed() {
    let schema = load_clean(&["ADD TABLE \"t\"\n\n"]);
    assert!(
        schema.table("_file").is_some(),
        "control: the loader makes the metaschema visible"
    );
    let printed = print(&schema);
    assert_eq!(printed, "ADD TABLE \"t\"\n\n");
}

// ---------------------------------------------------------------------------
// The trailer
// ---------------------------------------------------------------------------

/// The count of the trailer that a dump ends with.
fn count_of(dump: &str) -> u64 {
    dump.trim_end()
        .rsplit('\n')
        .next()
        .and_then(|line| line.parse().ok())
        .expect("the dump ends with a count")
}

/// The text of a dump before the first `.` of its trailer.
fn before_trailer(dump: &str) -> &str {
    let at = dump.rfind("\n.\nPSC\n").expect("the dump has a trailer") + 1;
    &dump[..at]
}

#[test]
fn the_count_of_a_trailer_is_the_bytes_of_the_text_through_the_first_dot_and_its_line_feed() {
    // Each dump of OpenEdge 12.8.9 counts so: the offset of the first `.` of
    // the trailer plus 2. The UTF-8 dump has multi-byte characters, so its
    // count is in bytes, not in characters.
    for (name, text) in DUMPS {
        let before = before_trailer(text);
        assert_eq!(count_of(text), trailer_count(before), "{name}");
        assert_eq!(
            count_of(text),
            u64::try_from(before.len() + 2).expect("fits"),
            "{name}"
        );
    }
    let utf8 = DUMPS
        .iter()
        .find(|(name, _)| *name == "dump-utf8")
        .expect("dump")
        .1;
    let before = before_trailer(utf8);
    assert_ne!(
        before.chars().count(),
        before.len(),
        "control: the text has a multi-byte character"
    );
    assert_eq!(trailer_count("é日"), 7);
    assert_eq!(trailer_count(""), 2);
}

#[test]
fn the_trailer_has_five_lines_and_a_ten_digit_count() {
    // OpenEdge writes the code page argument as typed (`UTF-8`, `utf-8` and
    // `ISO8859-1` each stay as they are), and the bytes before the trailer do
    // not depend on it.
    assert_eq!(
        trailer("UTF-8", 42, LineEnd::Lf),
        ".\nPSC\ncpstream=UTF-8\n.\n0000000042\n"
    );
    assert_eq!(
        trailer("UTF-8", 42, LineEnd::CrLf),
        ".\r\nPSC\r\ncpstream=UTF-8\r\n.\r\n0000000042\r\n"
    );
    assert_eq!(
        trailer("a\nb\r", 0, LineEnd::Lf),
        ".\nPSC\ncpstream=ab\n.\n0000000000\n",
        "a control character stays out of the code page line"
    );
}

#[test]
fn a_schema_is_printed_with_a_trailer_that_counts_the_text_before_it() {
    let schema = load_clean(&[GOLDEN[0].1]);
    let body = print(&schema);
    for line_end in [LineEnd::Lf, LineEnd::CrLf] {
        let options = PrintOptions {
            codepage: Some("ISO8859-15".to_string()),
            line_end,
        };
        let printed = print_schema(&schema, &options);
        let plain = print_schema(
            &schema,
            &PrintOptions {
                codepage: None,
                line_end,
            },
        );
        let expected = format!(
            "{plain}{}",
            trailer("ISO8859-15", trailer_count(&plain), line_end)
        );
        assert_eq!(printed, expected);
        let nl = line_end_text(line_end);
        assert_eq!(printed.find(&format!(".{nl}PSC")), Some(plain.len()));
        let tree = parse_df_tree(&printed, FileId::new(1));
        assert!(tree.trailer().is_some(), "the loader sees the trailer");
        assert_eq!(tree.directives().len(), 3);
    }
    assert_eq!(
        trailer_count(&body),
        u64::try_from(body.len() + 2).unwrap_or(0)
    );
    assert!(!body.contains("PSC"), "no code page, no trailer");
}

// ---------------------------------------------------------------------------
// The Sports2000 dump
// ---------------------------------------------------------------------------

/// How `print_schema(load(sp2k.df))` differs from `sp2k.df`, each as an exact
/// text, what it becomes and how many times it occurs. Each one is a thing
/// that the model does not keep, or keeps in another form
/// (`docs/design/schema-print.md`, "Known differences").
const SP2K_DIFFERENCES: &[(&str, &str, usize)] = &[
    // The model folds `ADD UNIQUE INDEX` into the `UNIQUE` attribute.
    (
        "ADD UNIQUE INDEX \"custnumbillto\" ON \"BillTo\" \n  AREA \"Order\"\n  PRIMARY\n",
        "ADD INDEX \"custnumbillto\" ON \"BillTo\" \n  AREA \"Order\"\n  UNIQUE\n  PRIMARY\n",
        1,
    ),
    // A bare `?` and a quoted one are one value in the model.
    ("  LABEL ?\n", "  LABEL \"?\"\n", 1),
    // An `INITIAL` is always written as a string, or `?` for the unknown value.
    ("  INITIAL now\n", "  INITIAL \"now\"\n", 1),
    // The `UPDATE TABLE` at the end of the file is applied, so the table that
    // it changes prints the attributes it set.
    (
        "  DUMP-NAME \"warehous\"\n",
        "  ENCRYPTION yes\n  CIPHER-NAME \"AES_CBC_128\"\n  DUMP-NAME \"warehous\"\n",
        1,
    ),
    // OpenEdge 12.8.9 ends a field trigger with a space, as it does a table
    // trigger. The older dump of the fixture has none.
    (
        "  FIELD-TRIGGER \"Assign\" NO-OVERRIDE PROCEDURE \"benefits-dependant-care-assign.p\" CRC \"?\"\n",
        "  FIELD-TRIGGER \"Assign\" NO-OVERRIDE PROCEDURE \"benefits-dependant-care-assign.p\" CRC \"?\" \n",
        1,
    ),
    // `LOB-SIZE ?` is no `LOB-SIZE`.
    ("  LOB-SIZE ?\n", "", 1),
    // The dump ends each `INDEX-FIELD` line with a space.
    (
        "  INDEX-FIELD \"WarehouseName\" ASCENDING\n  INDEX-FIELD \"Phone\" ASCENDING\n",
        "  INDEX-FIELD \"WarehouseName\" ASCENDING \n  INDEX-FIELD \"Phone\" ASCENDING \n",
        1,
    ),
    // The `UPDATE` directives (applied above, or dropped with the attribute
    // that the model does not keep) and the constraint are not printed.
    (
        "UPDATE INDEX \"warehousenum\" OF \"Warehouse\"\n  BUFFER-POOL \"Alternate\"\n\nUPDATE TABLE \"Warehouse\"\n  ENCRYPTION YES\n  CIPHER-NAME AES_CBC_128\n\nADD CONSTRAINT \"xxx\" ON \"customer\"\n  PRIMARY\n  ACTIVE\n  CONSTRAINT-INDEX \"yyy\"\n\n",
        "",
        1,
    ),
];

#[test]
fn the_sports2000_dump_prints_back_with_the_listed_differences_only() {
    let schema = load_clean(&[SP2K]);
    let printed = print_schema(
        &schema,
        &PrintOptions {
            codepage: Some("ISO8859-15".to_string()),
            line_end: LineEnd::Lf,
        },
    );
    let (body, original_trailer) = SP2K
        .split_once("\n.\nPSC\n")
        .expect("the fixture has a trailer");
    let mut expected = format!("{body}\n");
    for (from, to, count) in SP2K_DIFFERENCES {
        assert_eq!(
            expected.matches(from).count(),
            *count,
            "the fixture no longer has {from:?} {count} times"
        );
        expected = expected.replace(from, to);
    }
    let (printed_body, printed_trailer) = printed
        .split_once("\n.\nPSC\n")
        .expect("the printed text has a trailer");
    assert_eq!(format!("{printed_body}\n"), expected);
    // The fixture was edited after the dump, so its count is not the count of
    // its text: only the lines before the count are compared.
    assert_eq!(
        printed_trailer.lines().take(2).collect::<Vec<_>>(),
        original_trailer.lines().take(2).collect::<Vec<_>>()
    );
}

// ---------------------------------------------------------------------------
// The directives of a delta
// ---------------------------------------------------------------------------

fn trigger(event: &str, overridable: bool) -> Trigger {
    Trigger {
        event: event.to_string(),
        procedure: Some("t.p".to_string()),
        overridable,
        crc: None,
    }
}

#[test]
fn attribute_text_writes_one_attribute_as_the_printer_does() {
    use AttrValue::{Flag, Integer, Text, Unknown};
    let text = |kind, keyword: &str, value: AttrValue<'_>| {
        attribute_text(kind, keyword, &value).map(|a| match a.value {
            Some(value) => format!("{} {value}", a.keyword),
            None => a.keyword,
        })
    };
    let cases: &[(ObjectKind, &str, AttrValue<'_>, Option<&str>)] = &[
        (
            ObjectKind::Field,
            "LABEL",
            Text("a \"b\""),
            Some("LABEL \"a \"\"b\"\"\""),
        ),
        (ObjectKind::Field, "label", Text("x"), Some("LABEL \"x\"")),
        (
            ObjectKind::Field,
            "LOB-SIZE",
            Text("1_0-M"),
            Some("LOB-SIZE 1_0-M"),
        ),
        (ObjectKind::Field, "LABEL", Unknown, Some("LABEL ?")),
        (
            ObjectKind::Field,
            "MAX-WIDTH",
            Integer(40),
            Some("MAX-WIDTH 40"),
        ),
        (
            ObjectKind::Field,
            "MANDATORY",
            Flag(true),
            Some("MANDATORY"),
        ),
        (
            ObjectKind::Field,
            "MANDATORY",
            Flag(false),
            Some("NULL-ALLOWED"),
        ),
        (
            ObjectKind::Field,
            "NULL-ALLOWED",
            Flag(true),
            Some("NULL-ALLOWED"),
        ),
        (
            ObjectKind::Field,
            "CASE-SENSITIVE",
            Flag(false),
            Some("NOT-CASE-SENSITIVE"),
        ),
        (
            ObjectKind::Field,
            "VIEW-AS",
            Text("VIEW-AS EDITOR"),
            Some("VIEW-AS \"VIEW-AS EDITOR\""),
        ),
        (ObjectKind::Field, "LENGTH", Text("12"), Some("LENGTH 12")),
        (
            ObjectKind::Field,
            "LOB-SIZE",
            Text("100M"),
            Some("LOB-SIZE 100M"),
        ),
        (
            ObjectKind::Field,
            "LOB-SIZE",
            Text("1 M"),
            Some("LOB-SIZE \"1 M\""),
        ),
        (
            ObjectKind::Table,
            "ENCRYPTION",
            Flag(false),
            Some("ENCRYPTION no"),
        ),
        (
            ObjectKind::Table,
            "MULTITENANT",
            Flag(true),
            Some("MULTITENANT yes"),
        ),
        (ObjectKind::Table, "FROZEN", Flag(true), Some("FROZEN")),
        (
            ObjectKind::Sequence,
            "MAX-VAL",
            Integer(-5),
            Some("MAX-VAL -5"),
        ),
        (
            ObjectKind::Sequence,
            "CYCLE-ON-LIMIT",
            Flag(true),
            Some("CYCLE-ON-LIMIT yes"),
        ),
        (ObjectKind::Index, "WORD", Flag(true), Some("WORD")),
        // What cannot be written: a flag that has no negative form, an
        // attribute that the model drops, a keyword of another kind, a value
        // of the wrong kind.
        (ObjectKind::Table, "FROZEN", Flag(false), None),
        (ObjectKind::Index, "WORD", Flag(false), None),
        (ObjectKind::Table, "CAN-READ", Text("x"), None),
        (ObjectKind::Table, "FORMAT", Text("x"), None),
        (ObjectKind::Field, "LABEL", Integer(1), None),
        (ObjectKind::Field, "MAX-WIDTH", Text("1"), None),
        (ObjectKind::Constraint, "PRIMARY", Flag(true), None),
    ];
    for (kind, keyword, value, expected) in cases {
        assert_eq!(
            text(*kind, keyword, *value).as_deref(),
            *expected,
            "{} {keyword} {value:?}",
            kind.keyword()
        );
    }
    let create = trigger("CREATE", false);
    assert_eq!(
        text(
            ObjectKind::Table,
            "TABLE-TRIGGER",
            AttrValue::Trigger(&create)
        )
        .as_deref(),
        Some("TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"t.p\" CRC \"?\"")
    );
    assert_eq!(
        text(
            ObjectKind::Field,
            "FIELD-TRIGGER",
            AttrValue::TriggerDelete("ASSIGN")
        )
        .as_deref(),
        Some("FIELD-TRIGGER \"ASSIGN\" DELETE")
    );
}

const DELTA_BASE: &str = r#"
ADD SEQUENCE "s"
  INITIAL 1
  INCREMENT 1
  CYCLE-ON-LIMIT no

ADD TABLE "t"
  AREA "Data"

ADD FIELD "a" OF "t" AS integer
  ORDER 10

ADD FIELD "b" OF "t" AS character
  ORDER 20

ADD INDEX "ia" ON "t"
  AREA "Data"
  INDEX-FIELD "a" ASCENDING

ADD INDEX "ib" ON "t"
  AREA "Data"
  INDEX-FIELD "b" ASCENDING

ADD TABLE "gone"
"#;

#[test]
fn the_directives_of_a_delta_print_as_the_golden_and_load_onto_a_base() {
    let tables = load_clean(&[GOLDEN[0].1]);
    let fields = load_clean(&[GOLDEN[1].1]);
    let indexes = load_clean(&[GOLDEN[3].1]);
    let sequences = load_clean(&[GOLDEN[4].1]);
    let every = tables.table("Everything").expect("table");
    let t = fields.table("t").expect("table");
    let all = t.field("all").expect("field");
    let it = indexes.table("t").expect("table");
    let full = it
        .get_index(&oxabl_schema::fold_atom("full"))
        .expect("index");
    let down = sequences.sequence("down").expect("sequence");
    let label = attribute_text(
        ObjectKind::Table,
        "LABEL",
        &AttrValue::Text("New \"label\""),
    )
    .expect("label");
    let clear =
        attribute_text(ObjectKind::Table, "DESCRIPTION", &AttrValue::Unknown).expect("clear");
    let widen =
        attribute_text(ObjectKind::Field, "MAX-WIDTH", &AttrValue::Integer(80)).expect("width");
    let optional =
        attribute_text(ObjectKind::Field, "MANDATORY", &AttrValue::Flag(false)).expect("optional");
    let step =
        attribute_text(ObjectKind::Sequence, "INCREMENT", &AttrValue::Integer(7)).expect("step");
    let delete = attribute_text(
        ObjectKind::Table,
        "TABLE-TRIGGER",
        &AttrValue::TriggerDelete("CREATE"),
    )
    .expect("delete");
    let directives = [
        PrintDirective::Add(AddObject::Table(every)),
        PrintDirective::Add(AddObject::Field {
            table: t,
            field: all,
        }),
        PrintDirective::Add(AddObject::Index {
            table: it,
            index: full,
        }),
        PrintDirective::Add(AddObject::Sequence(down)),
        PrintDirective::Update {
            object: ObjectName::Table("t"),
            attributes: vec![label, clear, delete],
        },
        PrintDirective::Update {
            object: ObjectName::Field {
                table: "t",
                name: "a",
            },
            attributes: vec![widen, optional],
        },
        PrintDirective::Update {
            object: ObjectName::Index {
                table: "t",
                name: "ia",
            },
            attributes: vec![],
        },
        PrintDirective::Update {
            object: ObjectName::Sequence("s"),
            attributes: vec![step],
        },
        PrintDirective::UpdatePrimaryIndex {
            table: "t",
            index: "ib",
        },
        PrintDirective::UpdateInactiveIndex {
            table: "t",
            index: "ia",
        },
        PrintDirective::Rename {
            from: ObjectName::Table("t"),
            to: "renamed",
        },
        PrintDirective::Rename {
            from: ObjectName::Field {
                table: "renamed",
                name: "b",
            },
            to: "c",
        },
        PrintDirective::Rename {
            from: ObjectName::Index {
                table: "renamed",
                name: "ib",
            },
            to: "ic",
        },
        PrintDirective::Rename {
            from: ObjectName::Sequence("s"),
            to: "s2",
        },
        PrintDirective::Drop(ObjectName::Index {
            table: "renamed",
            name: "ia",
        }),
        PrintDirective::Drop(ObjectName::Index {
            table: "renamed",
            name: "full",
        }),
        PrintDirective::Drop(ObjectName::Field {
            table: "renamed",
            name: "a",
        }),
        PrintDirective::Drop(ObjectName::Sequence("s2")),
        PrintDirective::Drop(ObjectName::Table("gone")),
    ];
    let printed: String = directives.iter().map(print_directive).collect();
    assert_eq!(printed, include_str!("../fixtures/print/directives.df"));

    // pending OpenEdge confirmation (step DL15): that OpenEdge loads this file,
    // which holds every directive form of the printer. The loader of this crate
    // applies it in order.
    let schema = load_clean(&[DELTA_BASE, &printed]);
    assert!(schema.table("t").is_none(), "t is renamed");
    assert!(schema.table("gone").is_none(), "gone is dropped");
    assert!(schema.sequence("s").is_none() && schema.sequence("s2").is_none());
    let renamed = schema.table("renamed").expect("the renamed table");
    assert_eq!(renamed.label.as_deref(), Some("New \"label\""));
    assert_eq!(renamed.description, None);
    assert!(renamed.field("a").is_none(), "a is dropped");
    assert!(renamed.field("b").is_none() && renamed.field("c").is_some());
    let ic = renamed
        .get_index(&oxabl_schema::fold_atom("ic"))
        .expect("ic");
    assert!(ic.primary, "ib became the primary index and was renamed");
    assert!(renamed.get_index(&oxabl_schema::fold_atom("ia")).is_none());
    assert!(schema.table("Everything").is_some());
    assert!(schema.sequence("down").is_some());
}

#[test]
fn an_object_prints_as_the_text_of_its_directive() {
    let fields = load_clean(&[GOLDEN[1].1]);
    let indexes = load_clean(&[GOLDEN[3].1]);
    let sequences = load_clean(&[GOLDEN[4].1]);
    let t = fields.table("t").expect("table");
    let field = t.field("all").expect("field");
    let it = indexes.table("t").expect("table");
    let index = &it.indexes[0];
    let sequence = sequences.sequence("down").expect("sequence");
    let whole = print_table(it);
    assert!(whole.starts_with("ADD TABLE \"t\"\n"), "{whole}");
    let parts = format!(
        "{}{}{}",
        print_directive(&PrintDirective::Add(AddObject::Table(it))),
        it.fields
            .iter()
            .map(|field| print_field(it, field))
            .collect::<String>(),
        it.indexes
            .iter()
            .map(|index| print_index(it, index))
            .collect::<String>()
    );
    assert_eq!(whole, parts, "a table is its header, fields and indexes");
    assert_eq!(
        it.fields.len() + it.indexes.len(),
        5,
        "control: it has parts"
    );
    assert!(print_field(t, field).starts_with("ADD FIELD \"all\" OF \"t\" AS clob \n"));
    assert!(print_index(it, index).starts_with("ADD INDEX \"full\" ON \"t\" \n"));
    assert!(print_sequence(sequence).starts_with("ADD SEQUENCE \"down\"\n"));
}

// ---------------------------------------------------------------------------
// The round trip
// ---------------------------------------------------------------------------

/// Every `.df` file of the repository, in the groups that load together: a
/// delta loads onto the file it changes. A test fails when a file is not here.
const REPOSITORY_DF: &[&[&str]] = &[
    &["clients/vscode/test/grammar/cases/attributes.df"],
    &["clients/vscode/test/grammar/cases/directives.df"],
    &["clients/vscode/test/grammar/cases/strings-comments.df"],
    &["clients/vscode/test/grammar/cases/trailer.df"],
    &["clients/vscode/test/grammar/snapshots/schema-tour.df"],
    &["crates/oxabl/tests/fixtures/explain/schema.df"],
    &["crates/oxabl/tests/fixtures/inlay_hints/schema.df"],
    &[
        "crates/oxabl/tests/fixtures/one-database/workspace/schema/base.df",
        "crates/oxabl/tests/fixtures/one-database/workspace/schema/changes.df",
        "crates/oxabl/tests/fixtures/one-database/workspace/delta/change.df",
    ],
    &["crates/oxabl_effects/tests/fields/schema.df"],
    &["crates/oxabl_effects/tests/fixtures/schema.df"],
    &["crates/oxabl_effects/tests/xref/fields.df"],
    &["crates/oxabl_lsp/tests/fixtures/effect_lenses/schema.df"],
    &["crates/oxabl_nulls/tests/fixtures/schema.df"],
    &["crates/oxabl_schema/fixtures/delta-write/case-flag/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/case-flag/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/case-rename/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/case-rename/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/clear-attributes/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/clear-attributes/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/drop-field-index/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/drop-field-index/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/drop-table/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/drop-table/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/inactive/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/inactive/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/index-fields/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/index-fields/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/new-primary/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/new-primary/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/new-table/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/new-table/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-add/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-add/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-change/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-change/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-dump-name/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/rename-dump-name/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/sequences/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/sequences/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/triggers/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/triggers/b.df"],
    &["crates/oxabl_schema/fixtures/delta-write/type-change/a.df"],
    &["crates/oxabl_schema/fixtures/delta-write/type-change/b.df"],
    &[
        "crates/oxabl_schema/fixtures/delta/drop-and-update/a.df",
        "crates/oxabl_schema/fixtures/delta/drop-and-update/delta.df",
    ],
    &["crates/oxabl_schema/fixtures/delta/drop-and-update/b.df"],
    &[
        "crates/oxabl_schema/fixtures/delta/dump-inc/a.df",
        "crates/oxabl_schema/fixtures/delta/dump-inc/delta.df",
    ],
    &["crates/oxabl_schema/fixtures/delta/dump-inc/b.df"],
    &[
        "crates/oxabl_schema/fixtures/delta/primary-index/a.df",
        "crates/oxabl_schema/fixtures/delta/primary-index/delta.df",
    ],
    &["crates/oxabl_schema/fixtures/delta/primary-index/b.df"],
    &[
        "crates/oxabl_schema/fixtures/delta/rename-then-add/a.df",
        "crates/oxabl_schema/fixtures/delta/rename-then-add/delta.df",
    ],
    &["crates/oxabl_schema/fixtures/delta/rename-then-add/b.df"],
    &["crates/oxabl_schema/fixtures/print/directives.df"],
    &["crates/oxabl_schema/fixtures/print/dump-extent.df"],
    &["crates/oxabl_schema/fixtures/print/dump-field-position.df"],
    &["crates/oxabl_schema/fixtures/print/dump-hidden.df"],
    &["crates/oxabl_schema/fixtures/print/dump-index-flags.df"],
    &["crates/oxabl_schema/fixtures/print/dump-index-fold.df"],
    &["crates/oxabl_schema/fixtures/print/dump-pr01.df"],
    &["crates/oxabl_schema/fixtures/print/dump-sequence-order.df"],
    &["crates/oxabl_schema/fixtures/print/dump-table-fold.df"],
    &["crates/oxabl_schema/fixtures/print/dump-table-order.df"],
    &["crates/oxabl_schema/fixtures/print/dump-utf8.df"],
    &["crates/oxabl_schema/fixtures/print/field-types.df"],
    &["crates/oxabl_schema/fixtures/print/field.df"],
    &["crates/oxabl_schema/fixtures/print/index.df"],
    &["crates/oxabl_schema/fixtures/print/sequence.df"],
    &["crates/oxabl_schema/fixtures/print/table.df"],
    &["crates/oxabl_schema/fixtures/sp2k.df"],
    &["crates/oxabl_schema/resources/metaschema.df"],
    &["crates/oxabl_scope/tests/fixtures/schema.df"],
];

/// The files under `crates/` and `clients/vscode/test/grammar` that end in
/// `.df`, relative to the repository, sorted.
fn discovered_df() -> Vec<String> {
    fn walk(dir: &Path, found: &mut Vec<PathBuf>) {
        let Ok(entries) = fs::read_dir(dir) else {
            return;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                walk(&path, found);
            } else if path.extension().is_some_and(|ext| ext == "df") {
                found.push(path);
            }
        }
    }
    let root = repository();
    let mut found = Vec::new();
    walk(&root.join("crates"), &mut found);
    walk(&root.join("clients/vscode/test/grammar"), &mut found);
    let mut names: Vec<String> = found
        .iter()
        .filter_map(|path| path.strip_prefix(&root).ok())
        .map(|path| path.to_string_lossy().replace('\\', "/"))
        .collect();
    names.sort();
    names
}

#[test]
fn the_list_of_df_files_is_every_df_file_of_the_repository() {
    let mut listed: Vec<String> = REPOSITORY_DF
        .iter()
        .flat_map(|group| group.iter().map(|path| (*path).to_string()))
        .collect();
    listed.sort();
    // A delta is listed with the file it changes and once more is not needed.
    listed.dedup();
    let mut found = discovered_df();
    found.retain(|path| !path.contains("/target/"));
    assert_eq!(listed, found);
}

#[cfg(feature = "test-support")]
mod round_trip {
    use super::*;
    use oxabl_schema::test_support::model_text;

    /// `schema` printed, loaded again and printed again: the same model, and a
    /// text that is its own print.
    pub fn assert_round_trip(what: &str, schema: &Schema) {
        for line_end in [LineEnd::Lf, LineEnd::CrLf] {
            let options = PrintOptions {
                codepage: Some("UTF-8".to_string()),
                line_end,
            };
            let printed = print_schema(schema, &options);
            let (again, diagnostics) = load_all(&[&printed]);
            assert_eq!(diagnostics, [], "{what}: the printed text does not load");
            assert_eq!(
                model_text(&again),
                model_text(schema),
                "{what}: the model changed"
            );
            assert_eq!(
                print_schema(&again, &options),
                printed,
                "{what}: not stable"
            );
        }
    }

    #[test]
    fn every_df_file_of_the_repository_loads_again_as_the_same_model() {
        let root = repository();
        for group in REPOSITORY_DF {
            let texts: Vec<String> = group
                .iter()
                .map(|path| {
                    let bytes = fs::read(root.join(path)).expect("the file is there");
                    String::from_utf8_lossy(&bytes).into_owned()
                })
                .collect();
            let refs: Vec<&str> = texts.iter().map(String::as_str).collect();
            let (schema, _) = load_all(&refs);
            assert_round_trip(&group.join(" + "), &schema);
        }
    }

    /// Whether the `ADD INDEX` that holds line `at` is the first of its table
    /// in `lines`: its `PRIMARY` line says what OpenEdge does with no such line.
    fn first_index_of_its_table(lines: &[&str], at: usize) -> bool {
        let header = |line: &str| line.starts_with("ADD INDEX");
        let own = lines[..at]
            .iter()
            .rposition(|line| header(line))
            .expect("a header");
        let table = lines[own].split(" ON ").nth(1);
        !lines[..own]
            .iter()
            .any(|line| header(line) && line.split(" ON ").nth(1) == table)
    }

    #[test]
    fn the_model_text_tells_two_schemas_apart_by_each_attribute() {
        // Each attribute line of a fixture, taken out, changes the model: so
        // the round trip cannot pass because the text leaves a value out.
        let mut total = 0;
        for (name, text) in GOLDEN {
            let base = model_text(&load_clean(&[text]));
            assert!(!base.is_empty());
            let lines: Vec<&str> = text.lines().collect();
            let mut checked = 0;
            for (at, line) in lines.iter().enumerate() {
                let attribute = line.starts_with("  ") && !line.starts_with("   ");
                // `no` is what a sequence has when the line is missing.
                if !attribute
                    || *line == "  CYCLE-ON-LIMIT no"
                    || (*line == "  PRIMARY" && first_index_of_its_table(&lines, at))
                {
                    continue;
                }
                let variant: String = lines
                    .iter()
                    .enumerate()
                    .filter(|(other, _)| *other != at)
                    .map(|(_, line)| format!("{line}\n"))
                    .collect();
                let (schema, _) = load_all(&[&variant]);
                assert_ne!(
                    model_text(&schema),
                    base,
                    "{name}: without {line:?} the model text is the same"
                );
                checked += 1;
            }
            total += checked;
        }
        assert!(total > 90, "only {total} attribute lines");
    }

    /// A small deterministic generator (an xorshift) for the values below.
    struct Rng(u64);

    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }

        fn below(&mut self, bound: usize) -> usize {
            usize::try_from(self.next() % u64::try_from(bound).unwrap_or(1)).unwrap_or(0)
        }

        /// A text with no line feed: after a line feed inside a quoted string
        /// the reader takes the rest of the line for a new line, which ends a
        /// trigger early.
        fn single_line(&mut self) -> String {
            self.text().replace('\n', " ")
        }

        /// A text built from the pieces that break a printer.
        fn text(&mut self) -> String {
            const PIECES: &[&str] = &[
                "a",
                "Z",
                "0",
                " ",
                "\"",
                "\"\"",
                "~",
                "\n",
                "\r\n",
                "?",
                "é",
                "日本",
                "#",
                "/*",
                "*/",
                ".",
                "'",
                "(",
                ")",
                ",",
                "=",
                "@x",
                "ADD TABLE",
                "\nADD FIELD",
                "\n.\nPSC",
                "yes",
                "-",
                "_",
                "\t",
                "INITIAL",
            ];
            let mut out = String::new();
            for _ in 0..self.below(6) {
                out.push_str(PIECES[self.below(PIECES.len())]);
            }
            out
        }
    }

    fn quoted(text: &str) -> String {
        format!("\"{}\"", text.replace('"', "\"\""))
    }

    /// A `.df` text whose every value is a text that `rng` made.
    fn generated(rng: &mut Rng, table: usize) -> String {
        let mut out = String::new();
        let name = format!("t{table}{}", rng.text());
        out.push_str(&format!("ADD TABLE {}\n", quoted(&name)));
        for keyword in [
            "AREA",
            "LABEL",
            "DESCRIPTION",
            "VALEXP",
            "VALMSG",
            "DUMP-NAME",
        ] {
            if rng.below(2) == 0 {
                out.push_str(&format!("  {keyword} {}\n", quoted(&rng.text())));
            }
        }
        out.push('\n');
        for field in 0..rng.below(4) {
            let field_name = format!("f{field}{}", rng.text());
            out.push_str(&format!(
                "ADD FIELD {} OF {} AS character\n",
                quoted(&field_name),
                quoted(&name)
            ));
            for keyword in [
                "FORMAT",
                "LABEL",
                "INITIAL",
                "HELP",
                "VALEXP",
                "VALMSG",
                "COLUMN-LABEL",
                "DESCRIPTION",
                "LABEL-SA",
                "LOB-AREA",
                "CUSTOM",
                "VIEW-AS",
                "LENGTH",
            ] {
                if rng.below(2) == 0 {
                    out.push_str(&format!("  {keyword} {}\n", quoted(&rng.text())));
                }
            }
            if rng.below(3) == 0 {
                out.push_str(&format!(
                    "  FIELD-TRIGGER {} OVERRIDE PROCEDURE {} CRC {}\n",
                    quoted(&rng.single_line()),
                    quoted(&rng.single_line()),
                    quoted(&rng.single_line())
                ));
            }
            out.push('\n');
        }
        out.push_str(&format!(
            "ADD INDEX {} ON {}\n  INDEX-FIELD {} ASCENDING\n\n",
            quoted(&rng.text()),
            quoted(&name),
            quoted(&rng.text())
        ));
        out
    }

    #[test]
    fn a_value_made_of_awkward_pieces_survives_a_round_trip() {
        let mut rng = Rng(0x9E37_79B9_7F4A_7C15);
        for round in 0..300 {
            let text = generated(&mut rng, round);
            let (schema, _) = load_all(&[&text]);
            assert_round_trip(&format!("round {round}: {text:?}"), &schema);
        }
    }
}
