//! The attributes that the model keeps beyond the first ones: triggers,
//! categories, storage and encryption of a table, column labels, LOB and `-SA`
//! texts of a field, and local indexes. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::Severity;
use oxabl_schema::{Schema, SchemaLoader};
use oxabl_workspace::InMemoryFileSystem;

const SP2K: &str = include_str!("../fixtures/sp2k.df");

fn load(text: &str) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/a.df"), text.to_string());
    let (schema, diagnostics) = SchemaLoader::load_files(&[PathBuf::from("/a.df")], &fs);
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:#?}"
    );
    schema
}

#[test]
fn table_triggers_keep_their_event_procedure_override_and_crc() {
    let schema = load(
        r#"ADD TABLE "t"
  TABLE-TRIGGER "CREATE" NO-OVERRIDE PROCEDURE "a/create.p" CRC "1234"
  TABLE-TRIGGER "WRITE" OVERRIDE PROCEDURE "write.p" CRC "?"
  TABLE-TRIGGER "FIND" PROCEDURE "find.p"
"#,
    );
    let triggers = &schema.table("t").expect("t").triggers;
    let shown: Vec<_> = triggers
        .iter()
        .map(|t| {
            (
                t.event.as_str(),
                t.procedure.as_deref(),
                t.overridable,
                t.crc.as_deref(),
            )
        })
        .collect();
    assert_eq!(
        shown,
        [
            ("CREATE", Some("a/create.p"), false, Some("1234")),
            ("WRITE", Some("write.p"), true, None),
            ("FIND", Some("find.p"), false, None),
        ]
    );
}

#[test]
fn a_field_trigger_is_kept_on_the_field() {
    let schema = load(
        r#"ADD TABLE "t"
ADD FIELD "f" OF "t" AS character
  FIELD-TRIGGER "Assign" OVERRIDE PROCEDURE "as.p" CRC "9"
  MANDATORY
"#,
    );
    let field = schema.table("t").and_then(|t| t.field("f")).expect("f");
    assert!(field.mandatory, "the attribute after a trigger is read");
    let [trigger] = field.triggers() else {
        panic!("one trigger: {:?}", field.triggers());
    };
    assert_eq!(trigger.event, "Assign");
    assert_eq!(trigger.procedure.as_deref(), Some("as.p"));
    assert!(trigger.overridable);
    assert_eq!(trigger.crc.as_deref(), Some("9"));
}

#[test]
fn table_category_tenancy_pool_and_encryption_are_read() {
    let schema = load(
        r#"ADD TABLE "t"
  CATEGORY "Archive"
  MULTITENANT yes
  KEEP-DEFAULT-AREA
  BUFFER-POOL "Alternate"
  ENCRYPTION yes
  CIPHER-NAME "AES_CBC_256"
ADD TABLE "plain"
  ENCRYPTION no
"#,
    );
    let t = schema.table("t").expect("t");
    assert_eq!(t.category.as_deref(), Some("Archive"));
    assert!(t.multitenant && t.keep_default_area);
    assert_eq!(t.buffer_pool.as_deref(), Some("Alternate"));
    assert_eq!(t.encryption, Some(true));
    assert_eq!(t.cipher_name.as_deref(), Some("AES_CBC_256"));
    let plain = schema.table("plain").expect("plain");
    assert_eq!(plain.encryption, Some(false));
    assert!(!plain.multitenant && plain.category.is_none());
}

#[test]
fn a_cipher_name_without_quotes_is_read() {
    let schema = load("ADD TABLE \"t\"\n  CIPHER-NAME AES_CBC_128\n");
    assert_eq!(
        schema.table("t").and_then(|t| t.cipher_name.as_deref()),
        Some("AES_CBC_128")
    );
}

#[test]
fn a_column_label_is_read() {
    let schema = load(
        "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  COLUMN-LABEL \"Col\"\n  LABEL \"Long\"\n",
    );
    let field = schema.table("t").and_then(|t| t.field("f")).expect("f");
    assert_eq!(field.column_label.as_deref(), Some("Col"));
    assert_eq!(field.label.as_deref(), Some("Long"));
    assert!(field.details.is_none(), "no detail, no box");
}

#[test]
fn lob_and_clob_attributes_are_read() {
    let schema = load(
        r#"ADD TABLE "t"
ADD FIELD "b" OF "t" AS blob
  LOB-AREA "Lob Area"
  LOB-BYTES 104857600
  LOB-SIZE 100M
ADD FIELD "c" OF "t" AS clob
  CLOB-CODEPAGE "iso8859-1"
  CLOB-COLLATION "basic"
  CLOB-TYPE 2
  LOB-SIZE ?
"#,
    );
    let table = schema.table("t").expect("t");
    let blob = table
        .field("b")
        .and_then(|f| f.details.as_deref())
        .expect("b");
    assert_eq!(blob.lob_area.as_deref(), Some("Lob Area"));
    assert_eq!(blob.lob_bytes, Some(104_857_600));
    assert_eq!(blob.lob_size.as_deref(), Some("100M"));
    let clob = table
        .field("c")
        .and_then(|f| f.details.as_deref())
        .expect("c");
    assert_eq!(clob.clob_codepage.as_deref(), Some("iso8859-1"));
    assert_eq!(clob.clob_collation.as_deref(), Some("basic"));
    assert_eq!(clob.clob_type, Some(2));
    assert_eq!(clob.lob_size, None, "`?` is no size");
}

#[test]
fn each_sa_text_is_read() {
    let schema = load(
        r#"ADD TABLE "t"
ADD FIELD "f" OF "t" AS character
  LABEL-SA "l"
  COLUMN-LABEL-SA "cl"
  FORMAT-SA "fo"
  INITIAL-SA "i"
  HELP-SA "h"
  VALMSG-SA "v"
"#,
    );
    let details = schema
        .table("t")
        .and_then(|t| t.field("f"))
        .and_then(|f| f.details.as_deref())
        .expect("details");
    let shown = [
        &details.label_sa,
        &details.column_label_sa,
        &details.format_sa,
        &details.initial_sa,
        &details.help_sa,
        &details.valmsg_sa,
    ]
    .map(|text| text.as_deref());
    assert_eq!(
        shown,
        [
            Some("l"),
            Some("cl"),
            Some("fo"),
            Some("i"),
            Some("h"),
            Some("v")
        ]
    );
}

#[test]
fn a_local_index_is_marked() {
    let schema = load(
        r#"ADD TABLE "t"
ADD FIELD "f" OF "t" AS integer
ADD INDEX "a" ON "t"
  IS-LOCAL
  INDEX-FIELD "f" ASCENDING
ADD INDEX "b" ON "t"
  INDEX-FIELD "f" ASCENDING
"#,
    );
    let t = schema.table("t").expect("t");
    let local: Vec<bool> = t.indexes.iter().map(|i| i.is_local).collect();
    assert_eq!(local, [true, false]);
}

#[test]
fn sp2k_triggers_and_column_labels_are_read() {
    let schema = load(SP2K);
    let table_triggers: usize = schema.tables().map(|(_, t)| t.triggers.len()).sum();
    let column_labels = schema
        .tables()
        .flat_map(|(_, t)| &t.fields)
        .filter(|f| f.column_label.is_some())
        .count();
    let field_triggers: usize = schema
        .tables()
        .flat_map(|(_, t)| &t.fields)
        .map(|f| f.triggers().len())
        .sum();
    assert_eq!(table_triggers, 20);
    assert_eq!(column_labels, 16);
    assert_eq!(field_triggers, 1);
    let warehouse = schema.table("warehouse").expect("warehouse");
    assert_eq!(warehouse.encryption, Some(true));
    assert_eq!(warehouse.cipher_name.as_deref(), Some("AES_CBC_128"));
    assert_eq!(warehouse.buffer_pool, None, "the pool is the index's");
}
